// -*- Mode: C -*-

// HDR thumbnails of SDR images with gain maps.
//
// an "Ultra HDR" JPEG (Pixel phones, and Android generally) is an
//  ordinary SDR JPEG with a second, small JPEG appended: the gain map,
//  found through the MPF segment (photos/ultrahdr.scm finds it).  the
//  gain map's XMP says how to use it (the hdrgm: namespace):
//
//    g      = gainmap ^ (1 / Gamma)                         (0..1)
//    boost  = GainMapMin * (1 - g) + GainMapMax * g         (log2)
//    HDR    = (SDR + OffsetSDR) * 2^boost - OffsetHDR       (linear light)
//
//  (that's the whole HDR rendition: a display that can't show all of it
//  would weight boost by its headroom, between HDRCapacityMin and Max.)
//
// here both images are decoded at a reduced scale by libjpeg (as in
//  jpegthumb.c), the gain map is applied (sampled bilinearly: it's
//  smaller than the image), and the result is encoded as a JPEG XL
//  image by libjxl, with PQ and SDR white at 203 nits (ITU-R BT.2408),
//  in the image's primaries (sRGB, or Display P3, from its ICC profile).
//
// unlike the other shims this is done in one call: both decodes are of
//  small scaled images (~50-100ms for 12 megapixels).
//
//   gm_thumbnail (path, gm_offset, gm_length, xmp, target, orientation, dst, cap)
//     the thumbnail (up to <cap> bytes into <dst>): its size, or -1.
//     <xmp> is the gain map's XMP packet; <orientation> (EXIF) is put
//     in the JPEG XL header.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <math.h>
#include <setjmp.h>
#include <jpeglib.h>
#include <jxl/encode.h>
#include <jxl/thread_parallel_runner.h>

#include "gainmap.h"
#include "gm_encode.h"

// --------------------------------------------------------------------------------
// hdrgm: values from XMP, as attributes (hdrgm:GainMapMax="1.07") or, one
//  per channel, as an rdf:Seq of rdf:li elements.

static int
gm_values (const char *xmp, const char *name, double out[3])
{
  char key[64];
  snprintf (key, sizeof key, "hdrgm:%s=\"", name);
  const char *p = strstr (xmp, key);
  if (p) {
    out[0] = out[1] = out[2] = strtod (p + strlen (key), NULL);
    return 1;
  }
  snprintf (key, sizeof key, "<hdrgm:%s>", name);
  p = strstr (xmp, key);
  if (!p) {
    return 0;
  }
  char close[64];
  snprintf (close, sizeof close, "</hdrgm:%s>", name);
  const char *end = strstr (p, close);
  int n = 0;
  while (n < 3 && (p = strstr (p, "<rdf:li>")) && (!end || p < end)) {
    p += 8;
    out[n++] = strtod (p, NULL);
  }
  for (int i = n; i < 3 && n > 0; i++) {
    out[i] = out[n - 1];
  }
  return n;
}

// --------------------------------------------------------------------------------
// decoding a JPEG (in memory) at a reduced scale

typedef struct {
  struct jpeg_error_mgr pub;
  jmp_buf jump;
} gm_error;

static void
gm_error_exit (j_common_ptr cinfo)
{
  longjmp (((gm_error *) cinfo->err)->jump, 1);
}

static void
gm_message (j_common_ptr cinfo)
{
}

typedef struct {
  int width, height, channels;
  uint8_t *pixels;
  int p3;               // Display P3 primaries (from the ICC profile)
} gm_image;

// is the ICC profile's red primary Display P3's (rather than sRGB's)?
//  (rXYZ, D50-adapted: X is 0.436 for sRGB, 0.515 for P3.)
int
gm_icc_is_p3 (const uint8_t *icc, unsigned int len)
{
  if (len < 132) {
    return 0;
  }
  uint32_t count = (icc[128] << 24) | (icc[129] << 16) | (icc[130] << 8) | icc[131];
  for (uint32_t i = 0; i < count && 132 + 12 * (i + 1) <= len; i++) {
    const uint8_t *t = icc + 132 + 12 * i;
    if (memcmp (t, "rXYZ", 4) == 0) {
      uint32_t off = (t[4] << 24) | (t[5] << 16) | (t[6] << 8) | t[7];
      if (off + 12 > len) {
        return 0;
      }
      const uint8_t *x = icc + off + 8;
      int32_t fixed = (int32_t) ((x[0] << 24) | (x[1] << 16) | (x[2] << 8) | x[3]);
      return fixed / 65536.0 > 0.48;
    }
  }
  return 0;
}

// decode <data> at the largest 1/n scale whose size is at least
//  <min_w> x <min_h> (or <target> on the long side, if min_w is 0).
static int
gm_decode (const uint8_t *data, size_t len, int target, int min_w, int min_h, gm_image *out)
{
  struct jpeg_decompress_struct d;
  gm_error err;
  memset (out, 0, sizeof *out);
  d.err = jpeg_std_error (&err.pub);
  err.pub.error_exit = gm_error_exit;
  err.pub.output_message = gm_message;
  if (setjmp (err.jump)) {
    jpeg_destroy_decompress (&d);
    free (out->pixels);
    out->pixels = NULL;
    return 0;
  }
  jpeg_create_decompress (&d);
  jpeg_mem_src (&d, data, len);
  jpeg_save_markers (&d, JPEG_APP0 + 2, 0xffff);
  jpeg_read_header (&d, TRUE);
  JOCTET *icc = NULL;
  unsigned int icc_len = 0;
  if (jpeg_read_icc_profile (&d, &icc, &icc_len)) {
    out->p3 = gm_icc_is_p3 (icc, icc_len);
    free (icc);
  }
  unsigned int denom = 8;
  for (; denom > 1; denom /= 2) {
    unsigned int w = (d.image_width + denom - 1) / denom;
    unsigned int h = (d.image_height + denom - 1) / denom;
    unsigned int longest = w > h ? w : h;
    if (min_w > 0 ? (w >= (unsigned) min_w && h >= (unsigned) min_h) : longest >= (unsigned) target) {
      break;
    }
  }
  d.scale_num = 1;
  d.scale_denom = denom;
  d.out_color_space = (d.num_components == 1) ? JCS_GRAYSCALE : JCS_RGB;
  jpeg_start_decompress (&d);
  out->width = d.output_width;
  out->height = d.output_height;
  out->channels = d.output_components;
  size_t row = (size_t) out->width * out->channels;
  out->pixels = malloc (row * out->height);
  if (!out->pixels) {
    jpeg_destroy_decompress (&d);
    return 0;
  }
  while (d.output_scanline < d.output_height) {
    JSAMPROW r = out->pixels + row * d.output_scanline;
    jpeg_read_scanlines (&d, &r, 1);
  }
  jpeg_finish_decompress (&d);
  jpeg_destroy_decompress (&d);
  return 1;
}

// --------------------------------------------------------------------------------

static double
srgb_to_linear (double v)
{
  return v <= 0.04045 ? v / 12.92 : pow ((v + 0.055) / 1.055, 2.4);
}

// SMPTE ST 2084: nits (0..10000) to the PQ signal (0..1).
double
gm_pq (double nits)
{
  const double m1 = 0.1593017578125, m2 = 78.84375;
  const double c1 = 0.8359375, c2 = 18.8515625, c3 = 18.6875;
  double y = nits / 10000.0;
  if (y <= 0) {
    return 0;
  }
  double ym = pow (y, m1);
  return pow ((c1 + c2 * ym) / (1 + c3 * ym), m2);
}

// sample channel <c> of <img> at (x, y), bilinearly, as 0..1.
static double
gm_sample (const gm_image *img, double x, double y, int c)
{
  if (x < 0) x = 0;
  if (y < 0) y = 0;
  if (x > img->width - 1) x = img->width - 1;
  if (y > img->height - 1) y = img->height - 1;
  int x0 = (int) x, y0 = (int) y;
  int x1 = x0 + 1 < img->width ? x0 + 1 : x0;
  int y1 = y0 + 1 < img->height ? y0 + 1 : y0;
  double fx = x - x0, fy = y - y0;
  int ch = c < img->channels ? c : 0;
#define P(xx, yy) (img->pixels[((size_t) (yy) * img->width + (xx)) * img->channels + ch] / 255.0)
  double top = P (x0, y0) * (1 - fx) + P (x1, y0) * fx;
  double bot = P (x0, y1) * (1 - fx) + P (x1, y1) * fx;
#undef P
  return top * (1 - fy) + bot * fy;
}

static uint8_t *
gm_read_range (FILE *f, long offset, long length)
{
  uint8_t *buf = malloc (length);
  if (buf && (fseek (f, offset, SEEK_SET) != 0 || fread (buf, 1, length, f) != (size_t) length)) {
    free (buf);
    buf = NULL;
  }
  return buf;
}


// --------------------------------------------------------------------------------
// encoding linear-light HDR (<pixels>: w*h RGB floats, the PQ signal) as
//  JPEG XL, with PQ, in sRGB's or Display P3's primaries.  <peak>: the
//  brightest pixel, in nits.  returns the size of the image (malloc'd,
//  at *dst), or -1.

long
gm_encode (float *pixels, int w, int h, int p3, double peak, int orientation, uint8_t **dst)
{
  long result = -1;
  JxlEncoder *enc = NULL;
  uint8_t *out = NULL;
  void *runner = NULL;
  size_t n = (size_t) w * h;
  *dst = NULL;
  if (!(enc = JxlEncoderCreate (NULL))) {
    goto done;
  }
  // a big image (a full one, not a thumbnail) is encoded by several
  //  threads: it's a second or more for one.  (they're done with by the
  //  time this returns.)
  if (n > 1000000) {
    runner = JxlThreadParallelRunnerCreate (NULL, JxlThreadParallelRunnerDefaultNumWorkerThreads ());
    if (runner && JxlEncoderSetParallelRunner (enc, JxlThreadParallelRunner, runner) != JXL_ENC_SUCCESS) {
      goto done;
    }
  }
  JxlBasicInfo bi;
  JxlEncoderInitBasicInfo (&bi);
  bi.xsize = w;
  bi.ysize = h;
  bi.bits_per_sample = 16;
  bi.num_color_channels = 3;
  bi.uses_original_profile = JXL_FALSE;
  bi.intensity_target = peak > SDR_WHITE_NITS ? (float) peak : (float) SDR_WHITE_NITS;
  bi.orientation = (orientation >= 1 && orientation <= 8) ? (JxlOrientation) orientation : JXL_ORIENT_IDENTITY;
  JxlColorEncoding ce;
  memset (&ce, 0, sizeof ce);
  ce.color_space = JXL_COLOR_SPACE_RGB;
  ce.white_point = JXL_WHITE_POINT_D65;
  ce.primaries = p3 ? JXL_PRIMARIES_P3 : JXL_PRIMARIES_SRGB;
  ce.transfer_function = JXL_TRANSFER_FUNCTION_PQ;
  ce.rendering_intent = JXL_RENDERING_INTENT_RELATIVE;
  if (JxlEncoderSetBasicInfo (enc, &bi) != JXL_ENC_SUCCESS
      || JxlEncoderSetColorEncoding (enc, &ce) != JXL_ENC_SUCCESS) {
    goto done;
  }
  JxlEncoderFrameSettings *fs = JxlEncoderFrameSettingsCreate (enc, NULL);
  JxlEncoderSetFrameDistance (fs, 1.5f);
  JxlEncoderFrameSettingsSetOption (fs, JXL_ENC_FRAME_SETTING_EFFORT, 4);
  JxlPixelFormat format = { 3, JXL_TYPE_FLOAT, JXL_NATIVE_ENDIAN, 0 };
  if (JxlEncoderAddImageFrame (fs, &format, pixels, n * 3 * sizeof (float)) != JXL_ENC_SUCCESS) {
    goto done;
  }
  JxlEncoderCloseInput (enc);
  size_t ocap = 65536;
  if (!(out = malloc (ocap))) {
    goto done;
  }
  uint8_t *next = out;
  size_t avail = ocap;
  JxlEncoderStatus st;
  while ((st = JxlEncoderProcessOutput (enc, &next, &avail)) == JXL_ENC_NEED_MORE_OUTPUT) {
    size_t used = next - out;
    uint8_t *bigger = realloc (out, ocap * 2);
    if (!bigger) {
      goto done;
    }
    out = bigger;
    ocap *= 2;
    next = out + used;
    avail = ocap - used;
  }
  if (st == JXL_ENC_SUCCESS) {
    result = next - out;
    *dst = out;
    out = NULL;
  }
 done:
  if (enc) JxlEncoderDestroy (enc);
  if (runner) JxlThreadParallelRunnerDestroy (runner);
  free (out);
  return result;
}



long
gm_thumbnail (char *path, long gm_offset, long gm_length, char *xmp,
              int target, int orientation, char *dst, long cap)
{
  long result = -1;
  FILE *f = fopen (path, "rb");
  uint8_t *sdr_data = NULL, *gm_data = NULL;
  gm_image sdr = { 0 }, gain = { 0 };
  float *pixels = NULL;
  double mn[3] = { 0, 0, 0 }, mx[3], gamma[3] = { 1, 1, 1 };
  double osdr[3] = { 1 / 64.0, 1 / 64.0, 1 / 64.0 }, ohdr[3] = { 1 / 64.0, 1 / 64.0, 1 / 64.0 };

  if (!f || gm_length <= 0 || gm_offset <= 0) {
    goto done;
  }
  // a gain map that's the HDR version's, applied to an HDR base: not
  //  this (it would make an SDR one).
  if (strstr (xmp, "BaseRenditionIsHDR=\"True\"") || !gm_values (xmp, "GainMapMax", mx)) {
    goto done;
  }
  gm_values (xmp, "GainMapMin", mn);
  gm_values (xmp, "Gamma", gamma);
  gm_values (xmp, "OffsetSDR", osdr);
  gm_values (xmp, "OffsetHDR", ohdr);
  // the primary image is everything before the gain map (MPF puts it
  //  first); a JPEG decoder stops at its EOI anyway.
  if (!(sdr_data = gm_read_range (f, 0, gm_offset)) || !(gm_data = gm_read_range (f, gm_offset, gm_length))) {
    goto done;
  }
  if (!gm_decode (sdr_data, gm_offset, target, 0, 0, &sdr)
      || !gm_decode (gm_data, gm_length, 0, sdr.width, sdr.height, &gain)) {
    goto done;
  }
  // the gain map can be smaller than <sdr> still (it's usually a quarter
  //  of the image's size): bilinear.
  size_t n = (size_t) sdr.width * sdr.height;
  if (!(pixels = malloc (n * 3 * sizeof (float)))) {
    goto done;
  }
  double sx = (double) gain.width / sdr.width, sy = (double) gain.height / sdr.height;
  double peak = 0;
  for (int y = 0; y < sdr.height; y++) {
    for (int x = 0; x < sdr.width; x++) {
      size_t i = (size_t) y * sdr.width + x;
      double gx = (x + 0.5) * sx - 0.5, gy = (y + 0.5) * sy - 0.5;
      for (int c = 0; c < 3; c++) {
        double v = sdr.pixels[i * sdr.channels + (sdr.channels == 1 ? 0 : c)] / 255.0;
        double g = gm_sample (&gain, gx, gy, c);
        if (gamma[c] != 1.0 && gamma[c] > 0) {
          g = pow (g, 1.0 / gamma[c]);
        }
        double boost = mn[c] * (1 - g) + mx[c] * g;
        double hdr = (srgb_to_linear (v) + osdr[c]) * exp2 (boost) - ohdr[c];
        double nits = (hdr > 0 ? hdr : 0) * SDR_WHITE_NITS;
        if (nits > peak) {
          peak = nits;
        }
        pixels[i * 3 + c] = (float) gm_pq (nits);
      }
    }
  }

  {
    uint8_t *jxl = NULL;
    long len = gm_encode (pixels, sdr.width, sdr.height, sdr.p3, peak, orientation, &jxl);
    if (len > 0) {
      result = len;
      memcpy (dst, jxl, result < cap ? result : cap);
    }
    free (jxl);
  }
 done:
  if (f) fclose (f);
  free (sdr_data);
  free (gm_data);
  free (sdr.pixels);
  free (gain.pixels);
  free (pixels);
  return result;
}
