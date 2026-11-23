// -*- Mode: C -*-

// HDR JPEG XL images of iPhone HEICs, from their gain maps.
//
// an iPhone's HEIC is an SDR image (Display P3) with an auxiliary image:
//  the gain map (urn:com:apple:photo:2020:aux:hdrgainmap), one channel,
//  a quarter of the image's size, HEVC-coded like the image.  Apple's
//  "Applying Apple HDR effect to your photos" says how to use it:
//
//    headroom = from the MakerNote's tags 33 and 48 (below)
//    gain     = the gain map, made linear with Rec. 709's transfer
//    HDR      = SDR * (1 + (headroom - 1) * gain)       (linear light)
//
//  with 1.0 as SDR white.  (a newer file may say its headroom in the
//  gain map's XMP, as HDRGainMap:HDRGainMapHeadroom: that's used first.)
//
// the images are decoded by libheif (and libde265), with no rotation or
//  mirroring (the caller passes the primary image's, as an EXIF
//  orientation: it goes in the JPEG XL header).  the result is encoded
//  as in gainmap.c: PQ, SDR white at 203 nits.
//
//   hg_jxl (path, target, orientation, outpath)
//     writes the image to <outpath> (by way of a temporary name, so
//     that it's never seen half-written): its size, or -1 (no gain
//     map, or something failed).  <target> is a thumbnail's longest side; for
//     those the file's own thumbnail (320 pixels, usually) is used if
//     it's big enough, so only the gain map is decoded at full size
//     (~2000x1500).  0 means the full image.

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <math.h>
#include <libheif/heif.h>

#include "heifgain.h"
#include "gm_encode.h"

#define APPLE_GAIN_MAP "urn:com:apple:photo:2020:aux:hdrgainmap"

// --------------------------------------------------------------------------------
// the headroom

static uint32_t
rd32 (const uint8_t *p, int be)
{
  return be ? ((uint32_t) p[0] << 24) | (p[1] << 16) | (p[2] << 8) | p[3]
            : ((uint32_t) p[3] << 24) | (p[2] << 16) | (p[1] << 8) | p[0];
}

static uint16_t
rd16 (const uint8_t *p, int be)
{
  return be ? (p[0] << 8) | p[1] : (p[1] << 8) | p[0];
}

// tag <tag> of the Apple MakerNote (in an EXIF block) as a number.  the
//  MakerNote is "Apple iOS\0", a version (2 bytes), a byte order, and
//  an IFD, with offsets from the MakerNote's start.
static int
apple_maker_value (const uint8_t *exif, size_t len, int tag, double *out)
{
  const uint8_t *mn = NULL;
  for (size_t i = 0; i + 10 <= len; i++) {
    if (memcmp (exif + i, "Apple iOS", 10) == 0) {
      mn = exif + i;
      break;
    }
  }
  if (!mn) {
    return 0;
  }
  size_t avail = len - (mn - exif);
  if (avail < 16) {
    return 0;
  }
  int be = mn[12] == 'M';
  int count = rd16 (mn + 14, be);
  for (int k = 0; k < count && 16 + 12 * (size_t) (k + 1) <= avail; k++) {
    const uint8_t *e = mn + 16 + 12 * k;
    if (rd16 (e, be) != tag) {
      continue;
    }
    int type = rd16 (e + 2, be);
    uint32_t value = rd32 (e + 8, be);
    if (type == 5 || type == 10) {      // (signed) rational
      if ((size_t) value + 8 > avail) {
        return 0;
      }
      uint32_t num = rd32 (mn + value, be), den = rd32 (mn + value + 4, be);
      if (den == 0) {
        return 0;
      }
      *out = (type == 10) ? (double) (int32_t) num / (int32_t) den : (double) num / den;
      return 1;
    }
    if (type == 11) {                   // float, in the entry itself
      float f;
      memcpy (&f, &value, 4);
      *out = f;
      return 1;
    }
    return 0;
  }
  return 0;
}

// Apple's formula.
static double
apple_headroom (double maker33, double maker48)
{
  double stops;
  if (maker33 < 1.0) {
    stops = (maker48 <= 0.01) ? -20.0 * maker48 + 1.8 : -0.101 * maker48 + 1.601;
  } else {
    stops = (maker48 <= 0.01) ? -70.0 * maker48 + 3.0 : -0.303 * maker48 + 2.303;
  }
  return exp2 (stops > 0 ? stops : 0);
}

// the first metadata block of <type> ("Exif", "mime") of <h>, malloc'd
//  and NUL-terminated (for XMP), with a content type of <ctype> if not
//  NULL.
static uint8_t *
hg_metadata (struct heif_image_handle *h, const char *type, const char *ctype, size_t *len)
{
  heif_item_id ids[16];
  int n = heif_image_handle_get_list_of_metadata_block_IDs (h, type, ids, 16);
  for (int i = 0; i < n; i++) {
    if (ctype) {
      const char *ct = heif_image_handle_get_metadata_content_type (h, ids[i]);
      if (!ct || strcmp (ct, ctype) != 0) {
        continue;
      }
    }
    size_t size = heif_image_handle_get_metadata_size (h, ids[i]);
    uint8_t *data = malloc (size + 1);
    if (!data) {
      return NULL;
    }
    struct heif_error err = heif_image_handle_get_metadata (h, ids[i], data);
    if (err.code != heif_error_Ok) {
      free (data);
      continue;
    }
    data[size] = 0;
    *len = size;
    return data;
  }
  return NULL;
}

// a number in XMP, as an element or as an attribute.
static int
xmp_number (const char *xmp, const char *name, double *out)
{
  char key[96];
  snprintf (key, sizeof key, "<%s>", name);
  const char *p = strstr (xmp, key);
  if (!p) {
    snprintf (key, sizeof key, "%s=\"", name);
    p = strstr (xmp, key);
  }
  if (!p) {
    return 0;
  }
  *out = strtod (p + strlen (key), NULL);
  return 1;
}

// the headroom (linear: HDR white / SDR white), or 0.
static double
hg_headroom (struct heif_image_handle *primary, struct heif_image_handle *gain)
{
  size_t len = 0;
  double headroom = 0, m33, m48;
  uint8_t *xmp = hg_metadata (gain, "mime", "application/rdf+xml", &len);
  if (xmp) {
    double v;
    if (xmp_number ((char *) xmp, "HDRGainMap:HDRGainMapHeadroom", &v) && v > 1) {
      headroom = v;
    }
    free (xmp);
  }
  if (headroom == 0) {
    uint8_t *exif = hg_metadata (primary, "Exif", NULL, &len);
    if (exif) {
      if (apple_maker_value (exif, len, 33, &m33) && apple_maker_value (exif, len, 48, &m48)) {
        headroom = apple_headroom (m33, m48);
      }
      free (exif);
    }
  }
  return headroom;
}

// --------------------------------------------------------------------------------
// pixels

typedef struct {
  int width, height, channels;
  uint8_t *pixels;              // (packed: no stride)
} hg_image;

static int
hg_decode (struct heif_image_handle *h, int mono, hg_image *out)
{
  struct heif_image *img = NULL;
  struct heif_decoding_options *opts = heif_decoding_options_alloc ();
  memset (out, 0, sizeof *out);
  opts->ignore_transformations = 1;
  struct heif_error err = heif_decode_image (h, &img,
                                             mono ? heif_colorspace_monochrome : heif_colorspace_RGB,
                                             mono ? heif_chroma_monochrome : heif_chroma_interleaved_RGB,
                                             opts);
  heif_decoding_options_free (opts);
  if (err.code != heif_error_Ok) {
    return 0;
  }
  enum heif_channel ch = mono ? heif_channel_Y : heif_channel_interleaved;
  int stride;
  const uint8_t *p = heif_image_get_plane_readonly (img, ch, &stride);
  int w = heif_image_get_width (img, ch), hh = heif_image_get_height (img, ch);
  int c = mono ? 1 : 3;
  if (!p || w <= 0 || hh <= 0 || !(out->pixels = malloc ((size_t) w * hh * c))) {
    heif_image_release (img);
    return 0;
  }
  for (int y = 0; y < hh; y++) {
    memcpy (out->pixels + (size_t) y * w * c, p + (size_t) y * stride, (size_t) w * c);
  }
  out->width = w;
  out->height = hh;
  out->channels = c;
  heif_image_release (img);
  return 1;
}

// <src>'s channel <c>, resized to w x h, as floats 0..1: averaged over
//  each output pixel's area when shrinking, bilinear when not.
static float *
hg_resize (const hg_image *src, int c, int w, int h)
{
  float *out = malloc ((size_t) w * h * sizeof (float));
  if (!out) {
    return NULL;
  }
  double sx = (double) src->width / w, sy = (double) src->height / h;
#define P(xx, yy) (src->pixels[((size_t) (yy) * src->width + (xx)) * src->channels + c] / 255.0)
  for (int y = 0; y < h; y++) {
    for (int x = 0; x < w; x++) {
      double v;
      if (sx > 1.5 || sy > 1.5) {
        int x0 = (int) (x * sx), x1 = (int) ((x + 1) * sx);
        int y0 = (int) (y * sy), y1 = (int) ((y + 1) * sy);
        if (x1 <= x0) x1 = x0 + 1;
        if (y1 <= y0) y1 = y0 + 1;
        if (x1 > src->width) x1 = src->width;
        if (y1 > src->height) y1 = src->height;
        double sum = 0;
        for (int yy = y0; yy < y1; yy++) {
          for (int xx = x0; xx < x1; xx++) {
            sum += P (xx, yy);
          }
        }
        v = sum / ((x1 - x0) * (y1 - y0));
      } else {
        double fx = (x + 0.5) * sx - 0.5, fy = (y + 0.5) * sy - 0.5;
        if (fx < 0) fx = 0;
        if (fy < 0) fy = 0;
        if (fx > src->width - 1) fx = src->width - 1;
        if (fy > src->height - 1) fy = src->height - 1;
        int x0 = (int) fx, y0 = (int) fy;
        int x1 = x0 + 1 < src->width ? x0 + 1 : x0;
        int y1 = y0 + 1 < src->height ? y0 + 1 : y0;
        double ax = fx - x0, ay = fy - y0;
        double top = P (x0, y0) * (1 - ax) + P (x1, y0) * ax;
        double bot = P (x0, y1) * (1 - ax) + P (x1, y1) * ax;
        v = top * (1 - ay) + bot * ay;
      }
      out[(size_t) y * w + x] = (float) v;
    }
  }
#undef P
  return out;
}

static double
srgb_to_linear (double v)
{
  return v <= 0.04045 ? v / 12.92 : pow ((v + 0.055) / 1.055, 2.4);
}

// Rec. 709's OETF, inverted.
static double
rec709_to_linear (double v)
{
  return v < 0.081 ? v / 4.5 : pow ((v + 0.099) / 1.099, 1 / 0.45);
}

// transfer functions, by table (there are tens of millions of pixels in
//  a full image): <f> over 0..<range>, sampled at the squares of evenly
//  spaced points (so more of them near 0, where the curves are steep),
//  interpolated.

#define LUT_SIZE 4096

typedef struct {
  float v[LUT_SIZE + 1];
  double range;
} lut;

static void
lut_init (lut *t, double (*f) (double), double range)
{
  t->range = range;
  for (int i = 0; i <= LUT_SIZE; i++) {
    double u = (double) i / LUT_SIZE;
    t->v[i] = (float) f (u * u * range);
  }
}

static inline float
lut_get (const lut *t, double x)
{
  if (x <= 0) {
    return t->v[0];
  }
  double u = sqrt (x / t->range) * LUT_SIZE;
  if (u >= LUT_SIZE) {
    return t->v[LUT_SIZE];
  }
  int i = (int) u;
  float f = (float) (u - i);
  return t->v[i] * (1 - f) + t->v[i + 1] * f;
}

// are <h>'s primaries Display P3?  (from its ICC profile, or nclx.)
static int
hg_is_p3 (struct heif_image_handle *h)
{
  int p3 = 0;
  size_t n = heif_image_handle_get_raw_color_profile_size (h);
  if (n > 0) {
    uint8_t *icc = malloc (n);
    if (icc && heif_image_handle_get_raw_color_profile (h, icc).code == heif_error_Ok) {
      p3 = gm_icc_is_p3 (icc, n);
    }
    free (icc);
  } else {
    struct heif_color_profile_nclx *nclx = NULL;
    if (heif_image_handle_get_nclx_color_profile (h, &nclx).code == heif_error_Ok && nclx) {
      p3 = nclx->color_primaries == heif_color_primaries_SMPTE_EG_432_1;
      heif_nclx_color_profile_free (nclx);
    }
  }
  return p3;
}

// --------------------------------------------------------------------------------

long
hg_jxl (char *path, int target, int orientation, char *outpath)
{
  long result = -1;
  struct heif_context *ctx = heif_context_alloc ();
  struct heif_image_handle *primary = NULL, *gain = NULL, *base = NULL;
  hg_image sdr = { 0 }, gm = { 0 };
  float *gains = NULL, *chans[3] = { NULL, NULL, NULL }, *pixels = NULL;
  uint8_t *jxl = NULL;

  if (!ctx
      || heif_context_read_from_file (ctx, path, NULL).code != heif_error_Ok
      || heif_context_get_primary_image_handle (ctx, &primary).code != heif_error_Ok) {
    goto done;
  }
  // the gain map
  heif_item_id aux[8];
  int naux = heif_image_handle_get_list_of_auxiliary_image_IDs (primary, 0, aux, 8);
  for (int i = 0; i < naux && !gain; i++) {
    struct heif_image_handle *h;
    const char *type = NULL;
    if (heif_image_handle_get_auxiliary_image_handle (primary, aux[i], &h).code != heif_error_Ok) {
      continue;
    }
    if (heif_image_handle_get_auxiliary_type (h, &type).code == heif_error_Ok && type) {
      if (strcmp (type, APPLE_GAIN_MAP) == 0) {
        gain = h;
      }
      heif_image_handle_release_auxiliary_type (h, &type);
    }
    if (gain != h) {
      heif_image_handle_release (h);
    }
  }
  double headroom = gain ? hg_headroom (primary, gain) : 0;
  if (headroom <= 1) {
    goto done;
  }
  // what to apply it to: the thumbnail, if it's big enough.
  if (target > 0) {
    heif_item_id th[4];
    int nth = heif_image_handle_get_list_of_thumbnail_IDs (primary, th, 4);
    for (int i = 0; i < nth && !base; i++) {
      struct heif_image_handle *h;
      if (heif_image_handle_get_thumbnail (primary, th[i], &h).code == heif_error_Ok) {
        int w = heif_image_handle_get_ispe_width (h), hh = heif_image_handle_get_ispe_height (h);
        if ((w > hh ? w : hh) >= target * 9 / 10) {
          base = h;
        } else {
          heif_image_handle_release (h);
        }
      }
    }
  }
  if (!hg_decode (base ? base : primary, 0, &sdr) || !hg_decode (gain, 1, &gm)) {
    goto done;
  }
  // the size to make: <target> on the long side, at most.
  int w = sdr.width, h = sdr.height;
  int longest = w > h ? w : h;
  if (target > 0 && longest > target) {
    w = (int) ((double) w * target / longest + 0.5);
    h = (int) ((double) h * target / longest + 0.5);
  }
  if (!(gains = hg_resize (&gm, 0, w, h))) {
    goto done;
  }
  // the SDR image, in linear light: by table when it's not resized (a
  //  full image), which is most of the work.
  static lut rec709, pq;
  static float srgb256[256];
  static int luts = 0;
  if (!luts) {
    lut_init (&rec709, rec709_to_linear, 1.0);
    lut_init (&pq, gm_pq, 10000.0);
    for (int i = 0; i < 256; i++) {
      srgb256[i] = (float) srgb_to_linear (i / 255.0);
    }
    luts = 1;
  }
  int same = (w == sdr.width && h == sdr.height);
  for (int c = 0; c < 3 && !same; c++) {
    if (!(chans[c] = hg_resize (&sdr, c, w, h))) {
      goto done;
    }
  }
  size_t n = (size_t) w * h;
  if (!(pixels = malloc (n * 3 * sizeof (float)))) {
    goto done;
  }
  double peak = 0;
  for (size_t i = 0; i < n; i++) {
    double boost = (1.0 + (headroom - 1.0) * lut_get (&rec709, gains[i])) * SDR_WHITE_NITS;
    for (int c = 0; c < 3; c++) {
      double lin = same ? srgb256[sdr.pixels[i * 3 + c]] : srgb_to_linear (chans[c][i]);
      double nits = lin * boost;
      if (nits > peak) {
        peak = nits;
      }
      pixels[i * 3 + c] = lut_get (&pq, nits);
    }
  }
  long len = gm_encode (pixels, w, h, hg_is_p3 (primary), peak, orientation, &jxl);
  if (len > 0) {
    char tmp[4096];
    snprintf (tmp, sizeof tmp, "%s.tmp", outpath);
    FILE *f = fopen (tmp, "wb");
    if (f) {
      int ok = fwrite (jxl, 1, len, f) == (size_t) len;
      if (fclose (f) == 0 && ok && rename (tmp, outpath) == 0) {
        result = len;
      } else {
        remove (tmp);
      }
    }
  }
 done:
  if (base) heif_image_handle_release (base);
  if (gain) heif_image_handle_release (gain);
  if (primary) heif_image_handle_release (primary);
  if (ctx) heif_context_free (ctx);
  free (sdr.pixels);
  free (gm.pixels);
  free (gains);
  for (int c = 0; c < 3; c++) free (chans[c]);
  free (pixels);
  free (jxl);
  return result;
}
