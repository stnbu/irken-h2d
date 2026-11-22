// -*- Mode: C -*-

// thumbnails of JPEG XL images: libjxl decodes them, and libjpeg makes a
//  JPEG of the result (see jpegthumb.c for the way these shims work).
//
// a lossy JPEG XL image (VarDCT, including JPEGs recompressed with
//  cjxl) has its DC first: the image at 1/8 resolution.  libjxl says
//  when that's in (JXL_DEC_FRAME_PROGRESSION) and can hand it over
//  (JxlDecoderFlushImage), so we stop there, having read only the start
//  of the file.  others (lossless) are decoded whole.  either way the
//  pixels come to a callback a row at a time, and are averaged down to
//  the thumbnail as they come, so the whole image is never in memory.
//
// libjxl applies the image's orientation (unless asked not to: a JPEG
//  whose orientation tag was stale when it was recompressed has it in
//  the codestream too), converts to sRGB, and tone maps HDR down to SDR
//  (JxlDecoderSetDesiredIntensityTarget).
//
// like jpegthumb.c, the input is given a chunk per jx_step, so the
//  server can let other threads run in between: when libjxl wants more
//  (JXL_DEC_NEED_MORE_INPUT), the step ends, and the next one keeps the
//  bytes it hadn't used (JxlDecoderReleaseInput) and adds another chunk.
//
//   h = jx_open (path, target, keep_orientation)
//                                 never NULL unless out of memory
//   jx_step (h)                   1: more to do, 0: done, -1: failed (jx_error)
//   jx_size (h), jx_copy (h, dst) the JPEG, once jx_step returns 0
//   jx_close (h)
//   jx_exif (path, dst, cap)      the Exif box (decompressed, if it's in a
//                                 brob box), up to <cap> bytes of it into
//                                 <dst>: its size, or -1 if there isn't one

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <setjmp.h>
#include <jpeglib.h>
#include <jxl/decode.h>
#include <jxl/encode.h>
#include <jxl/cms.h>

#include "jxlthumb.h"

#define JX_CHUNK (64 * 1024)

typedef struct {
  JxlDecoder *dec;
  FILE *in;
  uint8_t *buf;
  size_t cap, len;        // buf[0:len] is what libjxl has been given
  int eof;
  int target;
  int keep_orientation;
  // the image, as shown (after orientation), and the thumbnail
  size_t width, height;
  size_t factor;          // thumbnail pixel = factor x factor image pixels
  size_t tw, th;
  int channels;           // 1 (grey) or 3
  uint32_t *sum;          // per thumbnail pixel and channel
  uint32_t *count;        // per thumbnail pixel
  int have_pixels;
  unsigned char *out;     // the JPEG
  unsigned long out_size;
  int state;              // 1 working, 0 done, -1 failed
  char error[200];
} jx;

static int
jx_fail (jx *h, const char *why)
{
  snprintf (h->error, sizeof (h->error), "%s", why);
  h->state = -1;
  return -1;
}

// a row (or part of one) of pixels, in the image as shown: add it to
//  the thumbnail.
static void
jx_pixels (void *opaque, size_t x, size_t y, size_t n, const void *pixels)
{
  jx *h = (jx *) opaque;
  const uint8_t *p = (const uint8_t *) pixels;
  if (y >= h->height) {
    return;
  }
  size_t ty = y / h->factor;
  for (size_t i = 0; i < n && x + i < h->width; i++) {
    size_t t = ty * h->tw + (x + i) / h->factor;
    for (int c = 0; c < h->channels; c++) {
      h->sum[t * h->channels + c] += p[i * h->channels + c];
    }
    h->count[t]++;
  }
  h->have_pixels = 1;
}

// libjpeg's errors, during compression.
typedef struct {
  struct jpeg_error_mgr pub;
  jmp_buf jump;
} jx_jpeg_error;

static void
jx_jpeg_error_exit (j_common_ptr cinfo)
{
  longjmp (((jx_jpeg_error *) cinfo->err)->jump, 1);
}

static void
jx_jpeg_message (j_common_ptr cinfo)
{
}

// the averaged pixels, as a JPEG.
static int
jx_compress (jx *h)
{
  struct jpeg_compress_struct c;
  jx_jpeg_error err;
  size_t rowlen = h->tw * h->channels;
  unsigned char *row = malloc (rowlen);
  if (!row) {
    return jx_fail (h, "out of memory");
  }
  c.err = jpeg_std_error (&err.pub);
  err.pub.error_exit = jx_jpeg_error_exit;
  err.pub.output_message = jx_jpeg_message;
  if (setjmp (err.jump)) {
    jpeg_destroy_compress (&c);
    free (row);
    if (h->out) {
      free (h->out);
      h->out = NULL;
    }
    return jx_fail (h, "JPEG compression failed");
  }
  jpeg_create_compress (&c);
  jpeg_mem_dest (&c, &h->out, &h->out_size);
  c.image_width = h->tw;
  c.image_height = h->th;
  c.input_components = h->channels;
  c.in_color_space = (h->channels == 1) ? JCS_GRAYSCALE : JCS_RGB;
  jpeg_set_defaults (&c);
  jpeg_set_quality (&c, 80, TRUE);
  jpeg_start_compress (&c, TRUE);
  for (size_t ty = 0; ty < h->th; ty++) {
    for (size_t tx = 0; tx < h->tw; tx++) {
      size_t t = ty * h->tw + tx;
      uint32_t n = h->count[t] ? h->count[t] : 1;
      for (int ch = 0; ch < h->channels; ch++) {
        row[tx * h->channels + ch] = (unsigned char) ((h->sum[t * h->channels + ch] + n / 2) / n);
      }
    }
    JSAMPROW rows[1] = { row };
    jpeg_write_scanlines (&c, rows, 1);
  }
  jpeg_finish_compress (&c);
  jpeg_destroy_compress (&c);
  free (row);
  h->state = 0;
  return 0;
}

static void
jx_release (jx *h)
{
  if (h->dec) {
    JxlDecoderDestroy (h->dec);
    h->dec = NULL;
  }
  if (h->in) {
    fclose (h->in);
    h->in = NULL;
  }
  free (h->buf);
  h->buf = NULL;
  free (h->sum);
  h->sum = NULL;
  free (h->count);
  h->count = NULL;
}

void *
jx_open (char *path, int target, int keep_orientation)
{
  jx *h = calloc (1, sizeof (jx));
  if (!h) {
    return NULL;
  }
  h->state = 1;
  h->target = target;
  h->keep_orientation = keep_orientation;
  if (!(h->in = fopen (path, "rb"))) {
    jx_fail (h, "can't open the file");
    return h;
  }
  if (!(h->dec = JxlDecoderCreate (NULL))) {
    jx_fail (h, "out of memory");
    return h;
  }
  if (JxlDecoderSubscribeEvents (h->dec, JXL_DEC_BASIC_INFO | JXL_DEC_COLOR_ENCODING | JXL_DEC_FRAME
                                 | JXL_DEC_FRAME_PROGRESSION | JXL_DEC_FULL_IMAGE) != JXL_DEC_SUCCESS) {
    jx_fail (h, "JxlDecoderSubscribeEvents failed");
    return h;
  }
  if (keep_orientation) {
    JxlDecoderSetKeepOrientation (h->dec, JXL_TRUE);
  }
  JxlDecoderSetCms (h->dec, *JxlGetDefaultCms ());
  // HDR: tone map to SDR.
  JxlDecoderSetDesiredIntensityTarget (h->dec, 255);
  return h;
}

// give libjxl another chunk, keeping what it hasn't used of the last.
static int
jx_feed (jx *h)
{
  size_t kept = h->len ? JxlDecoderReleaseInput (h->dec) : 0;
  if (kept > 0) {
    memmove (h->buf, h->buf + h->len - kept, kept);
  }
  if (kept + JX_CHUNK > h->cap) {
    uint8_t *buf = realloc (h->buf, kept + JX_CHUNK);
    if (!buf) {
      return jx_fail (h, "out of memory");
    }
    h->buf = buf;
    h->cap = kept + JX_CHUNK;
  }
  size_t n = h->eof ? 0 : fread (h->buf + kept, 1, JX_CHUNK, h->in);
  if (n == 0) {
    h->eof = 1;
  }
  h->len = kept + n;
  if (JxlDecoderSetInput (h->dec, h->buf, h->len) != JXL_DEC_SUCCESS) {
    return jx_fail (h, "JxlDecoderSetInput failed");
  }
  if (h->eof) {
    JxlDecoderCloseInput (h->dec);
  }
  return 1;
}

// once the size is known: the thumbnail's.
static int
jx_setup (jx *h, JxlBasicInfo *info)
{
  int transposed = info->orientation > 4;
  h->width = transposed ? info->ysize : info->xsize;
  h->height = transposed ? info->xsize : info->ysize;
  size_t longest = h->width > h->height ? h->width : h->height;
  h->factor = (h->target > 0 && longest > (size_t) h->target) ? longest / h->target : 1;
  h->tw = (h->width + h->factor - 1) / h->factor;
  h->th = (h->height + h->factor - 1) / h->factor;
  h->channels = (info->num_color_channels == 1) ? 1 : 3;
  h->sum = calloc (h->tw * h->th * h->channels, sizeof (uint32_t));
  h->count = calloc (h->tw * h->th, sizeof (uint32_t));
  if (!h->sum || !h->count) {
    return jx_fail (h, "out of memory");
  }
  return 1;
}

int
jx_step (void *vh)
{
  jx *h = (jx *) vh;
  if (h->state != 1) {
    return h->state;
  }
  if (jx_feed (h) < 0) {
    return -1;
  }
  for (;;) {
    JxlDecoderStatus s = JxlDecoderProcessInput (h->dec);
    switch (s) {
    case JXL_DEC_BASIC_INFO: {
      JxlBasicInfo info;
      if (JxlDecoderGetBasicInfo (h->dec, &info) != JXL_DEC_SUCCESS) {
        return jx_fail (h, "JxlDecoderGetBasicInfo failed");
      }
      if (h->keep_orientation) {
        info.orientation = JXL_ORIENT_IDENTITY;
      }
      if (jx_setup (h, &info) < 0) {
        return -1;
      }
      break;
    }
    case JXL_DEC_COLOR_ENCODING: {
      JxlColorEncoding srgb;
      JxlColorEncodingSetToSRGB (&srgb, h->channels == 1);
      // (if it can't, it'll be in the image's own colors.)
      JxlDecoderSetPreferredColorProfile (h->dec, &srgb);
      break;
    }
    case JXL_DEC_NEED_IMAGE_OUT_BUFFER: {
      JxlPixelFormat format = { (uint32_t) h->channels, JXL_TYPE_UINT8, JXL_NATIVE_ENDIAN, 0 };
      if (JxlDecoderSetImageOutCallback (h->dec, &format, jx_pixels, h) != JXL_DEC_SUCCESS) {
        return jx_fail (h, "JxlDecoderSetImageOutCallback failed");
      }
      break;
    }
    case JXL_DEC_FRAME_PROGRESSION:
      // the DC: the image at 1/8 resolution.  that's enough.
      if (JxlDecoderFlushImage (h->dec) == JXL_DEC_SUCCESS && h->have_pixels) {
        return jx_compress (h);
      }
      break;
    case JXL_DEC_FULL_IMAGE:
      return jx_compress (h);
    case JXL_DEC_FRAME:
      break;
    case JXL_DEC_NEED_MORE_INPUT:
      if (h->eof) {
        // a truncated file: whatever there is.
        if (JxlDecoderFlushImage (h->dec) == JXL_DEC_SUCCESS && h->have_pixels) {
          return jx_compress (h);
        }
        return jx_fail (h, "the file ends too soon");
      }
      return 1;
    case JXL_DEC_SUCCESS:
      return jx_fail (h, "no image");
    case JXL_DEC_ERROR:
    default:
      return jx_fail (h, "not a JPEG XL image the decoder can read");
    }
  }
}

long
jx_size (void *vh)
{
  jx *h = (jx *) vh;
  return (h->state == 0) ? (long) h->out_size : 0;
}

void
jx_copy (void *vh, char *dst)
{
  jx *h = (jx *) vh;
  if (h->state == 0) {
    memcpy (dst, h->out, h->out_size);
  }
}

char *
jx_error (void *vh)
{
  return ((jx *) vh)->error;
}

void
jx_close (void *vh)
{
  jx *h = (jx *) vh;
  jx_release (h);
  if (h->out) {
    free (h->out);
  }
  free (h);
}

// the Exif box.  libjxl finds it, and decompresses it if it's in a brob
//  box (as cjxl writes them).  up to <cap> bytes are copied to <dst>;
//  returns its whole size, or -1.  (gives up after 16MB of the file:
//  the Exif box is normally before the bulk of the codestream.)
long
jx_exif (char *path, char *dst, long cap)
{
  long result = -1;
  FILE *f = fopen (path, "rb");
  JxlDecoder *dec = JxlDecoderCreate (NULL);
  uint8_t *in = NULL, *box = NULL;
  size_t in_cap = 0, in_len = 0, box_cap = 0, box_off = 0;
  long total = 0;
  int in_exif = 0, eof = 0;
  if (!f || !dec
      || JxlDecoderSubscribeEvents (dec, JXL_DEC_BOX | JXL_DEC_BOX_COMPLETE) != JXL_DEC_SUCCESS
      || JxlDecoderSetDecompressBoxes (dec, JXL_TRUE) != JXL_DEC_SUCCESS) {
    goto done;
  }
  for (;;) {
    JxlDecoderStatus s = JxlDecoderProcessInput (dec);
    if (s == JXL_DEC_NEED_MORE_INPUT) {
      if (eof || total > 16L * 1024 * 1024) {
        break;
      }
      size_t kept = in_len ? JxlDecoderReleaseInput (dec) : 0;
      if (kept + JX_CHUNK > in_cap) {
        uint8_t *b = malloc (kept + JX_CHUNK);
        if (!b) {
          break;
        }
        if (kept) {
          memcpy (b, in + in_len - kept, kept);
        }
        free (in);
        in = b;
        in_cap = kept + JX_CHUNK;
      } else if (kept) {
        memmove (in, in + in_len - kept, kept);
      }
      size_t n = fread (in + kept, 1, JX_CHUNK, f);
      total += n;
      in_len = kept + n;
      JxlDecoderSetInput (dec, in, in_len);
      if (n == 0) {
        eof = 1;
        JxlDecoderCloseInput (dec);
      }
    } else if (s == JXL_DEC_BOX) {
      JxlBoxType type;
      if (!in_exif && JxlDecoderGetBoxType (dec, type, JXL_TRUE) == JXL_DEC_SUCCESS
          && memcmp (type, "Exif", 4) == 0) {
        in_exif = 1;
        box_cap = 65536;
        box_off = 0;
        if (!(box = malloc (box_cap))) {
          break;
        }
        JxlDecoderSetBoxBuffer (dec, box, box_cap);
      }
    } else if (s == JXL_DEC_BOX_NEED_MORE_OUTPUT) {
      size_t rem = JxlDecoderReleaseBoxBuffer (dec);
      box_off = box_cap - rem;
      if (box_cap >= 16 * 1024 * 1024) {
        break;
      }
      uint8_t *b = realloc (box, box_cap * 2);
      if (!b) {
        break;
      }
      box = b;
      box_cap *= 2;
      JxlDecoderSetBoxBuffer (dec, box + box_off, box_cap - box_off);
    } else if (s == JXL_DEC_BOX_COMPLETE) {
      if (in_exif) {
        size_t rem = JxlDecoderReleaseBoxBuffer (dec);
        size_t size = box_cap - rem;
        memcpy (dst, box, (long) size < cap ? size : (size_t) cap);
        result = (long) size;
        break;
      }
    } else {
      // JXL_DEC_SUCCESS (no more boxes) or JXL_DEC_ERROR
      break;
    }
  }
 done:
  if (dec) JxlDecoderDestroy (dec);
  if (f) fclose (f);
  free (in);
  free (box);
  return result;
}
