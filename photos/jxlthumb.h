// -*- Mode: C -*-

// thumbnails of JPEG XL images, with libjxl (see jxlthumb.c).

void *jx_open (char *path, int target, int keep_orientation);
int jx_step (void *h);
long jx_size (void *h);
void jx_copy (void *h, char *dst);
char *jx_error (void *h);
void jx_close (void *h);
long jx_exif (char *path, char *dst, long cap);
