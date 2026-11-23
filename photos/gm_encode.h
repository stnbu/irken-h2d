// -*- Mode: C -*-

// shared by gainmap.c and heifgain.c (not part of the Irken interface).

#include <stdint.h>

#define SDR_WHITE_NITS 203.0

int gm_icc_is_p3 (const uint8_t *icc, unsigned int len);
double gm_pq (double nits);
long gm_encode (float *pixels, int w, int h, int p3, double peak, int orientation, uint8_t **dst);
