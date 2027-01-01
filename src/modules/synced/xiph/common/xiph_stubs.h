/* What the stubs of every codec share: growing byte buffers kept in C memory
   while the runtime lock is released, and the conversion of samples. */
#ifndef XIPH_STUBS_H
#define XIPH_STUBS_H

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include <stdlib.h>
#include <string.h>

typedef struct {
  unsigned char *data;
  size_t length;
  size_t capacity;
} xiph_buffer;

/* Returns 0 when memory is missing, and leaves the buffer as it was. */
static inline int xiph_buffer_add(xiph_buffer *buffer, const void *data,
                                  size_t length) {
  if (length > buffer->capacity - buffer->length) {
    size_t capacity = 2 * buffer->capacity + length;
    unsigned char *grown = realloc(buffer->data, capacity);
    if (grown == NULL)
      return 0;
    buffer->data = grown;
    buffer->capacity = capacity;
  }
  if (length > 0)
    memcpy(buffer->data + buffer->length, data, length);
  buffer->length += length;
  return 1;
}

static inline void xiph_buffer_free(xiph_buffer *buffer) {
  free(buffer->data);
  memset(buffer, 0, sizeof(*buffer));
}

/* Nominal samples are in [-1, 1]. NaN fails both comparisons. */
static inline double xiph_clip(double sample) {
  if (sample >= 1.)
    return 1.;
  if (sample <= -1.)
    return -1.;
  return sample == sample ? sample : 0.;
}

/* One fresh float array per channel. Empty ones are the empty array. */
static inline value xiph_alloc_channels(int channels, int samples) {
  CAMLparam0();
  CAMLlocal2(_channels, _samples);
  _channels = caml_alloc(channels, 0);
  for (int channel = 0; channel < channels; channel++) {
    _samples = samples == 0 ? Atom(0) : caml_alloc_float_array(samples);
    Store_field(_channels, channel, _samples);
  }
  CAMLreturn(_channels);
}

#endif
