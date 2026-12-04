/*
 * OCaml bindings for libshine
 *
 * Copyright 2005-2010 Savonet team
 *
 * This file is part of ocaml-shine.
 *
 * ocaml-shine is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * ocaml-shine is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with ocaml-shine; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
 */

/* OCaml bindings for the libshine library. */

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/misc.h>
#include <caml/signals.h>

#include <string.h>

#include "config.h"

#ifdef HAVE_SHINE_SHINE_H
#include <shine/shine.h>
#define Mpeg_bitrate(config) ((config).mpeg.bitrate)
#else
/* shine 3.x, before its API moved to shine.h, under the 4.0 names. */
#include <shine/layer3.h>
#define SHINE_MONO MONO
#define SHINE_JOINT_STEREO JOINT_STEREO
#define SHINE_QUALITY_MAX 0
#define Mpeg_bitrate(config) ((config).mpeg.bitr)
/* Delay of the analysis filterbank, polyphase (240) and MDCT (288). */
#define shine_encoder_delay(encoder) 528
#endif

#ifndef Bytes_val
#define Bytes_val String_val
#endif

#define Encoder_val(v) (*((shine_t *)Data_custom_val(v)))

static void finalize_encoder(value _encoder) {
  shine_close(Encoder_val(_encoder));
}

static struct custom_operations encoder_ops = {
    "ocaml_shine_encoder",    finalize_encoder,
    custom_compare_default,   custom_hash_default,
    custom_serialize_default, custom_deserialize_default};

/* shine 4.0 reports a failed encoder, out of memory, with -1. */
static value copy_encoded(unsigned char *encoded, int written) {
  value _encoded;

  if (written < 0)
    caml_raise_out_of_memory();

  _encoded = caml_alloc_string(written);
  memcpy(Bytes_val(_encoded), encoded, written);
  return _encoded;
}

CAMLprim value ocaml_shine_max_quality(value _unit) {
  return Val_int(SHINE_QUALITY_MAX);
}

CAMLprim value ocaml_shine_flush_drains(value _unit) {
#ifdef HAVE_SHINE_SHINE_H
  return Val_true;
#else
  return Val_false;
#endif
}

CAMLprim value ocaml_shine_samples_per_pass(value _encoder) {
  CAMLparam1(_encoder);
  CAMLreturn(Val_int(shine_samples_per_pass(Encoder_val(_encoder))));
}

CAMLprim value ocaml_shine_encoder_delay(value _encoder) {
  CAMLparam1(_encoder);
  CAMLreturn(Val_int(shine_encoder_delay(Encoder_val(_encoder))));
}

CAMLprim value ocaml_shine_check_config(value _samplerate, value _bitrate) {
  CAMLparam0();

  if (shine_check_config(Int_val(_samplerate), Int_val(_bitrate)) < 0)
    CAMLreturn(Val_false);

  CAMLreturn(Val_true);
}

CAMLprim value ocaml_shine_init(value _channels, value _samplerate,
                                value _bitrate, value _quality) {
  CAMLparam0();
  CAMLlocal1(_encoder);
  shine_config_t config;
  shine_t encoder;

  shine_set_config_mpeg_defaults(&config.mpeg);

  config.wave.channels = Int_val(_channels);
  config.wave.samplerate = Int_val(_samplerate);
  Mpeg_bitrate(config) = Int_val(_bitrate);
  config.mpeg.mode =
      config.wave.channels == 1 ? SHINE_MONO : SHINE_JOINT_STEREO;
#ifdef HAVE_SHINE_SHINE_H
  if (Is_some(_quality))
    config.mpeg.quality = Int_val(Some_val(_quality));
#endif

  encoder = shine_initialise(&config);
  if (encoder == NULL)
    caml_raise_out_of_memory();

  _encoder = caml_alloc_custom(&encoder_ops, sizeof(shine_t), 1, 0);
  Encoder_val(_encoder) = encoder;

  CAMLreturn(_encoder);
}

static inline int16_t clip(double sample) {
  if (sample < -1) {
    return INT16_MIN;
  } else if (sample > 1) {
    return INT16_MAX;
  } else
    return (sample * INT16_MAX);
}

CAMLprim value ocaml_shine_encode_float(value _encoder, value _pcm) {
  CAMLparam2(_encoder, _pcm);
  CAMLlocal1(_channel);
  int16_t *pcm[2];
  int16_t left[SHINE_MAX_SAMPLES], right[SHINE_MAX_SAMPLES];
  int channel, sample;
  int written;
  unsigned char *encoded;

  shine_t encoder = Encoder_val(_encoder);
  pcm[0] = left, pcm[1] = right;

  for (channel = 0; channel < Wosize_val(_pcm); channel++) {
    _channel = Field(_pcm, channel);
    for (sample = 0; sample < shine_samples_per_pass(encoder); sample++) {
      pcm[channel][sample] = clip(Double_field(_channel, sample));
    }
  }

  caml_enter_blocking_section();

  encoded = shine_encode_buffer(encoder, pcm, &written);

  caml_leave_blocking_section();

  CAMLreturn(copy_encoded(encoded, written));
}

#ifdef IS_BIGENDIAN
static inline int16_t bswap_16(int16_t x) {
  return ((((x) >> 8) & 0xff) | (((x) & 0xff) << 8));
}

void swap_buffer(int16_t *sample_buffer, int length) {
  int i;
  for (i = 0; i < length; i++)
    sample_buffer[i] = bswap_16(sample_buffer[i]);
}
#endif

CAMLprim value ocaml_shine_encode_s16le(value _encoder, value _data,
                                        value _channels) {
  CAMLparam2(_encoder, _data);
  int16_t pcm[2 * SHINE_MAX_SAMPLES];
  int16_t *data = (int16_t *)Bytes_val(_data);
  int written;
  int channels = Int_val(_channels);
  unsigned char *encoded;

  shine_t encoder = Encoder_val(_encoder);

  memcpy(pcm, data,
         channels * shine_samples_per_pass(encoder) * sizeof(int16_t));

  caml_enter_blocking_section();

#ifdef IS_BIGENDIAN
  swap_buffer(pcm, channels * shine_samples_per_pass(encoder));
#endif

  encoded = shine_encode_buffer_interleaved(encoder, pcm, &written);

  caml_leave_blocking_section();

  CAMLreturn(copy_encoded(encoded, written));
}

CAMLprim value ocaml_shine_flush(value _encoder) {
  CAMLparam1(_encoder);
  int written;
  unsigned char *encoded;

  encoded = shine_flush(Encoder_val(_encoder), &written);

  CAMLreturn(copy_encoded(encoded, written));
}

/* None with shine 3.x, which writes no Info frame. */
CAMLprim value ocaml_shine_info_frame(value _encoder, value _samples) {
  CAMLparam2(_encoder, _samples);
#ifdef HAVE_SHINE_SHINE_H
  CAMLlocal1(_info_frame);
  int written;
  unsigned char *info_frame;

  info_frame = shine_info_frame(Encoder_val(_encoder), NULL, Long_val(_samples),
                                &written);
  _info_frame = copy_encoded(info_frame, written);
  CAMLreturn(caml_alloc_some(_info_frame));
#else
  CAMLreturn(Val_none);
#endif
}
