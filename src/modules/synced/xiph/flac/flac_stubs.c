#include "xiph_stubs.h"

#include <FLAC/metadata.h>
#include <FLAC/stream_decoder.h>
#include <FLAC/stream_encoder.h>

#include <math.h>

/* Orders of magnitude of libFLAC's states, for the collector. */
#define ENCODER_SIZE (1024 * 1024)
#define DECODER_SIZE (256 * 1024)

#define STREAMINFO_LENGTH 34
#define MAX_BLOCKS 2

/* libFLAC's callbacks run while the runtime lock is released. They only touch
   these structures, which are in C memory. */
typedef struct {
  FLAC__StreamEncoder *encoder;
  FLAC__StreamMetadata *blocks[MAX_BLOCKS];
  int block_count;
  int channels;
  int bits_per_sample;
  xiph_buffer output;
  int no_memory;
  int has_streaminfo;
  FLAC__StreamMetadata_StreamInfo streaminfo;
} encoder_state;

#define Encoder_val(_encoder) (*(encoder_state **)Data_custom_val(_encoder))

static void free_encoder(encoder_state *state) {
  if (state == NULL)
    return;
  if (state->encoder != NULL)
    FLAC__stream_encoder_delete(state->encoder);
  for (int index = 0; index < state->block_count; index++)
    FLAC__metadata_object_delete(state->blocks[index]);
  xiph_buffer_free(&state->output);
  free(state);
}

static void finalize_encoder(value _encoder) {
  free_encoder(Encoder_val(_encoder));
}

static struct custom_operations encoder_ops = {
    "xiph_flac_encoder",        finalize_encoder,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

CAMLprim value xiph_flac_close_encoder(value _encoder) {
  free_encoder(Encoder_val(_encoder));
  Encoder_val(_encoder) = NULL;
  return Val_unit;
}

static FLAC__StreamEncoderWriteStatus
write_encoded(const FLAC__StreamEncoder *encoder, const FLAC__byte *bytes,
              size_t length, uint32_t samples, uint32_t frame, void *data) {
  encoder_state *state = data;
  (void)encoder, (void)samples, (void)frame;
  if (xiph_buffer_add(&state->output, bytes, length))
    return FLAC__STREAM_ENCODER_WRITE_STATUS_OK;
  state->no_memory = 1;
  return FLAC__STREAM_ENCODER_WRITE_STATUS_FATAL_ERROR;
}

static void keep_streaminfo(const FLAC__StreamEncoder *encoder,
                            const FLAC__StreamMetadata *metadata, void *data) {
  encoder_state *state = data;
  (void)encoder;
  state->streaminfo = metadata->data.stream_info;
  state->has_streaminfo = 1;
}

static FLAC__StreamMetadata *add_block(encoder_state *state,
                                       FLAC__MetadataType type) {
  FLAC__StreamMetadata *block = FLAC__metadata_object_new(type);
  if (block == NULL)
    caml_raise_out_of_memory();
  state->blocks[state->block_count++] = block;
  return block;
}

static void add_comments(encoder_state *state, value _comments) {
  FLAC__StreamMetadata *block =
      add_block(state, FLAC__METADATA_TYPE_VORBIS_COMMENT);
  for (mlsize_t index = 0; index < Wosize_val(_comments); index++) {
    value _comment = Field(_comments, index);
    FLAC__StreamMetadata_VorbisComment_Entry entry = {
        caml_string_length(_comment), (FLAC__byte *)String_val(_comment)};
    if (!FLAC__metadata_object_vorbiscomment_append_comment(block, entry, 1))
      caml_failwith("a comment was refused");
  }
}

static void add_picture(encoder_state *state, value _mime_type, value _data) {
  const char *violation;
  FLAC__StreamMetadata *block = add_block(state, FLAC__METADATA_TYPE_PICTURE);
  block->data.picture.type = FLAC__STREAM_METADATA_PICTURE_TYPE_FRONT_COVER;
  if (!FLAC__metadata_object_picture_set_mime_type(
          block, (char *)String_val(_mime_type), 1) ||
      !FLAC__metadata_object_picture_set_data(
          block, (FLAC__byte *)Bytes_val(_data), caml_string_length(_data), 1))
    caml_raise_out_of_memory();
  if (!FLAC__metadata_object_picture_is_legal(block, &violation))
    caml_failwith(violation);
}

/* A negative serial number is for a native stream. */
CAMLprim value xiph_flac_create_encoder(value _config, value _serial,
                                        value _comments, value _picture) {
  CAMLparam4(_config, _serial, _comments, _picture);
  CAMLlocal1(_encoder);
  _encoder = caml_alloc_custom_mem(&encoder_ops, sizeof(encoder_state *),
                                   ENCODER_SIZE);
  Encoder_val(_encoder) = NULL;
  encoder_state *state = calloc(1, sizeof(*state));
  if (state == NULL)
    caml_raise_out_of_memory();
  Encoder_val(_encoder) = state;
  state->encoder = FLAC__stream_encoder_new();
  if (state->encoder == NULL)
    caml_raise_out_of_memory();

  state->channels = Int_val(Field(_config, 0));
  state->bits_per_sample = Int_val(Field(_config, 2));
  add_comments(state, _comments);
  if (Is_some(_picture))
    add_picture(state, Field(Some_val(_picture), 0),
                Field(Some_val(_picture), 1));

  FLAC__StreamEncoder *encoder = state->encoder;
  long serial = Long_val(_serial);
  int ogg = Long_val(_serial) >= 0;
  int accepted =
      FLAC__stream_encoder_set_channels(encoder, state->channels) &&
      FLAC__stream_encoder_set_sample_rate(encoder,
                                           Int_val(Field(_config, 1))) &&
      FLAC__stream_encoder_set_bits_per_sample(encoder,
                                               state->bits_per_sample) &&
      FLAC__stream_encoder_set_compression_level(encoder,
                                                 Int_val(Field(_config, 3))) &&
      FLAC__stream_encoder_set_metadata(encoder, state->blocks,
                                        state->block_count) &&
      (!ogg || FLAC__stream_encoder_set_ogg_serial_number(encoder, serial));
  if (!accepted)
    caml_failwith("libFLAC refused a setting");

  caml_release_runtime_system();
  FLAC__StreamEncoderInitStatus status =
      ogg ? FLAC__stream_encoder_init_ogg_stream(encoder, NULL, write_encoded,
                                                 NULL, NULL, keep_streaminfo,
                                                 state)
          : FLAC__stream_encoder_init_stream(encoder, write_encoded, NULL, NULL,
                                             keep_streaminfo, state);
  caml_acquire_runtime_system();

  if (state->no_memory)
    caml_raise_out_of_memory();
  if (status != FLAC__STREAM_ENCODER_INIT_STATUS_OK)
    caml_failwith(FLAC__StreamEncoderInitStatusString[status]);
  CAMLreturn(_encoder);
}

static void check_encoder(encoder_state *state, int success) {
  if (state->no_memory)
    caml_raise_out_of_memory();
  if (!success)
    caml_failwith(
        FLAC__stream_encoder_get_resolved_state_string(state->encoder));
}

/* The bytes written since the last call. */
CAMLprim value xiph_flac_take_output(value _encoder) {
  CAMLparam1(_encoder);
  CAMLlocal1(_output);
  xiph_buffer *output = &Encoder_val(_encoder)->output;
  _output = caml_alloc_initialized_string(output->length, (char *)output->data);
  output->length = 0;
  CAMLreturn(_output);
}

CAMLprim value xiph_flac_encode(value _encoder, value _samples, value _offset,
                                value _length) {
  CAMLparam2(_encoder, _samples);
  encoder_state *state = Encoder_val(_encoder);
  int channels = state->channels;
  size_t offset = Long_val(_offset), length = Long_val(_length);
  double scale = ldexp(1., state->bits_per_sample - 1);
  FLAC__int32 *samples = malloc(sizeof(FLAC__int32) * channels * length);
  if (samples == NULL)
    caml_raise_out_of_memory();
  for (int channel = 0; channel < channels; channel++) {
    value _channel = Field(_samples, channel);
    for (size_t index = 0; index < length; index++) {
      double sample =
          rint(scale * xiph_clip(Double_flat_field(_channel, offset + index)));
      samples[channels * index + channel] =
          sample > scale - 1. ? scale - 1. : sample;
    }
  }

  caml_release_runtime_system();
  int success =
      FLAC__stream_encoder_process_interleaved(state->encoder, samples, length);
  free(samples);
  caml_acquire_runtime_system();

  check_encoder(state, success);
  CAMLreturn(Val_unit);
}

static unsigned char *put(unsigned char *bytes, FLAC__uint64 number,
                          int length) {
  for (int index = 0; index < length; index++)
    bytes[index] = number >> (8 * (length - 1 - index));
  return bytes + length;
}

/* Returns the content of the STREAMINFO block, complete. */
CAMLprim value xiph_flac_finish(value _encoder) {
  CAMLparam1(_encoder);
  encoder_state *state = Encoder_val(_encoder);

  caml_release_runtime_system();
  int success = FLAC__stream_encoder_finish(state->encoder);
  caml_acquire_runtime_system();

  check_encoder(state, success && state->has_streaminfo);
  FLAC__StreamMetadata_StreamInfo *info = &state->streaminfo;
  unsigned char block[STREAMINFO_LENGTH], *end = block;
  end = put(end, info->min_blocksize, 2);
  end = put(end, info->max_blocksize, 2);
  end = put(end, info->min_framesize, 3);
  end = put(end, info->max_framesize, 3);
  end = put(end,
            ((FLAC__uint64)info->sample_rate << 44) |
                ((FLAC__uint64)(info->channels - 1) << 41) |
                ((FLAC__uint64)(info->bits_per_sample - 1) << 36) |
                info->total_samples,
            8);
  memcpy(end, info->md5sum, sizeof(info->md5sum));
  CAMLreturn(caml_alloc_initialized_string(sizeof(block), (char *)block));
}

typedef struct {
  FLAC__StreamDecoder *decoder;
  unsigned char *input;
  size_t length;
  size_t position;
  FLAC__int32 *samples;
  size_t capacity;
  unsigned channels;
  unsigned bits_per_sample;
  unsigned block_size;
  int got_frame;
  int starved;
  int damaged;
  int no_memory;
} decoder_state;

#define Decoder_val(_decoder) (*(decoder_state **)Data_custom_val(_decoder))

static void free_decoder(decoder_state *state) {
  if (state == NULL)
    return;
  if (state->decoder != NULL)
    FLAC__stream_decoder_delete(state->decoder);
  free(state->samples);
  free(state);
}

static void finalize_decoder(value _decoder) {
  free_decoder(Decoder_val(_decoder));
}

static struct custom_operations decoder_ops = {
    "xiph_flac_decoder",        finalize_decoder,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

CAMLprim value xiph_flac_close_decoder(value _decoder) {
  free_decoder(Decoder_val(_decoder));
  Decoder_val(_decoder) = NULL;
  return Val_unit;
}

static FLAC__StreamDecoderReadStatus
read_input(const FLAC__StreamDecoder *decoder, FLAC__byte *bytes,
           size_t *length, void *data) {
  decoder_state *state = data;
  size_t available = state->length - state->position;
  (void)decoder;
  if (state->damaged)
    return FLAC__STREAM_DECODER_READ_STATUS_ABORT;
  if (available == 0) {
    state->starved = 1;
    *length = 0;
    return FLAC__STREAM_DECODER_READ_STATUS_END_OF_STREAM;
  }
  if (*length > available)
    *length = available;
  memcpy(bytes, state->input + state->position, *length);
  state->position += *length;
  return FLAC__STREAM_DECODER_READ_STATUS_CONTINUE;
}

static FLAC__StreamDecoderTellStatus
tell_input(const FLAC__StreamDecoder *decoder, FLAC__uint64 *position,
           void *data) {
  (void)decoder;
  *position = ((decoder_state *)data)->position;
  return FLAC__STREAM_DECODER_TELL_STATUS_OK;
}

static FLAC__StreamDecoderWriteStatus
keep_samples(const FLAC__StreamDecoder *decoder, const FLAC__Frame *frame,
             const FLAC__int32 *const buffer[], void *data) {
  decoder_state *state = data;
  (void)decoder;
  if (state->damaged || state->got_frame)
    return FLAC__STREAM_DECODER_WRITE_STATUS_ABORT;
  if (frame->header.channels != state->channels ||
      frame->header.bits_per_sample != state->bits_per_sample ||
      frame->header.blocksize != state->block_size) {
    state->damaged = 1;
    return FLAC__STREAM_DECODER_WRITE_STATUS_ABORT;
  }
  size_t samples = (size_t)state->channels * state->block_size;
  if (samples > state->capacity) {
    FLAC__int32 *grown = realloc(state->samples, samples * sizeof(*grown));
    if (grown == NULL) {
      state->no_memory = 1;
      return FLAC__STREAM_DECODER_WRITE_STATUS_ABORT;
    }
    state->samples = grown;
    state->capacity = samples;
  }
  for (unsigned channel = 0; channel < state->channels; channel++)
    memcpy(state->samples + (size_t)channel * state->block_size,
           buffer[channel], state->block_size * sizeof(FLAC__int32));
  state->got_frame = 1;
  return FLAC__STREAM_DECODER_WRITE_STATUS_CONTINUE;
}

/* Once the input is starved, libFLAC reports a frame that is only incomplete.
 */
static void note_damage(const FLAC__StreamDecoder *decoder,
                        FLAC__StreamDecoderErrorStatus status, void *data) {
  decoder_state *state = data;
  (void)decoder, (void)status;
  if (!state->starved)
    state->damaged = 1;
}

static void set_input(decoder_state *state, unsigned char *input,
                      size_t length) {
  state->input = input;
  state->length = length;
  state->position = 0;
  state->got_frame = state->starved = state->damaged = 0;
}

/* Copies what libFLAC reads while the lock is released. */
static unsigned char *copy_input(value _input, size_t offset, size_t length) {
  unsigned char *input = malloc(length + 1);
  if (input == NULL)
    caml_raise_out_of_memory();
  memcpy(input, Bytes_val(_input) + offset, length);
  return input;
}

/* The header is the start of a native stream, with STREAMINFO alone. */
CAMLprim value xiph_flac_create_decoder(value _header, value _channels,
                                        value _bits_per_sample) {
  CAMLparam3(_header, _channels, _bits_per_sample);
  CAMLlocal1(_decoder);
  _decoder = caml_alloc_custom_mem(&decoder_ops, sizeof(decoder_state *),
                                   DECODER_SIZE);
  Decoder_val(_decoder) = NULL;
  decoder_state *state = calloc(1, sizeof(*state));
  if (state == NULL)
    caml_raise_out_of_memory();
  Decoder_val(_decoder) = state;
  state->channels = Int_val(_channels);
  state->bits_per_sample = Int_val(_bits_per_sample);
  state->decoder = FLAC__stream_decoder_new();
  if (state->decoder == NULL)
    caml_raise_out_of_memory();

  size_t length = caml_string_length(_header);
  unsigned char *header = copy_input(_header, 0, length);
  set_input(state, header, length);
  caml_release_runtime_system();
  int success =
      FLAC__stream_decoder_init_stream(state->decoder, read_input, NULL,
                                       tell_input, NULL, NULL, keep_samples,
                                       NULL, note_damage, state) ==
          FLAC__STREAM_DECODER_INIT_STATUS_OK &&
      FLAC__stream_decoder_process_until_end_of_metadata(state->decoder);
  free(header);
  caml_acquire_runtime_system();

  if (!success || state->damaged)
    caml_failwith("libFLAC refused the STREAMINFO block");
  CAMLreturn(_decoder);
}

/* Returns the samples and how many bytes the frame takes. The array of samples
   is empty when there is none, and the number is then -1 if the input was too
   short, or -2 if it is damaged. */
CAMLprim value xiph_flac_decode(value _decoder, value _input, value _offset,
                                value _length, value _block_size) {
  CAMLparam2(_decoder, _input);
  CAMLlocal2(_samples, _result);
  decoder_state *state = Decoder_val(_decoder);
  size_t length = Long_val(_length);
  unsigned char *input = copy_input(_input, Long_val(_offset), length);
  set_input(state, input, length);
  state->block_size = Int_val(_block_size);

  caml_release_runtime_system();
  FLAC__uint64 consumed = 0;
  int success =
      FLAC__stream_decoder_flush(state->decoder) &&
      FLAC__stream_decoder_process_single(state->decoder) && state->got_frame &&
      !state->damaged &&
      FLAC__stream_decoder_get_decode_position(state->decoder, &consumed);
  free(input);
  caml_acquire_runtime_system();

  if (state->no_memory || FLAC__stream_decoder_get_state(state->decoder) ==
                              FLAC__STREAM_DECODER_MEMORY_ALLOCATION_ERROR)
    caml_raise_out_of_memory();
  _samples = Atom(0);
  long size = consumed;
  if (!success)
    size = state->starved && !state->damaged ? -1 : -2;
  else {
    int channels = state->channels, samples = state->block_size;
    double scale = ldexp(1., 1 - (int)state->bits_per_sample);
    _samples = xiph_alloc_channels(channels, samples);
    for (int channel = 0; channel < channels; channel++) {
      FLAC__int32 *decoded = state->samples + (size_t)channel * samples;
      for (int index = 0; index < samples; index++)
        Store_double_flat_field(Field(_samples, channel), index,
                                scale * decoded[index]);
    }
  }
  _result = caml_alloc_tuple(2);
  Store_field(_result, 0, _samples);
  Store_field(_result, 1, Val_long(size));
  CAMLreturn(_result);
}
