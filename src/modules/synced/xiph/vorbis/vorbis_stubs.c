#include "xiph_stubs.h"

#include <vorbis/codec.h>
#include <vorbis/vorbisenc.h>

/* Order of magnitude of a libvorbis state, for the collector. */
#define STATE_SIZE (1024 * 1024)

/* Place of each of Vorbis's channels in ours. */
static const int channel_orders[9][8] = {
    {0},
    {0},
    {0, 1},
    {0, 2, 1},
    {0, 1, 2, 3},
    {0, 2, 1, 3, 4},
    {0, 2, 1, 4, 5, 3},
    {0, 2, 1, 5, 6, 4, 3},
    {0, 2, 1, 6, 7, 4, 5, 3},
};

static int our_channel(int channels, int channel) {
  return channels <= 8 ? channel_orders[channels][channel] : channel;
}

typedef struct {
  vorbis_info info;
  vorbis_comment comment;
  vorbis_dsp_state dsp;
  vorbis_block block;
  int has_dsp;
  int headers;
} codec_state;

#define State_val(_state) (*(codec_state **)Data_custom_val(_state))

static void free_state(codec_state *state) {
  if (state == NULL)
    return;
  if (state->has_dsp) {
    vorbis_block_clear(&state->block);
    vorbis_dsp_clear(&state->dsp);
  }
  vorbis_comment_clear(&state->comment);
  vorbis_info_clear(&state->info);
  free(state);
}

static void finalize_state(value _state) { free_state(State_val(_state)); }

static struct custom_operations state_ops = {
    "xiph_vorbis_state",        finalize_state,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

static value alloc_state(void) {
  CAMLparam0();
  CAMLlocal1(_state);
  _state = caml_alloc_custom_mem(&state_ops, sizeof(codec_state *), STATE_SIZE);
  State_val(_state) = NULL;
  codec_state *state = calloc(1, sizeof(*state));
  if (state == NULL)
    caml_raise_out_of_memory();
  vorbis_info_init(&state->info);
  vorbis_comment_init(&state->comment);
  State_val(_state) = state;
  CAMLreturn(_state);
}

CAMLprim value xiph_vorbis_close(value _state) {
  free_state(State_val(_state));
  State_val(_state) = NULL;
  return Val_unit;
}

/* A rate of 0 or less stands for none. */
CAMLprim value xiph_vorbis_encoder(value _channels, value _rate, value _quality,
                                   value _maximum, value _nominal,
                                   value _minimum) {
  CAMLparam5(_channels, _rate, _quality, _maximum, _nominal);
  CAMLxparam1(_minimum);
  CAMLlocal1(_state);
  _state = alloc_state();
  codec_state *state = State_val(_state);
  long channels = Long_val(_channels), rate = Long_val(_rate);
  long maximum = Long_val(_maximum), nominal = Long_val(_nominal),
       minimum = Long_val(_minimum);
  double quality = Double_val(_quality);

  caml_release_runtime_system();
  int error =
      maximum > 0 || nominal > 0 || minimum > 0
          ? vorbis_encode_init(&state->info, channels, rate, maximum, nominal,
                               minimum)
          : vorbis_encode_init_vbr(&state->info, channels, rate, quality);
  caml_acquire_runtime_system();

  CAMLreturn(error == 0 ? caml_alloc_some(_state) : Val_none);
}

CAMLprim value xiph_vorbis_encoder_bytecode(value *argv, int argn) {
  (void)argn;
  return xiph_vorbis_encoder(argv[0], argv[1], argv[2], argv[3], argv[4],
                             argv[5]);
}

static int start_dsp(codec_state *state, int encoding) {
  int error = encoding ? vorbis_analysis_init(&state->dsp, &state->info)
                       : vorbis_synthesis_init(&state->dsp, &state->info);
  if (error != 0) {
    vorbis_dsp_clear(&state->dsp);
    return 0;
  }
  vorbis_block_init(&state->dsp, &state->block);
  state->has_dsp = 1;
  return 1;
}

static value string_of_packet(ogg_packet *packet) {
  return caml_alloc_initialized_string(packet->bytes, (char *)packet->packet);
}

CAMLprim value xiph_vorbis_start(value _state, value _comments) {
  CAMLparam2(_state, _comments);
  CAMLlocal2(_headers, _header);
  codec_state *state = State_val(_state);
  for (mlsize_t index = 0; index < Wosize_val(_comments); index++)
    vorbis_comment_add(&state->comment, String_val(Field(_comments, index)));

  caml_release_runtime_system();
  ogg_packet headers[3];
  int ready =
      start_dsp(state, 1) &&
      vorbis_analysis_headerout(&state->dsp, &state->comment, &headers[0],
                                &headers[1], &headers[2]) == 0;
  caml_acquire_runtime_system();

  if (!ready)
    caml_failwith("libvorbis could not start the encoder");
  _headers = caml_alloc(3, 0);
  for (int index = 0; index < 3; index++) {
    _header = string_of_packet(&headers[index]);
    Store_field(_headers, index, _header);
  }
  CAMLreturn(_headers);
}

typedef struct {
  size_t length;
  ogg_int64_t granulepos;
  int eos;
} packet_info;

static int add_packet(xiph_buffer *infos, xiph_buffer *data,
                      ogg_packet *packet) {
  packet_info info = {packet->bytes, packet->granulepos, packet->e_o_s != 0};
  return xiph_buffer_add(infos, &info, sizeof(info)) &&
         xiph_buffer_add(data, packet->packet, packet->bytes);
}

enum { ANALYSIS_DONE, ANALYSIS_NO_MEMORY, ANALYSIS_ERROR };

static int analyze(codec_state *state, xiph_buffer *infos, xiph_buffer *data) {
  int blocks;
  while ((blocks = vorbis_analysis_blockout(&state->dsp, &state->block)) == 1) {
    ogg_packet packet;
    int packets;
    if (vorbis_analysis(&state->block, NULL) != 0 ||
        vorbis_bitrate_addblock(&state->block) != 0)
      return ANALYSIS_ERROR;
    while ((packets = vorbis_bitrate_flushpacket(&state->dsp, &packet)) == 1)
      if (!add_packet(infos, data, &packet))
        return ANALYSIS_NO_MEMORY;
    if (packets < 0)
      return ANALYSIS_ERROR;
  }
  return blocks < 0 ? ANALYSIS_ERROR : ANALYSIS_DONE;
}

/* A length of 0 tells libvorbis that the input has ended. */
CAMLprim value xiph_vorbis_encode(value _state, value _samples, value _length) {
  CAMLparam2(_state, _samples);
  CAMLlocal3(_packets, _packet, _data);
  codec_state *state = State_val(_state);
  int channels = state->info.channels;
  int length = Int_val(_length);
  if (length > 0) {
    float **input = vorbis_analysis_buffer(&state->dsp, length);
    for (int channel = 0; channel < channels; channel++) {
      value _channel = Field(_samples, our_channel(channels, channel));
      for (int index = 0; index < length; index++)
        input[channel][index] = xiph_clip(Double_flat_field(_channel, index));
    }
  }

  xiph_buffer infos = {0}, data = {0};
  caml_release_runtime_system();
  int status = vorbis_analysis_wrote(&state->dsp, length) == 0
                   ? analyze(state, &infos, &data)
                   : ANALYSIS_ERROR;
  caml_acquire_runtime_system();

  if (status != ANALYSIS_DONE) {
    xiph_buffer_free(&infos);
    xiph_buffer_free(&data);
    if (status == ANALYSIS_NO_MEMORY)
      caml_raise_out_of_memory();
    caml_failwith("libvorbis could not encode");
  }

  size_t count = infos.length / sizeof(packet_info), position = 0;
  _packets = count == 0 ? Atom(0) : caml_alloc(count, 0);
  for (size_t index = 0; index < count; index++) {
    packet_info *info = (packet_info *)infos.data + index;
    _data = caml_alloc_initialized_string(info->length,
                                          (char *)data.data + position);
    position += info->length;
    _packet = caml_alloc(3, 0);
    Store_field(_packet, 0, _data);
    _data = caml_copy_int64(info->granulepos);
    Store_field(_packet, 1, _data);
    Store_field(_packet, 2, Val_bool(info->eos));
    Store_field(_packets, index, _packet);
  }
  xiph_buffer_free(&infos);
  xiph_buffer_free(&data);
  CAMLreturn(_packets);
}

/* Packets given to libvorbis have no position and no end, as it would use them
   to trim what the reader trims. */
static ogg_packet packet_of(unsigned char *data, size_t length, int first) {
  ogg_packet packet = {0};
  packet.packet = data;
  packet.bytes = length;
  packet.b_o_s = first;
  packet.granulepos = -1;
  return packet;
}

CAMLprim value xiph_vorbis_is_header(value _packet) {
  CAMLparam1(_packet);
  ogg_packet packet = packet_of((unsigned char *)Bytes_val(_packet),
                                caml_string_length(_packet), 1);
  CAMLreturn(Val_bool(vorbis_synthesis_idheader(&packet)));
}

CAMLprim value xiph_vorbis_decoder(value _unit) { return alloc_state(); }

/* libvorbis reads the string while the lock is released, so it gets a copy. */
static unsigned char *copy_packet(value _packet, size_t *length) {
  *length = caml_string_length(_packet);
  unsigned char *data = malloc(*length + 1);
  if (data == NULL)
    caml_raise_out_of_memory();
  memcpy(data, String_val(_packet), *length);
  return data;
}

CAMLprim value xiph_vorbis_header(value _state, value _packet) {
  CAMLparam2(_state, _packet);
  codec_state *state = State_val(_state);
  size_t length;
  unsigned char *data = copy_packet(_packet, &length);

  caml_release_runtime_system();
  ogg_packet packet = packet_of(data, length, state->headers == 0);
  int accepted =
      vorbis_synthesis_headerin(&state->info, &state->comment, &packet) == 0;
  if (accepted)
    state->headers++;
  if (accepted && state->headers == 3)
    accepted = start_dsp(state, 0);
  free(data);
  caml_acquire_runtime_system();

  CAMLreturn(Val_bool(accepted));
}

/* Channels, sample rate and larger block size. */
CAMLprim value xiph_vorbis_format(value _state) {
  CAMLparam1(_state);
  CAMLlocal1(_format);
  codec_state *state = State_val(_state);
  _format = caml_alloc_tuple(3);
  Store_field(_format, 0, Val_int(state->info.channels));
  Store_field(_format, 1, Val_long(state->info.rate));
  Store_field(_format, 2, Val_int(vorbis_info_blocksize(&state->info, 1)));
  CAMLreturn(_format);
}

/* Negative for what is not an audio packet. */
CAMLprim value xiph_vorbis_block_size(value _state, value _packet) {
  CAMLparam2(_state, _packet);
  ogg_packet packet = packet_of((unsigned char *)Bytes_val(_packet),
                                caml_string_length(_packet), 0);
  CAMLreturn(
      Val_long(vorbis_packet_blocksize(&State_val(_state)->info, &packet)));
}

CAMLprim value xiph_vorbis_decode(value _state, value _packet) {
  CAMLparam2(_state, _packet);
  CAMLlocal1(_samples);
  codec_state *state = State_val(_state);
  size_t length;
  unsigned char *data = copy_packet(_packet, &length);

  caml_release_runtime_system();
  ogg_packet packet = packet_of(data, length, 0);
  int accepted = vorbis_synthesis(&state->block, &packet) == 0 &&
                 vorbis_synthesis_blockin(&state->dsp, &state->block) == 0;
  free(data);
  caml_acquire_runtime_system();

  if (!accepted)
    CAMLreturn(Val_none);
  float **output;
  int channels = state->info.channels;
  int samples = vorbis_synthesis_pcmout(&state->dsp, &output);
  _samples = xiph_alloc_channels(channels, samples);
  for (int channel = 0; channel < channels; channel++) {
    value _channel = Field(_samples, our_channel(channels, channel));
    for (int index = 0; index < samples; index++)
      Store_double_flat_field(_channel, index, output[channel][index]);
  }
  vorbis_synthesis_read(&state->dsp, samples);
  CAMLreturn(caml_alloc_some(_samples));
}

CAMLprim value xiph_vorbis_restart(value _state) {
  vorbis_synthesis_restart(&State_val(_state)->dsp);
  return Val_unit;
}
