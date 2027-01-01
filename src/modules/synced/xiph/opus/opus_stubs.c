#include "xiph_stubs.h"

#include <opus.h>

/* Order of magnitude of a libopus state, for the collector. */
#define STATE_SIZE (64 * 1024)

#define DECODED_RATE 48000
#define MAX_FRAME (DECODED_RATE * 120 / 1000)

/* RFC 6716: 48 frames at most in a packet, of 1275 bytes at most. The encoder
   makes 3 frames at most here, each with 2 bytes of framing. */
#define MAX_PACKET (3 * 1277 + 1)

typedef struct {
  OpusEncoder *encoder;
  OpusDecoder *decoder;
  int channels;
} codec_state;

#define State_val(_state) ((codec_state *)Data_custom_val(_state))

static void free_state(value _state) {
  codec_state *state = State_val(_state);
  if (state->encoder != NULL)
    opus_encoder_destroy(state->encoder);
  if (state->decoder != NULL)
    opus_decoder_destroy(state->decoder);
  state->encoder = NULL;
  state->decoder = NULL;
}

static struct custom_operations state_ops = {
    "xiph_opus_state",          free_state,
    custom_compare_default,     custom_hash_default,
    custom_serialize_default,   custom_deserialize_default,
    custom_compare_ext_default, custom_fixed_length_default};

static value alloc_state(int channels) {
  value _state =
      caml_alloc_custom_mem(&state_ops, sizeof(codec_state), STATE_SIZE);
  State_val(_state)->encoder = NULL;
  State_val(_state)->decoder = NULL;
  State_val(_state)->channels = channels;
  return _state;
}

CAMLprim value xiph_opus_close(value _state) {
  free_state(_state);
  return Val_unit;
}

CAMLprim value xiph_opus_version(value _unit) {
  return caml_copy_string(opus_get_version_string());
}

static const int applications[] = {OPUS_APPLICATION_VOIP,
                                   OPUS_APPLICATION_AUDIO,
                                   OPUS_APPLICATION_RESTRICTED_LOWDELAY};
static const int bandwidths[] = {
    OPUS_BANDWIDTH_NARROWBAND, OPUS_BANDWIDTH_MEDIUMBAND,
    OPUS_BANDWIDTH_WIDEBAND, OPUS_BANDWIDTH_SUPERWIDEBAND,
    OPUS_BANDWIDTH_FULLBAND};
static const int signals[] = {OPUS_SIGNAL_VOICE, OPUS_SIGNAL_MUSIC};

/* Same fields, in the same order, as [settings] in opus.ml. */
enum {
  CHANNELS,
  SAMPLE_RATE,
  APPLICATION,
  BITRATE,
  VBR,
  VBR_CONSTRAINT,
  COMPLEXITY,
  MAX_BANDWIDTH,
  SIGNAL,
  DTX,
  PHASE_INVERSION
};

static int configure(OpusEncoder *encoder, value _settings) {
#define SETTING(name) Int_val(Field(_settings, name))
#define SET(request)                                                           \
  if ((error = opus_encoder_ctl(encoder, request)) != OPUS_OK)                 \
  return error
  int error;
  int bitrate = SETTING(BITRATE);
  SET(OPUS_SET_BITRATE(bitrate == 0    ? OPUS_AUTO
                       : bitrate == -1 ? OPUS_BITRATE_MAX
                                       : bitrate));
  SET(OPUS_SET_VBR(SETTING(VBR)));
  SET(OPUS_SET_VBR_CONSTRAINT(SETTING(VBR_CONSTRAINT)));
  if (SETTING(COMPLEXITY) >= 0)
    SET(OPUS_SET_COMPLEXITY(SETTING(COMPLEXITY)));
  if (SETTING(MAX_BANDWIDTH) >= 0)
    SET(OPUS_SET_MAX_BANDWIDTH(bandwidths[SETTING(MAX_BANDWIDTH)]));
  if (SETTING(SIGNAL) >= 0)
    SET(OPUS_SET_SIGNAL(signals[SETTING(SIGNAL)]));
  SET(OPUS_SET_DTX(SETTING(DTX)));
  SET(OPUS_SET_PHASE_INVERSION_DISABLED(!SETTING(PHASE_INVERSION)));
  return OPUS_OK;
}

CAMLprim value xiph_opus_encoder(value _settings) {
  CAMLparam1(_settings);
  CAMLlocal1(_state);
  int channels = SETTING(CHANNELS), error;
  _state = alloc_state(channels);
  OpusEncoder *encoder =
      opus_encoder_create(SETTING(SAMPLE_RATE), channels,
                          applications[SETTING(APPLICATION)], &error);
  State_val(_state)->encoder = encoder;
  if (error == OPUS_OK)
    error = configure(encoder, _settings);
  if (error == OPUS_ALLOC_FAIL)
    caml_raise_out_of_memory();
  if (error != OPUS_OK)
    caml_failwith(opus_strerror(error));
  CAMLreturn(_state);
}

/* The encoder's delay, at its own sample rate. */
CAMLprim value xiph_opus_lookahead(value _state) {
  opus_int32 lookahead = 0;
  opus_encoder_ctl(State_val(_state)->encoder, OPUS_GET_LOOKAHEAD(&lookahead));
  return Val_int(lookahead);
}

CAMLprim value xiph_opus_encode(value _state, value _samples) {
  CAMLparam2(_state, _samples);
  OpusEncoder *encoder = State_val(_state)->encoder;
  int channels = State_val(_state)->channels;
  int length = Wosize_val(Field(_samples, 0)) / Double_wosize;
  float *input = malloc(sizeof(float) * channels * length);
  if (input == NULL)
    caml_raise_out_of_memory();
  for (int channel = 0; channel < channels; channel++)
    for (int index = 0; index < length; index++)
      input[channels * index + channel] =
          xiph_clip(Double_flat_field(Field(_samples, channel), index));

  unsigned char packet[MAX_PACKET];
  caml_release_runtime_system();
  int size = opus_encode_float(encoder, input, length, packet, sizeof(packet));
  free(input);
  caml_acquire_runtime_system();

  if (size < 0)
    caml_failwith(opus_strerror(size));
  CAMLreturn(caml_alloc_initialized_string(size, (char *)packet));
}

/* [gain] is in 1/256 dB. */
CAMLprim value xiph_opus_decoder(value _channels, value _gain) {
  CAMLparam2(_channels, _gain);
  CAMLlocal1(_state);
  int error;
  _state = alloc_state(Int_val(_channels));
  OpusDecoder *decoder =
      opus_decoder_create(DECODED_RATE, Int_val(_channels), &error);
  State_val(_state)->decoder = decoder;
  if (error == OPUS_OK)
    error = opus_decoder_ctl(decoder, OPUS_SET_GAIN(Int_val(_gain)));
  if (error == OPUS_ALLOC_FAIL)
    caml_raise_out_of_memory();
  if (error != OPUS_OK)
    caml_failwith(opus_strerror(error));
  CAMLreturn(_state);
}

/* Negative when the packet is malformed. */
CAMLprim value xiph_opus_duration(value _packet) {
  return Val_int(
      opus_packet_get_nb_samples((const unsigned char *)String_val(_packet),
                                 caml_string_length(_packet), DECODED_RATE));
}

CAMLprim value xiph_opus_decode(value _state, value _packet) {
  CAMLparam2(_state, _packet);
  CAMLlocal1(_samples);
  OpusDecoder *decoder = State_val(_state)->decoder;
  int channels = State_val(_state)->channels;
  size_t length = caml_string_length(_packet);
  float *output = malloc(sizeof(float) * channels * MAX_FRAME + length);
  if (output == NULL)
    caml_raise_out_of_memory();
  unsigned char *packet = (unsigned char *)(output + channels * MAX_FRAME);
  memcpy(packet, String_val(_packet), length);

  caml_release_runtime_system();
  int samples =
      opus_decode_float(decoder, packet, length, output, MAX_FRAME, 0);
  caml_acquire_runtime_system();

  if (samples <= 0) {
    free(output);
    CAMLreturn(Val_none);
  }
  _samples = xiph_alloc_channels(channels, samples);
  for (int channel = 0; channel < channels; channel++)
    for (int index = 0; index < samples; index++)
      Store_double_flat_field(Field(_samples, channel), index,
                              output[channels * index + channel]);
  free(output);
  CAMLreturn(caml_alloc_some(_samples));
}

CAMLprim value xiph_opus_restart(value _state) {
  opus_decoder_ctl(State_val(_state)->decoder, OPUS_RESET_STATE);
  return Val_unit;
}
