# A new peer's track starts with its own data: what an ended peer left in
# the buffer, shorter than a frame, is not played first (#5780).
%include "../test.liq"
%include "helpers.inc"

settings.frame.audio.samplerate := 48000
port = 19597

# Constant s16le mono levels; the first peer's length is not a whole number
# of frames, so less than a frame stays behind when it ends.
def make_pcm(file_name, level, samples) =
  r =
    process.run(
      timeout=30.,
      "ffmpeg -hide_banner -loglevel error -y -f lavfi -i aevalsrc=#{
        level
      }:s=48000:c=mono -af atrim=end_sample=#{samples} -f s16le -c:a pcm_s16le #{
        process.quote(file_name)
      }"
    )
  if
    r.status != "exit" or r.status.code != 0
  then
    test.fail(
      "ffmpeg could not write #{file_name}: #{r.stderr}"
    )
  end
end

make_pcm("stale-tail-first.raw", 0.25, 48311)
make_pcm("stale-tail-second.raw", 0.5, 96000)

i =
  input.srt(
    port=port,
    self_sync=false,
    content_type="application/ffmpeg;format=s16le,ch_layout=mono,sample_rate=48000"
  )

disconnects = ref(0)
i.on_disconnect(synchronous=true, fun () -> disconnects := disconnects() + 1)

segment = ref(0)
o =
  output.file(
    fallible=true,
    %wav(mono, samplesize = 16, header = false),
    {"stale-tail-segment-#{segment()}.raw"},
    i
  )
o.on_start(synchronous=true, fun () -> segment := segment() + 1)

def first_sample(file_name) =
  data = file.contents(file_name)
  if
    string.length(encoding="ascii", data) < 2
  then
    test.fail(
      "#{file_name} holds no sample"
    )
  end
  lo = string.nth(data, 0)
  hi = string.nth(data, 1)
  v = hi * 256 + lo
  v = if v >= 32768 then v - 65536 else v end
  float_of_int(v) / 32768.
end

def send(file_name) =
  if
    run_peer(
      "send --port #{port} --file #{file_name} --payload 1316 --then close"
    ) !=
      0
  then
    test.fail(
      "sender of #{file_name}: no connection"
    )
  end
end

def run() =
  send("stale-tail-first.raw")
  wait_until(
    what="the first peer to end",
    {disconnects() == 1}
  )
  wait_until(
    what="the first peer's segment to stop",
    {segment() >= 1 and not o.is_started()}
  )
  first_peer_segments = segment()
  send("stale-tail-second.raw")
  wait_until(
    what="the second peer to end",
    {disconnects() == 2}
  )
  wait_until(
    what="the second peer's segment to stop",
    {segment() > first_peer_segments and not o.is_started()}
  )
  v = first_sample("stale-tail-segment-#{first_peer_segments + 1}.raw")
  if
    abs(v - 0.5) > 0.01
  then
    test.fail(
      "the second peer's segment starts with level #{v}, not 0.5"
    )
  end
  test.pass()
end

thread.run(delay=0.1, run)
