%include "../test.liq"

# A mount whose feeder plays from the start keeps its always-ready fallback
# when the feeder leaves.

port = 18198
path = "/unwoken.mp3"

def encoded(s) =
  ffmpeg.encode.audio(
    %ffmpeg(%audio(codec = "libmp3lame", sample_format = "fltp")),
    s
  )
end

always = encoded(sine())
server =
  icecast.server(
    {port = port, mount = fun (_) -> {fallback = {source = always}}}
  )

feeder = encoded(sine())

def is_mounted() =
  list.exists(fun (m) -> m.mount == path, server.stats().mounts)
end

def wait_for(label, cond) =
  deadline = time() + 20.
  while not cond() and time() < deadline do thread.pause(0.1)  end
  if
    not cond()
  then
    test.fail(
      "timeout waiting for #{label}"
    )
  end
end

fed_frames = ref(0)
feeder.on_frame(synchronous=true, {ref.incr(fed_frames)})

def check() =
  server.attach_source(
    format=%ffmpeg(format = "mp3", %audio.copy),
    path,
    feeder
  )
  wait_for(
    "the mount",
    is_mounted
  )
  wait_for(
    "the feeder to play",
    {fed_frames() >= 20}
  )
  server.detach_source(path)
  if
    not is_mounted()
  then
    test.fail(
      "the mount was shut down although its fallback is ready"
    )
  end
  test.pass()
end

test.check(check)
