%include "../test.liq"

# A fallback source that had nothing to send when the mount last asked it, and
# has some by the time the feeder leaves, keeps the mount.

port = 18196
path = "/late.mp3"

def encoded(s) =
  ffmpeg.encode.audio(
    %ffmpeg(%audio(codec = "libmp3lame", sample_format = "fltp")),
    s
  )
end

fallback_ready = ref(false)
late = encoded(switch([({fallback_ready()}, sine().{track_sensitive = false})]))
feeder_ready = ref(false)
feeder = encoded(switch([({feeder_ready()}, sine().{track_sensitive = false})]))

def mount(_) =
  {fallback = {source = late}}
end

server = icecast.server({port = port, mount = mount})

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

def wait_for_frames() =
  target = fed_frames() + 10
  wait_for(
    "the feeder to play",
    {fed_frames() >= target}
  )
end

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

  # With no feeder playing, the mount turns to its fallback, which wakes it.
  wait_for(
    "the fallback to be asked",
    {late.is_up()}
  )
  feeder_ready := true
  wait_for_frames()
  fallback_ready := true
  wait_for_frames()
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
