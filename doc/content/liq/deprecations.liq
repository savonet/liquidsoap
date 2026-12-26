# APIs deprecated up to Liquidsoap 2.4.x and removed in 2.5.0.
#
# Copy this file next to your script and load it with
# `%include "deprecations.liq"` while porting the script. Each deprecated
# function and operator argument logs a warning when used.
# `set`, `get`, `json.parse(default=...)`, `of_json` and the `on_connect` and
# `on_disconnect` arguments of `output.harbor` are not covered: see the
# migration notes.

def deprecated(old, new) =
  new =
    if
      new == ""
    then
      ""
    else
      " Please use \"#{new}\" instead."
    end
  log.severe(
    label="lang.deprecated",
    "WARNING: \"#{old}\" was removed in Liquidsoap 2.5.0.#{new}"
  )
end

%ifdef input.external.rawaudio
# Deprecated: this function has been replaced by `input.external.rawaudio`.
def replaces input.external(%argsof(input.external.rawaudio), cmd) =
  deprecated("input.external", "input.external.rawaudio")
  input.external.rawaudio(%argsof(input.external.rawaudio), cmd)
end
%endif

# Deprecated: this function has been replaced by `string.quote`.
def quote(s) =
  deprecated("quote", "string.quote")
  string.quote(s)
end

let string.utf8 = ()

# Deprecated: this function has been replaced by `string.escape`.
def string.utf8.escape(s) =
  deprecated("string.utf8.escape", "string.escape")
  string.escape(s)
end

# Deprecated: use mksafe and playlist instead.
def playlist.safe(
  ~id=null,
  ~mime_type="",
  ~mode="randomize",
  ~on_track={()},
  ~prefix="",
  ~reload=0,
  ~reload_mode="seconds",
  uri
) =
  deprecated("playlist.safe", "")
  ignore(on_track)
  mksafe(
    playlist(
      id=id,
      mime_type=mime_type,
      mode=mode,
      prefix=prefix,
      reload=reload,
      reload_mode=reload_mode,
      uri
    )
  )
end

def deprecated.fast(name, (fast:bool?)) =
  if
    null.defined(fast)
  then
    log.severe(
      label="lang.deprecated",
      "WARNING: the \"fast\" argument of \"#{name}\" was removed in Liquidsoap \
       2.5.0: every task runs on a thread of the scheduler."
    )
  end
end

# Deprecated: every task runs on a thread of the scheduler.
def replaces thread.run(
  ~fast=null,
  ~delay=0.,
  ~on_error=null,
  ~every=null,
  ~domain=null,
  f
) =
  deprecated.fast("thread.run", fast)
  thread.run(delay=delay, on_error=on_error, every=every, domain=domain, f)
end

# Deprecated: every task runs on a thread of the scheduler.
def replaces thread.run.recurrent(
  ~fast=null,
  %argsof(thread.run.recurrent),
  f
) =
  deprecated.fast("thread.run.recurrent", fast)
  thread.run.recurrent(%argsof(thread.run.recurrent), f)
end

# Deprecated: this function has been replaced by `thread.run.recurrent`.
def add_timeout(~fast=null, delay, f) =
  deprecated("add_timeout", "thread.run.recurrent")
  thread.run.recurrent(fast=fast, delay=delay, f)
end

# Deprecated: this function has been replaced by `thread.when`.
def exec_at(~freq=1., ~pred, f) =
  deprecated("exec_at", "thread.when")
  thread.when(every=freq, pred, f)
end

# Deprecated: this function has been replaced by `file.which`.
def which(f) =
  deprecated("which", "file.which")
  file.which(f) ?? ""
end

base64 = ()

# Deprecated: this function has been replaced by `string.base64.decode`.
def base64.decode(s) =
  deprecated("base64.decode", "string.base64.decode")
  string.base64.decode(s)
end

# Deprecated: this function has been replaced by `string.base64.encode`.
def base64.encode(s) =
  deprecated("base64.encode", "string.base64.encode")
  string.base64.encode(s)
end

# Deprecated: this function has been replaced with `playlist`, setting
# `reload_mode` argument to `"never"` and `loop` to `false`.
def playlist.once(
  ~id=null,
  ~random=false,
  ~reload_mode="",
  ~prefetch=1,
  ~filter=fun (_) -> true,
  uri
) =
  deprecated("playlist.once", "playlist")
  mode = if random then "randomize" else "normal" end
  reload_mode = if reload_mode == "" then "never" else reload_mode end
  playlist(
    reload_mode=reload_mode,
    loop=false,
    id=id,
    mode=mode,
    prefetch=prefetch,
    check_next=filter,
    uri
  )
end

# Deprecated: use metadata.map
def map_metadata(
  ~id=null("metadata.map"),
  %argsof(track.metadata.map[!id]),
  fn,
  s
) =
  deprecated("map_metadata", "metadata.map")
  metadata.map(id=id, %argsof(track.metadata.map[!id]), fn, s)
end

# Deprecated: this function has been replaced by `metadata.map`.
def rewrite_metadata(l, ~insert_missing=true, ~update=true, ~strip=false, s) =
  deprecated("rewrite_metadata", "metadata.map")

  def map(m) =
    def apply(x) =
      label = fst(x)
      value = snd(x)
      (label, value % m)
    end

    list.map(apply, l)
  end

  metadata.map(
    map,
    insert_missing=insert_missing,
    update=update,
    strip=strip,
    s
  )
end

# Deprecated: removed in Liquidsoap 2.5.0.
def id(~id=null, s) =
  deprecated("id", "")
  ignore(id)
  s
end

# Deprecated: flow is no longer maintained
# Register a radio on Liquidsoap Flows.
#                 a pair of strings consisting of the format of the stream \
#                 and the url of the stream. The format should be \
#                 of the form "ogg/128k" consisting of the codec and \
#                 the bitrate, separated by "/".
def register_flow(
  ~server="",
  ~user="default",
  ~password="default",
  ~email="",
  ~radio,
  ~website,
  ~description,
  ~genre,
  ~streams,
  s
) =
  deprecated("register_flow", "")

  # If the server is "", we get the server from sf.net
  server =
    if
      server == ""
    then
      let data = http.get("http://liquidsoap.info/flows_server")
      if
        data.status_code == 200
      then
        data
      else
        # If sf is down, we use the hardcoded server
        "http://savonet.rastageeks.org/liqflows.py"
      end
    else
      server
    end

  log(
    level=4,
    "Flows server: #{server}"
  )

  # Initial variables
  ping_period = 600.

  # Pinging period in seconds

  # Fix default parameters
  # and set request function.
  base_params =
    [
      ("v", "0.0"),
      ("user", user),
      ("password", password),
      ("email", email),
      ("radio", radio)
    ]

  def request(~cmd, ~params) =
    def log(~level, x) =
      log(label=radio, level=level, x)
    end

    log(
      level=4,
      "Processing command #{cmd} with arguments:"
    )

    def log_arg(x) =
      let (label, value) = x
      log(
        level=4,
        "  #{label}: #{value}"
      )
    end

    list.iter(log_arg, params)
    cmd = url.encode(cmd)
    params = list.append(base_params, params)

    def f(z) =
      let (x, y) = z
      y = url.encode(y)
      "#{x}=#{y}"
    end

    params = string.concat(separator="&", list.map(f, params))
    url = "#{server}?cmd=#{cmd}&#{params}"

    # TODO: do something with errors!
    answer = http.get(url)
    log(
      level=4,
      "Response status: #{answer.http_version} #{answer.status_code} #{
        answer.status_message
      }"
    )

    log(
      level=4,
      "Response headers:"
    )
    list.iter(log_arg, answer.headers)
    log(
      level=4,
      "Response content: #{answer}"
    )
  end

  # Register radio
  params =
    [
      ("radio_website", website),
      ("radio_description", description),
      ("radio_genre", genre)
    ]

  request(
    cmd="add radio",
    params=params
  )

  # Ping
  def ping() =
    ignore(
      request(
        cmd="ping radio",
        params=[]
      )
    )
    ping_period
  end

  thread.run.recurrent(delay=ping_period, ping)

  # Register streams
  def register_stream(format_url) =
    let (format, url) = format_url
    params = [("stream_format", format), ("stream_url", url)]
    request(
      cmd="add stream",
      params=params
    )
  end

  request(
    cmd="clear streams",
    params=[]
  )
  list.iter(register_stream, streams)

  # Metadata update
  def metadata(m) =
    artist = m["artist"]
    title = m["title"]
    params = [("m_title", title), ("m_artist", artist)]
    request(cmd="metadata", params=params)
  end

  s.on_metadata(metadata)
end

# Deprecated: this function has been replaced by `source.fail`.
def empty(~id=null) =
  deprecated("empty", "source.fail")
  source.fail(id=id)
end

# Deprecated: use `request.create` instead.
def request.create.raw(%argsof(request.create), uri) =
  deprecated("request.create.raw", "request.create")
  request.create(%argsof(request.create), uri)
end

# Deprecated: use `file.remove` instead.
def file.unlink(filename) =
  deprecated("file.unlink", "file.remove")
  file.remove(filename)
end

# Deprecated: was designed for transitions only and is not
# needed anymore. Use `fade.out` instead.
def fade.final(~id="fade.final", ~duration=3., ~type="lin", s) =
  deprecated("fade.final", "fade.out")
  fn = mkfade(start=1., stop=0., type=type, duration=duration, s)
  should_play = ref(true)

  def fn() =
    v = fn()
    if v == 0. then should_play := false end
    v
  end

  s = fade.scale(id=id, fn, s)
  switch([(should_play, s)])
end

# Deprecated: was designed for transitions only and is not
# needed anymore. Use `fade.in` instead.
def fade.initial(~id="fade.initial", ~duration=3., ~type="lin", s) =
  deprecated("fade.initial", "fade.in")
  fn = mkfade(start=0., stop=1., type=type, duration=duration, s)
  fade.scale(id=id, fn, s)
end

# Deprecated: use `process.read` instead.
def get_process_output(
  ~timeout=(-1.),
  ~env=[],
  ~inherit_env=true,
  ~log_errors=true,
  cmd
) =
  deprecated("get_process_output", "process.read")
  process.read(
    timeout=timeout,
    env=env,
    inherit_env=inherit_env,
    log_errors=log_errors,
    cmd
  )
end

# Deprecated: use `process.read.lines` instead.
def get_process_lines(
  ~timeout=(-1.),
  ~env=[],
  ~inherit_env=true,
  ~log_errors=true,
  cmd
) =
  deprecated("get_process_lines", "process.read.lines")
  process.read.lines(
    timeout=timeout,
    env=env,
    inherit_env=inherit_env,
    log_errors=log_errors,
    cmd
  )
end

# Deprecated: use `process.test` instead.
def test_process(~timeout=(-1.), ~env=[], ~inherit_env=true, cmd) =
  deprecated("test_process", "process.test")
  process.test(timeout=timeout, env=env, inherit_env=inherit_env, cmd)
end

# Deprecated: use `process.run` instead.
def system(command) =
  deprecated("system", "process.run")
  process.run(command)
end

# Deprecated: use `blank.detect` instead
def on_blank(%argsof(blank.detect), f, s) =
  deprecated("on_blank", "blank.detect")
  s = blank.detect(%argsof(blank.detect), s)
  s.on_blank(synchronous=true, f)
  s
end

# Deprecated: use `blank.skip` instead
def skip_blank(
  ~id=null("blank.skip"),
  ~threshold=-40.,
  ~max_blank=20.,
  ~min_noise=0.,
  ~track_sensitive=true,
  s
) =
  deprecated("skip_blank", "blank.skip")
  blank.skip(
    id=id,
    threshold=threshold,
    max_blank=max_blank,
    min_noise=min_noise,
    track_sensitive=track_sensitive,
    s
  )
end

# Deprecated: use `blank.eat` instead
def eat_blank(%argsof(blank.eat), s) =
  deprecated("eat_blank", "blank.eat")
  blank.eat(%argsof(blank.eat), s)
end

# Deprecated: use `blank.strip` instead
def strip_blank(%argsof(blank.strip), s) =
  deprecated("strip_blank", "blank.strip")
  blank.strip(%argsof(blank.strip), s)
end

# Deprecated: use `time.local` instead
def localtime(t) =
  deprecated("localtime", "time.local")
  time.local(t)
end

# Deprecated: use `time.utc` instead
def gmtime(t) =
  deprecated("gmtime", "time.utc")
  time.utc(t)
end

# Deprecated: use `time` instead
def gettimeofday() =
  deprecated("gettimeofday", "time")
  time()
end

def output.preferred(~id=null, ~fallible=false, ~start=true, s) =
  deprecated("output.preferred", "output")
  output(id=id, fallible=fallible, start=start, s)
end

# Deprecated: use `output` instead.
def out(s) =
  deprecated("out", "output")
  output(mksafe(s))
end

# Deprecated: use `input` instead.
def in(~id=null, ~start=true, ~fallible=false) =
  deprecated("in", "input")
  input(id=id, start=start, fallible=fallible)
end

# Deprecated: use `source.available` instead.
def mkavailable(
  ~id="mkavailable",
  ~active=getter(false),
  ~available=getter(true),
  s
) =
  deprecated("mkavailable", "source.available")
  output.dummy(switch([(getter.function(active), s)]), fallible=true)
  switch(id=id, [(getter.function(available), s)])
end

# Deprecated: a source left mid-track is skipped by the `file` composition
# profile, so `fallback` on a fallback source with `track_sensitive` set to
# `false` does this natively.
def fallback.skip(s, ~fallback:f=null) =
  deprecated("fallback.skip", "fallback")
  f = f ?? (blank() : source)
  fallback([s, f.{track_sensitive = getter(false)}])
end

# Deprecated: use `at` instead.
def at(pred, s) =
  deprecated("at", "source.available")
  source.available(s, pred)
end

https = ()

# Deprecated: use `http.get` instead.
def https.get(%argsof(http.get), url) =
  deprecated("https.get", "http.get")
  http.get(%argsof(http.get), url)
end

# Deprecated: use `http.put` instead.
def https.put(%argsof(http.put), url) =
  deprecated("https.put", "http.put")
  http.put(%argsof(http.put), url)
end

# Deprecated: use `http.post` instead.
def https.post(%argsof(http.post), url) =
  deprecated("https.post", "http.post")
  http.post(%argsof(http.post), url)
end

# Deprecated: use `http.head` instead.
def https.head(%argsof(http.head), url) =
  deprecated("https.head", "http.head")
  http.head(%argsof(http.head), url)
end

# Deprecated: use `http.delete` instead.
def https.delete(%argsof(http.delete), url) =
  deprecated("https.delete", "http.delete")
  http.delete(%argsof(http.delete), url)
end

# Deprecated: use `source.say_metadata` instead
def say_metadata(s, ~pattern) =
  deprecated("say_metadata", "source.say_metadata")
  def pattern(m) =
    pattern % m
  end

  source.say_metadata(pattern=pattern, s)
end

# Deprecated: use `playlist.parse.register` instead
def add_playlist_parser(%argsof(playlist.parse.register), s) =
  deprecated("add_playlist_parser", "playlist.parse.register")
  playlist.parse.register(%argsof(playlist.parse.register), s)
end

# Deprecated: use `json.stringify` instead
def json_of(%argsof(json.stringify), v) =
  deprecated("json_of", "json.stringify")
  json.stringify(%argsof(json.stringify), v)
end

# Deprecated: use `playlist` instead
def playlist.reloadable(
  ~id=null,
  ~mime_type="",
  ~mode="randomize",
  ~on_track={()},
  ~prefix="",
  ~reload=0,
  ~reload_mode="seconds",
  uri
) =
  deprecated("playlist.reloadable", "playlist")
  ignore(on_track)
  playlist(
    id=id,
    mime_type=mime_type,
    mode=mode,
    prefix=prefix,
    reload=reload,
    reload_mode=reload_mode,
    uri
  )
end

# Deprecated: use `request.dynamic` instead
def request.dynamic.list(%argsof(request.dynamic), f) =
  deprecated("request.dynamic.list", "request.dynamic")
  add = ref(fun (_) -> ())

  def f() =
    l = f()
    if
      l != []
    then
      let [r, ...q] = list.rev(l)
      r = (r : request)
      list.iter(add(), list.rev(q))
      r
    else
      null
    end
  end

  s = request.dynamic(%argsof(request.dynamic), f)
  add := fun (r) -> ignore(s.add(r))
  s
end

# Deprecated: use `process.run` instead
def run_process(%argsof(process.run), p) =
  deprecated("run_process", "process.run")
  x = process.run(%argsof(process.run), p)
  (x.stdout, x.stderr, ("#{x.status}", x.status.description))
end

# Deprecated: use `list.assoc.mem` instead
def list.mem_assoc(x, y) =
  deprecated("list.mem_assoc", "list.assoc.mem")
  list.assoc.mem(x, y)
end

# Deprecated: use `runtime.gc.full_major` instead
def garbage_collect() =
  deprecated("garbage_collect", "runtime.gc.full_major")
  runtime.gc.full_major()
end

# Deprecated: use `video.alpha.of_color`
def video.transparent(%argsof(video.alpha.of_color), s) =
  deprecated("video.transparent", "video.alpha.of_color")
  video.alpha.of_color(%argsof(video.alpha.of_color), s)
end

# Deprecated: use `request.resolved`
def request.ready(r) =
  deprecated("request.ready", "request.resolved")
  request.resolved(r)
end

# Deprecated: use `environment.get`
def getenv(default="", v) =
  deprecated("getenv", "environment.get")
  environment.get(default=default, v)
end

# Deprecated: use `environment.set`
def setenv(k, v) =
  deprecated("setenv", "environment.set")
  environment.set(k, v)
end

# Deprecated: use `getpid`
def getpid() =
  deprecated("getpid", "process.pid")
  process.pid()
end

# Deprecated: use `file.mime`
def get_mime(fname) =
  deprecated("get_mime", "file.mime")
  file.mime(fname) ?? ""
end

# Deprecated: use `string`.
def string_of(s) =
  deprecated("string_of", "string")
  string(s)
end

# Deprecated: use `string.float`.
def string_of_float(x) =
  deprecated("string_of_float", "string.float")
  string.float(x)
end

# Deprecated: use `protocol.add`.
def add_protocol(%argsof(protocol.add), name, fn) =
  deprecated("add_protocol", "protocol.add")
  protocol.add(%argsof(protocol.add), name, fn)
end

# Deprecated: use `decoder.metadata.add`.
def add_metadata_resolver(name, fn) =
  deprecated("add_metadata_resolver", "decoder.metadata.add")
  decoder.metadata.add(name, fn)
end

# Deprecated: use `source.mux.audio`.
def mux_audio(~id=null, ~(audio:source), s) =
  deprecated("mux_audio", "source.mux.audio")
  source.mux.audio(id=id, audio=audio, s)
end

# Deprecated: use `source.mux.video`.
def mux_video(~id=null, ~(video:source), s) =
  deprecated("mux_video", "source.mux.video")
  source.mux.video(id=id, video=video, s)
end

# Deprecated: use `source.mux.midi`
def mux_midi(~id=null, ~(midi:source), s) =
  deprecated("mux_midi", "source.mux.midi")
  source.mux.midi(id=id, midi=midi, s)
end

# Deprecated: use `source.drop.audio`
def drop_audio(~id=null, s) =
  deprecated("drop_audio", "source.drop.audio")
  source.drop.audio(id=id, s)
end

# Deprecated: use `source.drop.video`
def drop_video(~id=null, s) =
  deprecated("drop_video", "source.drop.video")
  source.drop.video(id=id, s)
end

# Deprecated: use `source.drop.midi`
def drop_midi(~id=null, s) =
  deprecated("drop_midi", "source.drop.midi")
  source.drop.midi(id=id, s)
end

# Deprecated: use `source.drop.metadata`
def drop_metadata(~id=null, s) =
  deprecated("drop_metadata", "source.drop.metadata")
  source.drop.metadata(id=id, s)
end

# Deprecated: use `source.stereo`
def audio_to_stereo(~id=null, s) =
  deprecated("audio_to_stereo", "stereo")
  stereo(id=id, s)
end

# Deprecated: use `source.tracks` and `source`
def merge_tracks(~id=null, s) =
  deprecated("merge_tracks", "source")
  let {track_marks = _, ...tracks} = source.tracks(s)
  source(id=id, tracks)
end

# Deprecated: use `compress`
def compress.old(~id=null, s) =
  deprecated("compress.old", "compress")
  compress(id=id, s)
end

# Deprecated: use `thread.pause`
def sleep(s) =
  deprecated("sleep", "thread.pause")
  thread.pause(s)
end

# Deprecated: use `video.add_rectangle`.
def video.rectangle(%argsof(video.add_rectangle), s) =
  deprecated("video.rectangle", "video.add_rectangle")
  video.add_rectangle(%argsof(video.add_rectangle), s)
end

# Deprecated: use `video.add_line`.
def video.line(%argsof(video.add_line), src, tgt, s) =
  deprecated("video.line", "video.add_line")
  video.add_line(%argsof(video.add_line), src, tgt, s)
end

# Deprecated: integrated into requests resolution.
def cue_cut(
  ~id=null(""),
  ~cue_in_metadata="",
  ~cue_out_metadata="",
  ~on_cue_in=(fun () -> ()),
  ~on_cue_out=(fun () -> ()),
  s
) =
  ignore(id)
  ignore(cue_in_metadata)
  ignore(cue_out_metadata)
  ignore(on_cue_in)
  ignore(on_cue_out)
  log.severe(
    label="lang.deprecated",
    "WARNING: cue_cut has been removed and integrated directly into requests \
     resolution! This operator can be safely removed from your script now."
  )
  s
end

# Deprecated: use the on_metadata source method
def on_metadata(~id:_, s, fn) =
  log.severe(
    label="lang.deprecated",
    "Use the on_metadata source method!"
  )
  source.methods(s).on_metadata(synchronous=true, fn)
  s
end

# Deprecated: use the on_track source method
def on_track(~id:_, s, fn) =
  log.severe(
    label="lang.deprecated",
    "Use the on_track source method!"
  )
  source.methods(s).on_track(synchronous=true, fn)
  s
end

# Deprecated: use the last_metadata source method
def source.last_metadata(~id:_, s) =
  log.severe(
    label="lang.deprecated",
    "Use the last_metadata source method!"
  )
  source.methods(s).last_metadata()
end

# Deprecated: use the on_frame source method
def source.on_frame(~id:_, ~before=true, s, fn) =
  log.severe(
    label="lang.deprecated",
    "Use the on_frame source method!"
  )
  source.methods(s).on_frame(synchronous=true, before=before, fn)
end

# Deprecated: use the on_position source method
def source.on_offset(
  ~id:_,
  ~force:allow_partial=false,
  ~offset:position,
  fn,
  s
) =
  log.severe(
    label="lang.deprecated",
    "Use the on_position source method!"
  )
  source.methods(s).on_position(
    synchronous=true,
    remaining=false,
    allow_partial=allow_partial,
    position=position,
    fn
  )
end

# Deprecated: use the on_position source method
def source.on_end(~id:_, ~delay:position, s, fn) =
  log.severe(
    label="lang.deprecated",
    "Use the on_position source method!"
  )
  source.methods(s).on_position(
    synchronous=true,
    remaining=true,
    allow_partial=false,
    position=position,
    fn
  )
end

# Deprecated: use the insert_metadata source method
def insert_metadata(~id:_=null, s) =
  log.severe(
    label="lang.deprecated",
    "WARNING: `insert_metadata` operator is deprecated. Please use the \
     `insert_metadata` source method!"
  )
  source.methods(s)
end

# Deprecated: use `normalize_track_gain`
def replaygain(~id=null, s) =
  log.severe(
    label="lang.deprecated",
    "Use the normalize_track_gain operator!"
  )

  def add_legacy_meta(m) =
    if
      m["replaygain_track_gain"] != ""
      and m[settings.normalize_track_gain_metadata()] == ""
    then
      [(settings.normalize_track_gain_metadata(), m["replaygain_track_gain"])]
    else
      []
    end
  end

  s = metadata.map(add_legacy_meta, s)

  amplify(id=id, override=settings.normalize_track_gain_metadata(), 1., s)
end

# Deprecated: use json.object
def replaces json() =
  log.severe(
    label="lang.deprecated",
    "Use `json.object`"
  )
  json.object()
end

# Register a callback given through a deprecated operator argument.
def deprecated.callback(name, fn, register) =
  if
    null.defined(fn)
  then
    log.severe(
      label="lang.deprecated",
      "WARNING: the \"#{name}\" argument was removed in Liquidsoap 2.5.0. Please \
       use the source's \"#{name}\" method instead."
    )
    register(synchronous=true, null.get(fn))
  end
end

# Deprecated: use the source's callback methods instead.
def replaces output.shoutcast(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_error=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.icecast[!method,!mount,!description,!protocol]),
  ~icy_reset=true,
  ~dj=getter(""),
  ~aim="",
  ~icq="",
  ~irc="",
  fmt,
  s
) =
  o =
    output.shoutcast(
      %argsof(output.icecast[!method,!mount,!description,!protocol]),
      icy_reset=icy_reset,
      dj=dj,
      aim=aim,
      icq=icq,
      irc=irc,
      fmt,
      s
    )
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_error", on_error, o.on_error)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.icecast(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_error=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.icecast[!protocol,!icy_id]),
  fmt,
  s
) =
  o = output.icecast(%argsof(output.icecast[!protocol,!icy_id]), fmt, s)
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_error", on_error, o.on_error)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces input.harbor(
  ~on_connect=null,
  ~on_disconnect=null,
  %argsof(input.harbor),
  mount
) =
  o = input.harbor(%argsof(input.harbor), mount)
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.dummy(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.dummy),
  s
) =
  o = output.dummy(%argsof(output.dummy), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.external(
  ~on_reopen=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.external),
  fmt,
  cmd,
  s
) =
  o = output.external(%argsof(output.external), fmt, cmd, s)
  deprecated.callback("on_reopen", on_reopen, o.on_reopen)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.file(
  ~on_reopen=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.file),
  fmt,
  path,
  s
) =
  o = output.file(%argsof(output.file), fmt, path, s)
  deprecated.callback("on_reopen", on_reopen, o.on_reopen)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.harbor.hls(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.file.hls[!main_playlist_writer]),
  ~main_playlist_writer=null(
    fun (~extra_tags, ~prefix, ~version, streams) ->
      (
        hls.playlist.main(
          extra_tags=extra_tags,
          prefix=prefix,
          version=version,
          streams
        )
      :
        string?
      )
  ),
  ~headers=[("Access-Control-Allow-Origin", "*")],
  ~port=8000,
  ~path="/",
  ~tmpdir=null,
  ~transport=http.transport.unix,
  formats,
  s
) =
  o =
    output.harbor.hls(
      %argsof(output.file.hls[!main_playlist_writer]),
      main_playlist_writer=main_playlist_writer,
      headers=headers,
      port=port,
      path=path,
      tmpdir=tmpdir,
      transport=transport,
      formats,
      s
    )
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.file.hls(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.file.hls[!main_playlist_writer]),
  ~main_playlist_writer=null(
    fun (~extra_tags, ~prefix, ~version, streams) ->
      (
        hls.playlist.main(
          extra_tags=extra_tags,
          prefix=prefix,
          version=version,
          streams
        )
      :
        string?
      )
  ),
  dir,
  formats,
  s
) =
  o =
    output.file.hls(
      %argsof(output.file.hls[!main_playlist_writer]),
      main_playlist_writer=main_playlist_writer,
      dir,
      formats,
      s
    )
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

# Deprecated: use the source's callback methods instead.
def replaces output.harbor(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.harbor),
  fmt,
  s
) =
  o = output.harbor(%argsof(output.harbor), fmt, s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end

%ifdef input.ffmpeg
# Deprecated: use the source's callback methods instead.
def replaces input.ffmpeg(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_error=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(input.ffmpeg),
  url
) =
  o = input.ffmpeg(%argsof(input.ffmpeg), url)
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_error", on_error, o.on_error)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.http
# Deprecated: use the source's callback methods instead.
def replaces input.http(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_error=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(input.http),
  url
) =
  o = input.http(%argsof(input.http), url)
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_error", on_error, o.on_error)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.http
# Deprecated: use `input.http` instead
def input.https(%argsof(input.http), url) =
  deprecated("input.https", "input.http")
  input.http(%argsof(input.http), url)
end
%endif

%ifdef output.url
# Deprecated: use the source's callback methods instead.
def replaces output.url(
  ~on_error=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.url),
  fmt,
  s
) =
  o = output.url(%argsof(output.url), fmt, s)
  deprecated.callback("on_error", on_error, o.on_error)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.srt
# Deprecated: use the source's callback methods instead.
def replaces input.srt(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_socket=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(input.srt)
) =
  o = input.srt(%argsof(input.srt))
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_socket", on_socket, o.on_socket)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.srt
# Deprecated: use the source's callback methods instead.
def replaces output.srt(
  ~on_connect=null,
  ~on_disconnect=null,
  ~on_socket=null,
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.srt),
  fmt,
  s
) =
  o = output.srt(%argsof(output.srt), fmt, s)
  deprecated.callback("on_connect", on_connect, o.on_connect)
  deprecated.callback("on_disconnect", on_disconnect, o.on_disconnect)
  deprecated.callback("on_socket", on_socket, o.on_socket)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.ndi
# Deprecated: use the source's callback methods instead.
def replaces output.ndi(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.ndi),
  fmt,
  s
) =
  o = output.ndi(%argsof(output.ndi), fmt, s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.alsa
# Deprecated: use the source's callback methods instead.
def replaces input.alsa(~on_start=null, ~on_stop=null, %argsof(input.alsa)) =
  o = input.alsa(%argsof(input.alsa))
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.jack
# Deprecated: use the source's callback methods instead.
def replaces input.jack(~on_start=null, ~on_stop=null, %argsof(input.jack)) =
  o = input.jack(%argsof(input.jack))
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.oss
# Deprecated: use the source's callback methods instead.
def replaces input.oss(~on_start=null, ~on_stop=null, %argsof(input.oss)) =
  o = input.oss(%argsof(input.oss))
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.pulseaudio
# Deprecated: use the source's callback methods instead.
def replaces input.pulseaudio(
  ~on_start=null,
  ~on_stop=null,
  %argsof(input.pulseaudio)
) =
  o = input.pulseaudio(%argsof(input.pulseaudio))
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef input.portaudio
# Deprecated: use the source's callback methods instead.
def replaces input.portaudio(
  ~on_start=null,
  ~on_stop=null,
  %argsof(input.portaudio)
) =
  o = input.portaudio(%argsof(input.portaudio))
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.alsa
# Deprecated: use the source's callback methods instead.
def replaces output.alsa(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.alsa),
  s
) =
  o = output.alsa(%argsof(output.alsa), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.ao
# Deprecated: use the source's callback methods instead.
def replaces output.ao(~on_start=null, ~on_stop=null, %argsof(output.ao), s) =
  o = output.ao(%argsof(output.ao), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.jack
# Deprecated: use the source's callback methods instead.
def replaces output.jack(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.jack),
  s
) =
  o = output.jack(%argsof(output.jack), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.oss
# Deprecated: use the source's callback methods instead.
def replaces output.oss(~on_start=null, ~on_stop=null, %argsof(output.oss), s) =
  o = output.oss(%argsof(output.oss), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.pulseaudio
# Deprecated: use the source's callback methods instead.
def replaces output.pulseaudio(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.pulseaudio),
  s
) =
  o = output.pulseaudio(%argsof(output.pulseaudio), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.portaudio
# Deprecated: use the source's callback methods instead.
def replaces output.portaudio(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.portaudio),
  s
) =
  o = output.portaudio(%argsof(output.portaudio), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.sdl
# Deprecated: use the source's callback methods instead.
def replaces output.sdl(~on_start=null, ~on_stop=null, %argsof(output.sdl), s) =
  o = output.sdl(%argsof(output.sdl), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif

%ifdef output.graphics
# Deprecated: use the source's callback methods instead.
def replaces output.graphics(
  ~on_start=null,
  ~on_stop=null,
  %argsof(output.graphics),
  s
) =
  o = output.graphics(%argsof(output.graphics), s)
  deprecated.callback("on_start", on_start, o.on_start)
  deprecated.callback("on_stop", on_stop, o.on_stop)
  o
end
%endif
