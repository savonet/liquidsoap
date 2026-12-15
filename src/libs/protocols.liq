# @flag hidden
def settings.make.protocol(name) =
  settings.make.void(
    "Settings for the #{name} protocol"
  )
end

let settings.protocol =
  settings.make.void(
    "Settings for registered protocols"
  )

# Register the lufs_track_gain protocol.
# @flag hidden
def protocol.lufs_track_gain(~rlog:_, ~maxtime:_, arg) =
  gain = file.lufs(arg)
  if
    null.defined(gain)
  then
    "annotate:#{settings.normalize_track_gain_metadata()}=\"#{
      settings.lufs.track_gain_target() - null.get(gain)
    } dB\":#{arg}"
  else
    arg
  end
end

protocol.add(
  "lufs_track_gain",
  protocol.lufs_track_gain,
  syntax="lufs_track_gain:uri",
  doc="Compute LUFS track gain correction and add it as metadata"
)

# Register the replaygain protocol.
# @flag hidden
def protocol.replaygain(~rlog:_, ~maxtime:_, arg) =
  gain = file.replaygain(arg)
  tag = settings.normalize_track_gain_metadata()
  if
    null.defined(gain)
  then
    "annotate:#{tag}=\"#{null.get(gain)} dB\":#{arg}"
  else
    arg
  end
end

protocol.add(
  "replaygain",
  protocol.replaygain,
  syntax="replaygain:uri",
  doc="Compute ReplayGain value. Adds returned value as \
   `\"replaygain_track_gain\"` metadata"
)

let settings.protocol.process = settings.make.protocol("process")
let settings.protocol.process.env =
  settings.make(
    description="List of environment variables passed down to the executed \
     process.",
    []
  )

let settings.protocol.process.inherit_env =
  settings.make(
    description="Inherit calling process's environment when `env` parameter is \
     empty.",
    true
  )

let protocol.process = ()

# Parse process protocol arguments
# @flag hidden
def protocol.process.parse(~default_timeout, arg) =
  let [args, ...uri] = r/:/.split(arg)
  uri = string.concat(separator=":", uri)
  args = r/,/.split(args)
  let args =
    if
      string.contains(prefix="timeout=", list.hd(args))
    then
      let [timeout, extname, ...cmd] = args
      timeout = string.residual(prefix="timeout=", timeout)
      timeout = null.map(string.to_float, timeout) ?? default_timeout
      timeout = min(default_timeout, timeout)
      {timeout = timeout, extname = extname, cmd = cmd}
    else
      let [extname, ...cmd] = args
      {timeout = default_timeout, extname = extname, cmd = cmd}
    end

  args.{uri = uri, cmd = string.concat(separator=",", args.cmd)}
end

# Run a protocol command with the environment set by `settings.protocol.process`
# and return `true` if it exits with code 0. With `args`, `cmd` is the program,
# run with no shell.
# @flag hidden
def protocol.process.run(~timeout, ~args=null, cmd) =
  description =
    null.case(args, {cmd}, fun (args) -> process.quote.command(cmd, args=args))
  log.info(
    "Executing #{description}"
  )
  env_vars = settings.protocol.process.env()
  env = environment()

  def get_env(k) =
    (k, env[k])
  end

  env = list.map(get_env, env_vars)
  inherit_env = settings.protocol.process.inherit_env()
  p =
    process.run(
      cmd,
      args=args,
      timeout=timeout,
      env=env,
      inherit_env=inherit_env
    )

  if
    p.status == "exit" and p.status.code == 0
  then
    true
  else
    log.important(
      "Failed to execute #{description}: #{p.status} (#{p.status.code})"
    )
    log.info(
      "Standard output:\n#{p.stdout}"
    )
    log.info(
      "Error output:\n#{p.stderr}"
    )
    false
  end
end

# Run `binary` with `args`, with no shell, and return `tmp:<output>`. On
# failure, remove `output` and return `null`.
# @flag hidden
def protocol.process.output(~maxtime, ~args, ~output, binary) =
  if
    protocol.process.run(binary, args=args, timeout=maxtime - time())
  then
    "tmp:#{output}"
  else
    file.remove(output)
    null
  end
end

# Register the process protocol. Syntax:
# process:[timeout=<seconds>],<output ext>,<cmd>:uri where `timeout` argument is optional and
# cannot exceed the underlying time and <cmd> is interpolated with:
# [("input",<input file>),("output",<output file>),("colon",":")]
# See say: protocol for an example.
# @flag hidden
def replaces protocol.process(~rlog:_, ~maxtime, arg) =
  log.info(
    "Processing #{arg}"
  )
  let {uri, timeout, extname, cmd} =
    protocol.process.parse(default_timeout=maxtime - time(), arg)

  output = file.temp("liq-process", ".#{extname}")

  def resolve(input) =
    cmd =
      cmd %
        [
          ("input", process.quote(input)),
          ("output", process.quote(output)),
          ("colon", ":")
        ]

    if
      protocol.process.run(timeout=timeout, cmd)
    then
      output
    else
      log.info(
        "Removing #{output}."
      )
      file.remove(output)
      null
    end
  end

  if
    uri == ""
  then
    resolve("")
  else
    r = request.create(uri)
    delay = maxtime - time()
    if
      request.resolve(timeout=delay, r)
    then
      res = resolve(request.filename(r))
      request.destroy(r)
      res
    else
      log(
        level=3,
        "Failed to resolve #{uri}"
      )
      null
    end
  end
end

protocol.add(
  temporary=true,
  "process",
  protocol.process,
  doc="Resolve a request using an arbitrary process. `<cmd>` is interpolated \
   with: `[(\"input\",<input>),(\"output\",<output>),(\"colon\",\":\")]`. `uri` \
   is an optional child request, `<output>` is the name of a fresh temporary \
   file and has extension `.<extname>`. `<input>` is an optional input file name \
   as returned while resolving `uri`.",
  syntax="process:<extname>,<cmd>[:uri]"
)

# Create a process: uri, replacing `:` with `$(colon)`.
# @category Liquidsoap
# @param cmd Command line to execute
# @param ~extname Output file extension (with no leading '.')
# @param ~uri Input uri
def process.uri(~timeout=null, ~extname, ~uri="", cmd) =
  timeout = null.case(timeout, {""}, fun (t) -> "timeout=" ^ string(t) ^ ",")
  cmd = r/:/g.replace(fun (_) -> "$(colon)", cmd)
  uri = if uri != "" then ":#{uri}" else "" end
  "process:#{timeout}#{extname},#{cmd}#{uri}"
end

# Resolve http(s) URLs using curl
# @flag hidden
def protocol.http(proto, ~rlog, ~maxtime, arg) =
  uri = "#{proto}:#{arg}"

  def log(~level, s) =
    rlog(s)
    log(label="procol.external", level=level, s)
  end

  timeout = maxtime - time()
  ret = http.head(timeout=timeout, uri)
  code = ret.status_code ?? 999
  extname =
    200 <= code and code < 300 ? http.headers.extname(ret.headers) : null

  extname =
    if
      null.defined(extname)
    then
      null.get(extname)
    else
      begin
        content_type = http.headers.content_type(ret.headers)
        extra_log =
          if
            null.defined(content_type) and null.get(content_type).mime != ""
          then
            begin
              content_type = null.get(content_type).mime
              " Response has unknown mime-type: #{string.quote(content_type)} \
               you may want to add it to `settings.http.mime.extnames` and \
               report to us if it is a common one."
            end
          else
            ""
          end

        log(
          level=3,
          "Failed to find a file extension for #{string.quote(uri)}.#{
            extra_log
          }"
        )

        ".osb"
      end
    end

  output = file.temp("liq-process", extname)
  file_writer = file.write.stream(output)
  timeout = maxtime - time()
  try
    response = http.get.stream(on_body_data=file_writer, timeout=timeout, uri)
    if
      response.status_code < 400
    then
      output
    else
      log(
        level=3,
        "Error while fetching http data: #{response.status_code} - #{
          response.status_message
        }"
      )

      # A timeout or a connection failure is a status too, with no final null
      # passed to `on_body_data`.
      file_writer(null)
      file.remove(output)
      null
    end
  catch err do
    file_writer(null)
    file.remove(output)
    log(
      level=3,
      "Error while fetching http data: #{err}"
    )
    null
  end
end

# Register download protocol.
# @flag hidden
def protocol.add.http(proto) =
  def protocol.http(~rlog, ~maxtime, arg) =
    protocol.http(proto, rlog=rlog, maxtime=maxtime, arg)
  end

  protocol.add(
    temporary=true,
    syntax="#{proto}://...",
    doc="Download http URLs using curl",
    proto,
    protocol.http
  )
end

list.iter(protocol.add.http, ["http", "https"])
let settings.protocol.youtube_dl = settings.make.protocol("youtube-dl")
let settings.protocol.youtube_dl.path =
  settings.make(
    description="Path of the youtube-dl (or yt-dlp) binary.",
    "yt-dlp"
  )

let settings.protocol.youtube_dl.timeout =
  settings.make(
    description="Timeout (in seconds) for youtube-dl executions.",
    300.
  )

# Register the youtube-dl protocol, using youtube-dl.
# Syntax: youtube-dl:<ID>
# @flag hidden
def protocol.youtube_dl(~rlog, ~maxtime, arg) =
  binary = settings.protocol.youtube_dl.path()
  timeout = settings.protocol.youtube_dl.timeout()

  def log(~level, s) =
    rlog(s)
    log(label="protocol.youtube-dl", level=level, s)
  end

  delay = maxtime - time()
  args = ["--get-title", "--get-filename", "--", arg]
  log(
    level=4,
    "Executing #{process.quote.command(binary, args=args)}"
  )
  x = process.read.lines(binary, args=args, timeout=delay)
  x = if list.length(x) >= 2 then x else ["", ".osb"] end
  title = list.hd(default="", x)
  ext = file.extension(leading_dot=false, list.nth(default="", x, 1))
  output = file.temp("liq-process", ".#{ext}")
  uri =
    protocol.process.output(
      maxtime=min(maxtime, time() + timeout),
      args=[
        "-q",
        "-f",
        "best",
        "--no-continue",
        "--no-playlist",
        "-o",
        output,
        "--",
        arg
      ],
      output=output,
      binary
    )

  if
    title != "" and null.defined(uri)
  then
    "annotate:title=#{string.quote(title)}:#{null.get(uri)}"
  else
    uri
  end
end

protocol.add(
  "youtube-dl",
  protocol.youtube_dl,
  doc="Resolve a request using youtube-dl.",
  syntax="youtube-dl:uri"
)

# Register the youtube-pl protocol.
# Syntax: youtube-pl:<ID>
# @flag hidden
def protocol.youtube_pl(~rlog:_, ~maxtime, arg) =
  binary = settings.protocol.youtube_dl.path()
  delay = maxtime - time()
  args = ["-i", "-s", "--get-id", "--flat-playlist", "--", arg]
  log(
    level=4,
    "Executing #{process.quote.command(binary, args=args)}"
  )
  l = process.read.lines(binary, args=args, timeout=delay)
  l = list.map(fun (s) -> "youtube-dl:https://www.youtube.com/watch?v=" ^ s, l)
  l = string.concat(separator="\n", l) ^ "\n"
  tmp = file.temp("youtube-pl", "")
  file.write(data=l, tmp)
  tmp
end

protocol.add(
  "youtube-pl",
  protocol.youtube_pl,
  doc="Resolve a request as a youtube playlist using youtube-dl. You typically \
   want to use this as `playlist(\"youtube-pl:...\")`.",
  temporary=true,
  syntax="youtube-pl:uri"
)

# Register tmp
# @flag hidden
def protocol.tmp(~rlog, ~maxtime, arg) =
  r = request.create(arg)
  delay = maxtime - time()
  if
    request.resolve(timeout=delay, r)
  then
    request.filename(r)
  else
    rlog(
      "Failed to resolve #{arg}"
    )
    log(
      level=3,
      "Failed to resolve #{arg}"
    )
    null
  end
end

protocol.add(
  "tmp",
  protocol.tmp,
  doc="Mark the given uri as temporary. Useful when chaining protocols",
  temporary=true,
  syntax="tmp:uri"
)

# Register fallible
# @flag hidden
def protocol.fallible(~rlog:_, ~maxtime:_, arg) =
  arg
end

protocol.add(
  "fallible",
  protocol.fallible,
  doc="Mark the given uri as being fallible. This can be used to prevent a \
   request or source from being resolved once and for all and considered \
   infallible for the duration of the script, typically when debugging.",
  static=fun (_) -> false,
  syntax="fallible:uri"
)

let settings.protocol.ffmpeg = settings.make.protocol("FFmpeg")
let settings.protocol.ffmpeg.path =
  settings.make(
    description="Path to the ffmpeg binary",
    "ffmpeg"
  )

let settings.protocol.ffmpeg.metadata =
  settings.make(
    description="Should the protocol extract metadata",
    true
  )

let settings.protocol.ffmpeg.replaygain =
  settings.make(
    description="Should the protocol adjust ReplayGain",
    false
  )

# Register ffmpeg
# @flag hidden
def protocol.ffmpeg(~rlog, ~maxtime, arg) =
  ffmpeg = settings.protocol.ffmpeg.path()
  metadata = settings.protocol.ffmpeg.metadata()
  replaygain = settings.protocol.ffmpeg.replaygain()

  def log(~level, s) =
    rlog(s)
    log(label="protocol.ffmpeg", level=level, s)
  end

  def annotate(m) =
    def f(x) =
      let (key, value) = x
      "#{key}=#{string.quote(value)}"
    end

    m = string.concat(separator=",", list.map(f, m))
    if string.bytes.length(m) > 0 then "annotate:#{m}:" else "" end
  end

  def parse_metadata(file) =
    args = ["-i", file, "-f", "ffmetadata", "-"]
    cmd = process.quote.command(ffmpeg, args=args)
    delay = maxtime - time()
    log(
      level=4,
      "Executing #{cmd}"
    )
    p = process.run(ffmpeg, args=args, timeout=delay)
    if
      p.status != "exit" or p.status.code != 0
    then
      log(
        level=3,
        "Failed to read metadata with #{cmd}: #{p.status} (#{p.status.code})"
      )
    end

    lines =
      list.filter(
        fun (line) -> not string.contains(prefix=";", line),
        r/\r?\n/.split(p.stdout)
      )

    def f(cur, line) =
      m = r/=/.split(line)
      if
        list.length(m) >= 2
      then
        key = list.hd(default="", m)
        value = string.concat(separator="=", list.tl(m))
        (key, value)::cur
      else
        cur
      end
    end

    list.fold(f, [], lines)
  end

  def replaygain_filter(fname) =
    if
      replaygain
    then
      gain = file.replaygain(fname)
      if
        null.defined(gain)
      then
        [
          "-af",
          "volume=#{null.get(gain)} dB"
        ]
      else
        []
      end
    else
      []
    end
  end

  def cue_points(m) =
    cue_in =
      float_of_string(default=0., list.assoc(default="0.", "liq_cue_in", m))

    cue_out =
      float_of_string(default=0., list.assoc(default="", "liq_cue_out", m))

    args = if cue_in > 0. then ["-ss", "#{cue_in}"] else [] end
    if
      cue_out > cue_in
    then
      [...args, "-t", "#{cue_out - cue_in}"]
    else
      args
    end
  end

  def fades(r) =
    m = request.metadata(r)
    fade_type = list.assoc(default="", "liq_fade_type", m)
    fade_in = list.assoc(default="", "liq_fade_in", m)
    cue_in = list.assoc(default="", "liq_cue_in", m)
    fade_out = list.assoc(default="", "liq_fade_out", m)
    cue_out = list.assoc(default="", "liq_cue_out", m)
    curve =
      if
        fade_type == "lin"
      then
        ":curve=tri"
      elsif
        fade_type == "sin"
      then
        ":curve=qsin"
      elsif
        fade_type == "log"
      then
        ":curve=log"
      elsif
        fade_type == "exp"
      then
        ":curve=exp"
      else
        ""
      end

    args =
      if
        fade_in != ""
      then
        fade_in = float_of_string(default=0., fade_in)
        start_time =
          if cue_in != "" then float_of_string(default=0., cue_in) else 0. end

        if
          fade_in > 0.
        then
          ["afade=in:st=#{start_time}:d=#{fade_in}#{curve}"]
        else
          []
        end
      else
        []
      end

    args =
      if
        fade_out != ""
      then
        fade_out = float_of_string(default=0., fade_out)
        end_time =
          if
            cue_out != ""
          then
            float_of_string(default=0., cue_out)
          else
            null.get(request.duration(request.filename(r)))
          end

        if
          fade_out > 0.
        then
          list.append(
            args,
            ["afade=out:st=#{end_time - fade_out}:d=#{fade_out}#{curve}"]
          )
        else
          args
        end
      else
        args
      end

    if
      list.length(args) > 0
    then
      ["-af", string.concat(separator=",", args)]
    else
      []
    end
  end

  r = request.create(arg)
  delay = maxtime - time()
  if
    request.resolve(timeout=delay, r)
  then
    filename = request.filename(r)
    m = request.metadata(r)
    m = if metadata then list.append(m, parse_metadata(filename)) else m end
    annotate = annotate(m)
    request.destroy(r)

    # Now parse the audio
    wav = file.temp("liq-process", ".wav")
    cue_points = cue_points(request.metadata(r))
    fades = fades(r)
    replaygain_filter = replaygain_filter(filename)
    args =
      ["-y", "-i", filename, ...cue_points, ...fades, ...replaygain_filter, wav]

    uri =
      protocol.process.output(maxtime=maxtime, args=args, output=wav, ffmpeg)

    if
      null.defined(uri)
    then
      "#{annotate}#{null.get(uri)}"
    else
      log(
        level=3,
        "Failed to decode #{filename}"
      )
      null
    end
  else
    log(
      level=3,
      "Failed to resolve #{arg}"
    )
    null
  end
end

protocol.add(
  "ffmpeg",
  protocol.ffmpeg,
  doc="Decode any file to wave using ffmpeg",
  syntax="ffmpeg:uri"
)

# Register stereo protocol which converts a file to stereo (currently decodes as
# wav).
# @flag hidden
def protocol.stereo(~rlog:_, ~maxtime:_, arg) =
  file = file.temp("liq-stereo", ".wav")
  r = request.create(arg)
  if
    not request.resolve(r)
  then
    log.info(
      "Stereo: failed to resolve request #{arg}"
    )
    null
  else
    request.dump(%wav, file, request.create(arg))
    file
  end
end

protocol.add(
  static=fun (_) -> true,
  temporary=true,
  "stereo",
  protocol.stereo,
  doc="Convert a file to stereo (currently decodes to wav).",
  syntax="stereo:<uri>"
)

# Copy

# @flag hidden
def protocol.copy(~rlog:_, ~maxtime:_, arg) =
  extname = file.extension(arg)
  tmpfile = file.temp("tmp", extname)
  file.copy(force=true, arg, tmpfile)
  tmpfile
end

protocol.add(
  static=fun (_) -> true,
  "copy",
  protocol.copy,
  doc="Copy file to a temporary destination",
  syntax="copy:/path/to/file.extname"
)

# Text2wave
# @category Settings
let settings.protocol.text2wave = settings.make.protocol("text2wave")
let settings.protocol.text2wave.path =
  settings.make(
    description="Path to the text2wave binary",
    "text2wave"
  )

# Register the text2wave: protocol using text2wave
# @flag hidden
def protocol.text2wave(~rlog:_, ~maxtime, arg) =
  binary = settings.protocol.text2wave.path()
  output = file.temp("liq-process", ".wav")

  text = file.temp("liq-text2wave", ".txt")
  file.write(data="#{arg}\n", text)
  try
    protocol.process.output(
      maxtime=maxtime,
      args=["-scale", "1.9", "-o", output, text],
      output=output,
      binary
    )
  finally
    file.remove(text)
  end
end

protocol.add(
  static=fun (_) -> true,
  "text2wave",
  protocol.text2wave,
  doc="Generate speech synthesis using text2wave. Result may be mono.",
  syntax="text2wave:Text to read"
)

# Pico2wave
# @category Settings
let settings.protocol.pico2wave = settings.make.protocol("pico2wave")
let settings.protocol.pico2wave.path =
  settings.make(
    description="Path to the pico2wave binary",
    "pico2wave"
  )

let settings.protocol.pico2wave.lang =
  settings.make(
    description="pico2wave language. One of: `\"en-US\"`, `\"en-GB\"`, \
     `\"es-ES\"`, `\"de-DE\"`, `\"fr-FR\"` or `\"it-IT\"`.",
    "en-US"
  )

# @flag hidden
def protocol.pico2wave(~rlog:_, ~maxtime, arg) =
  binary = settings.protocol.pico2wave.path()
  lang = settings.protocol.pico2wave.lang()
  output = file.temp("liq-process", ".wav")
  protocol.process.output(
    maxtime=maxtime,
    args=["-l", lang, "-w", output, arg],
    output=output,
    binary
  )
end

protocol.add(
  static=fun (_) -> true,
  "pico2wave",
  protocol.pico2wave,
  doc="Generate speech synthesis using pico2wave. Result may be mono.",
  syntax="pico2wave:Text to read"
)

# GTTS
# @category Settings
let settings.protocol.gtts = settings.make.protocol("gtts")
let settings.protocol.gtts.path =
  settings.make(
    description="Path to the gtts binary",
    "gtts-cli"
  )

let settings.protocol.gtts.lang =
  settings.make(
    description="Language to speak in.",
    "en"
  )

let settings.protocol.gtts.options =
  settings.make(
    description="Command line options.",
    ""
  )

# Register the gtts: protocol using gtts
# @flag hidden
def protocol.gtts(~rlog:_, ~maxtime:_, arg) =
  binary = settings.protocol.gtts.path()
  lang = settings.protocol.gtts.lang()
  options = settings.protocol.gtts.options()
  process.uri(
    extname="mp3",
    "#{binary} --lang #{lang} #{options} -o $(output) #{process.quote(arg)}"
  )
end

protocol.add(
  static=fun (_) -> true,
  "gtts",
  protocol.gtts,
  doc="Generate speech synthesis using Google translate's text-to-speech API. \
   This requires the `gtts-cli` binary.  Result may be mono.",
  syntax="gtts:Text to read"
)

# MacOS say
# @category Settings
let settings.protocol.macos_say = settings.make.protocol("macos_say")
let settings.protocol.macos_say.path =
  settings.make(
    description="Path to the say binary",
    "say"
  )

let settings.protocol.macos_say.options =
  settings.make(
    description="Command line options.",
    ""
  )

# Register the macos_say: protocol using the say command available on macos
# @flag hidden
def protocol.macos_say(~rlog:_, ~maxtime:_, arg) =
  binary = settings.protocol.macos_say.path()
  options = settings.protocol.macos_say.options()
  process.uri(
    extname="aiff",
    "#{binary} #{options} -o $(output) #{process.quote(arg)}"
  )
end

protocol.add(
  static=fun (_) -> true,
  "macos_say",
  protocol.macos_say,
  doc="Generate speech synthesis using the `say` command available on macos.",
  syntax="macos_say:Text to read"
)

# Say
# @category Settings
let settings.protocol.say = settings.make.protocol("say")
let settings.protocol.say.implementation =
  settings.make(
    description="Implementation to use. One of: \"pico2wave\", \"gtts\", \
     \"text2wave\" or \"macos_say\".",
    liquidsoap.build_config.system == "macosx" ? "macos_say" : "pico2wave"
  )

# Register the legacy say: protocol
# @flag hidden
def protocol.say(~rlog:_, ~maxtime:_, arg) =
  "#{settings.protocol.say.implementation()}:#{arg}"
end

protocol.add(
  static=fun (_) -> true,
  "say",
  protocol.say,
  doc="Generate speech synthesis using text2wave. Result is always stereo.",
  syntax="say:Text to read"
)

let settings.protocol.aws = settings.make.protocol("AWS")
let settings.protocol.aws.profile =
  settings.make(
    description="Use a specific profile from your credential file.",
    null
  )

let settings.protocol.aws.endpoint =
  settings.make(
    description="Alternative endpoint URL (useful for other S3 \
     implementations).",
    null
  )

let settings.protocol.aws.region =
  settings.make(
    description="AWS Region",
    null
  )

let settings.protocol.aws.path =
  settings.make(
    description="Path to aws CLI binary",
    "aws"
  )

let settings.protocol.aws.polly = settings.make.protocol("polly")
let settings.protocol.aws.polly.format =
  settings.make(
    description="Output format",
    "mp3"
  )

let settings.protocol.aws.polly.voice =
  settings.make(
    description="Voice ID",
    "Joanna"
  )

let settings.protocol.aws.polly.extra_args =
  settings.make(
    description="Extra command line arguments",
    ([] : [string])
  )

# The aws CLI arguments common to all calls.
# @flag hidden
def aws_base_args() =
  def option(name, value) =
    null.case(value, {[]}, fun (value) -> [name, value])
  end

  [
    ...option("--region", settings.protocol.aws.region()),
    ...option("--endpoint-url", settings.protocol.aws.endpoint()),
    ...option("--profile", settings.protocol.aws.profile())
  ]
end

# Register the s3:// protocol
# @flag hidden
def s3_protocol(~rlog:_, ~maxtime, arg) =
  extname = file.extension(leading_dot=false, dir_sep="/", arg)
  output = file.temp("liq-process", ".#{extname}")
  protocol.process.output(
    maxtime=maxtime,
    args=[...aws_base_args(), "s3", "cp", "s3:#{arg}", output],
    output=output,
    settings.protocol.aws.path()
  )
end

protocol.add(
  "s3",
  s3_protocol,
  doc="Fetch files from s3 using the AWS CLI",
  syntax="s3://uri"
)

# Register the polly: protocol using AWS Polly
# speech synthesis services. Syntax: polly:<text>
# @flag hidden
def polly_protocol(~rlog:_, ~maxtime, text) =
  format = settings.protocol.aws.polly.format()
  extname =
    if
      format == "mp3"
    then
      "mp3"
    elsif
      format == "ogg_vorbis"
    then
      "ogg"
    else
      "wav"
    end

  output = file.temp("liq-process", ".#{extname}")
  args =
    [
      ...aws_base_args(),
      "polly",
      "synthesize-speech",
      "--output-format",
      format,
      "--text",
      text,
      "--voice-id",
      settings.protocol.aws.polly.voice(),
      ...settings.protocol.aws.polly.extra_args(),
      output
    ]

  protocol.process.output(
    maxtime=maxtime,
    args=args,
    output=output,
    settings.protocol.aws.path()
  )
end

protocol.add(
  static=fun (_) -> true,
  "polly",
  polly_protocol,
  doc="Generate speech synthesis using AWS polly service. Result might be mono, \
   needs aws binary in the path.",
  syntax="polly:Text to read"
)

# Protocol to synthesize audio.
# @flag hidden
def synth_protocol(~rlog:_, ~maxtime:_, text) =
  log.debug(
    label="synth",
    "Synthesizing request: #{text}"
  )
  args = r/,/.split(text)
  args = list.map(r/=/.split, args)
  if
    list.exists(fun (l) -> list.length(l) != 2, args)
  then
    null
  else
    args =
      list.map(
        fun (l) -> (list.hd(default="", l), list.hd(default="", list.tl(l))),
        args
      )

    shape = ref("sine")
    duration = ref(10.)
    frequency = ref(440.)

    def set(p) =
      let (k, v) = p
      if
        k == "d" or k == "duration"
      then
        duration := float_of_string(v)
      elsif
        k == "f" or k == "freq" or k == "frequency"
      then
        frequency := float_of_string(v)
      elsif
        k == "s" or k == "shape"
      then
        shape := v
      end
    end

    list.iter(set, args)

    def synth(s) =
      file = file.temp("liq-synth", ".wav")
      log.info(
        label="synth",
        "Synthesizing #{shape()} in #{file}."
      )

      clock.assign_new(sync="passive", [s])

      stopped = ref(false)
      o = output.file(fallible=true, %wav, file, once(s))
      o.on_stop(synchronous=true, {stopped.set(true)})

      c = clock(s.clock)
      c.start()
      while not stopped() do c.tick()  end
      c.stop()

      file
    end

    if
      shape() == "sine"
    then
      synth(sine(duration=duration(), frequency()))
    elsif
      shape() == "saw"
    then
      synth(saw(duration=duration(), frequency()))
    elsif
      shape() == "square"
    then
      synth(square(duration=duration(), frequency()))
    elsif
      shape() == "blank"
    then
      synth(blank(duration=duration()))
    else
      null
    end
  end
end

protocol.add(
  static=fun (_) -> true,
  temporary=true,
  "synth",
  synth_protocol,
  doc="Synthesize audio. Parameters are optional.",
  syntax="synth:shape=sine,frequency=440.,duration=10."
)

# File protocol
# @flag hidden
def file_protocol(~rlog:_, ~maxtime:_, arg) =
  if
    not r/^file:/.test(arg)
  then
    null
  else
    url.decode(r/^file:(?:\/\/)?/.replace(fun (_) -> "", arg))
  end
end

protocol.add(
  static=fun (_) -> true,
  temporary=false,
  "file",
  file_protocol,
  doc="File protocol. Only local files are supported",
  syntax="file:///path/to/file"
)
