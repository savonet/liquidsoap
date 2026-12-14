%include "../test.liq"

# protocol.ffmpeg and protocol.text2wave pass filenames and text full of shell
# meta-characters as is, without a pipe that cmd.exe would parse again.
#
# No metadata decoder reads the file's tags, so they can only come from the
# ffmetadata output that protocol.ffmpeg parses.
settings.request.metadata_decoders := []

hostile =
  "it's \"a\" & b; $(c) |x %PATH% ^!"
dir = file.temp_dir(cleanup=true, "protocol_process_quote")

def check_ffmpeg_metadata() =
  flac_path = path.concat(dir, "#{hostile}.flac")
  if
    not process.test(
      "ffmpeg -nostdin -y -f lavfi -i sine=duration=0.2 -metadata \
       probe_key=probe_value #{process.quote(flac_path)}"
    )
  then
    test.fail(
      "could not generate #{flac_path}"
    )
  end

  r = request.create("ffmpeg:#{flac_path}")
  if
    not request.resolve(r)
  then
    test.fail(
      "ffmpeg:#{flac_path} did not resolve"
    )
  end

  m = request.metadata(r)
  request.destroy(r)
  probe_value = m["probe_key"]
  if
    probe_value != "probe_value"
  then
    test.fail(
      "probe_key not parsed from the ffmetadata output, got #{
        string.quote(probe_value)
      } in #{m}"
    )
  end

  comments = list.filter(fun (kv) -> string.contains(prefix=";", fst(kv)), m)
  if
    comments != []
  then
    test.fail(
      "ffmetadata comment lines parsed as metadata: #{comments}"
    )
  end
end

# A stand-in for text2wave: copies its text file argument and writes a short wav
# to the file given with `-o`.
def check_text2wave() =
  recorded = path.concat(dir, "text2wave.txt")
  script = path.concat(dir, "text2wave.sh")
  file.write(
    perms=0o755,
    data="#!/bin/sh\ncp \"$5\" #{process.quote(recorded)}\nffmpeg -nostdin -y -f \
     lavfi -i sine=duration=0.2 \"$4\"\n",
    script
  )

  settings.protocol.text2wave.path := script
  r = request.create("text2wave:#{hostile}")
  if
    not request.resolve(r)
  then
    test.fail(
      "text2wave:#{hostile} did not resolve"
    )
  end

  request.destroy(r)
  text = file.contents(recorded)
  if
    text != "#{hostile}\n"
  then
    test.fail(
      "text2wave read #{string.quote(text)}"
    )
  end
end

test.check(
  fun () ->
    begin
      check_ffmpeg_metadata()
      check_text2wave()
      test.pass()
    end
)
