(** Other implementations: the [ffmpeg], [flac] and [metaflac] programs. *)

let read_file file = In_channel.with_open_bin file In_channel.input_all

let write_file file data =
  Out_channel.with_open_bin file (fun channel ->
      Out_channel.output_string channel data)

let with_files names f =
  let files = List.map (fun suffix -> Filename.temp_file "xiph" suffix) names in
  Fun.protect
    ~finally:(fun () -> List.iter Sys.remove files)
    (fun () -> f files)

let run command =
  if Sys.command command <> 0 then Check.fail "command failed: %s" command

let ffmpeg = "ffmpeg -nostdin -hide_banner -loglevel error -y"

let to_raw samples =
  let channels = Array.length samples in
  let length = Signal.length samples in
  let raw = Bytes.create (8 * channels * length) in
  Array.iteri
    (fun channel ->
      Array.iteri (fun index sample ->
          Bytes.set_int64_le raw
            (8 * ((index * channels) + channel))
            (Int64.bits_of_float sample)))
    samples;
  Bytes.unsafe_to_string raw

let of_raw channels raw =
  let length = String.length raw / (8 * channels) in
  Signal.make channels length (fun channel index ->
      Int64.float_of_bits
        (String.get_int64_le raw (8 * ((index * channels) + channel))))

let decode ?(suffix = ".ogg") ?(options = "") ~channels data =
  with_files [suffix; ".raw"] (function
    | [encoded; raw] ->
        write_file encoded data;
        run
          (Printf.sprintf "%s %s -i %s -map 0:a:0 -c:a pcm_f64le -f f64le %s"
             ffmpeg options encoded raw);
        of_raw channels (read_file raw)
    | _ -> assert false)

let encode ?(suffix = ".ogg") ~rate ~options samples =
  with_files [".raw"; suffix] (function
    | [raw; encoded] ->
        write_file raw (to_raw samples);
        run
          (Printf.sprintf "%s -f f64le -ar %d -ac %d -i %s %s %s" ffmpeg rate
             (Array.length samples) raw options encoded);
        read_file encoded
    | _ -> assert false)

let output command =
  let channel = Unix.open_process_in command in
  let text = In_channel.input_all channel in
  match Unix.close_process_in channel with
    | Unix.WEXITED 0 -> text
    | _ -> Check.fail "command failed: %s" command

let probe data ~suffix arguments =
  with_files [suffix] (function
    | [file] ->
        write_file file data;
        output (Printf.sprintf "ffprobe -loglevel quiet %s %s" arguments file)
    | _ -> assert false)

let sox_length data =
  with_files [".ogg"; ".raw"] (function
    | [encoded; raw] ->
        write_file encoded data;
        run
          (Printf.sprintf "sox -V1 -t ogg %s -t raw -e float -b 64 %s" encoded
             raw);
        String.length (read_file raw) / 8
    | _ -> assert false)

(** Samples per channel. libvorbisfile counts short Vorbis files right, and
    ffmpeg does not. *)
let length ~codec ~channels data =
  match codec with
    | "vorbis" -> sox_length data / channels
    | "native" -> Signal.length (decode ~suffix:".flac" ~channels data)
    | _ -> Signal.length (decode ~channels data)
