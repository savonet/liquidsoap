include Contract

exception Not_seekable = Input.Not_seekable

type seekable = Input.seekable = { seek : int -> unit; length : unit -> int }

type input = Input.t = {
  read : bytes -> int -> int -> int;
  seekable : seekable option;
}

type config = Codec.config = {
  channels : int;
  sample_rate : int;
  bits_per_sample : int;
  compression : int;
}

type picture = Codec.picture = { mime_type : string; data : string }

let default ~channels ~sample_rate =
  { channels; sample_rate; bits_per_sample = 16; compression = 5 }

let writable_comments = Comments.writable
let writable_picture = Codec.writable_picture

module Encoder = Encoder
module Decoder = Decoder

module Internal = struct
  module Codec = Codec
  module Frame = Frame
  module Metadata = Metadata
end
