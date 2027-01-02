include Contract

exception Not_seekable = Input.Not_seekable

type seekable = Input.seekable = { seek : int -> unit; length : unit -> int }

type input = Input.t = {
  read : bytes -> int -> int -> int;
  seekable : seekable option;
}

let writable_comments = Comments.writable

module Writer = Writer
module Reader = Reader

module Codec = struct
  module Chunks = Chunks
  module Comments = Comments
  module Contract = Contract
  module Decoder = Decoder
  module Page = Page
  module Pager = Pager
end
