(*
 * Copyright 2003-2010 Savonet team
 *
 * This file is part of Ocaml-shine.
 *
 * Ocaml-shine is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * Ocaml-shine is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with Ocaml-shine; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
 *)

(** OCaml bindings for the libshine. *)

type t

(** [quality]: [None] for the library's default, else from [0] (no
    psychoacoustic model) to {!max_quality}. *)
type parameters = {
  samplerate : int;
  channels : int;
  bitrate : int;
  quality : int option;
}

exception Invalid_buffer_size

(** Raised when samplerate and/or bitrate * is invalid. *)
exception Invalid_configuration

exception Invalid_channels

(** The highest quality the library offers: [0] with shine 3.x, which has no
    psychoacoustic model. *)
val max_quality : int

(** Raises [Invalid_configuration] on a quality above {!max_quality}. *)
val create : parameters -> t

val samples_per_pass : t -> int

(** Encoded data is whole frames: one per pass at quality [0], none or several
    above it, frames being held in the bit reservoir. *)
val encode_buffer : t -> float array array -> string

val encode_s16le : t -> string -> int -> string

(** Samples the stream lags the input by, before any decoder delay. *)
val encoder_delay : t -> int

(** Whether {!flush} drains the encoder (shine 4.0). Otherwise (shine 3.x) it
    returns only the bits still held, not the encoder's last [encoder_delay]
    samples. *)
val flush_drains : bool

(** With {!flush_drains}, silence follows the input until every sample has left
    the encoder and a decoder's synthesis filter. *)
val flush : t -> string

(** A LAME-format Info frame, [None] with shine 3.x. [samples] is the input
    length per channel, or [0] for every sample passed. Write it before the
    first frame, then over it after {!flush}: both are the same size. *)
val info_frame : samples:int -> t -> string option
