(*****************************************************************************

  Liquidsoap, a programmable stream generator.
  Copyright 2003-2026 Savonet team

  This program is free software; you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation; either version 2 of the License, or
  (at your option) any later version.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details, fully stated in the COPYING
  file at the root of the liquidsoap distribution.

  You should have received a copy of the GNU General Public License
  along with this program; if not, write to the Free Software
  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301  USA

 *****************************************************************************)

let source = Muxer.source

(* The source is the first unlabeled argument. The call environment also holds
   entries the method does not take, such as the call position. *)
let split_source_arg ~labels p =
  let rec split = function
    | ("", source) :: args -> (Lang.to_source source, args)
    | arg :: args ->
        let source, args = split args in
        (source, arg :: args)
    | [] -> assert false
  in
  let source, args = split p in
  (source, List.filter (fun (label, _) -> List.mem label labels) args)

(* Optional method arguments are not supported: the proto would need their
   default values. *)
let add_operator_of_method
    ({ Lang_source.name; scheme; descr; value; _ } : Lang_source.source_meth) =
  let _, method_t = scheme (Lang.univ_t ()) in
  let shape =
    match (Type.deref method_t).Type.descr with
      | Type.Arrow (args, return_t) ->
          let args =
            List.map
              (fun (optional, label, typ) ->
                assert (not optional);
                (label, typ, None, None))
              args
          in
          `Function (args, return_t)
      | _ -> `Value method_t
  in
  let args, return_t =
    match shape with
      | `Function (args, return_t) -> (args, return_t)
      | `Value typ -> ([], typ)
  in
  Lang.add_builtin ~base:source name ~category:(`Source `Liquidsoap) ~descr
    (("", Lang.source_t (Lang.univ_t ()), None, None) :: args)
    return_t
    (fun p ->
      let s, args =
        split_source_arg
          ~labels:(List.map (fun (label, _, _, _) -> label) args)
          p
      in
      match shape with
        | `Function _ -> Lang.apply (value s) args
        | `Value _ -> value s)
  |> ignore

let () =
  List.iter
    (fun ((meth : Lang_source.source_meth), _) ->
      if meth.export_as_operator then add_operator_of_method meth)
    Lang_source.non_composition_source_methods

let _ =
  let univ = Lang.univ_t () in
  Lang.add_builtin ~base:source "methods" ~category:(`Source `Liquidsoap)
    ~descr:"Returns the given source decorated with all its methods."
    [("", Lang.source_t ~methods:false univ, None, None)]
    (Lang.source_t ~methods:true univ)
    (fun p -> List.assoc "" p)

let _ =
  let univ = Lang.univ_t () in
  Lang.add_builtin ~base:source "effective" ~category:(`Source `Liquidsoap)
    ~descr:
      "Returns the effective source for the given source that is the source \
       effectively being animated during the current streaming cycle. For \
       instance, this return the currently active source in a `switch` and \
       etc. The operator is recursive so it is applied through the whole \
       streaming graph until it finds a leaf source."
    [("", Lang.source_t ~methods:false univ, None, None)]
    (Lang.source_t ~methods:false univ)
    (fun p -> Lang.source (Lang.to_source (List.assoc "" p))#effective_source)

let _ =
  Lang.add_builtin ~base:source "set_id" ~category:(`Source `Liquidsoap)
    ~descr:"Set the id of an operator."
    [
      ("", Lang.source_t (Lang.univ_t ()), None, None);
      ("", Lang.string_t, None, None);
    ]
    Lang.unit_t
    (fun p ->
      let s = Lang.assoc "" 1 p |> Lang.to_source in
      let n = Lang.assoc "" 2 p |> Lang.to_string in
      s#set_id n;
      Lang.unit)

let _ =
  let univ = Lang.univ_t () in
  Lang.add_builtin ~base:source "collect_callback_releases"
    ~category:(`Source `Liquidsoap)
    [
      ("", Lang.list_t (Lang.abstract_source_t ()), None, None);
      ("", Lang.fun_t [] univ, None, None);
    ]
    (Lang.record_t [("release", Lang.fun_t [] Lang.unit_t); ("result", univ)])
    ~descr:
      "Run the given function, collecting the callbacks it registers on any of \
       the given sources into a single `release`. Use this when calling a \
       function more than once with the same sources: the callbacks it \
       registers on them live as long as those sources do, so they pile up \
       unless they are released."
    (fun p ->
      let sources =
        List.map Lang.to_source (Lang.to_list (Lang.assoc "" 1 p))
      in
      let fn = Lang.assoc "" 2 p in
      let { Lang_source.release; result } =
        Lang_source.collect_callback_releases sources (fun () ->
            Lang.apply fn [])
      in
      Lang.record
        [
          ( "release",
            Lang.val_fun [] (fun _ ->
                release ();
                Lang.unit) );
          ("result", result);
        ])

let _ =
  Lang.add_builtin ~base:source "on_shutdown" ~category:(`Source `Liquidsoap)
    [
      ("", Lang.source_t (Lang.univ_t ()), None, None);
      ("", Lang.fun_t [] Lang.unit_t, None, None);
    ]
    Lang.unit_t
    ~descr:
      "Register a function to be called when source is not used anymore by \
       another source."
    (fun p ->
      let s = Lang.to_source (Lang.assoc "" 1 p) in
      let f = Lang.assoc "" 2 p in
      let wrap_f () = ignore (Lang.apply f []) in
      s#on_sleep wrap_f;
      Lang.unit)

let _ =
  Lang.add_builtin ~base:source "content" ~category:(`Source `Liquidsoap)
    ~descr:
      "Return the content type of the source as an associative list mapping \
       frame field names (e.g. `\"audio\"`, `\"video\"`) to their content \
       format. Use `format.description` to introspect a format value."
    [("", Lang.source_t (Lang.univ_t ()), None, None)]
    (Lang.list_t (Lang.product_t Lang.string_t Content.Format_val.t))
    (fun p ->
      let s = Lang.to_source (List.assoc "" p) in
      let entries =
        Frame.Fields.fold
          (fun field fmt acc ->
            let field_name = Frame.Fields.string_of_field field in
            Lang.product (Lang.string field_name)
              (Content.Format_val.to_value fmt)
            :: acc)
          s#content_type []
      in
      Lang.list (List.rev entries))
