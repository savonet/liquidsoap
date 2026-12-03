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

(** Terms and values in the Liquidsoap language. *)

include Runtime_term

type encoder = t Runtime_term.encoder
type encoder_params = t Runtime_term.encoder_params
type parsed_pos = Lexing.position * Lexing.position

(** An internal error. Those should not happen in theory... *)
exception Internal_error of (Pos.t list * string)

(** A parsing error. *)
exception Parse_error of (parsed_pos * string)

(** Unsupported encoder *)
exception Unsupported_encoder of (Pos.t option * string)

let () =
  Printexc.register_printer (function
    | Internal_error (pos, e) ->
        Some
          (Printf.sprintf "Lang_values.Internal_error %s: %s"
             (Pos.List.to_string pos) e)
    | Parse_error (pos, e) ->
        Some
          (Printf.sprintf "Term.Parse_error %s: %s"
             Pos.(to_string (of_lexing_pos pos))
             e)
    | Unsupported_encoder (pos, e) ->
        Some
          (Printf.sprintf "Lang_values.Unsupported_encoder at %s: %s"
             (Pos.Option.to_string pos) e)
    | _ -> None)

let conf_debug = ref false
let conf_debug_errors = ref false

(** Are we in debugging mode? *)
let debug =
  Lazy.Mutexed.from_fun (fun () ->
      try
        ignore (Sys.getenv "LIQUIDSOAP_DEBUG_LANG");
        true
      with Not_found -> !conf_debug)

(* We want to keep this a reference and not a dtools and not something more
   complicated (e.g. dtools) in order not to impact performances. *)
let profile = ref false

let ref_t ?pos t =
  Type.make ?pos
    (* The type has to be invariant because we don't want the sup mechanism to be used here, see #2806. *)
    (Type.Constr { Type.constructor = "ref"; params = [(`Invariant, t)] })

(** {2 Terms} *)

module Custom = Term_custom

let unit = `Tuple []

(* Only used for printing very simple functions. *)
let rec is_ground x =
  match x.term with
    | `List l | `Tuple l -> List.for_all is_ground l
    | `Null | `Int _ | `Float _ | `String _ | `Bool _ -> true
    | _ -> false

let string_of_pat = function
  | `PVar l -> String.concat "." l
  | `PTuple l -> "(" ^ String.concat ", " l ^ ")"

(* A plain variable binding is written `x = ...`, anything else needs `let`. *)
let prefix_of_pat = function `PVar [_] -> "" | _ -> "let "

let indent s =
  String.concat "\n"
    (List.map
       (fun l -> if l = "" then l else "  " ^ l)
       (String.split_on_char '\n' s))

(** String representation of terms, (almost) assuming they are in normal form.
*)

let rec to_string (v : t) =
  let to_base_string (v : t) =
    match v.term with
      | `Cache_env _ -> "<cache_env>"
      | `Custom c -> Custom.to_string c
      | `Int i ->
          if has_flag v Flags.octal_int then Printf.sprintf "0o%o" i
          else if has_flag v Flags.hex_int then Printf.sprintf "0x%x" i
          else string_of_int i
      | `Float f -> Utils_base.string_of_float f
      | `Bool b -> string_of_bool b
      | `String s -> Lang_string.quote_string s
      | `Encoder e ->
          let rec aux (e, p) =
            let p =
              p
              |> List.map (function
                | `Anonymous s -> s
                | `Encoder e -> aux e
                | `Labelled (l, v) -> l ^ "=" ^ to_string v)
              |> String.concat ", "
            in
            "%" ^ e ^ "(" ^ p ^ ")"
          in
          aux e
      | `List l -> "[" ^ String.concat ", " (List.map to_string l) ^ "]"
      | `Tuple l -> "(" ^ String.concat ", " (List.map to_string l) ^ ")"
      | `Null -> "null"
      | `Hide (tm, l) ->
          "{"
          ^ String.concat ", " (List.map (Printf.sprintf "%s = _") l)
          ^ ", ..." ^ to_string tm ^ "}"
      | `Cast { cast; typ } ->
          "(" ^ to_string cast ^ " : " ^ Type.to_string typ ^ ")"
      | `Typeof { holes = _; body } -> to_string body
      | `Invoke { invoked = e; meth = l; invoke_default } -> (
          match invoke_default with
            | None -> to_string e ^ "." ^ l
            | Some v -> "(" ^ to_string e ^ "." ^ l ^ " ?? " ^ to_string v ^ ")"
          )
      | `Open (m, e) -> "open " ^ to_string m ^ "\n" ^ to_string e
      | `Fun { name = None; arguments = []; body = v } when is_ground v ->
          "{" ^ to_string v ^ "}"
      | `Fun { name; arguments; body } -> (
          let arguments =
            List.map
              (fun { label; as_variable; default } ->
                let name =
                  match (label, as_variable) with
                    | "", None -> "_"
                    | "", Some v -> v
                    | l, None -> "~" ^ l
                    | l, Some v -> "~" ^ l ^ "=" ^ v
                in
                match default with
                  | None -> name
                  | Some d -> name ^ "=" ^ to_string d)
              arguments
          in
          let arguments = String.concat ", " arguments in
          (* A named function is a `def rec`: that is the only way a function
             gets a name. *)
            match name with
            | None -> Printf.sprintf "fun (%s) -> %s" arguments (to_string body)
            | Some name ->
                Printf.sprintf "def rec %s(%s) =\n%s\nend" name arguments
                  (indent (to_string body)))
      | `Var s -> s
      | `App (hd, tl) ->
          let tl =
            List.map
              (fun (lbl, v) ->
                (if lbl = "" then "" else lbl ^ "=") ^ to_string v)
              tl
          in
          to_string hd ^ "(" ^ String.concat ", " tl ^ ")"
      (* A recursive function already prints as `def rec f(..) = .. end`, which
         names it: no need for the enclosing `f = ..`. *)
      | `Let
          {
            pat = `PVar [name];
            def = { term = `Fun { name = Some n } } as def;
            body;
          }
        when n = name ->
          to_string def ^ "\n" ^ to_string body
      | `Let { pat; def; replace; body } ->
          (* Bindings are statements in liquidsoap, not expressions: print the
             definition and then the rest of the program under it. *)
          Printf.sprintf "%s%s = %s\n%s"
            (if replace then "let replaces " else prefix_of_pat pat)
            (string_of_pat pat) (to_string def) (to_string body)
      | `Seq (e, e') -> to_string e ^ "\n" ^ to_string e'
  in
  let term = to_base_string v in
  if Methods.is_empty v.methods then term
  else (
    let methods = Methods.bindings v.methods in
    (if v.term = `Tuple [] then "" else term ^ ".")
    ^ "{"
    ^ String.concat ", "
        (List.map (fun (l, meth_term) -> l ^ "=" ^ to_string meth_term) methods)
    ^ "}")

let make ?pos ?t ?(flags = Flags.empty) ?(methods = Methods.empty) e =
  let t = match t with Some t -> t | None -> Type.var ?pos () in
  { t; term = e; methods; flags }

let bound_vars_pat = function
  | `PVar [] -> assert false
  | `PVar [x] -> Vars.singleton x
  | `PVar _ -> Vars.empty
  | `PTuple l -> Vars.of_list l

let rec merge_usage a b =
  match (a, b) with
    | Whole, _ | _, Whole -> Whole
    | Methods a, Methods b -> Methods (union_uses a b)

and union_uses a b = Uses.union (fun _ a b -> Some (merge_usage a b)) a b

let remove_uses vars uses = Uses.filter (fun x _ -> not (Vars.mem x vars)) uses

let rec path_usage = function
  | [] -> Whole
  | meth :: path -> Methods (Uses.singleton meth (path_usage path))

let rec free_term_uses tm =
  let root_uses = function
    | `Cache_env _ | `Int _ | `Float _ | `String _ | `Bool _ | `Custom _ ->
        Uses.empty
    | `Var x -> Uses.singleton x Whole
    | `Tuple l -> union_list l
    | `Null -> Uses.empty
    | `Encoder e ->
        let rec enc (_, p) =
          List.fold_left
            (fun v t ->
              match t with
                | `Anonymous _ -> v
                | `Labelled (_, t) -> union_uses v (free_uses t)
                | `Encoder e -> union_uses v (enc e))
            Uses.empty p
        in
        enc e
    | `Cast { cast = e } -> free_uses e
    | `Typeof { holes; body } -> union_list (body :: List.map snd holes)
    | `Seq (a, b) | `Open (a, b) -> union_uses (free_uses a) (free_uses b)
    | `Hide (tm, l) ->
        free_uses
          {
            tm with
            methods = Methods.filter (fun n _ -> not (List.mem n l)) tm.methods;
          }
    | `Invoke { invoked; invoke_default; meth } ->
        union_uses (invoked_uses invoked [meth]) (default_uses invoke_default)
    | `List l -> union_list l
    | `App (hd, l) -> union_list (hd :: List.map snd l)
    | `Fun p -> free_fun_vars p
    | `Let { pat; replace; def; body } ->
        (* Both rebuild the bound variable from its current, whole, value. *)
        let rebuilt =
          match pat with
            | `PVar [x] when replace -> Uses.singleton x Whole
            | `PTuple l when replace ->
                List.fold_left
                  (fun uses x -> Uses.add x Whole uses)
                  Uses.empty l
            | `PVar (x :: _ :: _) -> Uses.singleton x Whole
            | _ -> Uses.empty
        in
        union_list_uses
          [
            rebuilt;
            free_uses def;
            remove_uses (bound_vars_pat pat) (free_uses body);
          ]
  in
  Methods.fold
    (fun _ meth_term uses -> union_uses uses (free_uses meth_term))
    tm.methods (root_uses tm.term)

(* A chain of method invocations on a variable only uses the invoked path. *)
and invoked_uses tm path =
  match tm with
    | { term = `Var x; methods } when Methods.is_empty methods ->
        Uses.singleton x (path_usage path)
    | { term = `Invoke { invoked; invoke_default; meth }; methods }
      when Methods.is_empty methods ->
        union_uses
          (invoked_uses invoked (meth :: path))
          (default_uses invoke_default)
    | tm -> free_uses tm

and default_uses = function None -> Uses.empty | Some d -> free_uses d
and union_list l = union_list_uses (List.map free_uses l)
and union_list_uses l = List.fold_left union_uses Uses.empty l

and free_fun_vars = function
  | { free_vars = Some fv } -> fv
  | { arguments; body } as p ->
      let bound =
        List.map
          (fun { label; as_variable } ->
            Option.value ~default:label as_variable)
          arguments
      in
      let defaults =
        union_list_uses
          (List.map (fun { default } -> default_uses default) arguments)
      in
      let fv = union_uses defaults (free_uses ~bound body) in
      p.free_vars <- Some fv;
      fv

and free_uses ?(bound = []) body =
  remove_uses (Vars.of_list bound) (free_term_uses body)

let free_vars ?bound body =
  Uses.fold (fun x _ vars -> Vars.add x vars) (free_uses ?bound body) Vars.empty

(** Values which can be ignored (and will thus not raise a warning if ignored).
*)
let can_ignore t =
  match (Type.demeth t).Type.descr with
    | Type.Tuple [] | Type.Var _ -> true
    | _ -> false

(** {1 Basic checks and errors} *)

(** Trying to use an unbound variable. *)
exception Unbound of Pos.Option.t * string

(** Silently discarding a meaningful value. *)
exception Ignored of t

(** [No_label (f,lbl,first,x)] indicates that the parameter [x] could not be
    passed to the function [f] because the latter has no label [lbl]. The
    [first] information tells whether [lbl=x] is the first parameter with label
    [lbl] in the considered application, which makes the message a bit more
    helpful. *)
exception No_label of t * string * bool * t

(** A function defines multiple arguments with the same label. *)
exception Duplicate_label of Pos.Option.t * string

(** Some mandatory arguments with given label and typed were not passed to the
    function during an application. *)
exception Missing_arguments of Pos.Option.t * (string * Type.t) list

(** Check that all let-bound variables are used. No check is performed for
    variable arguments. This cannot be done at parse-time (as for the
    computation of the free variables of functions) because we need types, as
    well as the ability to distinguish toplevel and inner let-in terms. *)
let rec encoder_children (_, params) =
  List.concat_map
    (function
      | `Anonymous _ -> []
      | `Labelled (_, tm) -> [tm]
      | `Encoder encoder -> encoder_children encoder)
    params

let children tm =
  let ast_children =
    match tm.term with
      | `Custom _ | `Null | `Var _ | `Int _ | `Float _ | `String _ | `Bool _
      | `Cache_env _ ->
          []
      | `Tuple l | `List l -> l
      | `Cast { cast } -> [cast]
      | `Typeof { holes; body } -> List.map snd holes @ [body]
      | `Open (a, b) | `Seq (a, b) -> [a; b]
      | `Let { def; body } -> [def; body]
      | `App (f, args) -> f :: List.map snd args
      | `Invoke { invoked; invoke_default } ->
          invoked :: Option.to_list invoke_default
      | `Hide (tm, _) -> [tm]
      | `Encoder encoder -> encoder_children encoder
      | `Fun { arguments; body } ->
          List.filter_map (fun { default } -> default) arguments @ [body]
  in
  ast_children @ List.map snd (Methods.bindings tm.methods)

let rec map_encoder_children f (lbl, params) =
  ( lbl,
    List.map
      (function
        | `Anonymous s -> `Anonymous s
        | `Labelled (l, tm) -> `Labelled (l, f tm)
        | `Encoder encoder -> `Encoder (map_encoder_children f encoder))
      params )

let map_children f tm =
  let term =
    match tm.term with
      | ( `Custom _ | `Null | `Var _ | `Int _ | `Float _ | `String _ | `Bool _
        | `Cache_env _ ) as term ->
          term
      | `Tuple l -> `Tuple (List.map f l)
      | `List l -> `List (List.map f l)
      | `Cast c -> `Cast { c with cast = f c.cast }
      | `Typeof { holes; body } ->
          let holes = List.map (fun (hole, tm) -> (hole, f tm)) holes in
          `Typeof { holes; body = f body }
      | `Open (a, b) -> `Open (f a, f b)
      | `Seq (a, b) -> `Seq (f a, f b)
      | `Let l -> `Let { l with def = f l.def; body = f l.body }
      | `App (fn, args) ->
          `App (f fn, List.map (fun (lbl, arg) -> (lbl, f arg)) args)
      | `Invoke i ->
          `Invoke
            {
              i with
              invoked = f i.invoked;
              invoke_default = Option.map f i.invoke_default;
            }
      | `Hide (t, l) -> `Hide (f t, l)
      | `Encoder encoder -> `Encoder (map_encoder_children f encoder)
      | `Fun fn ->
          `Fun
            {
              fn with
              arguments =
                List.map
                  (fun arg -> { arg with default = Option.map f arg.default })
                  fn.arguments;
              body = f fn.body;
            }
  in
  { tm with term; methods = Methods.map f tm.methods }

exception Unused_variable of (string * Pos.t)
exception Deprecated of (string * Pos.t)
exception Repeated_encoder_parameter of (string * Pos.Option.t)

let check_unused ~throw ~lib tm =
  let rec check ?(toplevel = false) v tm =
    let v =
      Methods.fold (fun _ meth_term e -> check e meth_term) tm.methods v
    in
    match tm.term with
      | `Var s -> Vars.remove s v
      | `Cache_env _ | `Int _ | `Float _ | `String _ | `Bool _ -> v
      | `Custom _ -> v
      | `Tuple l -> List.fold_left (fun a -> check a) v l
      | `Null -> v
      | `Hide (tm, l) ->
          check v
            {
              tm with
              methods =
                Methods.filter (fun n _ -> not (List.mem n l)) tm.methods;
            }
      | `Cast { cast = e } -> check v e
      | `Typeof { holes; body } ->
          check ~toplevel
            (List.fold_left (fun v (_, tm) -> check v tm) v holes)
            body
      | `Invoke { invoked = e; invoke_default } -> (
          let v = check v e in
          match invoke_default with Some d -> check v d | None -> v)
      | `Open (a, b) -> check (check v a) b
      | `Seq (a, b) -> check ~toplevel (check v a) b
      | `List l -> List.fold_left (fun x y -> check x y) v l
      | `Encoder e ->
          let rec enc v (_, p) =
            List.fold_left
              (fun v t ->
                match t with
                  | `Anonymous _ -> v
                  | `Labelled (_, t) -> check v t
                  | `Encoder e -> enc v e)
              v p
          in
          enc v e
      | `App (hd, l) ->
          let v = check v hd in
          List.fold_left (fun v (_, t) -> check v t) v l
      | `Fun { arguments; body } ->
          let v =
            List.fold_left
              (fun v -> function { default = Some d } -> check v d | _ -> v)
              v arguments
          in
          let bound =
            List.fold_left
              (fun v { label; as_variable } ->
                Vars.add (Option.value ~default:label as_variable) v)
              Vars.empty arguments
          in
          let masked = Vars.inter v bound in
          let v = Vars.union v bound in
          let v = check v body in
          Vars.iter
            (fun x ->
              if Vars.mem x v && x <> "_" then (
                let bt = Printexc.get_callstack 0 in
                throw ~bt (Unused_variable (x, Option.get tm.t.Type.pos))))
            bound;
          (* Restore masked variables. The masking variables have been used but
             it does not count for the ones they masked. Bound variables have
             been handled above. *)
          Vars.union masked (Vars.diff v bound)
      | `Let { pat; def; body; _ } ->
          let v = check v def in
          let bvpat = bound_vars_pat pat in
          let mask = Vars.inter v bvpat in
          let v = Vars.union v bvpat in
          let v = check ~toplevel v body in
          if
            (* Do not check for anything at toplevel in libraries *)
            not (toplevel && lib)
          then
            Vars.iter
              (fun s ->
                (* Do we have an unused definition? *)
                if Vars.mem s v then
                  (* There are exceptions: unit and functions when
                     at toplevel (sort of a lib situation...) *)
                  if
                    s <> "_"
                    && not (can_ignore def.t || (toplevel && Type.is_fun def.t))
                  then (
                    let bt = Printexc.get_callstack 0 in
                    throw ~bt (Unused_variable (s, Option.get tm.t.Type.pos))))
              bvpat;
          Vars.union v mask
  in
  (* Unused free variables may remain *)
  ignore (check ~toplevel:true Vars.empty tm)

(* Custom types. *)

module type Custom = sig
  type content

  val t : Type.t
  val to_custom : content -> Custom.t
  val of_custom : Custom.t -> content
  val is_custom : Custom.t -> bool
  val to_term : content -> t
  val of_term : t -> content
end

module type CustomDef = sig
  type content

  val name : string
  val to_string : content -> string
  val to_json : pos:Pos.t list -> content -> Json.t
  val compare : content -> content -> int
end

module MkCustom (Def : CustomDef) = struct
  module T = Type.Custom.Make (struct
    type content = unit

    let name = Def.name
    let copy_with _ _ = ()
    let occur_check _ _ = ()
    let filter_vars _ l _ = l
    let subtype _ c c' = assert (c = c')

    let sup _ c c' =
      assert (c = c');
      c

    let repr _ _ _ = `Constr (name, [])

    (* Nothing to carry, so nothing to lose in a dump. *)
    let serialize _ = ""
    let parse _ = Some ()
  end)

  let descr = Type.Custom (T.handler ())
  let t = Type.make descr
  let () = Type.register_type Def.name (fun () -> Type.make descr)

  include Custom.Make (struct
    include Def

    let t = t
  end)

  let of_term t =
    match t.term with `Custom c -> of_custom c | _ -> assert false

  let to_term c =
    {
      t = Type.make descr;
      term = `Custom (to_custom c);
      methods = Methods.empty;
      flags = Flags.empty;
    }
end

(** Create a new value. *)
let make ?pos ?t ?flags ?methods e =
  let term = make ?pos ?t ?flags ?methods e in
  let t = match t with Some t -> t | None -> Type.var ?pos () in
  if Lazy.Mutexed.force debug then
    Printf.eprintf "%s (%s): assigned type var %s\n"
      (Pos.Option.to_string t.Type.pos)
      (try to_string term with _ -> "<?>")
      (Repr.string_of_type t);
  term

let rec fresh ~handler { t; term; methods; flags } =
  let term =
    match term with
      | `Cache_env _ | `Int _ | `String _ | `Float _ | `Bool _ | `Custom _ ->
          term
      | `Tuple l -> `Tuple (List.map (fresh ~handler) l)
      | `Null -> `Null
      | `Open (t, t') -> `Open (fresh ~handler t, fresh ~handler t')
      | `Var s -> `Var s
      | `Seq (t, t') -> `Seq (fresh ~handler t, fresh ~handler t')
      | `Let { doc; replace; pat; gen; def; body } ->
          `Let
            {
              doc;
              replace;
              pat;
              gen = List.map (Type.Fresh.make_var handler) gen;
              def = fresh ~handler def;
              body = fresh ~handler body;
            }
      | `List l -> `List (List.map (fresh ~handler) l)
      | `Cast { cast = t; typ } ->
          `Cast { cast = fresh ~handler t; typ = Type.Fresh.make handler typ }
      | `Typeof { holes; body } ->
          let holes =
            List.map
              (fun (hole, tm) ->
                (Type.Fresh.make handler hole, fresh ~handler tm))
              holes
          in
          `Typeof { holes; body = fresh ~handler body }
      | `App (t, l) ->
          `App
            ( fresh ~handler t,
              List.map (fun (lbl, t) -> (lbl, fresh ~handler t)) l )
      | `Hide (tm, l) -> `Hide (fresh ~handler tm, l)
      | `Invoke { invoked; invoke_default; meth } ->
          `Invoke
            {
              invoked = fresh ~handler invoked;
              invoke_default = Option.map (fresh ~handler) invoke_default;
              meth;
            }
      | `Encoder encoder ->
          let rec map_encoder (lbl, params) =
            ( lbl,
              List.map
                (function
                  | `Anonymous s -> `Anonymous s
                  | `Encoder enc -> `Encoder (map_encoder enc)
                  | `Labelled (lbl, t) -> `Labelled (lbl, fresh ~handler t))
                params )
          in
          `Encoder (map_encoder encoder)
      | `Fun { free_vars; name; arguments; body } ->
          `Fun
            {
              free_vars;
              name;
              arguments =
                List.map
                  (fun { label; as_variable; default; typ; pos } ->
                    {
                      label;
                      as_variable;
                      default = Option.map (fresh ~handler) default;
                      typ = Type.Fresh.make handler typ;
                      pos;
                    })
                  arguments;
              body = fresh ~handler body;
            }
  in
  {
    t = Type.Fresh.make handler t;
    term;
    methods = Methods.map (fresh ~handler) methods;
    flags;
  }
