(* The location is OWNER/REPOSITORY. *)
let () =
  Git_package.run ~protocol:"github" ~url:(fun location ->
      match String.split_on_char '/' location with
        | [owner; repository] when owner <> "" && repository <> "" ->
            Ok (Printf.sprintf "https://github.com/%s/%s.git" owner repository)
        | _ ->
            Error
              (Printf.sprintf
                 "Invalid repository %S: expected OWNER/REPOSITORY." location))
