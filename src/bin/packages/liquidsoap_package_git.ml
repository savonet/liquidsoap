(* The location is a URL, given to git as it is. *)
let () = Git_package.run ~protocol:"git" ~url:Result.ok
