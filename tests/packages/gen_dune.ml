let () =
  let tests =
    Build_tools.read_files ~location:(Sys.getcwd ()) ""
    |> List.filter (fun f -> Filename.extension f = ".sh" && f <> "helpers.sh")
    |> List.map Filename.remove_extension
    |> List.sort_uniq Stdlib.compare
  in
  List.iter
    (fun test ->
      Printf.printf
        {|
(rule
 (target %s.actual)
 (deps
  helpers.sh
  %%{bin:liquidsoap}
  %%{bin:liquidsoap-package-git}
  %%{bin:liquidsoap-package-github}
  %%{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %%{target}
   (run sh %%{dep:%s.sh}))))

(rule
 (aliases test_packages_%s citest)
 (package liquidsoap)
 (action
  (diff expected/%s.expected %s.actual)))
|}
        test test test test test)
    tests
