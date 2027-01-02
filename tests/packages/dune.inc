(rule
 (target custom_protocol.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:custom_protocol.sh}))))

(rule
 (aliases test_packages_custom_protocol citest)
 (package liquidsoap)
 (action
  (diff expected/custom_protocol.expected custom_protocol.actual)))

(rule
 (target file_protocol.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:file_protocol.sh}))))

(rule
 (aliases test_packages_file_protocol citest)
 (package liquidsoap)
 (action
  (diff expected/file_protocol.expected file_protocol.actual)))

(rule
 (target git_auto_install_variable.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:git_auto_install_variable.sh}))))

(rule
 (aliases test_packages_git_auto_install_variable citest)
 (package liquidsoap)
 (action
  (diff
   expected/git_auto_install_variable.expected
   git_auto_install_variable.actual)))

(rule
 (target git_install.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:git_install.sh}))))

(rule
 (aliases test_packages_git_install citest)
 (package liquidsoap)
 (action
  (diff expected/git_install.expected git_install.actual)))

(rule
 (target nested.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:nested.sh}))))

(rule
 (aliases test_packages_nested citest)
 (package liquidsoap)
 (action
  (diff expected/nested.expected nested.actual)))

(rule
 (target refusals.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-file}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:refusals.sh}))))

(rule
 (aliases test_packages_refusals citest)
 (package liquidsoap)
 (action
  (diff expected/refusals.expected refusals.actual)))
