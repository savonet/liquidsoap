(rule
 (target add_failure.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:add_failure.sh}))))

(rule
 (aliases test_packages_add_failure citest)
 (package liquidsoap)
 (action
  (diff expected/add_failure.expected add_failure.actual)))

(rule
 (target checksum.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:checksum.sh}))))

(rule
 (aliases test_packages_checksum citest)
 (package liquidsoap)
 (action
  (diff expected/checksum.expected checksum.actual)))

(rule
 (target custom_protocol.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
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
 (target env_file.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:env_file.sh}))))

(rule
 (aliases test_packages_env_file citest)
 (package liquidsoap)
 (action
  (diff expected/env_file.expected env_file.actual)))

(rule
 (target env_file_help.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:env_file_help.sh}))))

(rule
 (aliases test_packages_env_file_help citest)
 (package liquidsoap)
 (action
  (diff expected/env_file_help.expected env_file_help.actual)))

(rule
 (target export.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:export.sh}))))

(rule
 (aliases test_packages_export citest)
 (package liquidsoap)
 (action
  (diff expected/export.expected export.actual)))

(rule
 (target file_protocol.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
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
  %{bin:liquidsoap-package-github}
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
 (target git_default_hash.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:git_default_hash.sh}))))

(rule
 (aliases test_packages_git_default_hash citest)
 (package liquidsoap)
 (action
  (diff expected/git_default_hash.expected git_default_hash.actual)))

(rule
 (target git_install.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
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
 (target git_revisions.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:git_revisions.sh}))))

(rule
 (aliases test_packages_git_revisions citest)
 (package liquidsoap)
 (action
  (diff expected/git_revisions.expected git_revisions.actual)))

(rule
 (target git_subdirectory.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:git_subdirectory.sh}))))

(rule
 (aliases test_packages_git_subdirectory citest)
 (package liquidsoap)
 (action
  (diff expected/git_subdirectory.expected git_subdirectory.actual)))

(rule
 (target github_protocol.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:github_protocol.sh}))))

(rule
 (aliases test_packages_github_protocol citest)
 (package liquidsoap)
 (action
  (diff expected/github_protocol.expected github_protocol.actual)))

(rule
 (target linked_files.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:linked_files.sh}))))

(rule
 (aliases test_packages_linked_files citest)
 (package liquidsoap)
 (action
  (diff expected/linked_files.expected linked_files.actual)))

(rule
 (target loop.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:loop.sh}))))

(rule
 (aliases test_packages_loop citest)
 (package liquidsoap)
 (action
  (diff expected/loop.expected loop.actual)))

(rule
 (target module.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:module.sh}))))

(rule
 (aliases test_packages_module citest)
 (package liquidsoap)
 (action
  (diff expected/module.expected module.actual)))

(rule
 (target names.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:names.sh}))))

(rule
 (aliases test_packages_names citest)
 (package liquidsoap)
 (action
  (diff expected/names.expected names.actual)))

(rule
 (target nested.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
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
 (target owner.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:owner.sh}))))

(rule
 (aliases test_packages_owner citest)
 (package liquidsoap)
 (action
  (diff expected/owner.expected owner.actual)))

(rule
 (target package_info.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:package_info.sh}))))

(rule
 (aliases test_packages_package_info citest)
 (package liquidsoap)
 (action
  (diff expected/package_info.expected package_info.actual)))

(rule
 (target refusals.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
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

(rule
 (target repair.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:repair.sh}))))

(rule
 (aliases test_packages_repair citest)
 (package liquidsoap)
 (action
  (diff expected/repair.expected repair.actual)))

(rule
 (target simultaneous.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:simultaneous.sh}))))

(rule
 (aliases test_packages_simultaneous citest)
 (package liquidsoap)
 (action
  (diff expected/simultaneous.expected simultaneous.actual)))

(rule
 (target stores.actual)
 (deps
  helpers.sh
  %{bin:liquidsoap}
  %{bin:liquidsoap-package-git}
  %{bin:liquidsoap-package-github}
  (package liquidsoap))
 (action
  (with-stdout-to
   %{target}
   (run sh %{dep:stores.sh}))))

(rule
 (aliases test_packages_stores citest)
 (package liquidsoap)
 (action
  (diff expected/stores.expected stores.actual)))
