(rule
 (alias test_115-1)
 (package liquidsoap)
 (deps
  115-1.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} 115-1 liquidsoap 115-1.liq)))

(rule
 (alias test_115-2)
 (package liquidsoap)
 (deps
  115-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} 115-2 liquidsoap 115-2.liq)))

(rule
 (alias test_3553)
 (package liquidsoap)
 (deps
  3553.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} 3553 liquidsoap 3553.liq)))

(rule
 (alias test_AC5109)
 (package liquidsoap)
 (deps
  AC5109.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} AC5109 liquidsoap AC5109.liq)))

(rule
 (alias test_BUG403)
 (package liquidsoap)
 (deps
  BUG403.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} BUG403 liquidsoap BUG403.liq)))

(rule
 (alias test_GH-action-919422659)
 (package liquidsoap)
 (deps
  GH-action-919422659.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH-action-919422659 liquidsoap GH-action-919422659.liq)))

(rule
 (alias test_GH1129)
 (package liquidsoap)
 (deps
  GH1129.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1129 liquidsoap GH1129.liq)))

(rule
 (alias test_GH1146)
 (package liquidsoap)
 (deps
  GH1146.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1146 liquidsoap GH1146.liq)))

(rule
 (alias test_GH1151)
 (package liquidsoap)
 (deps
  GH1151.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1151 liquidsoap GH1151.liq)))

(rule
 (alias test_GH1159)
 (package liquidsoap)
 (deps
  GH1159.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1159 liquidsoap GH1159.liq)))

(rule
 (alias test_GH1279)
 (package liquidsoap)
 (deps
  GH1279.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1279 liquidsoap GH1279.liq)))

(rule
 (alias test_GH1327)
 (package liquidsoap)
 (deps
  GH1327.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH1327 liquidsoap GH1327.liq)))

(rule
 (alias test_GH2585)
 (package liquidsoap)
 (deps
  GH2585.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2585 liquidsoap GH2585.liq)))

(rule
 (alias test_GH2602)
 (package liquidsoap)
 (deps
  GH2602.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2602 liquidsoap GH2602.liq)))

(rule
 (alias test_GH2756-2)
 (package liquidsoap)
 (deps
  GH2756-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2756-2 liquidsoap GH2756-2.liq)))

(rule
 (alias test_GH2756)
 (package liquidsoap)
 (deps
  GH2756.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2756 liquidsoap GH2756.liq)))

(rule
 (alias test_GH2758)
 (package liquidsoap)
 (deps
  GH2758.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2758 liquidsoap GH2758.liq)))

(rule
 (alias test_GH2842)
 (package liquidsoap)
 (deps
  GH2842.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2842 liquidsoap GH2842.liq)))

(rule
 (alias test_GH2850)
 (package liquidsoap)
 (deps
  GH2850.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2850 liquidsoap GH2850.liq)))

(rule
 (alias test_GH2867)
 (package liquidsoap)
 (deps
  GH2867.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2867 liquidsoap GH2867.liq)))

(rule
 (alias test_GH2871)
 (package liquidsoap)
 (deps
  GH2871.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2871 liquidsoap GH2871.liq)))

(rule
 (alias test_GH2872)
 (package liquidsoap)
 (deps
  GH2872.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2872 liquidsoap GH2872.liq)))

(rule
 (alias test_GH2897)
 (package liquidsoap)
 (deps
  GH2897.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2897 liquidsoap GH2897.liq)))

(rule
 (alias test_GH2902)
 (package liquidsoap)
 (deps
  GH2902.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH2902 liquidsoap GH2902.liq)))

(rule
 (alias test_GH3093)
 (package liquidsoap)
 (deps
  GH3093.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3093 liquidsoap GH3093.liq)))

(rule
 (alias test_GH3132)
 (package liquidsoap)
 (deps
  GH3132.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3132 liquidsoap GH3132.liq)))

(rule
 (alias test_GH3134)
 (package liquidsoap)
 (deps
  GH3134.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3134 liquidsoap GH3134.liq)))

(rule
 (alias test_GH3224)
 (package liquidsoap)
 (deps
  GH3224.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3224 liquidsoap GH3224.liq)))

(rule
 (alias test_GH3239-2)
 (package liquidsoap)
 (deps
  GH3239-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3239-2 liquidsoap GH3239-2.liq)))

(rule
 (alias test_GH3239-bis)
 (package liquidsoap)
 (deps
  GH3239-bis.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3239-bis liquidsoap GH3239-bis.liq)))

(rule
 (alias test_GH3239)
 (package liquidsoap)
 (deps
  GH3239.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3239 liquidsoap GH3239.liq)))

(rule
 (alias test_GH3303)
 (package liquidsoap)
 (deps
  GH3303.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3303 liquidsoap GH3303.liq)))

(rule
 (alias test_GH3316)
 (package liquidsoap)
 (deps
  GH3316.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3316 liquidsoap GH3316.liq)))

(rule
 (alias test_GH3344)
 (package liquidsoap)
 (deps
  GH3344.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3344 liquidsoap GH3344.liq)))

(rule
 (alias test_GH3645)
 (package liquidsoap)
 (deps
  GH3645.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3645 liquidsoap GH3645.liq)))

(rule
 (alias test_GH3675)
 (package liquidsoap)
 (deps
  GH3675.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3675 liquidsoap GH3675.liq)))

(rule
 (alias test_GH3813)
 (package liquidsoap)
 (deps
  GH3813.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3813 liquidsoap GH3813.liq)))

(rule
 (alias test_GH3840)
 (package liquidsoap)
 (deps
  GH3840.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3840 liquidsoap GH3840.liq)))

(rule
 (alias test_GH3881)
 (package liquidsoap)
 (deps
  GH3881.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3881 liquidsoap GH3881.liq)))

(rule
 (alias test_GH3944)
 (package liquidsoap)
 (deps
  GH3944.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3944 liquidsoap GH3944.liq)))

(rule
 (alias test_GH3960)
 (package liquidsoap)
 (deps
  GH3960.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH3960 liquidsoap GH3960.liq)))

(rule
 (alias test_GH4071)
 (package liquidsoap)
 (deps
  GH4071.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4071 liquidsoap GH4071.liq)))

(rule
 (alias test_GH4090)
 (package liquidsoap)
 (deps
  GH4090.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4090 liquidsoap GH4090.liq)))

(rule
 (alias test_GH4116)
 (package liquidsoap)
 (deps
  GH4116.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4116 liquidsoap GH4116.liq)))

(rule
 (alias test_GH4124)
 (package liquidsoap)
 (deps
  GH4124.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4124 liquidsoap GH4124.liq)))

(rule
 (alias test_GH4140)
 (package liquidsoap)
 (deps
  GH4140.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4140 liquidsoap GH4140.liq)))

(rule
 (alias test_GH4144)
 (package liquidsoap)
 (deps
  GH4144.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4144 liquidsoap GH4144.liq)))

(rule
 (alias test_GH4159)
 (package liquidsoap)
 (deps
  GH4159.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4159 liquidsoap GH4159.liq)))

(rule
 (alias test_GH4163)
 (package liquidsoap)
 (deps
  GH4163.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4163 liquidsoap GH4163.liq)))

(rule
 (alias test_GH4246)
 (package liquidsoap)
 (deps
  GH4246.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4246 liquidsoap GH4246.liq)))

(rule
 (alias test_GH4281-2)
 (package liquidsoap)
 (deps
  GH4281-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4281-2 liquidsoap GH4281-2.liq)))

(rule
 (alias test_GH4281)
 (package liquidsoap)
 (deps
  GH4281.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4281 liquidsoap GH4281.liq)))

(rule
 (alias test_GH4499)
 (package liquidsoap)
 (deps
  GH4499.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4499 liquidsoap GH4499.liq)))

(rule
 (alias test_GH4629)
 (package liquidsoap)
 (deps
  GH4629.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4629 liquidsoap GH4629.liq)))

(rule
 (alias test_GH4656)
 (package liquidsoap)
 (deps
  GH4656.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4656 liquidsoap GH4656.liq)))

(rule
 (alias test_GH4711)
 (package liquidsoap)
 (deps
  GH4711.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4711 liquidsoap GH4711.liq)))

(rule
 (alias test_GH4734)
 (package liquidsoap)
 (deps
  GH4734.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4734 liquidsoap GH4734.liq)))

(rule
 (alias test_GH4745)
 (package liquidsoap)
 (deps
  GH4745.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4745 liquidsoap GH4745.liq)))

(rule
 (alias test_GH4748)
 (package liquidsoap)
 (deps
  GH4748.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4748 liquidsoap GH4748.liq)))

(rule
 (alias test_GH4819-bis)
 (package liquidsoap)
 (deps
  GH4819-bis.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4819-bis liquidsoap GH4819-bis.liq)))

(rule
 (alias test_GH4819)
 (package liquidsoap)
 (deps
  GH4819.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4819 liquidsoap GH4819.liq)))

(rule
 (alias test_GH4828)
 (package liquidsoap)
 (deps
  GH4828.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4828 liquidsoap GH4828.liq)))

(rule
 (alias test_GH4840)
 (package liquidsoap)
 (deps
  GH4840.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4840 liquidsoap GH4840.liq)))

(rule
 (alias test_GH4882)
 (package liquidsoap)
 (deps
  GH4882.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (glob_files ./*.dylib)
  (glob_files ./*.so)
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4882 liquidsoap GH4882.liq)))

(rule
 (alias test_GH4922)
 (package liquidsoap)
 (deps
  GH4922.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4922 liquidsoap GH4922.liq)))

(rule
 (alias test_GH4992)
 (package liquidsoap)
 (deps
  GH4992.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4992 liquidsoap GH4992.liq)))

(rule
 (alias test_GH4995)
 (package liquidsoap)
 (deps
  GH4995.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  ../streams/playlist
  ../streams/file2.mp3
  ../streams/file3.mp3
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH4995 liquidsoap GH4995.liq)))

(rule
 (alias test_GH5012)
 (package liquidsoap)
 (deps
  GH5012.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5012 liquidsoap GH5012.liq)))

(rule
 (alias test_GH5019)
 (package liquidsoap)
 (targets GH5019.wav)
 (deps
  GH5019.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5019 liquidsoap GH5019.liq)))

(rule
 (alias test_GH5110)
 (package liquidsoap)
 (deps
  GH5110.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5110 liquidsoap GH5110.liq)))

(rule
 (alias test_GH5148)
 (package liquidsoap)
 (deps
  GH5148.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5148 liquidsoap GH5148.liq)))

(rule
 (alias test_GH5243)
 (package liquidsoap)
 (deps
  GH5243.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5243 liquidsoap GH5243.liq)))

(rule
 (alias test_GH5260)
 (package liquidsoap)
 (deps
  GH5260.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5260 liquidsoap GH5260.liq)))

(rule
 (alias test_GH5287)
 (package liquidsoap)
 (deps
  GH5287.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5287 liquidsoap GH5287.liq)))

(rule
 (alias test_GH5348)
 (package liquidsoap)
 (deps
  GH5348.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5348 liquidsoap GH5348.liq)))

(rule
 (alias test_GH5360)
 (package liquidsoap)
 (deps
  GH5360.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5360 liquidsoap GH5360.liq)))

(rule
 (alias test_GH5361)
 (package liquidsoap)
 (deps
  GH5361.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5361 liquidsoap GH5361.liq)))

(rule
 (alias test_GH5389)
 (package liquidsoap)
 (deps
  GH5389.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5389 liquidsoap GH5389.liq)))

(rule
 (alias test_GH5398)
 (package liquidsoap)
 (deps
  GH5398.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5398 liquidsoap GH5398.liq)))

(rule
 (alias test_GH5454)
 (package liquidsoap)
 (deps
  GH5454.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5454 liquidsoap GH5454.liq)))

(rule
 (alias test_GH5514)
 (package liquidsoap)
 (deps
  GH5514.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5514 liquidsoap GH5514.liq)))

(rule
 (alias test_GH5527)
 (package liquidsoap)
 (deps
  GH5527.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5527 liquidsoap GH5527.liq)))

(rule
 (alias test_GH5532)
 (package liquidsoap)
 (deps
  GH5532.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5532 liquidsoap GH5532.liq)))

(rule
 (alias test_GH5557)
 (package liquidsoap)
 (deps
  GH5557.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5557 liquidsoap GH5557.liq)))

(rule
 (alias test_GH5581-2)
 (package liquidsoap)
 (deps
  GH5581-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5581-2 liquidsoap GH5581-2.liq)))

(rule
 (alias test_GH5581)
 (package liquidsoap)
 (deps
  GH5581.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5581 liquidsoap GH5581.liq)))

(rule
 (alias test_GH5630)
 (package liquidsoap)
 (deps
  GH5630.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5630 liquidsoap GH5630.liq)))

(rule
 (alias test_GH5643)
 (package liquidsoap)
 (deps
  GH5643.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5643 liquidsoap GH5643.liq)))

(rule
 (alias test_GH5666)
 (package liquidsoap)
 (deps
  GH5666.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5666 liquidsoap GH5666.liq)))

(rule
 (alias test_GH5695)
 (package liquidsoap)
 (deps
  GH5695.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5695 liquidsoap GH5695.liq)))

(rule
 (alias test_GH5733)
 (package liquidsoap)
 (deps
  GH5733.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5733 liquidsoap GH5733.liq)))

(rule
 (alias test_GH5733_cross)
 (package liquidsoap)
 (deps
  GH5733_cross.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5733_cross liquidsoap GH5733_cross.liq)))

(rule
 (alias test_GH5747)
 (package liquidsoap)
 (deps
  GH5747.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5747 liquidsoap GH5747.liq)))

(rule
 (alias test_GH5761)
 (package liquidsoap)
 (deps
  GH5761.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5761 liquidsoap GH5761.liq)))

(rule
 (alias test_GH5764)
 (package liquidsoap)
 (deps
  GH5764.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5764 liquidsoap GH5764.liq)))

(rule
 (alias test_GH5775)
 (package liquidsoap)
 (deps
  GH5775.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5775 liquidsoap GH5775.liq)))

(rule
 (alias test_GH5779)
 (package liquidsoap)
 (deps
  GH5779.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5779 liquidsoap GH5779.liq)))

(rule
 (alias test_GH5818)
 (package liquidsoap)
 (deps
  GH5818.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5818 liquidsoap GH5818.liq)))

(rule
 (alias test_GH5835)
 (package liquidsoap)
 (deps
  GH5835.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} GH5835 liquidsoap GH5835.liq)))

(rule
 (alias test_LS268)
 (package liquidsoap)
 (deps
  LS268.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} LS268 liquidsoap LS268.liq)))

(rule
 (alias test_LS354-1)
 (package liquidsoap)
 (deps
  LS354-1.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} LS354-1 liquidsoap LS354-1.liq)))

(rule
 (alias test_LS354-2)
 (package liquidsoap)
 (deps
  LS354-2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} LS354-2 liquidsoap LS354-2.liq)))

(rule
 (alias test_LS460)
 (package liquidsoap)
 (deps
  LS460.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} LS460 liquidsoap LS460.liq)))

(rule
 (alias test_LS503)
 (package liquidsoap)
 (deps
  LS503.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} LS503 liquidsoap LS503.liq)))

(rule
 (alias test_add_gain_shared_input)
 (package liquidsoap)
 (deps
  add_gain_shared_input.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   add_gain_shared_input
   liquidsoap
   add_gain_shared_input.liq)))

(rule
 (alias test_add_metadata_merge)
 (package liquidsoap)
 (deps
  add_metadata_merge.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} add_metadata_merge liquidsoap add_metadata_merge.liq)))

(rule
 (alias test_add_mid_frame_track)
 (package liquidsoap)
 (deps
  add_mid_frame_track.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} add_mid_frame_track liquidsoap add_mid_frame_track.liq)))

(rule
 (alias test_add_normalize_ready_inputs)
 (package liquidsoap)
 (deps
  add_normalize_ready_inputs.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   add_normalize_ready_inputs
   liquidsoap
   add_normalize_ready_inputs.liq)))

(rule
 (alias test_append-merge)
 (package liquidsoap)
 (deps
  append-merge.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} append-merge liquidsoap append-merge.liq)))

(rule
 (alias test_append-merge2)
 (package liquidsoap)
 (deps
  append-merge2.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} append-merge2 liquidsoap append-merge2.liq)))

(rule
 (alias test_append)
 (package liquidsoap)
 (deps
  append.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} append liquidsoap append.liq)))

(rule
 (alias test_blank_strip_metadata_during_blank)
 (package liquidsoap)
 (deps
  blank_strip_metadata_during_blank.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   blank_strip_metadata_during_blank
   liquidsoap
   blank_strip_metadata_during_blank.liq)))

(rule
 (alias test_blank_strip_resume_metadata)
 (package liquidsoap)
 (deps
  blank_strip_resume_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   blank_strip_resume_metadata
   liquidsoap
   blank_strip_resume_metadata.liq)))

(rule
 (alias test_blank_track_inside_frame)
 (package liquidsoap)
 (deps
  blank_track_inside_frame.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   blank_track_inside_frame
   liquidsoap
   blank_track_inside_frame.liq)))

(rule
 (alias test_callback_counts)
 (package liquidsoap)
 (deps
  callback_counts.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} callback_counts liquidsoap callback_counts.liq)))

(rule
 (alias test_callback_from_task)
 (package liquidsoap)
 (deps
  callback_from_task.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} callback_from_task liquidsoap callback_from_task.liq)))

(rule
 (alias test_callback_raises)
 (package liquidsoap)
 (deps
  callback_raises.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} callback_raises liquidsoap callback_raises.liq)))

(rule
 (alias test_callback_release)
 (package liquidsoap)
 (deps
  callback_release.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} callback_release liquidsoap callback_release.liq)))

(rule
 (alias test_callback_release_mixed_content)
 (package liquidsoap)
 (deps
  callback_release_mixed_content.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   callback_release_mixed_content
   liquidsoap
   callback_release_mixed_content.liq)))

(rule
 (alias test_cleanup)
 (package liquidsoap)
 (deps
  cleanup.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cleanup liquidsoap cleanup.liq)))

(rule
 (alias test_clock_started_at_runtime)
 (package liquidsoap)
 (deps
  clock_started_at_runtime.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   clock_started_at_runtime
   liquidsoap
   clock_started_at_runtime.liq)))

(rule
 (alias test_closure_replaces)
 (package liquidsoap)
 (deps
  closure_replaces.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} closure_replaces liquidsoap closure_replaces.liq)))

(rule
 (alias test_cross_announcements)
 (package liquidsoap)
 (deps
  cross_announcements.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross_announcements liquidsoap cross_announcements.liq)))

(rule
 (alias test_cross_duration_per_track)
 (package liquidsoap)
 (deps
  cross_duration_per_track.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross_duration_per_track
   liquidsoap
   cross_duration_per_track.liq)))

(rule
 (alias test_cross_reads_when_read)
 (package liquidsoap)
 (deps
  cross_reads_when_read.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross_reads_when_read
   liquidsoap
   cross_reads_when_read.liq)))

(rule
 (alias test_cross_samples)
 (package liquidsoap)
 (deps
  cross_samples.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross_samples liquidsoap cross_samples.liq)))

(rule
 (alias test_cross_skip)
 (package liquidsoap)
 (deps
  cross_skip.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross_skip liquidsoap cross_skip.liq)))

(rule
 (alias test_cross_sleep_remaining)
 (package liquidsoap)
 (deps
  cross_sleep_remaining.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross_sleep_remaining
   liquidsoap
   cross_sleep_remaining.liq)))

(rule
 (alias test_cross_transition_end)
 (package liquidsoap)
 (deps
  cross_transition_end.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross_transition_end liquidsoap cross_transition_end.liq)))

(rule
 (alias test_cross_transition_raises)
 (package liquidsoap)
 (deps
  cross_transition_raises.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross_transition_raises
   liquidsoap
   cross_transition_raises.liq)))

(rule
 (alias test_default_format)
 (package liquidsoap)
 (deps
  default_format.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} default_format liquidsoap default_format.liq)))

(rule
 (alias test_delay_dry_between_tracks)
 (package liquidsoap)
 (deps
  delay_dry_between_tracks.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  delay_jingle0.mp3
  delay_jingle1.mp3
  delay_music.mp3
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   delay_dry_between_tracks
   liquidsoap
   delay_dry_between_tracks.liq)))

(rule
 (alias test_delay_gap)
 (package liquidsoap)
 (deps
  delay_gap.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} delay_gap liquidsoap delay_gap.liq)))

(rule
 (alias test_delay_track_advance)
 (package liquidsoap)
 (deps
  delay_track_advance.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} delay_track_advance liquidsoap delay_track_advance.liq)))

(rule
 (alias test_double-nullable)
 (package liquidsoap)
 (deps
  double-nullable.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} double-nullable liquidsoap double-nullable.liq)))

(rule
 (alias test_drawtext_percent)
 (package liquidsoap)
 (deps
  drawtext_percent.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} drawtext_percent liquidsoap drawtext_percent.liq)))

(rule
 (alias test_encoder_coverart_tag)
 (package liquidsoap)
 (deps
  encoder_coverart_tag.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} encoder_coverart_tag liquidsoap encoder_coverart_tag.liq)))

(rule
 (alias test_encoder_deferred_values)
 (package liquidsoap)
 (deps
  encoder_deferred_values.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   encoder_deferred_values
   liquidsoap
   encoder_deferred_values.liq)))

(rule
 (alias test_encoder_oversized_tags)
 (package liquidsoap)
 (deps
  encoder_oversized_tags.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   encoder_oversized_tags
   liquidsoap
   encoder_oversized_tags.liq)))

(rule
 (alias test_encoder_refusals)
 (package liquidsoap)
 (deps
  encoder_refusals.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} encoder_refusals liquidsoap encoder_refusals.liq)))

(rule
 (alias test_encoder_tail)
 (package liquidsoap)
 (deps
  encoder_tail.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} encoder_tail liquidsoap encoder_tail.liq)))

(rule
 (alias test_eval-check-demeth)
 (package liquidsoap)
 (deps
  eval-check-demeth.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} eval-check-demeth liquidsoap eval-check-demeth.liq)))

(rule
 (alias test_external-encoder)
 (package liquidsoap)
 (deps
  external-encoder.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} external-encoder liquidsoap external-encoder.liq)))

(rule
 (alias test_external_decoder_failure)
 (package liquidsoap)
 (deps
  external_decoder_failure.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   external_decoder_failure
   liquidsoap
   external_decoder_failure.liq)))

(rule
 (alias test_fade-zero-duration-delay)
 (package liquidsoap)
 (deps
  fade-zero-duration-delay.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   fade-zero-duration-delay
   liquidsoap
   fade-zero-duration-delay.liq)))

(rule
 (alias test_fallible_ogg)
 (package liquidsoap)
 (deps
  fallible_ogg.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} fallible_ogg liquidsoap fallible_ogg.liq)))

(rule
 (alias test_ffmpeg-copy-encode)
 (package liquidsoap)
 (deps
  ffmpeg-copy-encode.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ffmpeg-copy-encode liquidsoap ffmpeg-copy-encode.liq)))

(rule
 (alias test_ffmpeg-naming-convention)
 (package liquidsoap)
 (deps
  ffmpeg-naming-convention.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   ffmpeg-naming-convention
   liquidsoap
   ffmpeg-naming-convention.liq)))

(rule
 (alias test_ffmpeg_filter_create_after_start)
 (package liquidsoap)
 (deps
  ffmpeg_filter_create_after_start.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   ffmpeg_filter_create_after_start
   liquidsoap
   ffmpeg_filter_create_after_start.liq)))

(rule
 (alias test_ffmpeg_header_refused)
 (package liquidsoap)
 (deps
  ffmpeg_header_refused.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   ffmpeg_header_refused
   liquidsoap
   ffmpeg_header_refused.liq)))

(rule
 (alias test_ffmpeg_inline_shared_child_end)
 (package liquidsoap)
 (deps
  ffmpeg_inline_shared_child_end.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   ffmpeg_inline_shared_child_end
   liquidsoap
   ffmpeg_inline_shared_child_end.liq)))

(rule
 (alias test_ffmpeg_seek_preroll)
 (package liquidsoap)
 (deps
  ffmpeg_seek_preroll.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ffmpeg_seek_preroll liquidsoap ffmpeg_seek_preroll.liq)))

(rule
 (alias test_ffmpeg_shared_header)
 (package liquidsoap)
 (deps
  ffmpeg_shared_header.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ffmpeg_shared_header liquidsoap ffmpeg_shared_header.liq)))

(rule
 (alias test_flac_file_form)
 (package liquidsoap)
 (deps
  flac_file_form.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} flac_file_form liquidsoap flac_file_form.liq)))

(rule
 (alias test_flac_refused)
 (package liquidsoap)
 (deps
  flac_refused.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} flac_refused liquidsoap flac_refused.liq)))

(rule
 (alias test_harbor_admin_body_limit)
 (package liquidsoap)
 (deps
  harbor_admin_body_limit.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_admin_body_limit
   liquidsoap
   harbor_admin_body_limit.liq)))

(rule
 (alias test_harbor_icy_slow_auth)
 (package liquidsoap)
 (deps
  harbor_icy_slow_auth.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_icy_slow_auth liquidsoap harbor_icy_slow_auth.liq)))

(rule
 (alias test_harbor_pending_connections_limit)
 (package liquidsoap)
 (deps
  harbor_pending_connections_limit.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_pending_connections_limit
   liquidsoap
   harbor_pending_connections_limit.liq)))

(rule
 (alias test_harbor_redact_custom_keys)
 (package liquidsoap)
 (deps
  harbor_redact_custom_keys.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_redact_custom_keys
   liquidsoap
   harbor_redact_custom_keys.liq)))

(rule
 (alias test_harbor_redact_passwords)
 (package liquidsoap)
 (deps
  harbor_redact_passwords.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_redact_passwords
   liquidsoap
   harbor_redact_passwords.liq)))

(rule
 (alias test_harbor_request_deadline)
 (package liquidsoap)
 (deps
  harbor_request_deadline.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_request_deadline
   liquidsoap
   harbor_request_deadline.liq)))

(rule
 (alias test_harbor_request_header_limit)
 (package liquidsoap)
 (deps
  harbor_request_header_limit.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_request_header_limit
   liquidsoap
   harbor_request_header_limit.liq)))

(rule
 (alias test_harbor_source_relay)
 (package liquidsoap)
 (deps
  harbor_source_relay.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_source_relay liquidsoap harbor_source_relay.liq)))

(rule
 (alias test_harbor_static_traversal)
 (package liquidsoap)
 (deps
  harbor_static_traversal.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_static_traversal
   liquidsoap
   harbor_static_traversal.liq)))

(rule
 (alias test_harbor_tls_handshake_busy_scheduler)
 (package liquidsoap)
 (deps
  harbor_tls_handshake_busy_scheduler.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  ../streams/ssl.cert
  ../streams/ssl.key
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_tls_handshake_busy_scheduler
   liquidsoap
   harbor_tls_handshake_busy_scheduler.liq)))

(rule
 (alias test_harbor_tls_handshake_timeout)
 (package liquidsoap)
 (deps
  harbor_tls_handshake_timeout.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  ../streams/ssl.cert
  ../streams/ssl.key
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_tls_handshake_timeout
   liquidsoap
   harbor_tls_handshake_timeout.liq)))

(rule
 (alias test_harbor_tls_peer_eof)
 (package liquidsoap)
 (deps
  harbor_tls_peer_eof.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  ../streams/ssl.cert
  ../streams/ssl.key
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_tls_peer_eof liquidsoap harbor_tls_peer_eof.liq)))

(rule
 (alias test_harbor_xaudiocast_source)
 (package liquidsoap)
 (deps
  harbor_xaudiocast_source.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_xaudiocast_source
   liquidsoap
   harbor_xaudiocast_source.liq)))

(rule
 (alias test_hls_ffmpeg_mp3_preamble)
 (package liquidsoap)
 (deps
  hls_ffmpeg_mp3_preamble.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_ffmpeg_mp3_preamble
   liquidsoap
   hls_ffmpeg_mp3_preamble.liq)))

(rule
 (alias test_http_redirect_contract)
 (package liquidsoap)
 (deps
  http_redirect_contract.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   http_redirect_contract
   liquidsoap
   http_redirect_contract.liq)))

(rule
 (alias test_image_annotate_position)
 (package liquidsoap)
 (deps
  image_annotate_position.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   image_annotate_position
   liquidsoap
   image_annotate_position.liq)))

(rule
 (alias test_infallible-shutdown)
 (package liquidsoap)
 (deps
  infallible-shutdown.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} infallible-shutdown liquidsoap infallible-shutdown.liq)))

(rule
 (alias test_infallible_stays_full)
 (package liquidsoap)
 (deps
  infallible_stays_full.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   infallible_stays_full
   liquidsoap
   infallible_stays_full.liq)))

(rule
 (alias test_init-error)
 (package liquidsoap)
 (deps
  init-error.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} init-error liquidsoap init-error.liq)))

(rule
 (alias test_initial_request_queue)
 (package liquidsoap)
 (deps
  initial_request_queue.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   initial_request_queue
   liquidsoap
   initial_request_queue.liq)))

(rule
 (alias test_inline_encoder_sleep_in_tick)
 (package liquidsoap)
 (deps
  inline_encoder_sleep_in_tick.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   inline_encoder_sleep_in_tick
   liquidsoap
   inline_encoder_sleep_in_tick.liq)))

(rule
 (alias test_input_rtmp)
 (package liquidsoap)
 (deps
  input_rtmp.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} input_rtmp liquidsoap input_rtmp.liq)))

(rule
 (alias test_mad_seek)
 (package liquidsoap)
 (deps
  mad_seek.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} mad_seek liquidsoap mad_seek.liq)))

(rule
 (alias test_metadata-resolvers-metadata)
 (package liquidsoap)
 (deps
  metadata-resolvers-metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   metadata-resolvers-metadata
   liquidsoap
   metadata-resolvers-metadata.liq)))

(rule
 (alias test_metadata_cache)
 (package liquidsoap)
 (deps
  metadata_cache.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} metadata_cache liquidsoap metadata_cache.liq)))

(rule
 (alias test_mp3_file_form)
 (package liquidsoap)
 (deps
  mp3_file_form.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} mp3_file_form liquidsoap mp3_file_form.liq)))

(rule
 (alias test_mp3_id3v2_append)
 (package liquidsoap)
 (deps
  mp3_id3v2_append.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} mp3_id3v2_append liquidsoap mp3_id3v2_append.liq)))

(rule
 (alias test_ogg_chained_channels)
 (package liquidsoap)
 (deps
  ogg_chained_channels.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_chained_channels liquidsoap ogg_chained_channels.liq)))

(rule
 (alias test_ogg_end_of_stream)
 (package liquidsoap)
 (deps
  ogg_end_of_stream.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_end_of_stream liquidsoap ogg_end_of_stream.liq)))

(rule
 (alias test_ogg_flac_chained)
 (package liquidsoap)
 (deps
  ogg_flac_chained.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_flac_chained liquidsoap ogg_flac_chained.liq)))

(rule
 (alias test_ogg_pages)
 (package liquidsoap)
 (deps
  ogg_pages.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_pages liquidsoap ogg_pages.liq)))

(rule
 (alias test_ogg_printed_formats)
 (package liquidsoap)
 (deps
  ogg_printed_formats.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_printed_formats liquidsoap ogg_printed_formats.liq)))

(rule
 (alias test_ogg_refused)
 (package liquidsoap)
 (deps
  ogg_refused.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ogg_refused liquidsoap ogg_refused.liq)))

(rule
 (alias test_ogg_theora_late_listener)
 (package liquidsoap)
 (deps
  ogg_theora_late_listener.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   ogg_theora_late_listener
   liquidsoap
   ogg_theora_late_listener.liq)))

(rule
 (alias test_opus_pre_skip)
 (package liquidsoap)
 (deps
  opus_pre_skip.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} opus_pre_skip liquidsoap opus_pre_skip.liq)))

(rule
 (alias test_output_current_metadata)
 (package liquidsoap)
 (deps
  output_current_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   output_current_metadata
   liquidsoap
   output_current_metadata.liq)))

(rule
 (alias test_output_file_reopen_metadata)
 (package liquidsoap)
 (deps
  output_file_reopen_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   output_file_reopen_metadata
   liquidsoap
   output_file_reopen_metadata.liq)))

(rule
 (alias test_output_on_metadata)
 (package liquidsoap)
 (deps
  output_on_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} output_on_metadata liquidsoap output_on_metadata.liq)))

(rule
 (alias test_output_on_track)
 (package liquidsoap)
 (deps
  output_on_track.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} output_on_track liquidsoap output_on_track.liq)))

(rule
 (alias test_output_reopen_on_error_delay)
 (package liquidsoap)
 (deps
  output_reopen_on_error_delay.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   output_reopen_on_error_delay
   liquidsoap
   output_reopen_on_error_delay.liq)))

(rule
 (alias test_output_time_thread)
 (package liquidsoap)
 (deps
  output_time_thread.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} output_time_thread liquidsoap output_time_thread.liq)))

(rule
 (alias test_output_url_destination)
 (package liquidsoap)
 (deps
  output_url_destination.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   output_url_destination
   liquidsoap
   output_url_destination.liq)))

(rule
 (alias test_playlist-id)
 (package liquidsoap)
 (deps
  playlist-id.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} playlist-id liquidsoap playlist-id.liq)))

(rule
 (alias test_position_callbacks_order)
 (package liquidsoap)
 (deps
  position_callbacks_order.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   position_callbacks_order
   liquidsoap
   position_callbacks_order.liq)))

(rule
 (alias test_probes_change_nothing)
 (package liquidsoap)
 (deps
  probes_change_nothing.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   probes_change_nothing
   liquidsoap
   probes_change_nothing.liq)))

(rule
 (alias test_process_run_timeout_while_starting)
 (package liquidsoap)
 (deps
  process_run_timeout_while_starting.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   process_run_timeout_while_starting
   liquidsoap
   process_run_timeout_while_starting.liq)))

(rule
 (alias test_protocol_http_failed_download)
 (package liquidsoap)
 (deps
  protocol_http_failed_download.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   protocol_http_failed_download
   liquidsoap
   protocol_http_failed_download.liq)))

(rule
 (alias test_protocol_process_quote)
 (package liquidsoap)
 (deps
  protocol_process_quote.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   protocol_process_quote
   liquidsoap
   protocol_process_quote.liq)))

(rule
 (alias test_replaygain)
 (package liquidsoap)
 (deps
  replaygain.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} replaygain liquidsoap replaygain.liq)))

(rule
 (alias test_request_pool_concurrent)
 (package liquidsoap)
 (deps
  request_pool_concurrent.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   request_pool_concurrent
   liquidsoap
   request_pool_concurrent.liq)))

(rule
 (alias test_resampler_drain)
 (package liquidsoap)
 (deps
  resampler_drain.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} resampler_drain liquidsoap resampler_drain.liq)))

(rule
 (alias test_rotate_merge_rounds)
 (package liquidsoap)
 (deps
  rotate_merge_rounds.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} rotate_merge_rounds liquidsoap rotate_merge_rounds.liq)))

(rule
 (alias test_rotate_under_child_clock)
 (package liquidsoap)
 (deps
  rotate_under_child_clock.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   rotate_under_child_clock
   liquidsoap
   rotate_under_child_clock.liq)))

(rule
 (alias test_runtime_file_descriptors)
 (package liquidsoap)
 (deps
  runtime_file_descriptors.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   runtime_file_descriptors
   liquidsoap
   runtime_file_descriptors.liq)))

(rule
 (alias test_sandbox_args)
 (package liquidsoap)
 (deps
  sandbox_args.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_args liquidsoap sandbox_args.liq)))

(rule
 (alias test_sandbox_args_refusal)
 (package liquidsoap)
 (deps
  sandbox_args_refusal.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_args_refusal liquidsoap sandbox_args_refusal.liq)))

(rule
 (alias test_sandbox_bind_order)
 (package liquidsoap)
 (deps
  sandbox_bind_order.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_bind_order liquidsoap sandbox_bind_order.liq)))

(rule
 (alias test_sandbox_cwd_binary)
 (package liquidsoap)
 (deps
  sandbox_cwd_binary.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_cwd_binary liquidsoap sandbox_cwd_binary.liq)))

(rule
 (alias test_sandbox_quoting)
 (package liquidsoap)
 (deps
  sandbox_quoting.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_quoting liquidsoap sandbox_quoting.liq)))

(rule
 (alias test_sandbox_refusal)
 (package liquidsoap)
 (deps
  sandbox_refusal.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_refusal liquidsoap sandbox_refusal.liq)))

(rule
 (alias test_sandbox_trial_stderr)
 (package liquidsoap)
 (deps
  sandbox_trial_stderr.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sandbox_trial_stderr liquidsoap sandbox_trial_stderr.liq)))

(rule
 (alias test_scheduler_legacy)
 (package liquidsoap)
 (deps
  scheduler_legacy.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} scheduler_legacy liquidsoap scheduler_legacy.liq)))

(rule
 (alias test_scheduler_parallel)
 (package liquidsoap)
 (deps
  scheduler_parallel.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} scheduler_parallel liquidsoap scheduler_parallel.liq)))

(rule
 (alias test_seek_before_produced)
 (package liquidsoap)
 (deps
  seek_before_produced.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} seek_before_produced liquidsoap seek_before_produced.liq)))

(rule
 (alias test_seek_cue_out)
 (package liquidsoap)
 (deps
  seek_cue_out.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} seek_cue_out liquidsoap seek_cue_out.liq)))

(rule
 (alias test_seek_track_map)
 (package liquidsoap)
 (deps
  seek_track_map.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} seek_track_map liquidsoap seek_track_map.liq)))

(rule
 (alias test_sequence_item_end)
 (package liquidsoap)
 (deps
  sequence_item_end.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sequence_item_end liquidsoap sequence_item_end.liq)))

(rule
 (alias test_sequence_join_offsets)
 (package liquidsoap)
 (deps
  sequence_join_offsets.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   sequence_join_offsets
   liquidsoap
   sequence_join_offsets.liq)))

(rule
 (alias test_sequence_merge_single_track)
 (package liquidsoap)
 (deps
  sequence_merge_single_track.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   sequence_merge_single_track
   liquidsoap
   sequence_merge_single_track.liq)))

(rule
 (alias test_server.insert_metadata)
 (package liquidsoap)
 (deps
  server.insert_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   server.insert_metadata
   liquidsoap
   server.insert_metadata.liq)))

(rule
 (alias test_server_alias)
 (package liquidsoap)
 (deps
  server_alias.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} server_alias liquidsoap server_alias.liq)))

(rule
 (alias test_shared_source_one_frame_per_tick)
 (package liquidsoap)
 (deps
  shared_source_one_frame_per_tick.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   shared_source_one_frame_per_tick
   liquidsoap
   shared_source_one_frame_per_tick.liq)))

(rule
 (alias test_shine_quality)
 (package liquidsoap)
 (deps
  shine_quality.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} shine_quality liquidsoap shine_quality.liq)))

(rule
 (alias test_shoutcast-args)
 (package liquidsoap)
 (deps
  shoutcast-args.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} shoutcast-args liquidsoap shoutcast-args.liq)))

(rule
 (alias test_shutdown_mid_cycle)
 (package liquidsoap)
 (deps
  shutdown_mid_cycle.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} shutdown_mid_cycle liquidsoap shutdown_mid_cycle.liq)))

(rule
 (alias test_skip_from_another_thread)
 (package liquidsoap)
 (deps
  skip_from_another_thread.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   skip_from_another_thread
   liquidsoap
   skip_from_another_thread.liq)))

(rule
 (alias test_skip_from_track_callback)
 (package liquidsoap)
 (deps
  skip_from_track_callback.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   skip_from_track_callback
   liquidsoap
   skip_from_track_callback.liq)))

(rule
 (alias test_smooth_add)
 (package liquidsoap)
 (deps
  smooth_add.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} smooth_add liquidsoap smooth_add.liq)))

(rule
 (alias test_smooth_add_fade_out)
 (package liquidsoap)
 (deps
  smooth_add_fade_out.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} smooth_add_fade_out liquidsoap smooth_add_fade_out.liq)))

(rule
 (alias test_source_cleanup)
 (package liquidsoap)
 (deps
  source_cleanup.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} source_cleanup liquidsoap source_cleanup.liq)))

(rule
 (alias test_source_drop_tracks)
 (package liquidsoap)
 (deps
  source_drop_tracks.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} source_drop_tracks liquidsoap source_drop_tracks.liq)))

(rule
 (alias test_source_dynamic)
 (package liquidsoap)
 (deps
  source_dynamic.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} source_dynamic liquidsoap source_dynamic.liq)))

(rule
 (alias test_source_dynamic_lifetimes)
 (package liquidsoap)
 (deps
  source_dynamic_lifetimes.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   source_dynamic_lifetimes
   liquidsoap
   source_dynamic_lifetimes.liq)))

(rule
 (alias test_source_replaced_track_marks)
 (package liquidsoap)
 (deps
  source_replaced_track_marks.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   source_replaced_track_marks
   liquidsoap
   source_replaced_track_marks.liq)))

(rule
 (alias test_source_wake_up_failure)
 (package liquidsoap)
 (deps
  source_wake_up_failure.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   source_wake_up_failure
   liquidsoap
   source_wake_up_failure.liq)))

(rule
 (alias test_switch_activates_window)
 (package liquidsoap)
 (deps
  switch_activates_window.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_activates_window
   liquidsoap
   switch_activates_window.liq)))

(rule
 (alias test_switch_autodj_jingle_metadata)
 (package liquidsoap)
 (deps
  switch_autodj_jingle_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  autodj_jingle0.mp3
  autodj_jingle1.mp3
  autodj_music.mp3
  autodj_jingles.m3u
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_autodj_jingle_metadata
   liquidsoap
   switch_autodj_jingle_metadata.liq)))

(rule
 (alias test_switch_composition_pairs)
 (package liquidsoap)
 (deps
  switch_composition_pairs.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_composition_pairs
   liquidsoap
   switch_composition_pairs.liq)))

(rule
 (alias test_switch_copy_default_on_select)
 (package liquidsoap)
 (deps
  switch_copy_default_on_select.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_copy_default_on_select
   liquidsoap
   switch_copy_default_on_select.liq)))

(rule
 (alias test_switch_default_transition_finish)
 (package liquidsoap)
 (deps
  switch_default_transition_finish.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_default_transition_finish
   liquidsoap
   switch_default_transition_finish.liq)))

(rule
 (alias test_switch_default_transition_self_sync)
 (package liquidsoap)
 (deps
  switch_default_transition_self_sync.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_default_transition_self_sync
   liquidsoap
   switch_default_transition_self_sync.liq)))

(rule
 (alias test_switch_default_transition_video)
 (package liquidsoap)
 (deps
  switch_default_transition_video.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_default_transition_video
   liquidsoap
   switch_default_transition_video.liq)))

(rule
 (alias test_switch_handover_keeps_next_mark)
 (package liquidsoap)
 (deps
  switch_handover_keeps_next_mark.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_handover_keeps_next_mark
   liquidsoap
   switch_handover_keeps_next_mark.liq)))

(rule
 (alias test_switch_infallible_across_transition)
 (package liquidsoap)
 (deps
  switch_infallible_across_transition.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_infallible_across_transition
   liquidsoap
   switch_infallible_across_transition.liq)))

(rule
 (alias test_switch_jingle_after_insert)
 (package liquidsoap)
 (deps
  switch_jingle_after_insert.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_jingle_after_insert
   liquidsoap
   switch_jingle_after_insert.liq)))

(rule
 (alias test_switch_many_tracks_per_frame)
 (package liquidsoap)
 (deps
  switch_many_tracks_per_frame.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_many_tracks_per_frame
   liquidsoap
   switch_many_tracks_per_frame.liq)))

(rule
 (alias test_switch_on_leave_chained)
 (package liquidsoap)
 (deps
  switch_on_leave_chained.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_on_leave_chained
   liquidsoap
   switch_on_leave_chained.liq)))

(rule
 (alias test_switch_on_leave_track_boundary)
 (package liquidsoap)
 (deps
  switch_on_leave_track_boundary.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_on_leave_track_boundary
   liquidsoap
   switch_on_leave_track_boundary.liq)))

(rule
 (alias test_switch_per_source_no_reselect_during_fade)
 (package liquidsoap)
 (deps
  switch_per_source_no_reselect_during_fade.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_per_source_no_reselect_during_fade
   liquidsoap
   switch_per_source_no_reselect_during_fade.liq)))

(rule
 (alias test_switch_per_source_on_leave)
 (package liquidsoap)
 (deps
  switch_per_source_on_leave.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_per_source_on_leave
   liquidsoap
   switch_per_source_on_leave.liq)))

(rule
 (alias test_switch_per_source_on_select)
 (package liquidsoap)
 (deps
  switch_per_source_on_select.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_per_source_on_select
   liquidsoap
   switch_per_source_on_select.liq)))

(rule
 (alias test_switch_per_source_replay_metadata)
 (package liquidsoap)
 (deps
  switch_per_source_replay_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_per_source_replay_metadata
   liquidsoap
   switch_per_source_replay_metadata.liq)))

(rule
 (alias test_switch_per_source_single)
 (package liquidsoap)
 (deps
  switch_per_source_single.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_per_source_single
   liquidsoap
   switch_per_source_single.liq)))

(rule
 (alias test_switch_predicates_on_selection)
 (package liquidsoap)
 (deps
  switch_predicates_on_selection.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_predicates_on_selection
   liquidsoap
   switch_predicates_on_selection.liq)))

(rule
 (alias test_switch_reselect_after_idle)
 (package liquidsoap)
 (deps
  switch_reselect_after_idle.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_reselect_after_idle
   liquidsoap
   switch_reselect_after_idle.liq)))

(rule
 (alias test_switch_script_raises)
 (package liquidsoap)
 (deps
  switch_script_raises.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} switch_script_raises liquidsoap switch_script_raises.liq)))

(rule
 (alias test_switch_skipped_track_metadata)
 (package liquidsoap)
 (deps
  switch_skipped_track_metadata.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  skipped_track_music.mp3
  skipped_track_program.mp3
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_skipped_track_metadata
   liquidsoap
   switch_skipped_track_metadata.liq)))

(rule
 (alias test_switch_sync_source_follows_handoff)
 (package liquidsoap)
 (deps
  switch_sync_source_follows_handoff.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_sync_source_follows_handoff
   liquidsoap
   switch_sync_source_follows_handoff.liq)))

(rule
 (alias test_switch_unread_while_leaving)
 (package liquidsoap)
 (deps
  switch_unread_while_leaving.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   switch_unread_while_leaving
   liquidsoap
   switch_unread_while_leaving.liq)))

(rule
 (alias test_track_callbacks_inner_first)
 (package liquidsoap)
 (deps
  track_callbacks_inner_first.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   track_callbacks_inner_first
   liquidsoap
   track_callbacks_inner_first.liq)))

(rule
 (alias test_track_sensitive)
 (package liquidsoap)
 (deps
  track_sensitive.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} track_sensitive liquidsoap track_sensitive.liq)))

(rule
 (alias test_type_printing_from_task)
 (package liquidsoap)
 (deps
  type_printing_from_task.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   type_printing_from_task
   liquidsoap
   type_printing_from_task.liq)))

(rule
 (alias test_unified-pcm-types)
 (package liquidsoap)
 (deps
  unified-pcm-types.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} unified-pcm-types liquidsoap unified-pcm-types.liq)))

(rule
 (alias test_utf8_invalid_sequences)
 (package liquidsoap)
 (deps
  utf8_invalid_sequences.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   utf8_invalid_sequences
   liquidsoap
   utf8_invalid_sequences.liq)))

(rule
 (alias test_video-only)
 (package liquidsoap)
 (deps
  video-only.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} video-only liquidsoap video-only.liq)))

(rule
 (alias test_video_fade)
 (package liquidsoap)
 (deps
  video_fade.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} video_fade liquidsoap video_fade.liq)))

(rule
 (alias test_video_tile)
 (package liquidsoap)
 (deps
  video_tile.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} video_tile liquidsoap video_tile.liq)))

(rule
 (alias test_wav_header)
 (package liquidsoap)
 (deps
  wav_header.liq
  (glob_files ../media/**)
  ../liquidsoap-test-assets
  ../../src/bin/liquidsoap.exe
  ../streams/file1.png
  ../streams/file1.mp3
  ./theora-test.mp4
  (package liquidsoap)
  (source_tree ../../src/libs)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} wav_header liquidsoap wav_header.liq)))

(alias
 (name citest)
 (deps
  (alias test_115-1)
  (alias test_115-2)
  (alias test_3553)
  (alias test_AC5109)
  (alias test_BUG403)
  (alias test_GH-action-919422659)
  (alias test_GH1129)
  (alias test_GH1146)
  (alias test_GH1151)
  (alias test_GH1159)
  (alias test_GH1279)
  (alias test_GH1327)
  (alias test_GH2585)
  (alias test_GH2602)
  (alias test_GH2756)
  (alias test_GH2756-2)
  (alias test_GH2758)
  (alias test_GH2842)
  (alias test_GH2850)
  (alias test_GH2867)
  (alias test_GH2871)
  (alias test_GH2872)
  (alias test_GH2897)
  (alias test_GH2902)
  (alias test_GH3093)
  (alias test_GH3132)
  (alias test_GH3134)
  (alias test_GH3224)
  (alias test_GH3239)
  (alias test_GH3239-2)
  (alias test_GH3239-bis)
  (alias test_GH3303)
  (alias test_GH3316)
  (alias test_GH3344)
  (alias test_GH3645)
  (alias test_GH3675)
  (alias test_GH3813)
  (alias test_GH3840)
  (alias test_GH3881)
  (alias test_GH3944)
  (alias test_GH3960)
  (alias test_GH4071)
  (alias test_GH4090)
  (alias test_GH4116)
  (alias test_GH4124)
  (alias test_GH4140)
  (alias test_GH4144)
  (alias test_GH4159)
  (alias test_GH4163)
  (alias test_GH4246)
  (alias test_GH4281)
  (alias test_GH4281-2)
  (alias test_GH4499)
  (alias test_GH4629)
  (alias test_GH4656)
  (alias test_GH4711)
  (alias test_GH4734)
  (alias test_GH4745)
  (alias test_GH4748)
  (alias test_GH4819)
  (alias test_GH4819-bis)
  (alias test_GH4828)
  (alias test_GH4840)
  (alias test_GH4882)
  (alias test_GH4922)
  (alias test_GH4992)
  (alias test_GH4995)
  (alias test_GH5012)
  (alias test_GH5019)
  (alias test_GH5110)
  (alias test_GH5148)
  (alias test_GH5243)
  (alias test_GH5260)
  (alias test_GH5287)
  (alias test_GH5348)
  (alias test_GH5360)
  (alias test_GH5361)
  (alias test_GH5389)
  (alias test_GH5398)
  (alias test_GH5454)
  (alias test_GH5514)
  (alias test_GH5527)
  (alias test_GH5532)
  (alias test_GH5557)
  (alias test_GH5581)
  (alias test_GH5581-2)
  (alias test_GH5630)
  (alias test_GH5643)
  (alias test_GH5666)
  (alias test_GH5695)
  (alias test_GH5733)
  (alias test_GH5733_cross)
  (alias test_GH5747)
  (alias test_GH5761)
  (alias test_GH5764)
  (alias test_GH5775)
  (alias test_GH5779)
  (alias test_GH5818)
  (alias test_GH5835)
  (alias test_LS268)
  (alias test_LS354-1)
  (alias test_LS354-2)
  (alias test_LS460)
  (alias test_LS503)
  (alias test_add_gain_shared_input)
  (alias test_add_metadata_merge)
  (alias test_add_mid_frame_track)
  (alias test_add_normalize_ready_inputs)
  (alias test_append)
  (alias test_append-merge)
  (alias test_append-merge2)
  (alias test_blank_strip_metadata_during_blank)
  (alias test_blank_strip_resume_metadata)
  (alias test_blank_track_inside_frame)
  (alias test_callback_counts)
  (alias test_callback_from_task)
  (alias test_callback_raises)
  (alias test_callback_release)
  (alias test_callback_release_mixed_content)
  (alias test_cleanup)
  (alias test_clock_started_at_runtime)
  (alias test_closure_replaces)
  (alias test_cross_announcements)
  (alias test_cross_duration_per_track)
  (alias test_cross_reads_when_read)
  (alias test_cross_samples)
  (alias test_cross_skip)
  (alias test_cross_sleep_remaining)
  (alias test_cross_transition_end)
  (alias test_cross_transition_raises)
  (alias test_default_format)
  (alias test_delay_dry_between_tracks)
  (alias test_delay_gap)
  (alias test_delay_track_advance)
  (alias test_double-nullable)
  (alias test_drawtext_percent)
  (alias test_encoder_coverart_tag)
  (alias test_encoder_deferred_values)
  (alias test_encoder_oversized_tags)
  (alias test_encoder_refusals)
  (alias test_encoder_tail)
  (alias test_eval-check-demeth)
  (alias test_external-encoder)
  (alias test_external_decoder_failure)
  (alias test_fade-zero-duration-delay)
  (alias test_fallible_ogg)
  (alias test_ffmpeg-copy-encode)
  (alias test_ffmpeg-naming-convention)
  (alias test_ffmpeg_filter_create_after_start)
  (alias test_ffmpeg_header_refused)
  (alias test_ffmpeg_inline_shared_child_end)
  (alias test_ffmpeg_seek_preroll)
  (alias test_ffmpeg_shared_header)
  (alias test_flac_file_form)
  (alias test_flac_refused)
  (alias test_harbor_admin_body_limit)
  (alias test_harbor_icy_slow_auth)
  (alias test_harbor_pending_connections_limit)
  (alias test_harbor_redact_custom_keys)
  (alias test_harbor_redact_passwords)
  (alias test_harbor_request_deadline)
  (alias test_harbor_request_header_limit)
  (alias test_harbor_source_relay)
  (alias test_harbor_static_traversal)
  (alias test_harbor_tls_handshake_busy_scheduler)
  (alias test_harbor_tls_handshake_timeout)
  (alias test_harbor_tls_peer_eof)
  (alias test_harbor_xaudiocast_source)
  (alias test_hls_ffmpeg_mp3_preamble)
  (alias test_http_redirect_contract)
  (alias test_image_annotate_position)
  (alias test_infallible-shutdown)
  (alias test_infallible_stays_full)
  (alias test_init-error)
  (alias test_initial_request_queue)
  (alias test_inline_encoder_sleep_in_tick)
  (alias test_input_rtmp)
  (alias test_mad_seek)
  (alias test_metadata-resolvers-metadata)
  (alias test_metadata_cache)
  (alias test_mp3_file_form)
  (alias test_mp3_id3v2_append)
  (alias test_ogg_chained_channels)
  (alias test_ogg_end_of_stream)
  (alias test_ogg_flac_chained)
  (alias test_ogg_pages)
  (alias test_ogg_printed_formats)
  (alias test_ogg_refused)
  (alias test_ogg_theora_late_listener)
  (alias test_opus_pre_skip)
  (alias test_output_current_metadata)
  (alias test_output_file_reopen_metadata)
  (alias test_output_on_metadata)
  (alias test_output_on_track)
  (alias test_output_reopen_on_error_delay)
  (alias test_output_time_thread)
  (alias test_output_url_destination)
  (alias test_playlist-id)
  (alias test_position_callbacks_order)
  (alias test_probes_change_nothing)
  (alias test_process_run_timeout_while_starting)
  (alias test_protocol_http_failed_download)
  (alias test_protocol_process_quote)
  (alias test_replaygain)
  (alias test_request_pool_concurrent)
  (alias test_resampler_drain)
  (alias test_rotate_merge_rounds)
  (alias test_rotate_under_child_clock)
  (alias test_runtime_file_descriptors)
  (alias test_sandbox_args)
  (alias test_sandbox_args_refusal)
  (alias test_sandbox_bind_order)
  (alias test_sandbox_cwd_binary)
  (alias test_sandbox_quoting)
  (alias test_sandbox_refusal)
  (alias test_sandbox_trial_stderr)
  (alias test_scheduler_legacy)
  (alias test_scheduler_parallel)
  (alias test_seek_before_produced)
  (alias test_seek_cue_out)
  (alias test_seek_track_map)
  (alias test_sequence_item_end)
  (alias test_sequence_join_offsets)
  (alias test_sequence_merge_single_track)
  (alias test_server.insert_metadata)
  (alias test_server_alias)
  (alias test_shared_source_one_frame_per_tick)
  (alias test_shine_quality)
  (alias test_shoutcast-args)
  (alias test_shutdown_mid_cycle)
  (alias test_skip_from_another_thread)
  (alias test_skip_from_track_callback)
  (alias test_smooth_add)
  (alias test_smooth_add_fade_out)
  (alias test_source_cleanup)
  (alias test_source_drop_tracks)
  (alias test_source_dynamic)
  (alias test_source_dynamic_lifetimes)
  (alias test_source_replaced_track_marks)
  (alias test_source_wake_up_failure)
  (alias test_switch_activates_window)
  (alias test_switch_autodj_jingle_metadata)
  (alias test_switch_composition_pairs)
  (alias test_switch_copy_default_on_select)
  (alias test_switch_default_transition_finish)
  (alias test_switch_default_transition_self_sync)
  (alias test_switch_default_transition_video)
  (alias test_switch_handover_keeps_next_mark)
  (alias test_switch_infallible_across_transition)
  (alias test_switch_jingle_after_insert)
  (alias test_switch_many_tracks_per_frame)
  (alias test_switch_on_leave_chained)
  (alias test_switch_on_leave_track_boundary)
  (alias test_switch_per_source_no_reselect_during_fade)
  (alias test_switch_per_source_on_leave)
  (alias test_switch_per_source_on_select)
  (alias test_switch_per_source_replay_metadata)
  (alias test_switch_per_source_single)
  (alias test_switch_predicates_on_selection)
  (alias test_switch_reselect_after_idle)
  (alias test_switch_script_raises)
  (alias test_switch_skipped_track_metadata)
  (alias test_switch_sync_source_follows_handoff)
  (alias test_switch_unread_while_leaving)
  (alias test_track_callbacks_inner_first)
  (alias test_track_sensitive)
  (alias test_type_printing_from_task)
  (alias test_unified-pcm-types)
  (alias test_utf8_invalid_sequences)
  (alias test_video-only)
  (alias test_video_fade)
  (alias test_video_tile)
  (alias test_wav_header)))
