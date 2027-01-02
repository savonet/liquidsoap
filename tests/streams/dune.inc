(rule
 (alias test_195)
 (package liquidsoap)
 (deps
  195.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} 195.liq liquidsoap 195.liq)))

(rule
 (alias test_accelerate-end-empty-read)
 (package liquidsoap)
 (deps
  accelerate-end-empty-read.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   accelerate-end-empty-read.liq
   liquidsoap
   accelerate-end-empty-read.liq)))

(rule
 (alias test_accelerate-end)
 (package liquidsoap)
 (deps
  accelerate-end.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} accelerate-end.liq liquidsoap accelerate-end.liq)))

(rule
 (alias test_accelerate-remaining)
 (package liquidsoap)
 (deps
  accelerate-remaining.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   accelerate-remaining.liq
   liquidsoap
   accelerate-remaining.liq)))

(rule
 (alias test_add_all_metadata)
 (package liquidsoap)
 (deps
  add_all_metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} add_all_metadata.liq liquidsoap add_all_metadata.liq)))

(rule
 (alias test_autostart)
 (package liquidsoap)
 (deps
  autostart.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} autostart.liq liquidsoap autostart.liq)))

(rule
 (alias test_child-clock-empty-end-shared)
 (package liquidsoap)
 (deps
  child-clock-empty-end-shared.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   child-clock-empty-end-shared.liq
   liquidsoap
   child-clock-empty-end-shared.liq)))

(rule
 (alias test_child-clock-empty-end)
 (package liquidsoap)
 (deps
  child-clock-empty-end.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   child-clock-empty-end.liq
   liquidsoap
   child-clock-empty-end.liq)))

(rule
 (alias test_child-clock-end-at-frame-edge)
 (package liquidsoap)
 (deps
  child-clock-end-at-frame-edge.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   child-clock-end-at-frame-edge.liq
   liquidsoap
   child-clock-end-at-frame-edge.liq)))

(rule
 (alias test_cross-child-clock-end-at-frame-edge)
 (package liquidsoap)
 (deps
  cross-child-clock-end-at-frame-edge.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-child-clock-end-at-frame-edge.liq
   liquidsoap
   cross-child-clock-end-at-frame-edge.liq)))

(rule
 (alias test_cross-no-empty-metadata)
 (package liquidsoap)
 (deps
  cross-no-empty-metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-no-empty-metadata.liq
   liquidsoap
   cross-no-empty-metadata.liq)))

(rule
 (alias test_cross-override)
 (package liquidsoap)
 (deps
  cross-override.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross-override.liq liquidsoap cross-override.liq)))

(rule
 (alias test_cross-persist-override)
 (package liquidsoap)
 (deps
  cross-persist-override.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-persist-override.liq
   liquidsoap
   cross-persist-override.liq)))

(rule
 (alias test_cross-sequence-transition)
 (package liquidsoap)
 (deps
  cross-sequence-transition.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-sequence-transition.liq
   liquidsoap
   cross-sequence-transition.liq)))

(rule
 (alias test_cross-transition-arguments)
 (package liquidsoap)
 (deps
  cross-transition-arguments.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-transition-arguments.liq
   liquidsoap
   cross-transition-arguments.liq)))

(rule
 (alias test_cross-transition-drops-incoming)
 (package liquidsoap)
 (deps
  cross-transition-drops-incoming.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-transition-drops-incoming.liq
   liquidsoap
   cross-transition-drops-incoming.liq)))

(rule
 (alias test_cross-transition-metadata)
 (package liquidsoap)
 (deps
  cross-transition-metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   cross-transition-metadata.liq
   liquidsoap
   cross-transition-metadata.liq)))

(rule
 (alias test_cross)
 (package liquidsoap)
 (deps
  cross.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross.liq liquidsoap cross.liq)))

(rule
 (alias test_cross_on_track)
 (package liquidsoap)
 (deps
  cross_on_track.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cross_on_track.liq liquidsoap cross_on_track.liq)))

(rule
 (alias test_crossfade)
 (package liquidsoap)
 (deps
  crossfade.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} crossfade.liq liquidsoap crossfade.liq)))

(rule
 (alias test_crossfade2)
 (package liquidsoap)
 (deps
  crossfade2.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} crossfade2.liq liquidsoap crossfade2.liq)))

(rule
 (alias test_ctype1)
 (package liquidsoap)
 (deps
  ctype1.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ctype1.liq liquidsoap ctype1.liq)))

(rule
 (alias test_ctype2)
 (package liquidsoap)
 (deps
  ctype2.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ctype2.liq liquidsoap ctype2.liq)))

(rule
 (alias test_cue-cut)
 (package liquidsoap)
 (deps
  cue-cut.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} cue-cut.liq liquidsoap cue-cut.liq)))

(rule
 (alias test_dtmf)
 (package liquidsoap)
 (deps
  dtmf.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} dtmf.liq liquidsoap dtmf.liq)))

(rule
 (alias test_dtmf_pcm_s16)
 (package liquidsoap)
 (deps
  dtmf_pcm_s16.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} dtmf_pcm_s16.liq liquidsoap dtmf_pcm_s16.liq)))

(rule
 (alias test_fades-overrides)
 (package liquidsoap)
 (deps
  fades-overrides.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} fades-overrides.liq liquidsoap fades-overrides.liq)))

(rule
 (alias test_fades-persistent-override)
 (package liquidsoap)
 (deps
  fades-persistent-override.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   fades-persistent-override.liq
   liquidsoap
   fades-persistent-override.liq)))

(rule
 (alias test_ffmpeg-errors)
 (package liquidsoap)
 (deps
  ffmpeg-errors.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ffmpeg-errors.liq liquidsoap ffmpeg-errors.liq)))

(rule
 (alias test_ffmpeg-trim)
 (package liquidsoap)
 (deps
  ffmpeg-trim.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} ffmpeg-trim.liq liquidsoap ffmpeg-trim.liq)))

(rule
 (alias test_file_output)
 (package liquidsoap)
 (deps
  file_output.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} file_output.liq liquidsoap file_output.liq)))

(rule
 (alias test_harbor_dynamic_failed_connect)
 (package liquidsoap)
 (deps
  harbor_dynamic_failed_connect.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_dynamic_failed_connect.liq
   liquidsoap
   harbor_dynamic_failed_connect.liq)))

(rule
 (alias test_harbor_kick_client)
 (package liquidsoap)
 (deps
  harbor_kick_client.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_kick_client.liq liquidsoap harbor_kick_client.liq)))

(rule
 (alias test_harbor_kick_replaced_client)
 (package liquidsoap)
 (deps
  harbor_kick_replaced_client.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_kick_replaced_client.liq
   liquidsoap
   harbor_kick_replaced_client.liq)))

(rule
 (alias test_harbor_metadata)
 (package liquidsoap)
 (deps
  harbor_metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_metadata.liq liquidsoap harbor_metadata.liq)))

(rule
 (alias test_harbor_metadata_2)
 (package liquidsoap)
 (deps
  harbor_metadata_2.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_metadata_2.liq liquidsoap harbor_metadata_2.liq)))

(rule
 (alias test_harbor_metadata_3)
 (package liquidsoap)
 (deps
  harbor_metadata_3.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} harbor_metadata_3.liq liquidsoap harbor_metadata_3.liq)))

(rule
 (alias test_harbor_stop_during_relay)
 (package liquidsoap)
 (deps
  harbor_stop_during_relay.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_stop_during_relay.liq
   liquidsoap
   harbor_stop_during_relay.liq)))

(rule
 (alias test_harbor_unknown_codec)
 (package liquidsoap)
 (deps
  harbor_unknown_codec.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   harbor_unknown_codec.liq
   liquidsoap
   harbor_unknown_codec.liq)))

(rule
 (alias test_hls_bad_segment_name)
 (package liquidsoap)
 (deps
  hls_bad_segment_name.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_bad_segment_name.liq
   liquidsoap
   hls_bad_segment_name.liq)))

(rule
 (alias test_hls_callback_raises)
 (package liquidsoap)
 (deps
  hls_callback_raises.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_callback_raises.liq
   liquidsoap
   hls_callback_raises.liq)))

(rule
 (alias test_hls_cleanup)
 (package liquidsoap)
 (deps
  hls_cleanup.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_cleanup.liq liquidsoap hls_cleanup.liq)))

(rule
 (alias test_hls_construction_errors)
 (package liquidsoap)
 (deps
  hls_construction_errors.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_construction_errors.liq
   liquidsoap
   hls_construction_errors.liq)))

(rule
 (alias test_hls_construction_playlist_name)
 (package liquidsoap)
 (deps
  hls_construction_playlist_name.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_construction_playlist_name.liq
   liquidsoap
   hls_construction_playlist_name.liq)))

(rule
 (alias test_hls_construction_variants)
 (package liquidsoap)
 (deps
  hls_construction_variants.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_construction_variants.liq
   liquidsoap
   hls_construction_variants.liq)))

(rule
 (alias test_hls_default_id)
 (package liquidsoap)
 (deps
  hls_default_id.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_default_id.liq liquidsoap hls_default_id.liq)))

(rule
 (alias test_hls_deleted_segment)
 (package liquidsoap)
 (deps
  hls_deleted_segment.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_deleted_segment.liq
   liquidsoap
   hls_deleted_segment.liq)))

(rule
 (alias test_hls_file_events)
 (package liquidsoap)
 (deps
  hls_file_events.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_file_events.liq liquidsoap hls_file_events.liq)))

(rule
 (alias test_hls_file_modes)
 (package liquidsoap)
 (deps
  hls_file_modes.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_file_modes.liq liquidsoap hls_file_modes.liq)))

(rule
 (alias test_hls_harbor_id)
 (package liquidsoap)
 (deps
  hls_harbor_id.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_harbor_id.liq liquidsoap hls_harbor_id.liq)))

(rule
 (alias test_hls_harbor_paths)
 (package liquidsoap)
 (deps
  hls_harbor_paths.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_harbor_paths.liq liquidsoap hls_harbor_paths.liq)))

(rule
 (alias test_hls_harbor_serving)
 (package liquidsoap)
 (deps
  hls_harbor_serving.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_harbor_serving.liq liquidsoap hls_harbor_serving.liq)))

(rule
 (alias test_hls_harbor_temp_dir_removed)
 (package liquidsoap)
 (deps
  hls_harbor_temp_dir_removed.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_harbor_temp_dir_removed.liq
   liquidsoap
   hls_harbor_temp_dir_removed.liq)))

(rule
 (alias test_hls_id3_bytes)
 (package liquidsoap)
 (deps
  hls_id3_bytes.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_id3_bytes.liq liquidsoap hls_id3_bytes.liq)))

(rule
 (alias test_hls_id3_timestamp)
 (package liquidsoap)
 (deps
  hls_id3_timestamp.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_id3_timestamp.liq liquidsoap hls_id3_timestamp.liq)))

(rule
 (alias test_hls_insert_tag_catchable)
 (package liquidsoap)
 (deps
  hls_insert_tag_catchable.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_insert_tag_catchable.liq
   liquidsoap
   hls_insert_tag_catchable.liq)))

(rule
 (alias test_hls_inserted_tags)
 (package liquidsoap)
 (deps
  hls_inserted_tags.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_inserted_tags.liq liquidsoap hls_inserted_tags.liq)))

(rule
 (alias test_hls_main_playlist_null)
 (package liquidsoap)
 (deps
  hls_main_playlist_null.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_main_playlist_null.liq
   liquidsoap
   hls_main_playlist_null.liq)))

(rule
 (alias test_hls_main_playlist_writer_null)
 (package liquidsoap)
 (deps
  hls_main_playlist_writer_null.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_main_playlist_writer_null.liq
   liquidsoap
   hls_main_playlist_writer_null.liq)))

(rule
 (alias test_hls_metadata_covers)
 (package liquidsoap)
 (deps
  hls_metadata_covers.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_metadata_covers.liq
   liquidsoap
   hls_metadata_covers.liq)))

(rule
 (alias test_hls_metadata_cuts)
 (package liquidsoap)
 (deps
  hls_metadata_cuts.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_metadata_cuts.liq liquidsoap hls_metadata_cuts.liq)))

(rule
 (alias test_hls_mp3_vbr_bandwidth)
 (package liquidsoap)
 (deps
  hls_mp3_vbr_bandwidth.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_mp3_vbr_bandwidth.liq
   liquidsoap
   hls_mp3_vbr_bandwidth.liq)))

(rule
 (alias test_hls_overhead_null_state)
 (package liquidsoap)
 (deps
  hls_overhead_null_state.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_overhead_null_state.liq
   liquidsoap
   hls_overhead_null_state.liq)))

(rule
 (alias test_hls_persist_corrupt)
 (package liquidsoap)
 (deps
  hls_persist_corrupt.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_persist_corrupt.liq
   liquidsoap
   hls_persist_corrupt.liq)))

(rule
 (alias test_hls_persist_deleted_segment)
 (package liquidsoap)
 (deps
  hls_persist_deleted_segment.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_persist_deleted_segment.liq
   liquidsoap
   hls_persist_deleted_segment.liq)))

(rule
 (alias test_hls_persist_round_trip)
 (package liquidsoap)
 (deps
  hls_persist_round_trip.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_persist_round_trip.liq
   liquidsoap
   hls_persist_round_trip.liq)))

(rule
 (alias test_hls_persist_state_removed)
 (package liquidsoap)
 (deps
  hls_persist_state_removed.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_persist_state_removed.liq
   liquidsoap
   hls_persist_state_removed.liq)))

(rule
 (alias test_hls_persist_strict)
 (package liquidsoap)
 (deps
  hls_persist_strict.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_persist_strict.liq liquidsoap hls_persist_strict.liq)))

(rule
 (alias test_hls_persist_unstarted_sleep)
 (package liquidsoap)
 (deps
  hls_persist_unstarted_sleep.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_persist_unstarted_sleep.liq
   liquidsoap
   hls_persist_unstarted_sleep.liq)))

(rule
 (alias test_hls_playlist_main)
 (package liquidsoap)
 (deps
  hls_playlist_main.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_playlist_main.liq liquidsoap hls_playlist_main.liq)))

(rule
 (alias test_hls_playlist_uris)
 (package liquidsoap)
 (deps
  hls_playlist_uris.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_playlist_uris.liq liquidsoap hls_playlist_uris.liq)))

(rule
 (alias test_hls_retention)
 (package liquidsoap)
 (deps
  hls_retention.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_retention.liq liquidsoap hls_retention.liq)))

(rule
 (alias test_hls_sleep_no_persist)
 (package liquidsoap)
 (deps
  hls_sleep_no_persist.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_sleep_no_persist.liq
   liquidsoap
   hls_sleep_no_persist.liq)))

(rule
 (alias test_hls_stop_start)
 (package liquidsoap)
 (deps
  hls_stop_start.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_stop_start.liq liquidsoap hls_stop_start.liq)))

(rule
 (alias test_hls_tags_across_stop)
 (package liquidsoap)
 (deps
  hls_tags_across_stop.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   hls_tags_across_stop.liq
   liquidsoap
   hls_tags_across_stop.liq)))

(rule
 (alias test_hls_unwritable_dir)
 (package liquidsoap)
 (deps
  hls_unwritable_dir.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} hls_unwritable_dir.liq liquidsoap hls_unwritable_dir.liq)))

(rule
 (alias test_huge-playlist)
 (package liquidsoap)
 (deps
  huge-playlist.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} huge-playlist.liq liquidsoap huge-playlist.liq)))

(rule
 (alias test_icecast_last_meta)
 (package liquidsoap)
 (deps
  icecast_last_meta.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} icecast_last_meta.liq liquidsoap icecast_last_meta.liq)))

(rule
 (alias test_icecast_no_restart)
 (package liquidsoap)
 (deps
  icecast_no_restart.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} icecast_no_restart.liq liquidsoap icecast_no_restart.liq)))

(rule
 (alias test_iir_resonator)
 (package liquidsoap)
 (deps
  iir_resonator.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} iir_resonator.liq liquidsoap iir_resonator.liq)))

(rule
 (alias test_image)
 (package liquidsoap)
 (deps
  image.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} image.liq liquidsoap image.liq)))

(rule
 (alias test_many-playlists)
 (package liquidsoap)
 (deps
  many-playlists.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} many-playlists.liq liquidsoap many-playlists.liq)))

(rule
 (alias test_merge_metadata)
 (package liquidsoap)
 (deps
  merge_metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} merge_metadata.liq liquidsoap merge_metadata.liq)))

(rule
 (alias test_metadata-override)
 (package liquidsoap)
 (deps
  metadata-override.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} metadata-override.liq liquidsoap metadata-override.liq)))

(rule
 (alias test_never)
 (package liquidsoap)
 (deps
  never.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} never.liq liquidsoap never.liq)))

(rule
 (alias test_nfo_sidecar_metadata)
 (package liquidsoap)
 (deps
  nfo_sidecar_metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   nfo_sidecar_metadata.liq
   liquidsoap
   nfo_sidecar_metadata.liq)))

(rule
 (alias test_no-cue-cut)
 (package liquidsoap)
 (deps
  no-cue-cut.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} no-cue-cut.liq liquidsoap no-cue-cut.liq)))

(rule
 (alias test_non_repeating)
 (package liquidsoap)
 (deps
  non_repeating.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} non_repeating.liq liquidsoap non_repeating.liq)))

(rule
 (alias test_on_end)
 (package liquidsoap)
 (deps
  on_end.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_end.liq liquidsoap on_end.liq)))

(rule
 (alias test_on_end_partial)
 (package liquidsoap)
 (deps
  on_end_partial.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_end_partial.liq liquidsoap on_end_partial.liq)))

(rule
 (alias test_on_frame)
 (package liquidsoap)
 (deps
  on_frame.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_frame.liq liquidsoap on_frame.liq)))

(rule
 (alias test_on_metadata)
 (package liquidsoap)
 (deps
  on_metadata.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_metadata.liq liquidsoap on_metadata.liq)))

(rule
 (alias test_on_offset)
 (package liquidsoap)
 (deps
  on_offset.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_offset.liq liquidsoap on_offset.liq)))

(rule
 (alias test_on_offset_partial)
 (package liquidsoap)
 (deps
  on_offset_partial.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_offset_partial.liq liquidsoap on_offset_partial.liq)))

(rule
 (alias test_on_track)
 (package liquidsoap)
 (deps
  on_track.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} on_track.liq liquidsoap on_track.liq)))

(rule
 (alias test_playlist-watch)
 (package liquidsoap)
 (deps
  playlist-watch.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} playlist-watch.liq liquidsoap playlist-watch.liq)))

(rule
 (alias test_playlist_on_done)
 (package liquidsoap)
 (deps
  playlist_on_done.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} playlist_on_done.liq liquidsoap playlist_on_done.liq)))

(rule
 (alias test_playlist_reload_stops)
 (package liquidsoap)
 (deps
  playlist_reload_stops.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   playlist_reload_stops.liq
   liquidsoap
   playlist_reload_stops.liq)))

(rule
 (alias test_radio)
 (package liquidsoap)
 (deps
  radio.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} radio.liq liquidsoap radio.liq)))

(rule
 (alias test_radio2)
 (package liquidsoap)
 (deps
  radio2.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} radio2.liq liquidsoap radio2.liq)))

(rule
 (alias test_random)
 (package liquidsoap)
 (deps
  random.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} random.liq liquidsoap random.liq)))

(rule
 (alias test_replaygain)
 (package liquidsoap)
 (deps
  replaygain.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} replaygain.liq liquidsoap replaygain.liq)))

(rule
 (alias test_request)
 (package liquidsoap)
 (deps
  request.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} request.liq liquidsoap request.liq)))

(rule
 (alias test_rotate)
 (package liquidsoap)
 (deps
  rotate.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} rotate.liq liquidsoap rotate.liq)))

(rule
 (alias test_say)
 (package liquidsoap)
 (deps
  say.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} say.liq liquidsoap say.liq)))

(rule
 (alias test_sharing)
 (package liquidsoap)
 (deps
  sharing.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sharing.liq liquidsoap sharing.liq)))

(rule
 (alias test_sine.detect.full_conv)
 (package liquidsoap)
 (deps
  sine.detect.full_conv.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   sine.detect.full_conv.liq
   liquidsoap
   sine.detect.full_conv.liq)))

(rule
 (alias test_sine.detect)
 (package liquidsoap)
 (deps
  sine.detect.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} sine.detect.liq liquidsoap sine.detect.liq)))

(rule
 (alias test_sine.detect.pcm_f32)
 (package liquidsoap)
 (deps
  sine.detect.pcm_f32.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   sine.detect.pcm_f32.liq
   liquidsoap
   sine.detect.pcm_f32.liq)))

(rule
 (alias test_sine.detect.pcm_s16)
 (package liquidsoap)
 (deps
  sine.detect.pcm_s16.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   sine.detect.pcm_s16.liq
   liquidsoap
   sine.detect.pcm_s16.liq)))

(rule
 (alias test_soundtouch-track-boundary)
 (package liquidsoap)
 (deps
  soundtouch-track-boundary.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   soundtouch-track-boundary.liq
   liquidsoap
   soundtouch-track-boundary.liq)))

(rule
 (alias test_soundtouch-tracks)
 (package liquidsoap)
 (deps
  soundtouch-tracks.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} soundtouch-tracks.liq liquidsoap soundtouch-tracks.liq)))

(rule
 (alias test_source-cue)
 (package liquidsoap)
 (deps
  source-cue.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} source-cue.liq liquidsoap source-cue.liq)))

(rule
 (alias test_stretch-clock-propagation)
 (package liquidsoap)
 (deps
  stretch-clock-propagation.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   stretch-clock-propagation.liq
   liquidsoap
   stretch-clock-propagation.liq)))

(rule
 (alias test_stretch-ratio-back-to-one)
 (package liquidsoap)
 (deps
  stretch-ratio-back-to-one.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   stretch-ratio-back-to-one.liq
   liquidsoap
   stretch-ratio-back-to-one.liq)))

(rule
 (alias test_stretch-seek)
 (package liquidsoap)
 (deps
  stretch-seek.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} stretch-seek.liq liquidsoap stretch-seek.liq)))

(rule
 (alias test_stretch-track-boundary)
 (package liquidsoap)
 (deps
  stretch-track-boundary.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   stretch-track-boundary.liq
   liquidsoap
   stretch-track-boundary.liq)))

(rule
 (alias test_stretch-video)
 (package liquidsoap)
 (deps
  stretch-video.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} stretch-video.liq liquidsoap stretch-video.liq)))

(rule
 (alias test_test_ffmpeg_on_subitles)
 (package liquidsoap)
 (deps
  test_ffmpeg_on_subitles.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   test_ffmpeg_on_subitles.liq
   liquidsoap
   test_ffmpeg_on_subitles.liq)))

(rule
 (alias test_test_on_subtitle)
 (package liquidsoap)
 (deps
  test_on_subtitle.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} test_on_subtitle.liq liquidsoap test_on_subtitle.liq)))

(rule
 (alias test_test_subtitles_insert)
 (package liquidsoap)
 (deps
  test_subtitles_insert.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   test_subtitles_insert.liq
   liquidsoap
   test_subtitles_insert.liq)))

(rule
 (alias test_test_subtitles_map)
 (package liquidsoap)
 (deps
  test_subtitles_map.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run %{run_test} test_subtitles_map.liq liquidsoap test_subtitles_map.liq)))

(rule
 (alias test_test_subtitles_track_insert)
 (package liquidsoap)
 (deps
  test_subtitles_track_insert.liq
  ./file1.mp3
  ./file2.mp3
  ./file3.mp3
  ./jingle1.mp3
  ./jingle2.mp3
  ./jingle3.mp3
  ./file1.png
  ./file2.png
  ./jingles
  ./playlist
  ./huge_playlist
  ./replaygain_track_gain.mp3
  ./r128_track_gain.mp3
  ./replaygain_r128_track_gain.mp3
  ./replaygain_track_gain.opus
  ./r128_track_gain.opus
  ./replaygain_r128_track_gain.opus
  ./without_replaygain_track_gain.mp3
  ../media/test-subtitle.srt
  ../../src/bin/liquidsoap.exe
  (package liquidsoap)
  ../test.liq
  (:run_test ../run_test.exe))
 (action
  (run
   %{run_test}
   test_subtitles_track_insert.liq
   liquidsoap
   test_subtitles_track_insert.liq)))

(alias
 (name citest)
 (deps
  (alias test_195)
  (alias test_accelerate-end)
  (alias test_accelerate-end-empty-read)
  (alias test_accelerate-remaining)
  (alias test_add_all_metadata)
  (alias test_autostart)
  (alias test_child-clock-empty-end)
  (alias test_child-clock-empty-end-shared)
  (alias test_child-clock-end-at-frame-edge)
  (alias test_cross)
  (alias test_cross-child-clock-end-at-frame-edge)
  (alias test_cross-no-empty-metadata)
  (alias test_cross-override)
  (alias test_cross-persist-override)
  (alias test_cross-sequence-transition)
  (alias test_cross-transition-arguments)
  (alias test_cross-transition-drops-incoming)
  (alias test_cross-transition-metadata)
  (alias test_cross_on_track)
  (alias test_crossfade)
  (alias test_crossfade2)
  (alias test_ctype1)
  (alias test_ctype2)
  (alias test_cue-cut)
  (alias test_dtmf)
  (alias test_dtmf_pcm_s16)
  (alias test_fades-overrides)
  (alias test_fades-persistent-override)
  (alias test_ffmpeg-errors)
  (alias test_ffmpeg-trim)
  (alias test_file_output)
  (alias test_harbor_dynamic_failed_connect)
  (alias test_harbor_kick_client)
  (alias test_harbor_kick_replaced_client)
  (alias test_harbor_metadata)
  (alias test_harbor_metadata_2)
  (alias test_harbor_metadata_3)
  (alias test_harbor_stop_during_relay)
  (alias test_harbor_unknown_codec)
  (alias test_hls_bad_segment_name)
  (alias test_hls_callback_raises)
  (alias test_hls_cleanup)
  (alias test_hls_construction_errors)
  (alias test_hls_construction_playlist_name)
  (alias test_hls_construction_variants)
  (alias test_hls_default_id)
  (alias test_hls_deleted_segment)
  (alias test_hls_file_events)
  (alias test_hls_file_modes)
  (alias test_hls_harbor_id)
  (alias test_hls_harbor_paths)
  (alias test_hls_harbor_serving)
  (alias test_hls_harbor_temp_dir_removed)
  (alias test_hls_id3_bytes)
  (alias test_hls_id3_timestamp)
  (alias test_hls_insert_tag_catchable)
  (alias test_hls_inserted_tags)
  (alias test_hls_main_playlist_null)
  (alias test_hls_main_playlist_writer_null)
  (alias test_hls_metadata_covers)
  (alias test_hls_metadata_cuts)
  (alias test_hls_mp3_vbr_bandwidth)
  (alias test_hls_overhead_null_state)
  (alias test_hls_persist_corrupt)
  (alias test_hls_persist_deleted_segment)
  (alias test_hls_persist_round_trip)
  (alias test_hls_persist_state_removed)
  (alias test_hls_persist_strict)
  (alias test_hls_persist_unstarted_sleep)
  (alias test_hls_playlist_main)
  (alias test_hls_playlist_uris)
  (alias test_hls_retention)
  (alias test_hls_sleep_no_persist)
  (alias test_hls_stop_start)
  (alias test_hls_tags_across_stop)
  (alias test_hls_unwritable_dir)
  (alias test_huge-playlist)
  (alias test_icecast_last_meta)
  (alias test_icecast_no_restart)
  (alias test_iir_resonator)
  (alias test_image)
  (alias test_many-playlists)
  (alias test_merge_metadata)
  (alias test_metadata-override)
  (alias test_never)
  (alias test_nfo_sidecar_metadata)
  (alias test_no-cue-cut)
  (alias test_non_repeating)
  (alias test_on_end)
  (alias test_on_end_partial)
  (alias test_on_frame)
  (alias test_on_metadata)
  (alias test_on_offset)
  (alias test_on_offset_partial)
  (alias test_on_track)
  (alias test_playlist-watch)
  (alias test_playlist_on_done)
  (alias test_playlist_reload_stops)
  (alias test_radio)
  (alias test_radio2)
  (alias test_random)
  (alias test_replaygain)
  (alias test_request)
  (alias test_rotate)
  (alias test_say)
  (alias test_sharing)
  (alias test_sine.detect)
  (alias test_sine.detect.full_conv)
  (alias test_sine.detect.pcm_f32)
  (alias test_sine.detect.pcm_s16)
  (alias test_soundtouch-track-boundary)
  (alias test_soundtouch-tracks)
  (alias test_source-cue)
  (alias test_stretch-clock-propagation)
  (alias test_stretch-ratio-back-to-one)
  (alias test_stretch-seek)
  (alias test_stretch-track-boundary)
  (alias test_stretch-video)
  (alias test_test_ffmpeg_on_subitles)
  (alias test_test_on_subtitle)
  (alias test_test_subtitles_insert)
  (alias test_test_subtitles_map)
  (alias test_test_subtitles_track_insert)))
