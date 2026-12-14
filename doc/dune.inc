(rule
 (alias doc)
 (package liquidsoap)
 (deps
  (source_tree ../src/libs))
 (target protocols.md)
 (action
  (with-stdout-to
   protocols.md
   (setenv
    PAGER
    none
    (run %{bin:liquidsoap} --list-protocols-md --disable-deprecated)))))

(rule
 (alias doc)
 (package liquidsoap)
 (deps
  (:header content/reference-header.md)
  (source_tree ../src/libs))
 (target reference.md)
 (action
  (with-stdout-to
   reference.md
   (progn
    (cat %{header})
    (echo "\n")
    (setenv
     PAGER
     none
     (run %{bin:liquidsoap} --list-functions-md --disable-deprecated))))))

(rule
 (alias doc)
 (package liquidsoap)
 (deps
  (:header content/reference-header.md)
  (source_tree ../src/libs))
 (target reference-extras.md)
 (action
  (with-stdout-to
   reference-extras.md
   (progn
    (cat %{header})
    (echo "\n")
    (setenv
     PAGER
     none
     (run
      %{bin:liquidsoap}
      --no-external-plugins
      --list-extra-functions-md
      --disable-deprecated))))))

(rule
 (alias doc)
 (package liquidsoap)
 (deps
  (:header content/reference-header.md)
  (source_tree ../src/libs))
 (target reference-deprecated.md)
 (action
  (with-stdout-to
   reference-deprecated.md
   (progn
    (cat %{header})
    (echo "\n")
    (setenv
     PAGER
     none
     (run
      %{bin:liquidsoap}
      --list-deprecated-functions-md
      --enable-deprecated))))))

(rule
 (alias doc)
 (package liquidsoap)
 (deps
  (source_tree ../src/libs))
 (target settings.md)
 (action
  (with-stdout-to
   settings.md
   (setenv
    PAGER
    none
    (run %{bin:liquidsoap} --list-settings --disable-deprecated)))))

(rule
 (alias test-doc-append-silence)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/append-silence.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/append-silence.liq)))

(rule
 (alias test-doc-archive-cleaner)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/archive-cleaner.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/archive-cleaner.liq)))

(rule
 (alias test-doc-atomic-lock)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/atomic-lock.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/atomic-lock.liq)))

(rule
 (alias test-doc-atomic-now-playing)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/atomic-now-playing.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/atomic-now-playing.liq)))

(rule
 (alias test-doc-atomic-once)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/atomic-once.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/atomic-once.liq)))

(rule
 (alias test-doc-atomic-record)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/atomic-record.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/atomic-record.liq)))

(rule
 (alias test-doc-basic-radio)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/basic-radio.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/basic-radio.liq)))

(rule
 (alias test-doc-beets-amplify)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/beets-amplify.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/beets-amplify.liq)))

(rule
 (alias test-doc-beets-protocol-short)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/beets-protocol-short.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/beets-protocol-short.liq)))

(rule
 (alias test-doc-beets-protocol)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/beets-protocol.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/beets-protocol.liq)))

(rule
 (alias test-doc-beets-source)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/beets-source.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/beets-source.liq)))

(rule
 (alias test-doc-blank-detect)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/blank-detect.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/blank-detect.liq)))

(rule
 (alias test-doc-blank-sorry)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/blank-sorry.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/blank-sorry.liq)))

(rule
 (alias test-doc-callback-collect)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/callback-collect.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/callback-collect.liq)))

(rule
 (alias test-doc-callback-release-per-call)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/callback-release-per-call.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/callback-release-per-call.liq)))

(rule
 (alias test-doc-callback-release)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/callback-release.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/callback-release.liq)))

(rule
 (alias test-doc-clock-alsa-file)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-alsa-file.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-alsa-file.liq)))

(rule
 (alias test-doc-clock-alsa-pulseaudio-buffer)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-alsa-pulseaudio-buffer.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-alsa-pulseaudio-buffer.liq)))

(rule
 (alias test-doc-clock-alsa-pulseaudio-conflict)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-alsa-pulseaudio-conflict.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-alsa-pulseaudio-conflict.liq)))

(rule
 (alias test-doc-clock-alsa-pulseaudio-self-sync)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-alsa-pulseaudio-self-sync.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-alsa-pulseaudio-self-sync.liq)))

(rule
 (alias test-doc-clock-catch-conflict)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-catch-conflict.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-catch-conflict.liq)))

(rule
 (alias test-doc-clock-decoupling-conflict)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-decoupling-conflict.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-decoupling-conflict.liq)))

(rule
 (alias test-doc-clock-decoupling)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-decoupling.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-decoupling.liq)))

(rule
 (alias test-doc-clock-inspect)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-inspect.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-inspect.liq)))

(rule
 (alias test-doc-clock-log-delay)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-log-delay.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-log-delay.liq)))

(rule
 (alias test-doc-clock-parallel-sequential)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-parallel-sequential.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-parallel-sequential.liq)))

(rule
 (alias test-doc-clock-parallel)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-parallel.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-parallel.liq)))

(rule
 (alias test-doc-clock-sine-file)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-sine-file.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-sine-file.liq)))

(rule
 (alias test-doc-clock-srt-alsa-fallback)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-srt-alsa-fallback.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-srt-alsa-fallback.liq)))

(rule
 (alias test-doc-clock-srt-crossfade-buffer)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-srt-crossfade-buffer.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-srt-crossfade-buffer.liq)))

(rule
 (alias test-doc-clock-srt-crossfade-conflict)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/clock-srt-crossfade-conflict.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/clock-srt-crossfade-conflict.liq)))

(rule
 (alias test-doc-complete-case)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/complete-case.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/complete-case.liq)))

(rule
 (alias test-doc-cookbook-channels)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cookbook-channels.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cookbook-channels.liq)))

(rule
 (alias test-doc-cookbook-cross-loudness)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cookbook-cross-loudness.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cookbook-cross-loudness.liq)))

(rule
 (alias test-doc-cookbook-live-archive)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cookbook-live-archive.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cookbook-live-archive.liq)))

(rule
 (alias test-doc-cookbook-live-failsafe)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cookbook-live-failsafe.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cookbook-live-failsafe.liq)))

(rule
 (alias test-doc-cron_add)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cron_add.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cron_add.liq)))

(rule
 (alias test-doc-cron_id)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cron_id.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/cron_id.liq)))

(rule
 (alias test-doc-cron_id_arg)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cron_id_arg.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cron_id_arg.liq)))

(rule
 (alias test-doc-cron_remove)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cron_remove.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cron_remove.liq)))

(rule
 (alias test-doc-cross.custom)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/cross.custom.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/cross.custom.liq)))

(rule
 (alias test-doc-crossfade)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/crossfade.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/crossfade.liq)))

(rule
 (alias test-doc-decoder-metadata-metaflac)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/decoder-metadata-metaflac.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/decoder-metadata-metaflac.liq)))

(rule
 (alias test-doc-decoder-openmpt)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/decoder-openmpt.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/decoder-openmpt.liq)))

(rule
 (alias test-doc-deprecations)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/deprecations.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/deprecations.liq)))

(rule
 (alias test-doc-dump-hourly)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/dump-hourly.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/dump-hourly.liq)))

(rule
 (alias test-doc-dump-hourly2)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/dump-hourly2.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/dump-hourly2.liq)))

(rule
 (alias test-doc-dynamic-source)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/dynamic-source.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/dynamic-source.liq)))

(rule
 (alias test-doc-enc-fdkaac)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-fdkaac.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/enc-fdkaac.liq)))

(rule
 (alias test-doc-enc-ffmpeg)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-ffmpeg.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/enc-ffmpeg.liq)))

(rule
 (alias test-doc-enc-flac)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-flac.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/enc-flac.liq)))

(rule
 (alias test-doc-enc-mp3)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-mp3.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/enc-mp3.liq)))

(rule
 (alias test-doc-enc-opus)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-opus.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/enc-opus.liq)))

(rule
 (alias test-doc-enc-vorbis)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-vorbis.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/enc-vorbis.liq)))

(rule
 (alias test-doc-enc-wav)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/enc-wav.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/enc-wav.liq)))

(rule
 (alias test-doc-external-output.file)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/external-output.file.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/external-output.file.liq)))

(rule
 (alias test-doc-fallback)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/fallback.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/fallback.liq)))

(rule
 (alias test-doc-ffmpeg-autorotate)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-autorotate.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-autorotate.liq)))

(rule
 (alias test-doc-ffmpeg-filter-dynamic-volume)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-filter-dynamic-volume.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-filter-dynamic-volume.liq)))

(rule
 (alias test-doc-ffmpeg-filter-flanger-highpass)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-filter-flanger-highpass.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-filter-flanger-highpass.liq)))

(rule
 (alias test-doc-ffmpeg-filter-hflip)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-filter-hflip.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-filter-hflip.liq)))

(rule
 (alias test-doc-ffmpeg-filter-hflip2)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-filter-hflip2.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-filter-hflip2.liq)))

(rule
 (alias test-doc-ffmpeg-filter-parallel-flanger-highpass)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-filter-parallel-flanger-highpass.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-filter-parallel-flanger-highpass.liq)))

(rule
 (alias test-doc-ffmpeg-format-change)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-format-change.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-format-change.liq)))

(rule
 (alias test-doc-ffmpeg-live-switch)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-live-switch.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-live-switch.liq)))

(rule
 (alias test-doc-ffmpeg-relay-ondemand)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-relay-ondemand.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-relay-ondemand.liq)))

(rule
 (alias test-doc-ffmpeg-relay)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-relay.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-relay.liq)))

(rule
 (alias test-doc-ffmpeg-rotation)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-rotation.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-rotation.liq)))

(rule
 (alias test-doc-ffmpeg-shared-encoding-rtmp)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-shared-encoding-rtmp.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-shared-encoding-rtmp.liq)))

(rule
 (alias test-doc-ffmpeg-shared-encoding)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/ffmpeg-shared-encoding.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/ffmpeg-shared-encoding.liq)))

(rule
 (alias test-doc-fixed-time1)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/fixed-time1.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/fixed-time1.liq)))

(rule
 (alias test-doc-fixed-time2)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/fixed-time2.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/fixed-time2.liq)))

(rule
 (alias test-doc-frame-size)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/frame-size.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/frame-size.liq)))

(rule
 (alias test-doc-gc-finaliser)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/gc-finaliser.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/gc-finaliser.liq)))

(rule
 (alias test-doc-harbor-auth)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-auth.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-auth.liq)))

(rule
 (alias test-doc-harbor-dynamic-basic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-dynamic-basic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-dynamic-basic.liq)))

(rule
 (alias test-doc-harbor-dynamic-filter)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-dynamic-filter.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-dynamic-filter.liq)))

(rule
 (alias test-doc-harbor-dynamic-regexp)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-dynamic-regexp.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-dynamic-regexp.liq)))

(rule
 (alias test-doc-harbor-dynamic-routing)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-dynamic-routing.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-dynamic-routing.liq)))

(rule
 (alias test-doc-harbor-dynamic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-dynamic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-dynamic.liq)))

(rule
 (alias test-doc-harbor-insert-metadata)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-insert-metadata.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-insert-metadata.liq)))

(rule
 (alias test-doc-harbor-metadata)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-metadata.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-metadata.liq)))

(rule
 (alias test-doc-harbor-redirect)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-redirect.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-redirect.liq)))

(rule
 (alias test-doc-harbor-simple)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-simple.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-simple.liq)))

(rule
 (alias test-doc-harbor-tls-getter)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-tls-getter.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-tls-getter.liq)))

(rule
 (alias test-doc-harbor-tls-reload)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-tls-reload.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-tls-reload.liq)))

(rule
 (alias test-doc-harbor-usage)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor-usage.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor-usage.liq)))

(rule
 (alias test-doc-harbor.http.register)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor.http.register.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor.http.register.liq)))

(rule
 (alias test-doc-harbor.http.response)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/harbor.http.response.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/harbor.http.response.liq)))

(rule
 (alias test-doc-hls-basic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-basic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-basic.liq)))

(rule
 (alias test-doc-hls-copy)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-copy.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-copy.liq)))

(rule
 (alias test-doc-hls-files)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-files.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-files.liq)))

(rule
 (alias test-doc-hls-gop)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-gop.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/hls-gop.liq)))

(rule
 (alias test-doc-hls-harbor-https)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-harbor-https.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-harbor-https.liq)))

(rule
 (alias test-doc-hls-harbor)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-harbor.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-harbor.liq)))

(rule
 (alias test-doc-hls-main-playlist)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-main-playlist.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-main-playlist.liq)))

(rule
 (alias test-doc-hls-metadata)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-metadata.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-metadata.liq)))

(rule
 (alias test-doc-hls-persist)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-persist.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-persist.liq)))

(rule
 (alias test-doc-hls-playlists)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-playlists.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-playlists.liq)))

(rule
 (alias test-doc-hls-strftime)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-strftime.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-strftime.liq)))

(rule
 (alias test-doc-hls-variants)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/hls-variants.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/hls-variants.liq)))

(rule
 (alias test-doc-http-input)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/http-input.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/http-input.liq)))

(rule
 (alias test-doc-icecast-output-basic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-output-basic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-output-basic.liq)))

(rule
 (alias test-doc-icecast-output-callbacks)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-output-callbacks.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-output-callbacks.liq)))

(rule
 (alias test-doc-icecast-output-https)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-output-https.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-output-https.liq)))

(rule
 (alias test-doc-icecast-output-icy)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-output-icy.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-output-icy.liq)))

(rule
 (alias test-doc-icecast-output-multiple)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-output-multiple.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-output-multiple.liq)))

(rule
 (alias test-doc-icecast-server-access-log)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-access-log.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-access-log.liq)))

(rule
 (alias test-doc-icecast-server-attach)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-attach.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-attach.liq)))

(rule
 (alias test-doc-icecast-server-basic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-basic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-basic.liq)))

(rule
 (alias test-doc-icecast-server-complete)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-complete.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-complete.liq)))

(rule
 (alias test-doc-icecast-server-config-mount)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-config-mount.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-config-mount.liq)))

(rule
 (alias test-doc-icecast-server-config)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-config.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-config.liq)))

(rule
 (alias test-doc-icecast-server-decisions)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-decisions.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-decisions.liq)))

(rule
 (alias test-doc-icecast-server-dedicated-encoder)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-dedicated-encoder.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-dedicated-encoder.liq)))

(rule
 (alias test-doc-icecast-server-forwarded)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-forwarded.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-forwarded.liq)))

(rule
 (alias test-doc-icecast-server-headers)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-headers.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-headers.liq)))

(rule
 (alias test-doc-icecast-server-ip-hash)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-ip-hash.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-ip-hash.liq)))

(rule
 (alias test-doc-icecast-server-listener-callbacks)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-listener-callbacks.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-listener-callbacks.liq)))

(rule
 (alias test-doc-icecast-server-mounts)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-mounts.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-mounts.liq)))

(rule
 (alias test-doc-icecast-server-plain-ips)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-plain-ips.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-plain-ips.liq)))

(rule
 (alias test-doc-icecast-server-preroll)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-preroll.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-preroll.liq)))

(rule
 (alias test-doc-icecast-server-reload)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-reload.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-reload.liq)))

(rule
 (alias test-doc-icecast-server-serve-auth)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-serve-auth.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-serve-auth.liq)))

(rule
 (alias test-doc-icecast-server-serve-json)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-serve-json.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-serve-json.liq)))

(rule
 (alias test-doc-icecast-server-status-codes)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-status-codes.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-status-codes.liq)))

(rule
 (alias test-doc-icecast-server-tls)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-tls.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-tls.liq)))

(rule
 (alias test-doc-icecast-server-url-auth)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icecast-server-url-auth.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icecast-server-url-auth.liq)))

(rule
 (alias test-doc-icy-update)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/icy-update.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/icy-update.liq)))

(rule
 (alias test-doc-implicit-float-ok)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/implicit-float-ok.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/implicit-float-ok.liq)))

(rule
 (alias test-doc-jack-buffer)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-buffer.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-buffer.liq)))

(rule
 (alias test-doc-jack-connect)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-connect.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-connect.liq)))

(rule
 (alias test-doc-jack-low-latency)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-low-latency.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-low-latency.liq)))

(rule
 (alias test-doc-jack-passthrough)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-passthrough.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-passthrough.liq)))

(rule
 (alias test-doc-jack-record)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-record.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-record.liq)))

(rule
 (alias test-doc-jack-server-ports)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-server-ports.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-server-ports.liq)))

(rule
 (alias test-doc-jack-server)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jack-server.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jack-server.liq)))

(rule
 (alias test-doc-jingle-hour)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/jingle-hour.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/jingle-hour.liq)))

(rule
 (alias test-doc-json-ex)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/json-ex.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/json-ex.liq)))

(rule
 (alias test-doc-json-stringify)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/json-stringify.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/json-stringify.liq)))

(rule
 (alias test-doc-json-typeof)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/json-typeof.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/json-typeof.liq)))

(rule
 (alias test-doc-json1)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/json1.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/json1.liq)))

(rule
 (alias test-doc-labeled_arguments)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/labeled_arguments.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/labeled_arguments.liq)))

(rule
 (alias test-doc-live-switch)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/live-switch.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/live-switch.liq)))

(rule
 (alias test-doc-loudness-correction)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/loudness-correction.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/loudness-correction.liq)))

(rule
 (alias test-doc-medialib-predicate)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/medialib-predicate.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/medialib-predicate.liq)))

(rule
 (alias test-doc-medialib)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/medialib.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/medialib.liq)))

(rule
 (alias test-doc-medialib.sqlite)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/medialib.sqlite.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/medialib.sqlite.liq)))

(rule
 (alias test-doc-memory-usage)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/memory-usage.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/memory-usage.liq)))

(rule
 (alias test-doc-multitrack-add-video-track2)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/multitrack-add-video-track2.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/multitrack-add-video-track2.liq)))

(rule
 (alias test-doc-multitrack-default-video-track)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/multitrack-default-video-track.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/multitrack-default-video-track.liq)))

(rule
 (alias test-doc-multitrack2)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/multitrack2.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/multitrack2.liq)))

(rule
 (alias test-doc-playlists)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/playlists.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/playlists.liq)))

(rule
 (alias test-doc-process-run-args)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/process-run-args.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/process-run-args.liq)))

(rule
 (alias test-doc-prometheus-callback)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/prometheus-callback.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/prometheus-callback.liq)))

(rule
 (alias test-doc-prometheus-settings)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/prometheus-settings.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/prometheus-settings.liq)))

(rule
 (alias test-doc-raw-string-delimited)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/raw-string-delimited.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/raw-string-delimited.liq)))

(rule
 (alias test-doc-raw-string)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/raw-string.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/raw-string.liq)))

(rule
 (alias test-doc-re-encode)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/re-encode.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/re-encode.liq)))

(rule
 (alias test-doc-regular)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/regular.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/regular.liq)))

(rule
 (alias test-doc-replaygain-playlist)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/replaygain-playlist.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/replaygain-playlist.liq)))

(rule
 (alias test-doc-request.dynamic)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/request.dynamic.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/request.dynamic.liq)))

(rule
 (alias test-doc-rtmp)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/rtmp.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/rtmp.liq)))

(rule
 (alias test-doc-samplerate3)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/samplerate3.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/samplerate3.liq)))

(rule
 (alias test-doc-scheduler_domains)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduler_domains.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduler_domains.liq)))

(rule
 (alias test-doc-scheduling)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduling.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduling.liq)))

(rule
 (alias test-doc-scheduling_9am)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduling_9am.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduling_9am.liq)))

(rule
 (alias test-doc-scheduling_queue)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduling_queue.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduling_queue.liq)))

(rule
 (alias test-doc-scheduling_queue_midnight)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduling_queue_midnight.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduling_queue_midnight.liq)))

(rule
 (alias test-doc-scheduling_simple)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/scheduling_simple.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/scheduling_simple.liq)))

(rule
 (alias test-doc-seek-telnet)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/seek-telnet.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/seek-telnet.liq)))

(rule
 (alias test-doc-server-harbor)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-harbor.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-harbor.liq)))

(rule
 (alias test-doc-server-interactive-float)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-interactive-float.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-interactive-float.liq)))

(rule
 (alias test-doc-server-interactive-harbor)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-interactive-harbor.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-interactive-harbor.liq)))

(rule
 (alias test-doc-server-interactive-persistent)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-interactive-persistent.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-interactive-persistent.liq)))

(rule
 (alias test-doc-server-socket)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-socket.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-socket.liq)))

(rule
 (alias test-doc-server-switch)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/server-switch.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/server-switch.liq)))

(rule
 (alias test-doc-settings)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/settings.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/settings.liq)))

(rule
 (alias test-doc-shoutcast)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/shoutcast.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/shoutcast.liq)))

(rule
 (alias test-doc-single)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/single.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/single.liq)))

(rule
 (alias test-doc-source-cue)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/source-cue.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/source-cue.liq)))

(rule
 (alias test-doc-space_overhead)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/space_overhead.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/space_overhead.liq)))

(rule
 (alias test-doc-split-cue)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/split-cue.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/split-cue.liq)))

(rule
 (alias test-doc-sqlite)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/sqlite.liq))
 (action
  (run %{bin:liquidsoap} --check --no-fallible-check content/liq/sqlite.liq)))

(rule
 (alias test-doc-srt-receiver)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/srt-receiver.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/srt-receiver.liq)))

(rule
 (alias test-doc-srt-sender)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/srt-sender.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/srt-sender.liq)))

(rule
 (alias test-doc-switch-show)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/switch-show.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/switch-show.liq)))

(rule
 (alias test-doc-thread-task)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/thread-task.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/thread-task.liq)))

(rule
 (alias test-doc-transcoding)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/transcoding.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/transcoding.liq)))

(rule
 (alias test-doc-video-anonymizer)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-anonymizer.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-anonymizer.liq)))

(rule
 (alias test-doc-video-bluescreen)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-bluescreen.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-bluescreen.liq)))

(rule
 (alias test-doc-video-canvas-example)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-canvas-example.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-canvas-example.liq)))

(rule
 (alias test-doc-video-default-canvas)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-default-canvas.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-default-canvas.liq)))

(rule
 (alias test-doc-video-in-video)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-in-video.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-in-video.liq)))

(rule
 (alias test-doc-video-logo)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-logo.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-logo.liq)))

(rule
 (alias test-doc-video-osc)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-osc.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-osc.liq)))

(rule
 (alias test-doc-video-simple)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-simple.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-simple.liq)))

(rule
 (alias test-doc-video-static)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-static.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-static.liq)))

(rule
 (alias test-doc-video-text)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-text.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-text.liq)))

(rule
 (alias test-doc-video-transition)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-transition.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-transition.liq)))

(rule
 (alias test-doc-video-weather)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-weather.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-weather.liq)))

(rule
 (alias test-doc-video-webcam)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/video-webcam.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/video-webcam.liq)))

(rule
 (alias test-doc-xml-tree)
 (package liquidsoap)
 (deps
  (alias_rec ../install)
  (source_tree ../src/libs)
  (:test_liq content/liq/xml-tree.liq))
 (action
  (run
   %{bin:liquidsoap}
   --check
   --no-fallible-check
   content/liq/xml-tree.liq)))

(alias
 (name doctest)
 (deps
  (alias test-doc-append-silence)
  (alias test-doc-archive-cleaner)
  (alias test-doc-atomic-lock)
  (alias test-doc-atomic-now-playing)
  (alias test-doc-atomic-once)
  (alias test-doc-atomic-record)
  (alias test-doc-basic-radio)
  (alias test-doc-beets-amplify)
  (alias test-doc-beets-protocol)
  (alias test-doc-beets-protocol-short)
  (alias test-doc-beets-source)
  (alias test-doc-blank-detect)
  (alias test-doc-blank-sorry)
  (alias test-doc-callback-collect)
  (alias test-doc-callback-release)
  (alias test-doc-callback-release-per-call)
  (alias test-doc-clock-alsa-file)
  (alias test-doc-clock-alsa-pulseaudio-buffer)
  (alias test-doc-clock-alsa-pulseaudio-conflict)
  (alias test-doc-clock-alsa-pulseaudio-self-sync)
  (alias test-doc-clock-catch-conflict)
  (alias test-doc-clock-decoupling)
  (alias test-doc-clock-decoupling-conflict)
  (alias test-doc-clock-inspect)
  (alias test-doc-clock-log-delay)
  (alias test-doc-clock-parallel)
  (alias test-doc-clock-parallel-sequential)
  (alias test-doc-clock-sine-file)
  (alias test-doc-clock-srt-alsa-fallback)
  (alias test-doc-clock-srt-crossfade-buffer)
  (alias test-doc-clock-srt-crossfade-conflict)
  (alias test-doc-complete-case)
  (alias test-doc-cookbook-channels)
  (alias test-doc-cookbook-cross-loudness)
  (alias test-doc-cookbook-live-archive)
  (alias test-doc-cookbook-live-failsafe)
  (alias test-doc-cron_add)
  (alias test-doc-cron_id)
  (alias test-doc-cron_id_arg)
  (alias test-doc-cron_remove)
  (alias test-doc-cross.custom)
  (alias test-doc-crossfade)
  (alias test-doc-decoder-metadata-metaflac)
  (alias test-doc-decoder-openmpt)
  (alias test-doc-deprecations)
  (alias test-doc-dump-hourly)
  (alias test-doc-dump-hourly2)
  (alias test-doc-dynamic-source)
  (alias test-doc-enc-fdkaac)
  (alias test-doc-enc-ffmpeg)
  (alias test-doc-enc-flac)
  (alias test-doc-enc-mp3)
  (alias test-doc-enc-opus)
  (alias test-doc-enc-vorbis)
  (alias test-doc-enc-wav)
  (alias test-doc-external-output.file)
  (alias test-doc-fallback)
  (alias test-doc-ffmpeg-autorotate)
  (alias test-doc-ffmpeg-filter-dynamic-volume)
  (alias test-doc-ffmpeg-filter-flanger-highpass)
  (alias test-doc-ffmpeg-filter-hflip)
  (alias test-doc-ffmpeg-filter-hflip2)
  (alias test-doc-ffmpeg-filter-parallel-flanger-highpass)
  (alias test-doc-ffmpeg-format-change)
  (alias test-doc-ffmpeg-live-switch)
  (alias test-doc-ffmpeg-relay)
  (alias test-doc-ffmpeg-relay-ondemand)
  (alias test-doc-ffmpeg-rotation)
  (alias test-doc-ffmpeg-shared-encoding)
  (alias test-doc-ffmpeg-shared-encoding-rtmp)
  (alias test-doc-fixed-time1)
  (alias test-doc-fixed-time2)
  (alias test-doc-frame-size)
  (alias test-doc-gc-finaliser)
  (alias test-doc-harbor-auth)
  (alias test-doc-harbor-dynamic)
  (alias test-doc-harbor-dynamic-basic)
  (alias test-doc-harbor-dynamic-filter)
  (alias test-doc-harbor-dynamic-regexp)
  (alias test-doc-harbor-dynamic-routing)
  (alias test-doc-harbor-insert-metadata)
  (alias test-doc-harbor-metadata)
  (alias test-doc-harbor-redirect)
  (alias test-doc-harbor-simple)
  (alias test-doc-harbor-tls-getter)
  (alias test-doc-harbor-tls-reload)
  (alias test-doc-harbor-usage)
  (alias test-doc-harbor.http.register)
  (alias test-doc-harbor.http.response)
  (alias test-doc-hls-basic)
  (alias test-doc-hls-copy)
  (alias test-doc-hls-files)
  (alias test-doc-hls-gop)
  (alias test-doc-hls-harbor)
  (alias test-doc-hls-harbor-https)
  (alias test-doc-hls-main-playlist)
  (alias test-doc-hls-metadata)
  (alias test-doc-hls-persist)
  (alias test-doc-hls-playlists)
  (alias test-doc-hls-strftime)
  (alias test-doc-hls-variants)
  (alias test-doc-http-input)
  (alias test-doc-icecast-output-basic)
  (alias test-doc-icecast-output-callbacks)
  (alias test-doc-icecast-output-https)
  (alias test-doc-icecast-output-icy)
  (alias test-doc-icecast-output-multiple)
  (alias test-doc-icecast-server-access-log)
  (alias test-doc-icecast-server-attach)
  (alias test-doc-icecast-server-basic)
  (alias test-doc-icecast-server-complete)
  (alias test-doc-icecast-server-config)
  (alias test-doc-icecast-server-config-mount)
  (alias test-doc-icecast-server-decisions)
  (alias test-doc-icecast-server-dedicated-encoder)
  (alias test-doc-icecast-server-forwarded)
  (alias test-doc-icecast-server-headers)
  (alias test-doc-icecast-server-ip-hash)
  (alias test-doc-icecast-server-listener-callbacks)
  (alias test-doc-icecast-server-mounts)
  (alias test-doc-icecast-server-plain-ips)
  (alias test-doc-icecast-server-preroll)
  (alias test-doc-icecast-server-reload)
  (alias test-doc-icecast-server-serve-auth)
  (alias test-doc-icecast-server-serve-json)
  (alias test-doc-icecast-server-status-codes)
  (alias test-doc-icecast-server-tls)
  (alias test-doc-icecast-server-url-auth)
  (alias test-doc-icy-update)
  (alias test-doc-implicit-float-ok)
  (alias test-doc-jack-buffer)
  (alias test-doc-jack-connect)
  (alias test-doc-jack-low-latency)
  (alias test-doc-jack-passthrough)
  (alias test-doc-jack-record)
  (alias test-doc-jack-server)
  (alias test-doc-jack-server-ports)
  (alias test-doc-jingle-hour)
  (alias test-doc-json-ex)
  (alias test-doc-json-stringify)
  (alias test-doc-json-typeof)
  (alias test-doc-json1)
  (alias test-doc-labeled_arguments)
  (alias test-doc-live-switch)
  (alias test-doc-loudness-correction)
  (alias test-doc-medialib)
  (alias test-doc-medialib-predicate)
  (alias test-doc-medialib.sqlite)
  (alias test-doc-memory-usage)
  (alias test-doc-multitrack-add-video-track2)
  (alias test-doc-multitrack-default-video-track)
  (alias test-doc-multitrack2)
  (alias test-doc-playlists)
  (alias test-doc-process-run-args)
  (alias test-doc-prometheus-callback)
  (alias test-doc-prometheus-settings)
  (alias test-doc-raw-string)
  (alias test-doc-raw-string-delimited)
  (alias test-doc-re-encode)
  (alias test-doc-regular)
  (alias test-doc-replaygain-playlist)
  (alias test-doc-request.dynamic)
  (alias test-doc-rtmp)
  (alias test-doc-samplerate3)
  (alias test-doc-scheduler_domains)
  (alias test-doc-scheduling)
  (alias test-doc-scheduling_9am)
  (alias test-doc-scheduling_queue)
  (alias test-doc-scheduling_queue_midnight)
  (alias test-doc-scheduling_simple)
  (alias test-doc-seek-telnet)
  (alias test-doc-server-harbor)
  (alias test-doc-server-interactive-float)
  (alias test-doc-server-interactive-harbor)
  (alias test-doc-server-interactive-persistent)
  (alias test-doc-server-socket)
  (alias test-doc-server-switch)
  (alias test-doc-settings)
  (alias test-doc-shoutcast)
  (alias test-doc-single)
  (alias test-doc-source-cue)
  (alias test-doc-space_overhead)
  (alias test-doc-split-cue)
  (alias test-doc-sqlite)
  (alias test-doc-srt-receiver)
  (alias test-doc-srt-sender)
  (alias test-doc-switch-show)
  (alias test-doc-thread-task)
  (alias test-doc-transcoding)
  (alias test-doc-video-anonymizer)
  (alias test-doc-video-bluescreen)
  (alias test-doc-video-canvas-example)
  (alias test-doc-video-default-canvas)
  (alias test-doc-video-in-video)
  (alias test-doc-video-logo)
  (alias test-doc-video-osc)
  (alias test-doc-video-simple)
  (alias test-doc-video-static)
  (alias test-doc-video-text)
  (alias test-doc-video-transition)
  (alias test-doc-video-weather)
  (alias test-doc-video-webcam)
  (alias test-doc-xml-tree)))
