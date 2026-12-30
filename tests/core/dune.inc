(executable
 (name binary_strings_test)
 (modules binary_strings_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias binary_strings_test)
 (package liquidsoap)
 (deps
  (:binary_strings_test binary_strings_test.exe))
 (action
  (run %{binary_strings_test})))

(executable
 (name cached_self_sync_test)
 (modules cached_self_sync_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias cached_self_sync_test)
 (package liquidsoap)
 (deps
  (:cached_self_sync_test cached_self_sync_test.exe))
 (action
  (run %{cached_self_sync_test})))

(executable
 (name child_support_test)
 (modules child_support_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias child_support_test)
 (package liquidsoap)
 (deps
  (:child_support_test child_support_test.exe))
 (action
  (run %{child_support_test})))

(executable
 (name content_pcm_s16_clip_test)
 (modules content_pcm_s16_clip_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias content_pcm_s16_clip_test)
 (package liquidsoap)
 (deps
  (:content_pcm_s16_clip_test content_pcm_s16_clip_test.exe))
 (action
  (run %{content_pcm_s16_clip_test})))

(executable
 (name content_test)
 (modules content_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias content_test)
 (package liquidsoap)
 (deps
  (:content_test content_test.exe))
 (action
  (run %{content_test})))

(executable
 (name decoder_test)
 (modules decoder_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias decoder_test)
 (package liquidsoap)
 (deps
  (:decoder_test decoder_test.exe))
 (action
  (run %{decoder_test})))

(executable
 (name doc_cleared_test)
 (modules doc_cleared_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias doc_cleared_test)
 (package liquidsoap)
 (deps
  (:doc_cleared_test doc_cleared_test.exe))
 (action
  (run %{doc_cleared_test})))

(executable
 (name encoder_pcm_kind_test)
 (modules encoder_pcm_kind_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias encoder_pcm_kind_test)
 (package liquidsoap)
 (deps
  (:encoder_pcm_kind_test encoder_pcm_kind_test.exe))
 (action
  (run %{encoder_pcm_kind_test})))

(executable
 (name flush_test)
 (modules flush_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias flush_test)
 (package liquidsoap)
 (deps
  (:flush_test flush_test.exe))
 (action
  (run %{flush_test})))

(executable
 (name frame_checksum_test)
 (modules frame_checksum_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias frame_checksum_test)
 (package liquidsoap)
 (deps
  (:frame_checksum_test frame_checksum_test.exe))
 (action
  (run %{frame_checksum_test})))

(executable
 (name frame_test)
 (modules frame_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias frame_test)
 (package liquidsoap)
 (deps
  (:frame_test frame_test.exe))
 (action
  (run %{frame_test})))

(executable
 (name frame_video_dimensions_race_test)
 (modules frame_video_dimensions_race_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias frame_video_dimensions_race_test)
 (package liquidsoap)
 (deps
  (:frame_video_dimensions_race_test frame_video_dimensions_race_test.exe))
 (action
  (run %{frame_video_dimensions_race_test})))

(executable
 (name frame_video_dimensions_test)
 (modules frame_video_dimensions_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias frame_video_dimensions_test)
 (package liquidsoap)
 (deps
  (:frame_video_dimensions_test frame_video_dimensions_test.exe))
 (action
  (run %{frame_video_dimensions_test})))

(executable
 (name generator_test)
 (modules generator_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias generator_test)
 (package liquidsoap)
 (deps
  (:generator_test generator_test.exe))
 (action
  (run %{generator_test})))

(executable
 (name harbor_dedicated_test)
 (modules harbor_dedicated_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias harbor_dedicated_test)
 (package liquidsoap)
 (deps
  (:harbor_dedicated_test harbor_dedicated_test.exe))
 (action
  (run %{harbor_dedicated_test})))

(executable
 (name harbor_group_test)
 (modules harbor_group_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias harbor_group_test)
 (package liquidsoap)
 (deps
  (:harbor_group_test harbor_group_test.exe))
 (action
  (run %{harbor_group_test})))

(executable
 (name harbor_icy_test)
 (modules harbor_icy_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias harbor_icy_test)
 (package liquidsoap)
 (deps
  (:harbor_icy_test harbor_icy_test.exe))
 (action
  (run %{harbor_icy_test})))

(executable
 (name harbor_store_test)
 (modules harbor_store_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias harbor_store_test)
 (package liquidsoap)
 (deps
  (:harbor_store_test harbor_store_test.exe))
 (action
  (run %{harbor_store_test})))

(executable
 (name http_redirect_downgrade_test)
 (modules http_redirect_downgrade_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias http_redirect_downgrade_test)
 (package liquidsoap)
 (deps
  (:http_redirect_downgrade_test http_redirect_downgrade_test.exe))
 (action
  (run %{http_redirect_downgrade_test})))

(executable
 (name http_test)
 (modules http_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias http_test)
 (package liquidsoap)
 (deps
  (:http_test http_test.exe))
 (action
  (run %{http_test})))

(executable
 (name is_url)
 (modules is_url)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias is_url)
 (package liquidsoap)
 (deps
  (:is_url is_url.exe))
 (action
  (run %{is_url})))

(executable
 (name json_test)
 (modules json_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias json_test)
 (package liquidsoap)
 (deps
  (:json ./json)
  (:json5 ./json5)
  (:big-list-of-naughty-strings ./big-list-of-naughty-strings)
  (:json_test json_test.exe))
 (action
  (run %{json_test})))

(executable
 (name large_process_stdout_test)
 (modules large_process_stdout_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias large_process_stdout_test)
 (package liquidsoap)
 (deps
  (:large_process_stdout_test large_process_stdout_test.exe))
 (action
  (run %{large_process_stdout_test})))

(executable
 (name meth)
 (modules meth)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias meth)
 (package liquidsoap)
 (deps
  (:meth meth.exe))
 (action
  (run %{meth})))

(executable
 (name more_types)
 (modules more_types)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias more_types)
 (package liquidsoap)
 (deps
  (:more_types more_types.exe))
 (action
  (run %{more_types})))

(executable
 (name nullable_of_nullable)
 (modules nullable_of_nullable)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias nullable_of_nullable)
 (package liquidsoap)
 (deps
  (:nullable_of_nullable nullable_of_nullable.exe))
 (action
  (run %{nullable_of_nullable})))

(executable
 (name output_encoded_test)
 (modules output_encoded_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias output_encoded_test)
 (package liquidsoap)
 (deps
  (:output_encoded_test output_encoded_test.exe))
 (action
  (run %{output_encoded_test})))

(executable
 (name output_test)
 (modules output_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias output_test)
 (package liquidsoap)
 (deps
  (:output_test output_test.exe))
 (action
  (run %{output_test})))

(executable
 (name parsesrt)
 (modules parsesrt)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias parsesrt)
 (package liquidsoap)
 (deps
  (:test_srt ./test.srt)
  (:parsesrt parsesrt.exe))
 (action
  (run %{parsesrt} %{test_srt})))

(executable
 (name playlist_basic_test)
 (modules playlist_basic_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias playlist_basic_test)
 (package liquidsoap)
 (deps
  (:playlist_basic_test playlist_basic_test.exe))
 (action
  (run %{playlist_basic_test})))

(executable
 (name pool_test)
 (modules pool_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias pool_test)
 (package liquidsoap)
 (deps
  (:pool_test pool_test.exe))
 (action
  (run %{pool_test})))

(executable
 (name process_quote_test)
 (modules process_quote_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias process_quote_test)
 (package liquidsoap)
 (deps
  (:process_quote_test process_quote_test.exe))
 (action
  (run %{process_quote_test})))

(executable
 (name request_destroy_test)
 (modules request_destroy_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias request_destroy_test)
 (package liquidsoap)
 (deps
  (:request_destroy_test request_destroy_test.exe))
 (action
  (run %{request_destroy_test})))

(executable
 (name request_leak_test)
 (modules request_leak_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias request_leak_test)
 (package liquidsoap)
 (deps
  (:request_leak_test request_leak_test.exe))
 (action
  (run %{request_leak_test})))

(executable
 (name runtime_error_kinds_test)
 (modules runtime_error_kinds_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias runtime_error_kinds_test)
 (package liquidsoap)
 (deps
  (:runtime_error_kinds_test runtime_error_kinds_test.exe))
 (action
  (run %{runtime_error_kinds_test})))

(executable
 (name scheduler_test)
 (modules scheduler_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias scheduler_test)
 (package liquidsoap)
 (deps
  (:scheduler_test scheduler_test.exe))
 (action
  (run %{scheduler_test})))

(executable
 (name shared_stream_test)
 (modules shared_stream_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias shared_stream_test)
 (package liquidsoap)
 (deps
  (:shared_stream_test shared_stream_test.exe))
 (action
  (run %{shared_stream_test})))

(executable
 (name source_sync_test)
 (modules source_sync_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias source_sync_test)
 (package liquidsoap)
 (deps
  (:source_sync_test source_sync_test.exe))
 (action
  (run %{source_sync_test})))

(executable
 (name start_stop_test)
 (modules start_stop_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias start_stop_test)
 (package liquidsoap)
 (deps
  (:start_stop_test start_stop_test.exe))
 (action
  (run %{start_stop_test})))

(executable
 (name stream_decoder_test)
 (modules stream_decoder_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias stream_decoder_test)
 (package liquidsoap)
 (deps
  (:test_wav ./test.wav)
  (:test_mp3 ./test.mp3)
  (:stream_decoder_test stream_decoder_test.exe))
 (action
  (progn
   (run %{stream_decoder_test} %{test_wav} bla.wav)
   (run %{stream_decoder_test} %{test_mp3} bla.wav))))

(executable
 (name string_test)
 (modules string_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias string_test)
 (package liquidsoap)
 (deps
  (:string_test string_test.exe))
 (action
  (run %{string_test})))

(executable
 (name strings_test)
 (modules strings_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias strings_test)
 (package liquidsoap)
 (deps
  (:strings_test strings_test.exe))
 (action
  (run %{strings_test})))

(executable
 (name timezone)
 (modules timezone)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias timezone)
 (package liquidsoap)
 (deps
  (:timezone timezone.exe))
 (action
  (run %{timezone})))

(executable
 (name types)
 (modules types)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias types)
 (package liquidsoap)
 (deps
  (:types types.exe))
 (action
  (run %{types})))

(executable
 (name unifier_test)
 (modules unifier_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias unifier_test)
 (package liquidsoap)
 (deps
  (:unifier_test unifier_test.exe))
 (action
  (run %{unifier_test})))

(executable
 (name unix_utils_test)
 (modules unix_utils_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias unix_utils_test)
 (package liquidsoap)
 (deps
  (:unix_utils_test unix_utils_test.exe))
 (action
  (run %{unix_utils_test})))

(executable
 (name utils_test)
 (modules utils_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias utils_test)
 (package liquidsoap)
 (deps
  (:utils_test utils_test.exe))
 (action
  (run %{utils_test})))

(executable
 (name version_test)
 (modules version_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias version_test)
 (package liquidsoap)
 (deps
  (:version_test version_test.exe))
 (action
  (run %{version_test})))

(executable
 (name weak_queue_test)
 (modules weak_queue_test)
 (libraries
  liquidsoap_core
  liquidsoap_builtins
  liquidsoap_optionals
  liquidsoap_encoder_formats
  liquidsoap_ffmpeg
  ffmpeg-avutil
  ffmpeg-avcodec
  mm
  mm.base
  mm.audio
  mm.video
  mm.image
  dtools
  duppy
  duppy.stdlib_utils
  threads.posix
  unix))

(rule
 (alias weak_queue_test)
 (package liquidsoap)
 (deps
  (:weak_queue_test weak_queue_test.exe))
 (action
  (run %{weak_queue_test})))

(alias
 (name citest)
 (deps
  (alias binary_strings_test)
  (alias cached_self_sync_test)
  (alias child_support_test)
  (alias content_pcm_s16_clip_test)
  (alias content_test)
  (alias decoder_test)
  (alias doc_cleared_test)
  (alias encoder_pcm_kind_test)
  (alias flush_test)
  (alias frame_checksum_test)
  (alias frame_test)
  (alias frame_video_dimensions_race_test)
  (alias frame_video_dimensions_test)
  (alias generator_test)
  (alias harbor_dedicated_test)
  (alias harbor_group_test)
  (alias harbor_icy_test)
  (alias harbor_store_test)
  (alias http_redirect_downgrade_test)
  (alias http_test)
  (alias is_url)
  (alias json_test)
  (alias large_process_stdout_test)
  (alias meth)
  (alias more_types)
  (alias nullable_of_nullable)
  (alias output_encoded_test)
  (alias output_test)
  (alias parsesrt)
  (alias playlist_basic_test)
  (alias pool_test)
  (alias process_quote_test)
  (alias request_destroy_test)
  (alias request_leak_test)
  (alias runtime_error_kinds_test)
  (alias scheduler_test)
  (alias shared_stream_test)
  (alias source_sync_test)
  (alias start_stop_test)
  (alias stream_decoder_test)
  (alias string_test)
  (alias strings_test)
  (alias timezone)
  (alias types)
  (alias unifier_test)
  (alias unix_utils_test)
  (alias utils_test)
  (alias version_test)
  (alias weak_queue_test)))
