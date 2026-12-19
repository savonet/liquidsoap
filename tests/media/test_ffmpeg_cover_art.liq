%include "../test.liq"

# Cover art is metadata, not a video track (stream-description.md §3).

audio_with_cover = argv(default="", 1)
video_with_cover = argv(default="", 2)

def resolves(content_type, fname) =
  request.resolve(content_type=content_type, request.create(fname))
end

audio_only = (blank() : source(audio=pcm(stereo)))
audio_video = (blank() : source(audio=pcm(stereo), video=yuv420p))
video_only = (blank() : source(video=yuv420p))
two_videos =
  source(
    {
      video = source.tracks(video_only).video,
      video_2 = source.tracks(video_only).video
    }
  )
audio_video_copy =
  (source.fail() : source(audio=ffmpeg.copy, video=ffmpeg.copy))

cases =
  [
    (
      "audio with a cover resolves as audio",
      resolves(audio_only, audio_with_cover),
      true
    ),
    (
      "audio with a cover is refused as audio and video",
      resolves(audio_video, audio_with_cover),
      false
    ),
    (
      "audio with a cover is refused as copied audio and video",
      resolves(audio_video_copy, audio_with_cover),
      false
    ),
    (
      "video with a cover resolves as video",
      resolves(video_only, video_with_cover),
      true
    ),
    (
      "a cover is not a second video track",
      resolves(two_videos, video_with_cover),
      false
    )
  ]

failures =
  list.filter(
    fun (c) ->
      begin
        let (name, result, expected) = c
        if
          result != expected
        then
          print(
            "Failed: #{name}"
          )
        end
        result != expected
      end,
    cases
  )

if
  list.length(cases) == 5 and failures == []
then
  test.pass()
else
  test.fail()
end
