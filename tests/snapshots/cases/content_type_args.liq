# Every form a content type argument takes. Parsing only: content types belong
# to the streaming core, so typechecking fails without it.
def f(s) =
  ignore((s : source(audio=pcm(stereo))))
  ignore((s : source(audio=pcm("5.1"))))
  ignore((s : source(video=yuv420p(width=1280, height=720.))))
  ignore((s : source(video=yuv420p(alpha=true))))
  ignore((s : source(video=yuv420p(alpha=false))))
end
