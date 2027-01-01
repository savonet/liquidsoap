a = single("video.mkv")
b = single("video.mkv")
output.file(%ffmpeg(format = "mp4", %video(codec = "libx264")), "/tmp/a.mp4", a)
output.file(%ffmpeg(format = "mp4", %video(codec = "libx264")), "/tmp/b.mp4", b)
