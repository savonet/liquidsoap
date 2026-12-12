music = playlist("~/Music")

now_playing = ref([])

# Slow work: it only ever runs in the task, one call at a time.
def publish() =
  ignore(
    http.post(
      "https://example.com/now-playing",
      data=json.stringify(now_playing())
    )
  )
end

task = thread.task(publish)

# The callback records the latest metadata and wakes the task up.
def remember(m) =
  now_playing := m
  task.wake_up()
end

music.on_metadata(synchronous=true, remember)
output.dummy(music)
