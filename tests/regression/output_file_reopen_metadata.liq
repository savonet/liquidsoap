%include "../test.liq"

# reopen_on_metadata names and opens each file after the piece whose metadata
# triggered it, also when several tracks start within one frame, and on_reopen
# runs once that file exists.

settings.frame.duration := 0.1

dir = file.temp_dir("output_file_reopen_metadata")
on_cleanup({file.rmdir(dir)})

titles = ["a", "b", "c"]

def file_of(title) =
  "#{dir}/#{title}.wav"
end

def titled(title, length) =
  metadata.map(
    insert_missing=true,
    fun (_) -> [("title", title)],
    once(sine(duration=length))
  )
end

s = sequence([titled("a", 0.01), titled("b", 0.01), titled("c", 0.3)])

clock.assign_new(sync="none", [s])

reopens = ref(0)

def on_reopen() =
  reopens := reopens() + 1
  opened = list.filter(fun (title) -> file.exists(file_of(title)), titles)
  if
    list.length(opened) != reopens()
  then
    test.fail(
      "on_reopen #{reopens()}: files present: #{opened}"
    )
  end
end

def on_stop() =
  missing = list.filter(fun (title) -> not file.exists(file_of(title)), titles)
  if
    missing != []
  then
    test.fail(
      "missing files: #{missing}"
    )
  elsif
    reopens() != 3
  then
    test.fail(
      "on_reopen ran #{reopens()} times"
    )
  else
    test.pass()
  end
end

o =
  output.file(
    fallible=true,
    reopen_on_metadata=fun (_) -> true,
    %wav,
    "#{dir}/$(title).wav",
    s
  )

o.on_reopen(synchronous=true, on_reopen)
o.on_stop(synchronous=true, on_stop)
