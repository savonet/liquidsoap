%include "../test.liq"

# Metadata that several inputs carry at the same position is merged.

a =
  metadata.map(
    insert_missing=true,
    fun (_) -> [("title", "a")],
    once(sine(duration=0.5))
  )
b =
  metadata.map(
    insert_missing=true,
    fun (_) -> [("artist", "b")],
    once(sine(duration=0.5))
  )
s = add([a, b])
seen = ref([])
s.on_metadata(synchronous=true, fun (m) -> seen := [...seen(), m])

clock.assign_new(sync="none", [s])
o = output.dummy(fallible=true, s)
o.on_stop(
  synchronous=true,
  fun () ->
    begin
      merged =
        list.exists(fun (m) -> m["title"] == "a" and m["artist"] == "b", seen())
      if
        merged
      then
        test.pass()
      else
        test.fail(
          "no metadata with both labels, got #{seen()}"
        )
      end
    end
)
