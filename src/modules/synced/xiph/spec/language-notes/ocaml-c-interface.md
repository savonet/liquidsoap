# OCaml and C: notes

Advice for an implementation in OCaml and C. Nothing here is required.

- **`Val_int` and `Int_val`** are both integer conversions, so the compiler accepts one for
  the other. The wrong one stores an untagged value, which OCaml 5 follows as a pointer. It
  looks harmless until the collector runs.
- **Polymorphic variants** are compared by `caml_hash_variant` of their name. Turning a
  configuration into integers in OCaml, before the stub, leaves none of this to C.
- **Exceptions out of a C library's callback** leave by a long jump, and lose what the library
  held. `caml_callback_exn` returns the exception instead.
- **Global roots** keep what they reach. A callback that reaches its own handle through a root
  is never collected. Setting the root only while a call runs avoids it.
- **The custom block's finaliser** must not call the runtime.
- **`caml_alloc_custom_mem`** takes a real size, and paces the collector with it.
- **Releasing the lock** while C holds a pointer into a float array is wrong: the array can
  move. Copy first.
- **`assert` in a stub** ends the process.
- **A frame given to libFLAC by itself** may make it ask for bytes after the frame. What its
  read callback then answers decides the state it is left in.
