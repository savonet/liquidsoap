# OCaml and C: notes

Part B. About this implementation's language, not about the bindings'
behaviour.

- **`Val_int` and `Int_val`.** Both are integer conversions, so the compiler
  accepts one for the other. The wrong one stores an untagged value. OCaml 4
  tolerated some of these as out-of-heap pointers; OCaml 5 follows them and
  crashes. They look harmless until the collector runs.
- **An OCaml option passed to C** is `Val_int(0)` or a one-field block. An
  optional integer given as `unit` is also `Val_int(0)`, so "absent" and 0 are
  the same value.
- **Polymorphic variants** are compared by `caml_hash_variant` of their name.
  A constant one is an immediate. A control declared with a plain argument where
  the C code expects a reference compiles, and dereferences an integer.
- **A pointer into an OCaml-owned packet** is valid only as long as the packet is
  reachable. Keeping the C structure is not keeping the value.
- **Exceptions out of a C library's callback** leave by a long jump. Memory the C
  library held for that call is lost and its state is wherever it stopped.
- **Global roots** keep what they reach. A callback that reaches its own handle
  through a root is never collected. They must also be unregistered before the
  memory that holds them is freed, on failure paths too.
- **Two finalisers.** `Gc.finalise` runs while the value is still usable and can
  remove roots; the custom block's own finaliser runs last and must not call the
  runtime.
- **`caml_alloc_custom`'s last arguments** set how fast the collector reacts.
  States of hundreds of kilobytes declare a token amount.
- **Registered threads.** A thread OCaml did not create is registered on its first
  callback, and unregistered by a pthread key destructor. `caml/threads.h` needs
  the systhreads library, which `flac` uses but does not name.
- **Releasing the lock** while the C code holds a pointer to an array's contents
  is right only for big arrays and custom blocks.
- **`assert` in a stub** ends the process.
