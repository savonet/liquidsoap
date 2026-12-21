(* A probe made for a caller outside the streaming thread stops no clock, and a
   tick issued from inside another clock's tick stays inside it. *)

class probed ~can_generate id =
  object
    inherit Debug_sources.fail id
    method! can_generate_frame = can_generate ()
  end

let passive id =
  let clock =
    Clock.create ~sync:`Passive ~owner:{ Clock.kind = "test"; id } ()
  in
  Clock.start ~force:true clock;
  clock

let wake clock source =
  Clock.unify ~pos:None source#clock clock;
  source#content_type_computation_allowed;
  ignore (source#wake_up (source :> Clock.source))

let raising_probe () =
  let clock = passive "raising_probe" in
  let probes = ref 0 in
  let can_generate () =
    incr probes;
    failwith "broken probe"
  in
  let source = new probed ~can_generate "raising" in
  wake clock source;
  assert (not source#is_ready);
  Clock.tick clock;
  assert (!probes = 1);
  assert (Clock.started clock);
  assert (not source#is_ready);
  Clock.tick clock;
  assert (!probes = 2)

let nested_tick () =
  let outer = passive "outer" and inner = passive "inner" in
  let source = new probed ~can_generate:(fun () -> true) "outer_source" in
  wake outer source;
  let nested = ref false in
  Clock.on_tick outer (fun () ->
      Clock.on_tick inner (fun () ->
          assert (Clock.animating inner);
          assert (Clock.animating outer);
          assert source#is_ready;
          nested := true);
      Clock.tick inner;
      assert (not (Clock.animating inner)));
  Clock.tick outer;
  assert !nested;
  assert (not (Clock.animating outer))

let () =
  Frame_settings.lazy_config_eval := true;
  raising_probe ();
  nested_tick ();
  print_endline "outside_probe_test passed!"
