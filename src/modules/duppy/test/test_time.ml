module Time = Duppy.Time

let checks = ref 0

let check name condition =
  incr checks;
  if not condition then begin
    Printf.printf "FAIL: %s\n%!" name;
    exit 1
  end

let rate = 44100
let frame = 1024

let () =
  check "one second of periods is exactly one second"
    (Time.equal (Time.of_count ~rate rate) (Time.of_seconds 1.));
  (* 2.5 years of 1024-sample frames: count * 1e9 would overflow. *)
  let ticks = 3_400_000_000 in
  let span = Time.of_count ~rate (ticks * frame) in
  let seconds = float (ticks * frame) /. float rate in
  check "a long count converts without overflow"
    (Float.abs (Time.to_seconds span -. seconds) < 1e-6);
  check "converting back gives the whole frames"
    (Time.to_count ~rate span / frame = ticks);
  check "a frame not a whole number of nanoseconds rounds up"
    (Time.equal (Time.of_count ~rate frame) (Time.of_seconds 0.023219955));
  let later = Time.(now () + of_seconds 1.) in
  check "now advances by what is added" Time.(later > now ());
  let never = Time.(now () + of_seconds infinity) in
  check "an infinite delay is later than any finite one"
    Time.(never > now () + of_seconds 1e9);
  check "a delay too large for nanoseconds is still in the future"
    Time.(now () + of_seconds 5e9 > now ());
  check "NaN counts as an infinite delay"
    Time.(equal (of_seconds nan) (of_seconds infinity));
  check "a span from the far past saturates"
    Time.(now () - of_seconds neg_infinity > zero);
  Printf.printf "time: %d checks passed\n%!" !checks
