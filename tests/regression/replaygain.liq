%include "../test.liq"

enable_replaygain_metadata()
s = single("../media/@wav[stereo].wav")
s = normalize_track_gain(s)
s.on_track(synchronous=true, fun (_) -> test.pass())
output.dummy(fallible=true, s)
