enable_replaygain_metadata()

s = normalize_track_gain(playlist("~/playlist"))

# END
output.dummy(fallible=true, s)
