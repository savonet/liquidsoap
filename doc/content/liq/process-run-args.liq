# BEGIN
def normalize_protocol(~rlog:_, ~maxtime, arg) =
  normalized = file.temp("normalize", ".wav")
  p =
    process.run(
      timeout=maxtime - time(),
      args=["-o", normalized, arg],
      "normalize-audio"
    )

  p.status == "exit" and p.status.code == 0 ? "tmp:#{normalized}" : null
end

# END

protocol.add(
  "normalize",
  normalize_protocol,
  doc="Normalize audio levels before playback"
)
