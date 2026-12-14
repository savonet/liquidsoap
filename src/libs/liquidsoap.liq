let liquidsoap.chroot = ()

# Export all the files required to install liquidsoap in a root folder. Useful
# for packaging and docker images.
# @category Liquidsoap
def liquidsoap.chroot.make(chroot) =
  def chroot(p) =
    path.concat(chroot, p)
  end

  def mkdir(p) =
    process.run("mkdir", args=["-p", p])
  end

  def cp(source) =
    mkdir(chroot(path.dirname(source)))
    process.run("cp", args=["-rf", source, chroot(source)])
  end

  cp(configure.libdir)
  if file.exists(settings.default_font()) then cp(settings.default_font()) end
  mkdir(chroot(configure.logdir))
  mkdir(chroot(configure.rundir))
  cp(liquidsoap.executable)
  ()
end
