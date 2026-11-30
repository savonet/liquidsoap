# The help of a function documented with `@docof` lists the methods of the
# function it copies, even when its own result does not carry their
# descriptions.

# @docof file.watch
def watch(name, handler) =
  watcher = file.watch(name, handler)
  ().{unwatch = watcher.unwatch}
end
