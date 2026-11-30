# The help of a function documented with `@docof` lists the methods of the
# function it copies, even when its own result does not carry their
# descriptions, and the comment's own tags win over the copied ones.

# @docof file.watch
def watch(name, handler) =
  watcher = file.watch(name, handler)
  ().{unwatch = watcher.unwatch}
end

# @docof file.watch
# @category Interaction
# @method unwatch Stop watching.
def watch_override(name, handler) =
  watcher = file.watch(name, handler)
  ().{unwatch = watcher.unwatch}
end
