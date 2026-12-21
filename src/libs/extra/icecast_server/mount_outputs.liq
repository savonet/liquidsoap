# Mount outputs of icecast.server (mounts.md §1, §4, §8, §9; harbor
# icecast-server.md §2). `icecast.server.mounts.create` builds a mount's entry
# and its harbor output, reading the mount output parameters once; the output
# admits listeners through listeners.liq and follows its feeder, else its
# fallback, switching at the next frame. An output keeps `buffer_size` bytes of
# stream for its listeners: output.harbor's default `buffer`, raised to the
# burst when the burst is larger.
let icecast.server.mounts.buffer_size = 5 * 65535

# A source playing `get()`, switching at once and replaying the metadata of
# the source it switches to. `on_select` is called with the source when the
# mount switches to it.
# @flag hidden
def icecast.server.mounts.follow(~on_select=fun (_) -> (), id, get) =
  s = source.dynamic(id=id, track_sensitive=false, get)
  s.{
    track_sensitive = {false},
    replay_metadata = {true},
    on_select =
      fun (switch) ->
        begin
          on_select(s)
          switch.starting
        end,
    on_leave = fun (_) -> ()
  }
end

# The output `make_output(s)`, built on the server's clock and started, so
# that an output created by a running handler or thread serves at once. `s`
# joins that clock before the output exists: a new output's own clock starts
# by itself and, once started, merges with nothing. The clock `s` joined is
# the one started: another mount may set a new server clock meanwhile. A clock
# stopping with its last output keeps the new one and restarts on the next
# start pass.
# @flag hidden
def icecast.server.mounts.on_server_clock(state, s, make_output) =
  start_server_clock =
    try
      c = state.clock.get()
      c.unify(s.clock)
      {c.start(force=false)}
    catch err do
      icecast.server.log.info(
        state,
        "Taking a new clock: #{err.message}"
      )
      fresh = clock.create(id=state.name)
      state.clock.set(fresh)
      fresh.unify(s.clock)
      {fresh.start(force=false)}
    end
  o = make_output(s)
  try
    start_server_clock()
  catch err do
    icecast.server.log.debug(
      state,
      "Clock not started: #{err.message}"
    )
  end
  o
end

# Muxer options of the container `format` under the parameters `p`.
# @flag hidden
def icecast.server.mounts.muxer_options(p, format) =
  if
    not null.defined(format)
  then
    []
  elsif
    null.defined(p?.muxer_options)
  then
    muxer_options = null.get(p?.muxer_options)
    muxer_options(null.get(format))
  else
    # FFmpeg names a demuxer by all its formats, such as `matroska,webm`.
    defaults = settings.icecast.server.default_muxer_options()
    names = string.split(separator=",", null.get(format))
    list.case(
      list.filter(fun (name) -> list.assoc.mem(name, defaults), names),
      [],
      fun (name, _) -> list.assoc(name, defaults)
    )
  end
end

# The mount's metadata update: its current metadata, history and playlist log
# line, then the metadata event.
# @flag hidden
def icecast.server.mounts.on_metadata(state, entry, metadata) =
  entry.metadata.set(metadata)
  p = state.params.get()
  max_history =
    try
      icecast.server.parameters.mount(p, entry.path).max_history
    catch err do
      icecast.server.log.debug(
        state,
        "Mount #{entry.path} keeps the server's max_history: #{err.message}"
      )
      getter.get(p.max_history)
    end
  title = icecast.server.stats.title(metadata)
  if
    null.defined(title)
  then
    entry.stats.add_title(max_history=max_history, null.get(title))
  end
  state.logs.playlist(
    mount=entry.path,
    listeners=entry.stats.current(),
    metadata
  )
  state.events.metadata.fire(
    bindings=p.event_bindings(),
    mount=entry.path,
    listeners=entry.stats.current(),
    {mount = entry.path, metadata = metadata, listeners = entry.stats.current()}
  )
end

# The `icy-*` identity of the mount's replies (mounts.md §4): its feeder's,
# else the fallback's it follows, else a lingering feeder's.
# @flag hidden
def icecast.server.mounts.identity(feeder, fallback, lingering) =
  if
    null.defined(feeder)
    and (
      null.get(feeder).is_client
      or source.is_ready(null.get(feeder).source)
      or not null.defined(fallback)
    )
  then
    null.get(feeder).identity
  elsif
    null.defined(fallback)
  then
    null.get(fallback).identity
  elsif
    null.defined(lingering)
  then
    null.get(lingering).identity
  else
    []
  end
end

# A new mount entry for `path` under the parameters `p`, without a feeder, its
# output created for the format and encoder of the feeder `template`.
# @flag hidden
def icecast.server.mounts.create(state, p, path, template) =
  mount = icecast.server.parameters.mount(p, path)
  id = string.residual(prefix="/", path) ?? path
  feeder_ref = icecast.server.cell(null)
  lingering = icecast.server.cell(null)

  # The mount's current metadata (mounts.md §8). It is kept apart from the
  # output's last metadata, which a new track clears: a feeder that runs dry
  # and resumes starts a new track, but the mount's metadata stays until the
  # feeder sends new metadata or the mount moves to another source, which
  # empties it until that source's metadata comes.
  metadata = icecast.server.cell([])

  # A feeder that resumes is selected again, which is not a move.
  selected = icecast.server.cell("")

  def on_select(s) =
    if
      s.id() != selected.get()
    then
      selected.set(s.id())
      metadata.set([])
    end
  end

  # Retargeting the fallback the mount follows is a move too, without a switch
  # of the selector.
  fallback_cell = icecast.server.cell(null)

  def set_fallback(fallback) =
    def source_id(f) =
      null.map(fun (f) -> source.id(f.source), f)
    end

    moved = source_id(fallback) != source_id(fallback_cell.get())
    fallback_cell.set(fallback)
    if moved and selected.get() == "#{id}.fallback" then metadata.set([]) end
  end

  fallback_ref = fallback_cell.{set = set_fallback}

  nothing = source.fail()
  selector =
    fallback(
      id="#{id}.selector",
      [
        icecast.server.mounts.follow(
          on_select=on_select,
          "#{id}.feeder",
          fun () -> null.map(fun (f) -> f.source, feeder_ref.get()) ?? nothing
        ),
        icecast.server.mounts.follow(
          on_select=on_select,
          "#{id}.fallback",
          fun () -> null.map(fun (f) -> f.source, fallback_ref.get()) ?? nothing
        )
      ]
    )
  entry_ref = ref(null)
  burst = p.burst_on_connect and mount.burst_size > 0 ? mount.burst_size : 0
  def make_output(selector) =
    output.harbor(
      id="#{id}.output",
      fallible=true,
      keep_listeners=true,
      override_mount=true,
      mount=path,
      port=state.port,
      transport=state.transport,
      timeout=p.client_timeout,
      burst=burst > 0 ? burst : null,
      buffer=max(icecast.server.mounts.buffer_size, burst),
      dedicated_encoder=mount.dedicated_encoder,
      format=template.format.mime,
      accept=fun (listener) ->
        icecast.server.listeners.accept(state, null.get(entry_ref()), listener),
      template.encoder(
        icecast.server.mounts.muxer_options(p, template.format.container)
      ),
      selector
    )
  end

  o = icecast.server.mounts.on_server_clock(state, selector, make_output)

  # The feeder's departure asks once, from any thread, whether the fallback can
  # play. Nothing reads the fallback until then: this keeps the answer current.
  o.on_frame(
    synchronous=true,
    fun () ->
      begin
        followed = fallback_cell.get()
        if
          null.defined(followed)
        then
          ignore(source.is_ready(null.get(followed).source))
        end
      end
  )
  entry =
    {
      path = path,
      output = o,
      insert_metadata = fun (metadata) -> selector.insert_metadata(metadata),
      metadata = metadata,
      format = template.format,
      headers =
        [
          ...list.map(icecast.server.headers.entry, p.http_headers),
          ...list.map(icecast.server.headers.entry, mount.http_headers)
        ],
      stats = icecast.server.stats.mount(),
      sessions = icecast.server.listeners.sessions(),
      feeder = feeder_ref,
      fallback = fallback_ref,
      lingering = lingering,
      started = icecast.server.cell(time()),
      disconnect =
        icecast.server.cell(
          {on_disconnect = mount?.on_disconnect, dump = fun () -> ()}
        ),
      identity =
        fun () ->
          icecast.server.mounts.identity(
            feeder_ref.get(),
            fallback_ref.get(),
            lingering.get()
          ),
      audio =
        fun () ->
          begin
            f = feeder_ref.get()
            {
              channels = null.defined(f) ? null.get(f).format.channels : null,
              samplerate =
                null.defined(f) ? null.get(f).format.samplerate : null
            }
          end
    }
  entry_ref := entry
  o.on_connect(
    synchronous=true,
    fun (listener) -> icecast.server.listeners.connected(state, entry, listener)
  )
  o.on_disconnect(
    synchronous=true,
    fun (listener) ->
      icecast.server.listeners.disconnected(state, entry, listener)
  )
  o.on_metadata(
    synchronous=true,
    fun (metadata) -> icecast.server.mounts.on_metadata(state, entry, metadata)
  )
  entry
end
