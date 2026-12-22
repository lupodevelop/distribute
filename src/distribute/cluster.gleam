/// Cluster management: start a distributed node, connect to others,
/// check health.
import distribute/cluster_monitor
import distribute/telemetry
import gleam/erlang/process.{type Subject}
import gleam/list
import gleam/otp/actor

// ---------------------------------------------------------------------------
// Error types
// ---------------------------------------------------------------------------

pub type StartError {
  /// Node name failed format validation: must be `<name>@<host>` with
  /// charset `[a-zA-Z0-9_-]+@[a-zA-Z0-9._-]+` and 1..255 bytes.
  InvalidNodeName(String)
  /// Cookie failed format validation: charset `[a-zA-Z0-9_-]+`, 1..255 bytes.
  InvalidCookieFormat(String)
  /// `net_kernel:start/1` reported the node was already running.
  AlreadyStarted
  /// `net_kernel:start/1` failed with a network-related reason
  /// (`network`, `eaddrinuse`, `econnrefused`).
  NetworkError(String)
  /// `net_kernel:start/1` failed with another reason.
  StartFailed(String)
  /// The configured `max_distribution_atoms` budget has been exhausted.
  /// Creating the node-name or cookie atom would exceed the cap. Either
  /// raise `max_distribution_atoms` or stop accepting fresh node names
  /// from the upstream caller.
  StartAtomBudgetExceeded
}

/// Errors from `connect/1`.
///
/// `net_kernel:connect_node/1` returns only `true | false | ignored`.
/// It cannot distinguish "node does not exist" from "unreachable". A
/// `NodeNotFound` variant would be a lie at this layer, so it is not
/// exposed; both cases collapse to `ConnectFailed`.
pub type ConnectError {
  /// The peer was reachable in principle (distribution is up) but
  /// refused or did not answer. Returned by `net_kernel:connect_node/1 = false`.
  ConnectFailed
  /// The local node is not running distribution (`net_kernel` not started),
  /// so `connect_node` declined to even try. Returned by `connect_node = ignored`.
  ConnectIgnored
  /// The supplied name failed format validation (missing `@`, disallowed
  /// charset, length). Carries a human-readable reason.
  InvalidNodeFormat(String)
  /// Connecting would create a fresh node atom but the configured
  /// `max_distribution_atoms` budget is exhausted. Refused before
  /// touching `binary_to_atom`. The VM atom table stays safe.
  ConnectAtomBudgetExceeded
}

pub fn start_error_to_string(err: StartError) -> String {
  case err {
    InvalidNodeName(r) -> "Invalid node name: " <> r
    InvalidCookieFormat(r) -> "Invalid cookie format: " <> r
    AlreadyStarted -> "Node is already started"
    NetworkError(r) -> "Network error: " <> r
    StartFailed(r) -> "Node start failed: " <> r
    StartAtomBudgetExceeded ->
      "Atom budget exceeded (raise config.max_distribution_atoms)"
  }
}

pub fn connect_error_to_string(err: ConnectError) -> String {
  case err {
    ConnectFailed -> "Connect failed (peer unreachable or refused)"
    ConnectIgnored -> "Connect ignored (local node not distributed)"
    InvalidNodeFormat(r) -> "Invalid node format: " <> r
    ConnectAtomBudgetExceeded ->
      "Atom budget exceeded (raise config.max_distribution_atoms)"
  }
}

// ---------------------------------------------------------------------------
// FFI bindings (private)
// ---------------------------------------------------------------------------

/// Returns {ok, nil} | {error, already_started} | {error, {start_failed, R}}
/// etc. maps directly to Result(Nil, StartError).
/// Name/@-validation and cookie-length check are done in Gleam before calling.
@external(erlang, "cluster_ffi", "start_node")
fn start_node_ffi(name: String, cookie: String) -> Result(Nil, StartError)

/// Returns {ok, nil} | {error, connect_failed} | {error, connect_ignored}.
@external(erlang, "cluster_ffi", "connect")
fn connect_ffi(node: String) -> Result(Nil, ConnectError)

@external(erlang, "cluster_ffi", "nodes")
fn nodes_ffi() -> List(String)

@external(erlang, "cluster_ffi", "self_node")
fn self_node_ffi() -> String

@external(erlang, "cluster_ffi", "ping")
fn ping_ffi(node: String) -> Bool

@external(erlang, "cluster_ffi", "is_alive")
fn is_alive_ffi() -> Bool

// ---------------------------------------------------------------------------
// Public API
// ---------------------------------------------------------------------------

/// Start a distributed BEAM node.
///
/// `name` must contain `@` (e.g. `"myapp@127.0.0.1"`).
/// Cookie length and charset are enforced byte-wise by the FFI: any
/// failure surfaces as `InvalidCookieFormat`.
///
/// Atom-budget exhaustion: the FFI emits
/// `AtomBudgetExhausted(<offending input>, AtomBudgetOnStartNode)`
/// before returning, with the actual node name, or the marker
/// `[redacted cookie]` when the cookie was refused. We do not re-emit
/// here because the public unit constructor `StartAtomBudgetExceeded`
/// cannot carry that attribution.
///
/// ## Blocking and OS-level dependencies
///
/// **This call can block.** It delegates to `net_kernel:start/1`,
/// which talks to `epmd` (Erlang Port Mapper Daemon) and resolves
/// the host portion of `name` against the OS resolver. If `epmd`
/// is not running, if DNS is misconfigured, or if the network goes
/// down a moment before the call, the BEAM may hang on a libc
/// resolver timeout for tens of seconds and there is no Gleam-side
/// timeout the library can interpose.
///
/// Mitigations callers can apply:
///
/// - Run `epmd -daemon` before the process boots, and treat its
///   absence as a fatal startup condition rather than something
///   `start_node` should recover from.
/// - Use IP literals (`myapp@127.0.0.1`) when the deployment allows,
///   bypassing DNS entirely.
/// - In container deployments, ensure `/etc/hosts` resolves the
///   chosen host before `start_node` is called.
/// - If the home directory is not writable, also set the cookie on the
///   command line, for example `ERL_FLAGS="-setcookie <cookie>"`.
///   Otherwise Erlang fails to create `~/.erlang.cookie` and the call
///   returns `StartFailed`, even though a cookie was passed here.
///
/// If you cannot accept a potentially long boot wait, supervise the
/// boot itself: spawn a process that calls `start_node`, monitor
/// it, and treat a deadline miss as a startup failure. The library
/// does not bake a timeout in because the right value is
/// deployment-specific (a 2 s timeout is generous for IP literals
/// but a hair-trigger for DNS-backed names).
pub fn start_node(name: String, cookie: String) -> Result(Nil, StartError) {
  start_node_ffi(name, cookie)
}

/// Start the cluster monitor actor. It listens for Erlang node events
/// and broadcasts them to all Gleam subscribers.
pub fn start_monitor() -> Result(
  Subject(cluster_monitor.Message),
  actor.StartError,
) {
  cluster_monitor.start()
}

/// Subscribe a subject to cluster events (NodeUp/NodeDown).
pub fn subscribe(
  monitor: Subject(cluster_monitor.Message),
  listener: Subject(cluster_monitor.ClusterEvent),
) {
  cluster_monitor.subscribe(monitor, listener)
}

/// Unsubscribe from cluster events.
pub fn unsubscribe(
  monitor: Subject(cluster_monitor.Message),
  listener: Subject(cluster_monitor.ClusterEvent),
) {
  cluster_monitor.unsubscribe(monitor, listener)
}

/// Connect to a remote node. Returns `Ok(Nil)` on success.
///
/// ## Atom-table guardrail
///
/// Each call with a previously-unseen node name interns one atom in
/// the BEAM atom table (atoms are never garbage collected, and the
/// table is capped at 1 048 576 entries by default). To prevent a
/// caller, malicious or buggy, from exhausting the table by
/// looping over millions of valid-looking names, every fresh atom
/// creation is **counted against `config.max_distribution_atoms`**.
///
/// The check is atomic (`atomics:add_get/3`) and lock-free. Once the
/// budget is reached, this function returns
/// `Error(ConnectAtomBudgetExceeded)` *before* `binary_to_atom/2` is
/// called: the VM atom table cannot be exhausted through this path.
///
/// Default budget: 10 000 fresh atoms over the process lifetime.
/// 10x a generous cluster size, four orders of magnitude below the
/// VM cap. Tune via `config.configure(... max_distribution_atoms:)`.
pub fn connect(node: String) -> Result(Nil, ConnectError) {
  // Format/charset/byte-size validation is delegated to the FFI
  // (`is_valid_node_name/1`); a Gleam-side `string.contains("@")`
  // duplicate is not necessary and would diverge on edge inputs
  // (e.g. multi-byte codepoints) from the byte-wise FFI check.
  case connect_ffi(node) {
    Error(ConnectAtomBudgetExceeded) -> {
      telemetry.emit(telemetry.AtomBudgetExhausted(
        node,
        telemetry.AtomBudgetOnConnect,
      ))
      Error(ConnectAtomBudgetExceeded)
    }
    other -> other
  }
}

/// List all currently connected nodes.
pub fn nodes() -> List(String) {
  nodes_ffi()
}

/// Get the current node's name.
pub fn self_node() -> String {
  self_node_ffi()
}

/// Ping a remote node. Returns `True` if it responds.
///
/// Subject to the same `config.max_distribution_atoms` guardrail as
/// [`connect`](#connect): once the fresh-atom budget is exhausted,
/// `ping` returns `False` (cannot reach) without touching the VM
/// atom table.
pub fn ping(node: String) -> Bool {
  ping_ffi(node)
}

/// Whether this node is running BEAM distribution.
///
/// Backed by `erlang:is_alive/0`, which is the authoritative signal.
/// It returns `true` iff `net_kernel` has been started. Previous versions
/// compared the string form of the node name against `"nonode@nohost"`,
/// which would lie if the runtime ever changed that placeholder.
pub fn is_distributed() -> Bool {
  is_alive_ffi()
}

/// Number of currently connected nodes.
pub fn connected_count() -> Int {
  list.length(nodes())
}

/// Whether this node has at least one connected peer.
///
/// This is a topology check, not a health check: a single-node deployment
/// is operationally fine and will return `False` here.
pub fn has_peers() -> Bool {
  is_distributed() && nodes() != []
}

/// Deprecated alias for `has_peers/0`, kept for compatibility with direct
/// `distribute/cluster` imports from pre-facade code.
pub fn is_healthy() -> Bool {
  has_peers()
}

// ---------------------------------------------------------------------------
// Cluster health
// ---------------------------------------------------------------------------

pub type ClusterHealth {
  ClusterHealth(
    self_node: String,
    is_distributed: Bool,
    connected_nodes: List(String),
    connected_count: Int,
    reachable_nodes: List(String),
    unreachable_nodes: List(String),
  )
}

/// Check which connected nodes answer a remote call, all in parallel.
///
/// See also: `has_peers/0` (boolean topology shortcut), `is_healthy/0`
/// (compatibility alias), `is_distributed/0`, `ping/1` (single node).
///
/// Takes at most 8 seconds whatever the cluster size: a node that has not
/// answered by then is reported as unreachable. `reachable_nodes` and
/// `unreachable_nodes` keep the order of `connected_nodes`.
pub fn health() -> ClusterHealth {
  let self = self_node()
  let is_dist = is_distributed()
  case is_dist {
    False ->
      ClusterHealth(
        self_node: self,
        is_distributed: False,
        connected_nodes: [],
        connected_count: 0,
        reachable_nodes: [],
        unreachable_nodes: [],
      )
    True -> {
      let connected = nodes()
      let #(reachable, unreachable) =
        partition_reachable(connected, health_deadline_ms)
      ClusterHealth(
        self_node: self,
        is_distributed: True,
        connected_nodes: connected,
        connected_count: list.length(connected),
        reachable_nodes: reachable,
        unreachable_nodes: unreachable,
      )
    }
  }
}

const health_deadline_ms: Int = 8000

/// Split connected nodes into those that answer within `timeout_ms` and
/// those that do not, preserving order.
@external(erlang, "cluster_ffi", "partition_reachable")
@internal
pub fn partition_reachable(
  nodes: List(String),
  timeout_ms: Int,
) -> #(List(String), List(String))
