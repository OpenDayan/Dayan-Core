# Resource HW Scheduler

Implemented against the current `riscv-tensor-extension-spec` working tree
(HEAD `82d502f`, including its uncommitted `WAIT_PHASE` and masked initialization
updates), especially `src/CN/Instruction/01.Basic/TCSR/04.resource-scheduler.adoc`,
`01.produce+bar.adoc` and Context2.
`ResourceGlobalMgr` owns the shared resource state. Each
`ResourceLocalScheduler` keeps a scheduling snapshot and connects to it through
the `ShareResourcePort` request/response interface.

## Scope

`RVTNGTop` instantiates `ResourceLocalScheduler` and connects its CSR, unit
Produce, completion, token and interrupt paths. MAT, LSU, VEC and MACRO use
their real execution-unit scoreboards. Existing execution pipelines retain
`TensorInst` and add only `ScoreboardComp.isResource` to their completion
interface. Legacy MAT/VEC/VPU scoreboards continue to mark ordinary completions.

`RVTNGTop`, `RVTNGTestTop` and `RVTNGTopDemo` expose `sharedResource` and
`resourceClear`. The cluster owner instantiates `ResourceGlobalMgr` externally
and connects each core's `sharedResource` port to one `io.clients` port. The
existing standalone `sim/src/main.cpp` ties this unconnected shared interface
inactive; Local Resource works there, while Shared operations require a cluster
connection. The two-core Chisel integration test provides that connection.

All Resource code lives in `src/main/scala/rvtng/res`. Each hardware module has
its own same-named file. Shared Bundles and operation encodings are grouped in
`ResourceTypes.scala`; CSR definitions live in `ResourceTcsr.scala`. Common
Wait checks live in the `ResourceTable` companion object. Tests and their
hardware harness live under `src/test/scala/rvtng/res`.

- `ResourceLocalScheduler`: Context2, Resource TCSRs, physical Produce snapshots,
  None-Scheduling Queue, configurable Issue Queue, local state and the shared
  Try-Alloc request/response state machine.
- `ResourceGlobalMgr`: cluster-owned, round-robin shared-table arbitration,
  atomic checks/updates and one response slot per core. It is not instantiated
  inside either `RVTNGTop` or `ResourceLocalScheduler`.
- `ResourceTable`: the common 32-entry state machine used by both modules.

## Queue Capacity

| Parameter | Default | Meaning |
| --- | --- | --- |
| `waitEntries` | 64 | Total registered, unissued Wait capacity across both queues; configurable from 1 to 64. |
| `issueEntries` | 16 | Wait entries that participate in scheduling; configurable from 1 to 16 and no greater than `waitEntries`, matching the spec's scheduling-window limit. |
| `produceDepth` | 32 | Pending Resource Produce descriptors per execution unit. |
| `tokenEntries` | 32 | Resource token slots retained until software pops them; reduced capacity is used only by scheduler unit tests. |

`RVTNGTopConfig.resourceIssueEntries` and `resourceWaitEntries` expose the first
two settings. The generation flow forwards system properties with the same
names under `rvtng.`. The architectural configuration is 64 registered Waits
and up to 16 scheduling entries; reduced total capacity is for small test or
implementation configurations.

Every accepted Wait first enters `nonSchedulingQueue`, the None-Scheduling
Queue. Its head moves to the Issue Queue when a slot is available. Entries
outside the Issue Queue do not check dependencies or compete for issue, even
when they are runnable and have a higher QoS. Moving between queues preserves
registration order and does not release a Wait credit. Credits return only
when a Wait actually issues.

## State And Scheduling

Each authoritative entry has READY (`valid`), BUSY (`busy`), an 8-bit remaining
Consumer count and a phase bit. FREE has both state bits clear. The core keeps
only `valid`, `busy` and `phase` for each shared entry, packed as three 32-bit
maps; shared counts exist only in the central scheduler.

`phase` is the Resource lifecycle code. It remains unchanged while one
lifecycle moves from FREE to BUSY to READY, including non-final consumption.
The final consumption changes READY to FREE and flips `phase`, starting the
next lifecycle. `WAIT_PHASE` (`0x037`) holds a 64-bit expected-phase bitmap.
Every `WAIT_READY` input must be READY and match its expected phase; zero means
Phase 0, not disabled comparison. An election Wait may become a PRODUCER on
FREE or a CONSUMER on READY only when its resource matches the software-specified
phase. Ordinary `WAIT_FREE` outputs do not compare phases.

Wait registration and Resource Produce acceptance resolve logical masks through
Context2. Context2 resets to `0x200400`: both windows have BASE=0, COUNT=32,
matching cmodel. The current ISA text does not specify a Context2 reset value.
Physical Produce descriptors are queued per unit, independently of later
context switches. Produce acceptance and forwarding to the unit are one
handshake; only then does CONSUME_READY clear. Unit completion pops the matching
descriptor. Resource Produce reads return zero immediately without reaching the
unit, and completed Resource Produces never create tokens.

Wait admission accounts for the None-Scheduling Queue and Issue Queue.
Issue Queue entries remain packed in registration order.
Selection uses signed 3-bit QoS, then the earliest eligible entry. Removing an
entry shifts only its younger successors. No wrapping age counter is needed.
Wait issue checks READY inputs without decrementing them; Produce completion
performs the eventual input decrements and output publication atomically. A
final input decrement also flips that Resource's `phase`; output publication
does not change it.

Wait registration snapshots `WAIT_FREE`, `WAIT_READY`, `WAIT_QOS` and
`WAIT_PHASE`. The effective phase bits (`WAIT_PHASE & WAIT_READY`) map through
the same Context2 windows as the dependency masks. All four staging registers
clear only after a legal WAIT is accepted; rejected or backpressured writes
preserve them. Later staging writes or context switches cannot change the
registered physical masks or phases. Both local and shared elections register
without sampling the current resource phase or requesting a shared snapshot.

Software can submit the next expected phase while the old generation is still
READY. The Wait remains blocked through the final consume, FREE and BUSY, and
can issue after publication of the expected generation. Each buffer's phase
must follow its own completed lifecycles. The one-bit phase can wrap, so software
must prevent pending participants from being overtaken by two full lifecycles.
Phase matching does not reserve consumer credits or decrement counts at issue.

## Shared Protocol

All masks on this interface address the 32 **physical shared** resources.
Responses return in request order without transaction IDs. The local shared
controller waits for each response before starting another shared transaction;
instruction admission proceeds independently.

| Operation | Fields | Result |
| --- | --- | --- |
| `tryAlloc` | `ready`, `free`, 32-bit expected `phase` bitmap | Atomically check all dependencies, including every READY input's phase, and reserve outputs without changing their lifecycle codes. Election Producers and Consumers also require a matching phase. Contention or phase mismatch returns `success=0, error=0`, without modifying any entry. |
| `produce` | `ready` is the consume mask; `publish` is zero or one-hot; `consumers` is the output count | Check every input/output, then consume and publish together. Invalid state returns `success=0, error=1`, without modifying any entry. |
| `snapshot` | No resource masks required | Return the current state without modifying it. |

Every response carries `success`, `error`, election `role` and a post-operation
state snapshot. The central scheduler accepts a request only when its client's
response queue has space. Another client's stalled response does not block it.
The central request handshake is the shared-table serialization point.

For a mixed local/shared transaction, the core:

1. Checks the local half and, for Wait, reserves space in its token
   output queue. Selecting an Issue Queue entry starts Try-Alloc; it does not
   yet issue the Wait or remove its entry.
2. Locks the selected command in `sendReq`, holds `shared.req` stable across
   backpressure, then enters `waitResp` after the request handshake. Both states
   block subsequent Wait issues and Produce completions. CSR reads and staging
   writes, Wait registration, Produce input and NSQ-to-IQ refill continue subject
   to their own queue capacities. The selected Wait stays in the IQ, so only its
   index needs to be retained alongside the Local/Shared commands.
3. `ResourceGlobalMgr` atomically checks the whole shared mask and updates it on
   a successful request. Its response reports success or failure and carries
   the resulting state snapshot.
4. On a successful response handshake, the core commits the local half,
   enqueues the Wait token and removes its Issue Queue entry in the same cycle.
   A failed allocation refreshes the shared copy and retains the Wait for retry,
   without updating local resources or emitting a token. Either response unlocks
   subsequent scheduling. An invalid Produce retires with an error pulse and no
   local update.

The checked local resources cannot change before commit, and the reserved token
slot cannot be taken by another transaction. Thus a central grant never requires
rollback or a second commit message. The shared controller pauses scheduling
during shared latency; it does not serialize the instruction input pipeline.
Local-only Waits can issue every cycle. IQ removal and NSQ refill can occur in
the same cycle even when the IQ starts full, including a one-entry IQ. The token
queue likewise accepts a replacement when its full queue is popped.

Shared copies are scheduling hints, never authority to allocate or consume.
Failed attempts refresh them. When locally eligible entries are blocked by a
shared copy, snapshot probes alternate with useful work, or repeat while idle.
This prevents stale negative copies from blocking progress and prevents an
unavailable shared resource from monopolizing the core. QoS selection uses the
most recently observed shared state; every shared issue is checked again by the
central scheduler.

## Clear Interface

`LOCAL_RESOURCE_INIT` (`0x035`) accepts a 32-bit physical Local Resource mask;
high bits are reserved and writing zero is a no-op. It initializes selected
entries to FREE, count zero and Phase 0 without Context2 remapping. Per-resource
use counts track registered Waits through token pop and Produce descriptors
through completion. A pending shared Produce retains its local mask until its
response returns. A mask that intersects these users, or sets a reserved bit,
fails atomically. Unrelated Waits, Produces and tokens do not prevent a masked
initialization, including during a shared transaction. A legal initialization
waits one cycle if a shared response commits to the local table that cycle.
Runtime must also finish users not represented in these queues
before reassigning the selected resources.

Both schedulers expose `clear`. On the local scheduler it clears the 32-entry
Local table and the cached Shared state. New CSR and shared request handshakes
are blocked during the clear cycle. An already accepted shared request is
drained, and its response cannot restore the cleared state or commit local
updates. Per-unit descriptor queues retain enough ordering information to drain
pre-clear Produce completions without applying them to new allocations.
Registered Wait entries are currently retained across external `clear`.

The central scheduler exposes a 32-bit `clear` mask as its table-clear control.
Each set bit directly clears the corresponding shared entry and blocks new
requests for that cycle. The cluster owner ensures that prior resource users
and accepted transactions have drained.
Clearing one core's Shared copy does not clear the authoritative shared table.

## Top-Level Connections

`RVTNGInstDispatch` sends Context2 (`0x011`), Resource Produce (`0x020-0x02f`)
and Wait/helper CSRs (`0x030-0x037`) exclusively to LocalScheduler. Exact full
address decoding prevents aliases with ordinary Produce/Bar and Context1.
Only accepted, implemented-unit Resource Produce writes are forwarded to the
selected unit; reads return zero locally. Disabled units have no descriptor or
completion ports and their Resource Produce accesses raise an error.

`RVTNGTop.connectUnit` merges the ordinary unit request and Resource Produce
request while preserving frontend order. It splits completions using
`isResource`: ordinary completions enter `RVTNGScoreBoard`, Resource completions
return to the matching LocalScheduler port. Port order is MAT, VEC, LSU, MACRO
(`2, 3, 1, 4`), with disabled units removed from the resource side.

`RVTNGScoreBoard` arbitrates the original per-unit token queues and the resource
token queue. The resource path has no extra buffering: its 32 slots remain
reserved until a Produce/Bar[0] read pops them. Ordinary tokens set ROLE=0;
resource roles are preserved. Empty polls leave TOKEN_EXT unchanged; a valid
token with value zero still updates TOKEN_EXT. Writes to Produce/Bar[0] have no
response and do not pop tokens.

`resource_scheduler_error` enters the existing tensor interrupt controller.
Synchronous errors carry the rejected CSR address; asynchronous completion
errors carry the corresponding Resource Produce address. No `quiescent` input
is needed. LOCAL_RESOURCE_INIT checks pending Waits, Produces and resource
tokens against the selected physical mask; software must drain other users
of those resources before initialization.

Cluster integration connects `core.sharedResource <> globalMgr.io.clients(i)`.
The ControlXbar register at `0x6000` drives the 32-bit
`globalMgr.io.clear` mask after draining users and accepted transactions.
Writing a set bit clears the corresponding physical shared-resource entry.

## Cmodel Compatibility

The earlier scheduler was checked against `~/rvtng-cmodel` using its actual
`core_context_t::fetch_one`, IPC responses and all four execution threads,
as well as scheduler unit tests.
The accompanying cmodel changes fix complete-address decoding, duplicate CSR
delivery, invalid Produce forwarding, Context2 validation, CONSUME_READY reads,
QoS masking and initialization with unpopped resource tokens.
The `WAIT_PHASE` and masked initialization changes are validated by RTL tests;
cmodel compatibility for this revision has not been revalidated.

The shared test scenarios check the same observable sequence in RTL and cmodel:

| Scenario | Expected behavior |
| --- | --- |
| LSU -> MAT -> VEC -> MACRO dependency chain | Each completion publishes the next resource, consumes its inputs and emits no extra token; ordinary Produce still returns its marker. |
| Zero election token and empty polling | A valid zero token records PRODUCER; later empty polling preserves that role. |
| Context2 overflow and malformed Produce | Reject the operation, preserve the previous window and keep the next legal descriptor correctly matched. |
| Publishing an already READY resource | Report the Produce CSR address from the asynchronous error path. |
| Two cores reserving Shared[0] | Only one reservation succeeds; the other Wait survives and issues after the final consumption. |
| Mixed Local/Shared completion | Input release and output publication become visible together. |
| 32 unpopped Wait tokens | All 32 reservations issue and the last resource can be published; LOCAL_RESOURCE_INIT still rejects unpopped resource tokens. |

Compatibility is architectural, not cycle equivalence. RTL uses req/resp,
cached shared state and retries; cmodel serializes shared-table operations under
one cluster mutex. RTL ordinary tokens use per-unit 16-entry queues plus 32
resource slots; cmodel uses a common 32-entry queue. Arbitration latency,
backpressure and the order of independent completions can therefore differ.
Both meet the Produce/Bar guarantee of at least 32 combined unpopped tokens
(with at most two ordinary Produce markers per unit). Resource tokens alone
can occupy all 32 entries without depending on unused ordinary-unit queues.

Interrupt source numbers are implementation metadata: RTL assigns them from
the enabled units' placement order and exports a source map; cmodel currently
uses `resource_scheduler_error=38`, matching the generated default full RTL
configuration. For configurations with units removed or different VecGroup
counts, use the generated `top.RVTNGTestTop.interrupts.csv` source map. External
`resourceClear` and cluster MMIO integration are RTL control interfaces, not
additional Resource instructions implemented in cmodel.

## Validation

```sh
./mill --no-server test.testOnly rvtng.utils.InstScoreboardSpec rvtng.res.ResourceTableSpec rvtng.res.ResourceGlobalMgrSpec rvtng.res.ResourceLocalSchedulerSpec
./mill --no-server test.testOnly rvtng.res.ResourceIntegrationSpec rvtng.top.RVTNGInstDispatchSpec rvtng.top.RVTNGInterruptIntegrationSpec
make -C ../rvtng-cmodel test
```

The cluster harness connects two schedulers to real `InstScoreboard` instances
and one central scheduler. Tests cover completion watermarks and routing flags,
Context2 and consume snapshots, full 8-bit counts, QoS/age ordering, 64-entry
backpressure, 1/3/16-entry scheduling windows, queued runnable Waits outside the
Issue Queue, lifecycle-code transitions, producer election generations,
READY-time election Consumers, software-selected future elections, per-input
phase matching and Context2 mapping, delayed final consumption, stale shared
phase rejection, per-resource initialization ownership, cross-core reservation races and
retry after release, mixed-operation failure on either side, shared
request/response backpressure and locking of younger Issue Queue entries,
stale-copy progress under local load, malformed commands, table clearing and
late completions after clear.

`ResourceIntegrationSpec` instantiates actual RVTNGTop cores and an external
GlobalMgr. It covers all four unit routes, unified token behavior, response
backpressure, error reporting, disabled-unit configurations and cross-core
allocation retries. `rvtng-cmodel/tests/resource_integration_test.cpp` runs the
matching local/shared chains through real core IPC and execution-unit threads.
The RTL core test exercises CSR and scoreboard paths with idle datapaths;
instruction watermark and delayed task completion behavior is also covered
by the existing InstScoreboard and execution-unit tests.
