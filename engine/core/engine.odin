package core

import "base:intrinsics"
import "core:math"
import "core:mem"
import "core:sync"
import "engine:abi"

// Engine core: sample-accurate start, parameter set and free inside one
// block-processing function. Single-threaded and testable without threads;
// Task 7 wraps it with a control thread and rings.
//
// Control side (may allocate): engine_init, engine_destroy, engine_make_node,
// engine_free_node.
// RT side (never allocates, locks, waits, makes system calls or touches the
// loader or `context`): rt_post, rt_process_block. Both are "contextless".
//
// Scheduling model
// - Times in messages are render times (speaker time minus output_latency).
//   RT_ASAP (min(i64)) means "as soon as possible": offset 0 of the next block,
//   no late report, frac 0. (Render time -1 is a real time during the first
//   output_latency samples, so the protocol's -1 is mapped to RT_ASAP by the
//   control thread in Task 7.)
// - Messages live in a preallocated pool of max_pending slots (Rt_Body). The
//   pending heap holds small keys (time, post order, slot), so same-time
//   messages keep send order and a pop copies 24 bytes, not the message.
//   The control side takes slots (and array chunks) from free lists it alone
//   owns; the RT side hands each slot back, once the message has been applied,
//   through the `returns` ring, and engine_reclaim (control side) puts it and
//   its chunks back on the free lists. The RT side never touches a free list.
// - A Set's values: one inline (Rt_Body.value) when there is one; more go in
//   a chain of ARRAY_CHUNK_VALUES-value chunks from the array chunk pool
//   (Engine_Config.array_values values in all). When too few chunks are free
//   the message cannot be built (engine_make_body returns false; the control
//   side refuses the SET_PARAM with an error naming the array pool).
// - rt_post (one thread playing both sides: tests) reclaims, builds and posts;
//   rt_tick (control.odin) posts the slots the control side sends (rt_post_slot).
// - Rt_Start also links the node into the node list immediately, as Pending.
//   A node can be linked once: a second Start for it is refused.
//   The list is in post order, and that is the processing order.
//   It becomes Running when its Start pops, at the start offset.
// - A message whose time is before the current block applies at offset 0 and
//   appends Late{node_id, late_by} to late_out (overflow: dropped, counted in
//   late_dropped). Every late message is counted in late_events, whether its
//   report fits or not. late_events and late_dropped are written only here,
//   with relaxed atomic stores, so the control thread may read them (STATUS).
//   A late Start gets start_frac 0 (its phase is meaningless).
// - Sub-sample fracs: rt_post moves floor(frac) into the time (so any finite
//   frac, including >= 1 or negative, lands in [0, 1)), then rounds it to f32
//   once; a frac that would round to 1.0 carries into the time (time + 1,
//   frac 0). Non-finite fracs (NaN, inf) and |frac| >= 2^31 become 0. Late and
//   RT_ASAP events carry frac 0. engine_make_node splits start_frac the same
//   way (floor carried into start_time) but keeps it f64.
// - Frees end at the integer sample `time` (frac ignored): the node's last
//   call has frames = offset - start and it is Done after that block.
//   Events at or after the free offset are dropped from its list.
// - Set/Free for an unknown or Done node, or for a node already being freed,
//   are ignored (the control thread validates ids). Set with an out-of-range
//   parameter index is ignored.
// - Set aimed at a Pending node (time before its start) is kept in the node's
//   event list and applies at its start offset, in send order; its frac is
//   reset to 0 (it takes effect exactly at the node's start).
// - Free aimed at a Pending node (time at or before its start): the node never
//   runs; when its Start pops it goes straight to Done -> garbage. A Free at
//   the same time as the start but posted after it gives a zero-frame block:
//   process is not called, same outcome.
// - Per-node events: capacity NODE_EVENT_CAPACITY per block (more for a
//   Pending node, accumulated until it starts); overflow is dropped and counted
//   in node.events_dropped and e.events_dropped. Events are packed back to
//   back, each param_event_size(count) bytes; a node's buffer holds
//   NODE_EVENT_CAPACITY events of its synthdef's largest (max_event_size), so
//   the count is the only limit. An array parameter's Set carries all its
//   values (at most abi.MAX_ARRAY_LENGTH), and its event sets every element
//   at one offset. A Set whose count exceeds its parameter's limit is ignored
//   (the control side checks it first).
// - Garbage: Done nodes leave the node list into garbage_out (capacity
//   max_nodes). rt_tick (control.odin) empties garbage_out after every block
//   into the RT -> control ring or its intrusive overflow list
//   (Node.garbage_next), and at most max_nodes nodes are linked, so under
//   rt_tick garbage_out never fills and no Done node is left linked. For direct
//   engine use without rt_tick: if garbage_out is full the node stays in the
//   list as Done (ignored for lookup and processing) and is retried next block.
// - Posting fails (returns false, counted in posts_dropped) if the heap or the
//   slot pool is full, or for a Start if the node list is full or the node is
//   not Pending.
// - Output mixing: each node writes into its own zeroed scratch buffers; the
//   engine sums (PORT_SUM) or overwrites (PORT_REPLACE) the frames
//   [start, start + frames) into e.outputs per its out ports. Routing uses
//   fixed buses only: port.bus when bus_param is -1 (or out of range), else
//   the bus parameter's default value. Per-node bus parameter values are not
//   read here; they arrive with the bus plan (plan 1 has no bus parameters).
//   Channels on buses >= num_outputs are ignored.
// - Inputs: nodes get num_in zeroed input buffers (bus inputs come later).
// - Process_Ctx.flags is 0 (no flag bits are defined in ABI v5 yet).

DEFAULT_SAMPLE_RATE :: 48000.0
DEFAULT_BLOCK_SIZE :: 64
DEFAULT_NUM_OUTPUTS :: 2
DEFAULT_MAX_NODES :: 1024
DEFAULT_MAX_PENDING :: 4096
// Values in the array chunk pool: 2 MiB of f64, as much as max_pending
// messages of 64 values each (the array limit before it became 1024).
DEFAULT_ARRAY_VALUES :: 1 << 18
ARRAY_CHUNK_VALUES :: 64 // values per chunk: a 1024-value array takes 16
NO_CHUNK :: max(u32)
PAGE_BYTES :: 4096 // pre_touch stride (at most the page size)

NODE_EVENT_CAPACITY :: 64 // events per node per block
#assert(size_of(abi.Param_Event) == 32)
PARAM_EVENT_SIZE :: size_of(abi.Param_Event) + size_of(f64) // a scalar parameter's event
#assert(PARAM_EVENT_SIZE == 40)
BUFFER_ALIGN :: 64

// Rt_Msg / Node time meaning "as soon as possible" (see header comment).
RT_ASAP :: min(i64)

// Zero fields take the defaults above. block_size must be a power of two.
Engine_Config :: struct {
	sample_rate:    f64,
	block_size:     int,
	num_outputs:    int,
	max_nodes:      int, // 1024
	max_pending:    int, // 4096: the pending heap and the message slot pool
	array_values:   int, // DEFAULT_ARRAY_VALUES; rounded up to whole chunks
	output_latency: i64,
}

Node_Status :: enum u8 {
	Pending,
	Running,
	Done,
}

// Instance memory and buffers are allocated by the control side (engine_make_node);
// the RT side only links and unlinks nodes.
Node :: struct {
	id:             u64,
	def:            ^Loaded_Def, // the version it started with; the node holds a reference on it
	def_name:       string, // display name it was started with (owned; control side only, for messages)
	state:          rawptr,
	seed:           u64, // the random seed its start received (Start_Args.seed)
	start_time:     i64, // render time; RT_ASAP = as soon as possible
	start_frac:     f64,
	end_time:       i64, // -1 = none; set when a free is applied
	status:         Node_Status,
	garbage_next:   ^Node, // Task 7: overflow list

	channels:       [][^]f64, // num_in input buffers, then num_out output buffers, block_size each
	scratch:        [^]f64, // backing memory for channels, 64-aligned
	events:         [^]u8, // up to NODE_EVENT_CAPACITY packed EVENT_PARAM events (see max_event_size)
	num_events:     int,
	events_used:    int, // bytes of `events` in use
	events_dropped: int,

	// RT-only, per block
	block_start:    int, // first frame this block (start offset in the first block)
	block_end:      int, // one past the last frame (free offset in the last block)
	first_block:    bool,
	ctx_start_frac: f64,
	freeing:        bool, // a free applied while Running; Done after this block
	free_at_start:  bool, // a free arrived while Pending; Done when the Start pops
	linked:         bool, // set by rt_post when the Start is accepted
}

// A message as the control side writes it (engine_make_body turns it into an Rt_Body).
Rt_Start :: struct {
	node: ^Node,
}
// A parameter set: 1 value for a scalar parameter; 0 to its max_length for an
// array parameter, all set at once. `values` is only read by engine_make_body.
Rt_Set :: struct {
	node_id: u64,
	time:    i64,
	frac:    f64,
	index:   u16,
	values:  []f64,
}
Rt_Free :: struct {
	node_id: u64,
	time:    i64,
	frac:    f64,
}
Rt_Msg :: union {
	Rt_Start,
	Rt_Set,
	Rt_Free,
}

Rt_Kind :: enum u32 {
	None,
	Start,
	Set,
	Free,
}

// A message as the RT side keeps it: one slot of the pool (Engine.slots).
// Written by the control side before the slot is sent; read by the RT side.
Rt_Body :: struct {
	kind:        Rt_Kind,
	index:       u16, // Set
	count:       u16, // Set: values
	first_chunk: u32, // Set with count > 1: the chunk chain (Engine.chunk_next), else NO_CHUNK
	node:        ^Node, // Start
	node_id:     u64, // Set, Free
	time:        i64, // Set, Free (a Start's is node.start_time)
	frac:        f64, // Set, Free
	value:       f64, // Set with count 1
}
#assert(size_of(Rt_Body) == 56)

Late :: struct {
	node_id: u64,
	late_by: i64, // samples
}

// A pending heap entry: the message is in slot `slot`.
Queued_Key :: struct {
	time: i64,
	seq:  u64,
	slot: u32,
}
#assert(size_of(Queued_Key) == 24)

Engine :: struct {
	cfg:            Engine_Config,
	sample_time:    i64, // render time of frame 0 of the next block
	outputs:        [][]f64, // num_outputs planar channels of block_size
	out_mem:        [^]f64,

	queue:          []Queued_Key, // min-heap, capacity max_pending
	queue_len:      int,
	next_seq:       u64,

	// Message and array pools (see the header). Free lists: control side only.
	slots:          []Rt_Body, // max_pending
	free_slots:     []u32, // stack; free_slot_count in use
	free_slot_count: int,
	chunks:         [^][ARRAY_CHUNK_VALUES]f64, // num_chunks, 64-aligned
	chunk_next:     []u32, // chain links; NO_CHUNK ends a chain
	num_chunks:     int,
	free_chunks:    []u32, // stack; free_chunk_count in use
	free_chunk_count: int,
	returns:        ^Ring, // RT -> control: slot ids (u32) of applied messages; never fills
	returns_lost:   int, // returns that did not fit (cannot happen); those slots are leaked
	node_bytes_touched: int, // control side: bytes engine_make_node has pre-touched (state, scratch, events)

	nodes:          []^Node, // processing order, capacity max_nodes
	num_nodes:      int,

	late_out:       []Late, // drained by the control thread
	late_count:     int,
	garbage_out:    []^Node, // drained by the control thread
	garbage_count:  int,

	posts_dropped:  int,
	late_dropped:   int, // atomic (RT writes, control reads)
	late_events:    int, // atomic (RT writes, control reads): every late message, reported or not
	events_dropped: int,

	services:       abi.Engine_Services,
	ctx:            abi.Process_Ctx,
}

// A start argument: one value for a scalar parameter, 0 to max_length for an array.
Param_Value :: struct {
	index:  u16,
	values: []f64,
}

@(private = "file")
no_extension :: proc "c" (id: cstring) -> rawptr {return nil}

// The Engine_Services every Process_Ctx points at (no extensions in ABI v5).
// Shared with the offline harness (harness/harness.odin).
default_services :: proc "contextless" () -> abi.Engine_Services {
	return {struct_size = size_of(abi.Engine_Services), version = 1, get_extension = no_extension}
}

// The bytes of an EVENT_PARAM event of `count` values.
param_event_size :: #force_inline proc "contextless" (count: int) -> int {
	return size_of(abi.Param_Event) + count * size_of(f64)
}

// The largest EVENT_PARAM event of synthdef `d`: one of its longest array
// parameter (at least one value).
max_event_size :: proc "contextless" (d: ^abi.Synth_Desc) -> int {
	n := 1
	for i in 0 ..< d.num_params {
		if d.params[i].kind == abi.PARAM_ARRAY {n = max(n, d.params[i].max_length)}
	}
	return param_event_size(n)
}

// Writes one packed EVENT_PARAM event of `count` values (param_event_size(count)
// bytes) at `dst`. The one place events are packed: the engine (apply_msg) and
// the offline harness both use it, so a synthdef sees identical event lists
// from either.
pack_param_event :: #force_inline proc "contextless" (
	dst: rawptr,
	index: u16,
	values: [^]f64,
	count: int,
	offset: i32,
	frac: f32,
	node_id: u64,
) {
	dv := pack_param_header(dst, index, count, offset, frac, node_id)
	for k in 0 ..< count {dv[k] = values[k]}
}

// Writes the fixed part of an EVENT_PARAM event of `count` values at `dst`;
// returns where its values go.
pack_param_header :: #force_inline proc "contextless" (
	dst: rawptr,
	index: u16,
	count: int,
	offset: i32,
	frac: f32,
	node_id: u64,
) -> [^]f64 {
	e := (^abi.Param_Event)(dst)
	e^ = {
		header = {
			size    = u16(param_event_size(count)),
			type    = abi.EVENT_PARAM,
			port    = index,
			offset  = offset,
			frac    = frac,
			node_id = node_id,
		},
		count = u32(count),
	}
	return abi.param_event_values(e)
}

// Control side. Allocates everything the RT side will ever use.
engine_init :: proc(e: ^Engine, cfg: Engine_Config) {
	c := cfg
	if c.sample_rate == 0 {c.sample_rate = DEFAULT_SAMPLE_RATE}
	if c.block_size == 0 {c.block_size = DEFAULT_BLOCK_SIZE}
	if c.num_outputs == 0 {c.num_outputs = DEFAULT_NUM_OUTPUTS}
	if c.max_nodes == 0 {c.max_nodes = DEFAULT_MAX_NODES}
	if c.max_pending == 0 {c.max_pending = DEFAULT_MAX_PENDING}
	if c.array_values == 0 {c.array_values = DEFAULT_ARRAY_VALUES}
	assert(c.max_pending > 0 && c.max_pending < int(max(u32)), "max_pending out of range")
	assert(c.array_values > 0 && c.array_values / ARRAY_CHUNK_VALUES < int(max(u32)), "array_values out of range")
	assert(c.block_size > 0 && c.block_size & (c.block_size - 1) == 0, "block_size must be a power of two")

	e^ = {}
	e.cfg = c
	bs := c.block_size
	mem_ptr, _ := mem.alloc(c.num_outputs * bs * size_of(f64), BUFFER_ALIGN)
	e.out_mem = ([^]f64)(mem_ptr)
	e.outputs = make([][]f64, c.num_outputs)
	for ch in 0 ..< c.num_outputs {
		e.outputs[ch] = e.out_mem[ch * bs:][:bs]
	}
	e.queue = make([]Queued_Key, c.max_pending)
	e.nodes = make([]^Node, c.max_nodes)
	e.late_out = make([]Late, c.max_pending)
	e.garbage_out = make([]^Node, c.max_nodes)

	// Pools, free lists (every slot and chunk free) and the returns ring.
	e.slots = make([]Rt_Body, c.max_pending)
	e.free_slots = make([]u32, c.max_pending)
	for i in 0 ..< c.max_pending {e.free_slots[i] = u32(c.max_pending - 1 - i)} // slot 0 is taken first
	e.free_slot_count = c.max_pending
	e.num_chunks = (c.array_values + ARRAY_CHUNK_VALUES - 1) / ARRAY_CHUNK_VALUES
	cp, _ := mem.alloc(e.num_chunks * size_of([ARRAY_CHUNK_VALUES]f64), BUFFER_ALIGN)
	e.chunks = ([^][ARRAY_CHUNK_VALUES]f64)(cp)
	e.chunk_next = make([]u32, e.num_chunks)
	e.free_chunks = make([]u32, e.num_chunks)
	for i in 0 ..< e.num_chunks {e.free_chunks[i] = u32(e.num_chunks - 1 - i)}
	e.free_chunk_count = e.num_chunks
	// Every slot can be out at once and is returned once, so a ring of one
	// 8-byte record per slot never fills (records are all 8 bytes: no wrap waste).
	ret_bytes := u64(16)
	for ret_bytes < u64(c.max_pending) * 8 {ret_bytes *= 2}
	rp, _ := mem.alloc(ring_bytes_needed(ret_bytes), 64)
	e.returns = (^Ring)(rp)
	ring_init(e.returns, ret_bytes)

	// First-touch page faults belong here, not on the RT thread.
	pre_touch(raw_data(e.queue), len(e.queue) * size_of(Queued_Key))
	pre_touch(raw_data(e.slots), len(e.slots) * size_of(Rt_Body))
	pre_touch(e.chunks, e.num_chunks * size_of([ARRAY_CHUNK_VALUES]f64))
	pre_touch(raw_data(e.chunk_next), len(e.chunk_next) * size_of(u32))
	pre_touch(e.returns, ring_bytes_needed(ret_bytes))
	pre_touch(raw_data(e.late_out), len(e.late_out) * size_of(Late))
	pre_touch(raw_data(e.nodes), len(e.nodes) * size_of(^Node))
	pre_touch(raw_data(e.garbage_out), len(e.garbage_out) * size_of(^Node))
	e.services = default_services()
	e.ctx = {
		struct_size = size_of(abi.Process_Ctx),
	}
}

// Control side. Frees the engine's buffers and every node it still links
// (node list and undrained garbage_out). Messages still queued are discarded.
engine_destroy :: proc(e: ^Engine) {
	for n in e.nodes[:e.num_nodes] {engine_free_node(n)}
	for n in e.garbage_out[:e.garbage_count] {engine_free_node(n)}
	free(e.out_mem)
	delete(e.outputs)
	delete(e.queue)
	delete(e.slots)
	delete(e.free_slots)
	free(e.chunks)
	delete(e.chunk_next)
	delete(e.free_chunks)
	free(e.returns)
	delete(e.nodes)
	delete(e.late_out)
	delete(e.garbage_out)
	e^ = {}
}

// Which of a new node's allocations failed (see engine_make_node).
Node_Buffer :: enum u8 {
	None, // nothing failed
	Node, // the Node record
	State, // the instance state
	Channels, // the channel table
	Scratch, // the input and output buffers
	Events, // the event buffer
	Start_Params, // the temporary arrays for the start parameters
}

// An allocation engine_make_node could not make: which buffer, and the bytes it asked for.
Node_Alloc_Failure :: struct {
	buffer: Node_Buffer,
	bytes:  int,
}

// The name of a node buffer in error messages, e.g. "state".
node_buffer_name :: proc(b: Node_Buffer) -> string {
	switch b {
	case .None:         return "nothing"
	case .Node:         return "node record"
	case .State:        return "state"
	case .Channels:     return "channel table"
	case .Scratch:      return "scratch buffers"
	case .Events:       return "events"
	case .Start_Params: return "start parameters"
	}
	return "?"
}

// Control side. Allocates the instance state (aligned) and its buffers, then
// calls prepare and start (out-of-range parameter indices are skipped; the
// caller checks each value count against its parameter).
// The node is Pending; post Rt_Start{node} to schedule it at `time`.
// If an allocation fails it frees what it allocated for the node and returns
// nil with the failed buffer and its byte count; prepare and start are not
// called, the def's refcount and e.node_bytes_touched are unchanged.
// `seed` is the node's random seed, passed to start (Start_Args.seed).
engine_make_node :: proc(
	e: ^Engine,
	def: ^Loaded_Def,
	id: u64,
	params: []Param_Value,
	time: i64 = RT_ASAP,
	frac: f64 = 0,
	seed: u64 = 0,
) -> (
	node: ^Node,
	fail: Node_Alloc_Failure,
) {
	d := def.desc
	bs := e.cfg.block_size
	n, n_err := new(Node)
	if n_err != nil || n == nil {return nil, {.Node, size_of(Node)}}
	indices, counts: []u16
	values: []f64
	defer delete(indices)
	defer delete(counts)
	defer delete(values)
	// Every return below that sets fail frees the node's buffers (refcount not yet taken).
	defer if fail.buffer != .None {
		free(n.state)
		free(n.scratch)
		free(n.events)
		delete(n.channels)
		free(n)
	}
	n.id = id
	n.def = def
	n.start_time, n.start_frac = split_frac(time, frac)
	n.end_time = -1
	n.status = .Pending
	n.block_end = bs

	// Allocate everything first, so a failure calls nothing in the synthdef.
	state_bytes := d.state_size(e.cfg.sample_rate)
	if state_bytes > 0 {
		p, err := mem.alloc(state_bytes, max(d.state_align, BUFFER_ALIGN))
		if err != nil || p == nil {return nil, {.State, state_bytes}}
		n.state = p
	}
	num_ch := d.num_in + d.num_out
	scratch_bytes := num_ch * bs * size_of(f64)
	if num_ch > 0 {
		ch, ch_err := make([][^]f64, num_ch)
		if ch_err != nil {return nil, {.Channels, num_ch * size_of([^]f64)}}
		n.channels = ch
		p, err := mem.alloc(scratch_bytes, BUFFER_ALIGN)
		if err != nil || p == nil {return nil, {.Scratch, scratch_bytes}}
		n.scratch = ([^]f64)(p)
		for c in 0 ..< num_ch {n.channels[c] = n.scratch[c * bs:]}
	}
	event_bytes := NODE_EVENT_CAPACITY * max_event_size(d)
	{
		p, err := mem.alloc(event_bytes, BUFFER_ALIGN)
		if err != nil || p == nil {return nil, {.Events, event_bytes}}
		n.events = ([^]u8)(p)
	}
	total := 0
	for p in params {total += len(p.values)}
	err: mem.Allocator_Error
	if indices, err = make([]u16, len(params)); err != nil {return nil, {.Start_Params, len(params) * size_of(u16)}}
	if counts, err = make([]u16, len(params)); err != nil {return nil, {.Start_Params, len(params) * size_of(u16)}}
	if values, err = make([]f64, total); err != nil {return nil, {.Start_Params, total * size_of(f64)}}

	// Large allocations come back as lazily mapped zero pages: touch every
	// page here, on the control thread, so the RT thread's first writes to
	// the state, the scratch buffers and the events never page-fault.
	pre_touch(n.state, state_bytes)
	pre_touch(n.scratch, scratch_bytes)
	pre_touch(n.events, event_bytes)
	e.node_bytes_touched += max(state_bytes, 0) + scratch_bytes + event_bytes

	d.prepare(n.state, def.shared)
	count, nvalues := 0, 0
	for p in params {
		if int(p.index) >= d.num_params {continue}
		indices[count] = p.index
		counts[count] = u16(len(p.values))
		copy(values[nvalues:], p.values)
		nvalues += len(p.values)
		count += 1
	}
	args := abi.Start_Args {
		struct_size = size_of(abi.Start_Args),
		count       = count,
		indices     = raw_data(indices),
		values      = raw_data(values),
		counts      = raw_data(counts),
		seed        = seed,
	}
	n.seed = seed
	d.start(n.state, def.shared, &args)
	def.refcount += 1
	return n, {}
}

// Control side. Reads and writes every page of [p, p + n), keeping its
// contents, so the pages are resident before the RT side touches them.
pre_touch :: proc "contextless" (p: rawptr, n: int) {
	if p == nil || n <= 0 {return}
	b := ([^]u8)(p)
	for i := 0; i < n; i += PAGE_BYTES {
		intrinsics.volatile_store(&b[i], intrinsics.volatile_load(&b[i]))
	}
	intrinsics.volatile_store(&b[n - 1], intrinsics.volatile_load(&b[n - 1]))
}

// The values of chunk `c`.
chunk_values :: #force_inline proc "contextless" (e: ^Engine, c: u32) -> [^]f64 {
	return raw_data(e.chunks[c][:])
}

// Control side. Builds the body of `m`. A Set of more than one value takes
// chunks for its values from the free list (reclaiming returned slots first if
// too few are free); if there are still too few it returns ok = false and
// takes nothing.
engine_make_body :: proc "contextless" (e: ^Engine, m: Rt_Msg) -> (b: Rt_Body, ok: bool) {
	b.first_chunk = NO_CHUNK
	switch v in m {
	case Rt_Start:
		b.kind = .Start
		b.node = v.node
	case Rt_Free:
		b.kind = .Free
		b.node_id, b.time, b.frac = v.node_id, v.time, v.frac
	case Rt_Set:
		b.kind = .Set
		b.node_id, b.time, b.frac, b.index = v.node_id, v.time, v.frac, v.index
		count := min(len(v.values), abi.MAX_ARRAY_LENGTH)
		b.count = u16(count)
		if count == 1 {
			b.value = v.values[0]
		} else if count > 1 {
			need := (count + ARRAY_CHUNK_VALUES - 1) / ARRAY_CHUNK_VALUES
			if e.free_chunk_count < need {engine_reclaim(e)}
			if e.free_chunk_count < need {return {}, false}
			// Take the chain back to front so each link is known when written.
			next := NO_CHUNK
			for i := need - 1; i >= 0; i -= 1 {
				e.free_chunk_count -= 1
				c := e.free_chunks[e.free_chunk_count]
				e.chunk_next[c] = next
				lo := i * ARRAY_CHUNK_VALUES
				hi := min(lo + ARRAY_CHUNK_VALUES, count)
				intrinsics.mem_copy_non_overlapping(chunk_values(e, c), &v.values[lo], (hi - lo) * size_of(f64))
				next = c
			}
			b.first_chunk = next
		}
	case:
		return {}, false
	}
	return b, true
}

// Control side. Returns a body's chunks to the free list.
engine_free_chunks :: proc "contextless" (e: ^Engine, first: u32) {
	for c := first; c != NO_CHUNK; c = e.chunk_next[c] {
		e.free_chunks[e.free_chunk_count] = c
		e.free_chunk_count += 1
	}
}

// Control side. Takes a free slot (reclaiming returned ones first if none is
// free) and copies `b` into it. false: every slot is in use; nothing taken.
engine_take_slot :: proc "contextless" (e: ^Engine, b: Rt_Body) -> (slot: u32, ok: bool) {
	if e.free_slot_count == 0 {engine_reclaim(e)}
	if e.free_slot_count == 0 {return 0, false}
	e.free_slot_count -= 1
	slot = e.free_slots[e.free_slot_count]
	e.slots[slot] = b
	return slot, true
}

// Control side. Puts slot `s` and its chunks back on the free lists.
engine_release_slot :: proc "contextless" (e: ^Engine, s: u32) {
	engine_free_chunks(e, e.slots[s].first_chunk)
	e.slots[s] = {}
	e.free_slots[e.free_slot_count] = s
	e.free_slot_count += 1
}

// Control side. Releases every slot the RT side has returned. Returns how many.
engine_reclaim :: proc "contextless" (e: ^Engine) -> int {
	got := 0
	for {
		s: u32
		n, ok := ring_read(e.returns, mem.ptr_to_bytes(&s))
		if !ok {break}
		if n == size_of(u32) && int(s) < len(e.slots) {engine_release_slot(e, s)}
		got += 1
	}
	return got
}

// Control side. Frees a node that is not linked into any engine
// (never posted, or drained from garbage_out).
engine_free_node :: proc(n: ^Node) {
	if n == nil {return}
	free(n.state)
	free(n.scratch)
	free(n.events)
	delete(n.channels)
	delete(n.def_name)
	n.def.refcount -= 1 // the def's owner unloads it once nothing refers to it
	free(n)
}

// ---------------------------------------------------------------- RT side

@(private = "file")
msg_less :: #force_inline proc "contextless" (a, b: ^Queued_Key) -> bool {
	return a.time < b.time || (a.time == b.time && a.seq < b.seq)
}

@(private = "file")
heap_push :: proc "contextless" (e: ^Engine, m: Queued_Key) {
	q := e.queue
	i := e.queue_len
	e.queue_len += 1
	q[i] = m
	for i > 0 {
		parent := (i - 1) / 2
		if !msg_less(&q[i], &q[parent]) {break}
		q[i], q[parent] = q[parent], q[i]
		i = parent
	}
}

@(private = "file")
heap_pop :: proc "contextless" (e: ^Engine) -> Queued_Key {
	q := e.queue
	top := q[0]
	e.queue_len -= 1
	n := e.queue_len
	if n == 0 {return top}
	q[0] = q[n]
	i := 0
	for {
		l := 2 * i + 1
		if l >= n {break}
		m := l
		if r := l + 1; r < n && msg_less(&q[r], &q[l]) {m = r}
		if !msg_less(&q[m], &q[i]) {break}
		q[i], q[m] = q[m], q[i]
		i = m
	}
	return top
}

FRAC_LIMIT :: f64(1 << 31)

// Carries floor(frac) into time so frac lands in [0, 1). Non-finite or huge fracs become 0.
split_frac :: proc "contextless" (time: i64, frac: f64) -> (i64, f64) {
	if time == RT_ASAP {return RT_ASAP, 0}
	if math.is_nan(frac) || !(abs(frac) < FRAC_LIMIT) {return time, 0}
	fl := math.floor(frac)
	return time + i64(fl), frac - fl
}

// split_frac, then rounds frac to f32 once; a frac that would round to 1.0 carries into time.
normalize_time :: proc "contextless" (time: i64, frac: f64) -> (i64, f64) {
	t, fr := split_frac(time, frac)
	f := f32(fr)
	if f >= 1 {return t + 1, 0}
	return t, f64(f)
}

// One thread playing both sides (tests): reclaims returned slots, builds the
// message into a slot and posts it. Returns false (and counts posts_dropped)
// if it cannot be queued.
rt_post :: proc "contextless" (e: ^Engine, m: Rt_Msg) -> bool {
	if e.queue_len == len(e.queue) {
		e.posts_dropped += 1
		return false
	}
	engine_reclaim(e)
	b, ok := engine_make_body(e, m)
	if !ok {
		e.posts_dropped += 1
		return false
	}
	s, sok := engine_take_slot(e, b)
	if !sok {
		engine_free_chunks(e, b.first_chunk)
		e.posts_dropped += 1
		return false
	}
	if !rt_post_slot(e, s) {
		engine_release_slot(e, s)
		return false
	}
	return true
}

// RT side. Queues the message in slot `s`. Returns false (and counts
// posts_dropped) if it cannot be queued; the slot is then still the caller's.
rt_post_slot :: proc "contextless" (e: ^Engine, s: u32) -> bool {
	if e.queue_len == len(e.queue) || int(s) >= len(e.slots) {
		e.posts_dropped += 1
		return false
	}
	b := &e.slots[s]
	q := Queued_Key {
		seq  = e.next_seq,
		slot = s,
	}
	switch b.kind {
	case .Start:
		n := b.node
		if n == nil || n.linked || n.status != .Pending || e.num_nodes == len(e.nodes) {
			e.posts_dropped += 1
			return false
		}
		n.linked = true
		e.nodes[e.num_nodes] = n
		e.num_nodes += 1
		q.time = n.start_time
	case .Set, .Free:
		b.time, b.frac = normalize_time(b.time, b.frac)
		q.time = b.time
	case .None:
		e.posts_dropped += 1
		return false
	}
	e.next_seq += 1
	heap_push(e, q)
	return true
}

// RT side. Hands slot `s` back to the control side (engine_reclaim).
@(private = "file")
rt_return_slot :: #force_inline proc "contextless" (e: ^Engine, s: u32) {
	s := s
	if !ring_write(e.returns, mem.ptr_to_bytes(&s)) {
		// Cannot happen: the ring holds every slot.
		e.returns_lost += 1
		when ODIN_DEBUG {intrinsics.debug_trap()}
	}
}

@(private = "file")
find_live :: proc "contextless" (e: ^Engine, id: u64) -> ^Node {
	for n in e.nodes[:e.num_nodes] {
		if n.id == id && n.status != .Done {return n}
	}
	return nil
}

@(private = "file")
event_at_byte :: #force_inline proc "contextless" (n: ^Node, pos: int) -> ^abi.Event_Header {
	return (^abi.Event_Header)(&n.events[pos])
}

@(private = "file")
apply_msg :: proc "contextless" (e: ^Engine, v: ^Rt_Body, offset: int, exact: bool) {
	switch v.kind {
	case .None:
	case .Start:
		n := v.node
		if n.status != .Pending {return}
		if n.free_at_start {
			n.status = .Done
			n.num_events = 0
			n.events_used = 0
			return
		}
		n.status = .Running
		n.block_start = offset
		n.block_end = e.cfg.block_size
		n.first_block = true
		n.ctx_start_frac = exact ? n.start_frac : 0
		// Everything queued before the start applies at the start offset, in order.
		pos := 0
		for _ in 0 ..< n.num_events {
			h := event_at_byte(n, pos)
			h.offset = i32(offset)
			h.frac = 0
			pos += int(h.size)
		}

	case .Set:
		n := find_live(e, v.node_id)
		if n == nil || n.freeing || n.free_at_start {return}
		if int(v.index) >= n.def.desc.num_params {return}
		count := int(v.count)
		p := &n.def.desc.params[v.index]
		limit := min(p.max_length, abi.MAX_ARRAY_LENGTH) if p.kind == abi.PARAM_ARRAY else 1
		if count > limit {return} // the control side checks this; the event buffer depends on it
		if n.num_events == NODE_EVENT_CAPACITY {
			n.events_dropped += 1
			e.events_dropped += 1
			return
		}
		off := offset
		if n.status == .Running {off = max(off, n.block_start)}
		// count is within the parameter's limit, and the buffer holds
		// NODE_EVENT_CAPACITY events of max_event_size, so it fits.
		dv := pack_param_header(&n.events[n.events_used], v.index, count, i32(off), exact ? f32(v.frac) : 0, n.id)
		if count == 1 {
			dv[0] = v.value
		} else {
			k := 0
			for c := v.first_chunk; k < count && c != NO_CHUNK; c = e.chunk_next[c] {
				m := min(ARRAY_CHUNK_VALUES, count - k)
				intrinsics.mem_copy_non_overlapping(&dv[k], chunk_values(e, c), m * size_of(f64))
				k += m
			}
		}
		n.events_used += param_event_size(count)
		n.num_events += 1

	case .Free:
		n := find_live(e, v.node_id)
		if n == nil || n.freeing || n.free_at_start {return}
		if n.status == .Pending {
			n.free_at_start = true
			n.num_events = 0
			n.events_used = 0
			n.end_time = n.start_time
			return
		}
		f := max(offset, n.block_start)
		n.block_end = f
		n.freeing = true
		n.end_time = e.sample_time + i64(f)
		// Events are in offset order: keep those before the free offset.
		// Invariant: a Running node's offsets never decrease. Messages pop in
		// time order, a Set's offset is at least block_start, and the events
		// of the start block were all moved to the start offset when the
		// Start popped; events are cleared after every block.
		when ODIN_DEBUG {
			prev, at := i32(min(i32)), 0
			for _ in 0 ..< n.num_events {
				h := event_at_byte(n, at)
				if h.offset < prev {intrinsics.debug_trap()}
				prev = h.offset
				at += int(h.size)
			}
		}
		pos := 0
		for i in 0 ..< n.num_events {
			h := event_at_byte(n, pos)
			if int(h.offset) >= f {
				n.num_events = i
				n.events_used = pos
				break
			}
			pos += int(h.size)
		}
	}
}

@(private = "file")
mix_outputs :: proc "contextless" (e: ^Engine, n: ^Node) {
	d := n.def.desc
	ch := 0
	for p in 0 ..< d.num_out_ports {
		port := d.out_ports[p]
		bus := port.bus
		if port.bus_param >= 0 && port.bus_param < d.num_params {
			bus = int(d.params[port.bus_param].default_value)
		}
		for k in 0 ..< port.channels {
			c := ch + k
			if c >= d.num_out {break}
			b := bus + k
			if b < 0 || b >= len(e.outputs) {continue}
			src := n.channels[d.num_in + c]
			dst := e.outputs[b]
			if port.mode == abi.PORT_REPLACE {
				for j in n.block_start ..< n.block_end {dst[j] = src[j]}
			} else {
				for j in n.block_start ..< n.block_end {dst[j] += src[j]}
			}
		}
		ch += port.channels
	}
}

// Adds 1 to a counter only the RT side writes, with a relaxed atomic store, so
// the control side can read it with a relaxed atomic load.
@(private = "file")
rt_counter_add :: #force_inline proc "contextless" (field: ^int) {
	sync.atomic_store_explicit(field, sync.atomic_load_explicit(field, .Relaxed) + 1, .Relaxed)
}

// Renders the block [e.sample_time, e.sample_time + block_size) into e.outputs.
rt_process_block :: proc "contextless" (e: ^Engine) {
	bs := e.cfg.block_size
	t0 := e.sample_time
	t_end := t0 + i64(bs)

	intrinsics.mem_zero(e.out_mem, len(e.outputs) * bs * size_of(f64))

	// 1-2. Due messages, in (time, post order); events are appended in offset order.
	for e.queue_len > 0 && e.queue[0].time < t_end {
		q := heap_pop(e)
		b := &e.slots[q.slot]
		offset := 0
		exact := false
		if q.time >= t0 {
			offset = int(q.time - t0)
			exact = true
		} else if q.time != RT_ASAP {
			rt_counter_add(&e.late_events)
			if e.late_count < len(e.late_out) {
				id := b.node.id if b.kind == .Start else b.node_id
				e.late_out[e.late_count] = {node_id = id, late_by = t0 - q.time}
				e.late_count += 1
			} else {
				rt_counter_add(&e.late_dropped)
			}
		}
		apply_msg(e, b, offset, exact)
		rt_return_slot(e, q.slot)
	}

	// 3. Process running nodes in list order.
	ctx := &e.ctx
	ctx.services = &e.services
	ctx.sample_time = t0
	for n in e.nodes[:e.num_nodes] {
		if n.status != .Running {continue}
		if frames := n.block_end - n.block_start; frames > 0 {
			d := n.def.desc
			if len(n.channels) > 0 {
				intrinsics.mem_zero(n.scratch, len(n.channels) * bs * size_of(f64))
			}
			ctx.frames = frames
			ctx.start = n.block_start
			ctx.start_frac = n.first_block ? n.ctx_start_frac : 0
			ctx.inputs = raw_data(n.channels)
			ctx.outputs = raw_data(n.channels[d.num_in:])
			ctx.events = n.events
			ctx.num_events = n.num_events
			d.process(n.state, n.def.shared, ctx)
			mix_outputs(e, n)
		}
		if n.freeing {n.status = .Done}
		n.block_start = 0
		n.block_end = bs
		n.first_block = false
		n.num_events = 0
		n.events_used = 0
	}

	// 4. Done nodes to garbage_out; if it is full they stay listed and are retried next block.
	w := 0
	for i in 0 ..< e.num_nodes {
		n := e.nodes[i]
		if n.status == .Done && e.garbage_count < len(e.garbage_out) {
			e.garbage_out[e.garbage_count] = n
			e.garbage_count += 1
			continue
		}
		e.nodes[w] = n
		w += 1
	}
	e.num_nodes = w

	// 5.
	e.sample_time = t_end
}
