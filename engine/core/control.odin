package core

import "base:intrinsics"
import "core:fmt"
import "core:mem"
import "core:os"
import "core:strings"
import "core:sync"
import "engine:abi"

// Control/RT split. The control side (commands, allocation, dlopen, replies)
// sits in front of the engine core; the RT side (rt_tick) only drains a ring,
// renders a block and pushes reports back. Only ring traffic crosses between
// the two sides, so Task 9 can run them on separate threads.
//
// Control side (may allocate; one thread): control_init, control_destroy,
// control_handle_command, control_poll.
// RT side (contextless; never allocates, locks, waits, makes system calls or
// touches the loader): rt_tick.
//
// Ownership
// - Control owns `engine` but touches only its immutable cfg (and output
//   latency) after init; everything else in it is RT-owned. The exceptions are
//   control_init and control_destroy, which run while no RT thread is active.
// - The node table (`nodes`) is the authority: a node enters it when NEW_NODE
//   creates it and leaves it only in control_poll, when the RT side has
//   returned it as garbage. Every node that is anywhere (ring, carry, pending
//   heap, node list, garbage overflow list, report ring) is in the table, so
//   control_destroy frees exactly the table.
// - Field groups below marked "RT side" are written only by rt_tick. Counters
//   the control side may read (overflow_used, late_reports_dropped) are
//   updated atomically.
//
// Control -> RT ring: 8-byte records, each a slot id (u32) of the engine's
// message pool. The control side builds each message (engine_make_body; a
// Set's values go into array chunks then, and a SET_PARAM is refused with an
// error naming the array pool when too few are free), takes a slot for it
// (engine_take_slot) and sends the slot id. If no slot is free (max_pending
// messages in flight) or the ring is full, the body goes to a control-side
// backlog (`to_rt_backlog`, allocated) which control_poll and later commands
// flush first, after reclaiming the slots the RT side has returned; nothing is
// dropped and the control side never waits. rt_tick posts each slot
// (rt_post_slot); when rt_post_slot refuses it keeps that slot in `rt_carry`
// and stops draining until the next tick, so nothing is lost and order is kept.
//
// RT -> control ring: fixed-size Rt_Report records (FROM_RT_RECORD_BYTES each
// including the ring's length prefix): garbage (a ^Node) or late reports
// (node_id, late_by). Each tick, in order:
//   1. the garbage overflow list is drained into the ring (head first);
//   2. new garbage from garbage_out is written to the ring, or, if the list is
//      non-empty or the ring is full, appended at the list's tail through
//      Node.garbage_next (intrusive: no memory). garbage_out is emptied every
//      tick, so it can never fill (capacity max_nodes) and Done nodes are
//      never left linked for a retry;
//   3. late reports from late_out are written; if the ring is full they are
//      dropped and counted in late_reports_dropped (notifications, not memory).
// overflow_used counts overflow episodes: +1 each time the list goes from
// empty to non-empty. It is the spec's overflow warning for now: the protocol
// has no notification message to carry it (see the Task 7 report).
//
// Synthdefs (spec: Synthdef identity) are keyed by content hash: the loader
// registers each descriptor under its name, which compiler-built libraries set
// to the hash in hex. Two control-side maps: by_hash (hash -> Loaded_Def) and
// names (display name -> the hash bound to it last). Loading a hash that is
// already loaded only rebinds the name. A def's refcount counts the names
// bound to it and the nodes using it; when it drops to 0 (a rebind, or
// control_poll reclaiming the def's last node) the def is unloaded, and its
// library closed with its last def. So an old version stays loaded while its
// nodes run, even after its name has moved on. A node records the display
// name it was started with, and every error about it names it with def_label.
//
// HELLO: replies HELLO_OK (client_id 1, the engine config, the device latency
// D and the callback period from Control_Config) or ERROR protocol_version when
// the client's version differs.
//
// SET_SEED: sets the global seed (0 at first) and replies OK. A NEW_NODE's
// node starts with the seed it carries (has_seed), else with node_seed(global
// seed, node ID); its start gets it in Start_Args.seed (docs/spec.md,
// "Random numbers"). A change of the global seed applies to nodes whose
// NEW_NODE is received after it; one already scheduled for a later time keeps
// the seed it was given.
//
// STATUS: replies STATUS_OK from the Device_Counters the Control was given (a
// zeroed set of its own when none was: the null driver) and the late-event
// counters: late_events (Engine, every late event the RT side detected) and
// late_notifications_dropped = Engine.late_dropped (late_out was full) +
// late_reports_dropped (the RT -> control ring was full). All are read with
// relaxed atomic loads, so each field is current but the set is not one
// snapshot.
//
// Offline render (RENDER, offline drivers only): runs synchronously inside
// control_handle_command on the control thread, which is also the RT side's
// thread (no RT thread exists in offline mode), so it calls rt_tick directly;
// see offline_render.
//
// Times: protocol times are speaker time. -1 maps to RT_ASAP; any other time t
// becomes render time t - output_latency.
//
// Replies: every command gets exactly one reply through `reply`, synchronously
// from control_handle_command. Reply_Error.message is allocated by the control
// side and freed right after the sink returns: a sink that keeps it must copy
// it. LATE replies (request_id 0) are sent from control_poll.

// A record is a slot id (8 bytes with its length), so 64 KiB holds 8192: more
// than the default max_pending (4096) messages that can be in flight.
DEFAULT_TO_RT_RING_BYTES :: 1 << 16
DEFAULT_FROM_RT_RING_BYTES :: 1 << 16

Rt_Report_Kind :: enum u64 {
	Garbage = 1,
	Late    = 2,
}

Rt_Report :: struct {
	kind:     Rt_Report_Kind,
	using _: struct #raw_union {
		node: ^Node, // Garbage
		late: Late, // Late
	},
}
#assert(size_of(Rt_Report) == 24)

// Bytes one report occupies in the RT -> control ring (4-byte length + payload, 8-aligned).
FROM_RT_RECORD_BYTES :: (size_of(Rt_Report) + 4 + 7) &~ 7
#assert(FROM_RT_RECORD_BYTES == 32)
TO_RT_RECORD_BYTES :: (size_of(u32) + 4 + 7) &~ 7
#assert(TO_RT_RECORD_BYTES == 8)

// Ring sizes are bytes, powers of two (0 = default). Each ring must hold at least two records.
Control_Config :: struct {
	engine:             Engine_Config,
	to_rt_ring_bytes:   u64,
	from_rt_ring_bytes: u64,
	offline:            bool, // the active driver renders offline (RENDER allowed; Task 8)
	// Reported at HELLO, in frames: the device latency D and the callback period
	// (0 without a device; the null driver's --report-latency/--report-period).
	device_latency:     int,
	callback_period:    int,
	// The device's health counters, written by its callback, read by STATUS.
	// nil = the Control's own, which stay zero. Must outlive the Control.
	device_counters:    ^Device_Counters,
}

// Called synchronously for every reply. Reply_Error.message is only valid during the call.
Reply_Sink :: #type proc(c: ^Control, request_id: u64, reply: Reply)

Control :: struct {
	engine:               Engine,
	load_env:             abi.Load_Env,
	offline:              bool,
	quit:                 bool,
	device_latency:       int, // reported at HELLO
	callback_period:      int, // reported at HELLO
	device_counters:      ^Device_Counters, // read by STATUS; &own_device_counters unless given
	own_device_counters:  Device_Counters, // never written: zero
	global_seed:          u64, // SET_SEED's; nodes' seeds derive from it (node_seed)

	// Control side
	by_hash:              map[string]^Loaded_Def, // hash -> loaded def (keys are def_hash, in library memory)
	names:                map[string]string, // display name (owned) -> hash bound to it (a by_hash key)
	libs:                 [dynamic]rawptr, // ^Loaded_Lib of every open library
	libs_opened:          int, // libraries opened so far (a load of a known hash opens none)
	// Node ids are client-allocated. Once a node is reclaimed its id may be used
	// again, and Set/Free messages still queued for the old node (pending heap,
	// ring, carry) would then apply to the new one. The Lisp client allocates ids
	// from a counter and never reuses them, so this is accepted for plan 1.
	nodes:                map[u64]^Node,
	to_rt_backlog:        [dynamic]Rt_Body, // built (chunks taken), waiting for a slot or ring space
	nodes_reclaimed:      int,
	reply:                Reply_Sink,
	user:                 rawptr,

	// Rings (one allocation each, 64-aligned)
	to_rt:                ^Ring,
	from_rt:              ^Ring,

	// Test/introspection hook: called by control_poll with each reclaimed node's id, before it is freed.
	on_reclaim:           proc(c: ^Control, node_id: u64),

	// Set (atomically) by any thread or a signal handler through control_request_stop:
	// the process is shutting down. offline_render checks it every block.
	stop:                 bool,

	// RT side, on cache lines of its own (Control_Rt is 64-aligned and its size a
	// multiple of 64, so nothing control-written shares a line with it).
	using rt:             Control_Rt,
}

Control_Rt :: struct #align (64) {
	// Written once per block by whoever runs rt_tick (offline_render here; the
	// audio callback in real-time drivers). nil = no timing record. Set before
	// any RT thread starts; points into the shared region in the engine executable.
	timing:               ^Timing,
	rt_carry:             u32, // a slot rt_post_slot refused; defensive: control's max_nodes bound keeps the node list from refusing a Start
	rt_has_carry:         bool,
	overflow_head:        ^Node,
	overflow_tail:        ^Node,
	overflow_used:        int, // atomic
	late_reports_dropped: int, // atomic
	bad_rt_records:       int, // atomic; control -> RT records of the wrong size (cannot happen)
}
#assert(offset_of(Control, rt) % 64 == 0)
#assert(size_of(Control_Rt) % 64 == 0)

// Async-signal-safe: one atomic store.
control_request_stop :: proc "contextless" (c: ^Control) {
	sync.atomic_store_explicit(&c.stop, true, .Release)
}

control_stop_requested :: proc "contextless" (c: ^Control) -> bool {
	return sync.atomic_load_explicit(&c.stop, .Acquire)
}

@(private = "file")
alloc_ring :: proc(bytes: u64, record: u64) -> ^Ring {
	assert(bytes >= 2 * record, "ring must hold at least two records")
	p, _ := mem.alloc(ring_bytes_needed(bytes), 64)
	r := (^Ring)(p)
	ring_init(r, bytes)
	pre_touch(r, ring_bytes_needed(bytes))
	return r
}

control_init :: proc(c: ^Control, cfg: Control_Config, reply: Reply_Sink, user: rawptr = nil) {
	c^ = {}
	engine_init(&c.engine, cfg.engine)
	ec := c.engine.cfg
	c.load_env = {
		struct_size = size_of(abi.Load_Env),
		sample_rate = ec.sample_rate,
		block_size  = ec.block_size,
	}
	c.offline = cfg.offline
	c.device_latency = cfg.device_latency
	c.callback_period = cfg.callback_period
	c.device_counters = cfg.device_counters if cfg.device_counters != nil else &c.own_device_counters
	c.reply = reply
	c.user = user
	to_bytes := cfg.to_rt_ring_bytes if cfg.to_rt_ring_bytes != 0 else DEFAULT_TO_RT_RING_BYTES
	from_bytes := cfg.from_rt_ring_bytes if cfg.from_rt_ring_bytes != 0 else DEFAULT_FROM_RT_RING_BYTES
	c.to_rt = alloc_ring(to_bytes, TO_RT_RECORD_BYTES)
	c.from_rt = alloc_ring(from_bytes, FROM_RT_RECORD_BYTES)
}

// Run only when no RT thread is active. Frees every node in the table (wherever
// it is), then unloads every def and closes the libraries.
control_destroy :: proc(c: ^Control) {
	// Every node the engine still links is also in the table; free each once, here.
	c.engine.num_nodes = 0
	c.engine.garbage_count = 0
	engine_destroy(&c.engine)
	for _, n in c.nodes {engine_free_node(n)}
	delete(c.nodes)
	for name in c.names {delete(name)}
	delete(c.names)
	for _, d in c.by_hash {unload_def(d)}
	delete(c.by_hash)
	delete(c.libs)
	delete(c.to_rt_backlog)
	free(c.to_rt)
	free(c.from_rt)
	c^ = {}
}

// ---------------------------------------------------------------- control side

@(private = "file")
reply_ok :: proc(c: ^Control, rid: u64) {
	c.reply(c, rid, Reply_Ok{})
}

// `message` is allocated by the caller (fmt.aprintf) and freed here after the sink returns.
@(private = "file")
reply_error :: proc(c: ^Control, rid: u64, kind: Error_Kind, node_id: u64, message: string) {
	c.reply(c, rid, Reply_Error{kind = kind, node_id = node_id, message = message})
	delete(message)
}

// Refuses a NEW_NODE whose `buffer` of `bytes` could not be allocated (no budget
// yet: plan 3c brings :out-of-memory).
@(private = "file")
control_reply_out_of_memory :: proc(c: ^Control, rid: u64, node_id: u64, def_name: string, hash: string, bytes: int, buffer: Node_Buffer) {
	label := def_label(def_name, hash)
	defer delete(label)
	reply_error(c, rid, .bad_message, node_id, fmt.aprintf(
		"out of memory: node %d (%s) needs %d bytes for its %s; not started",
		node_id, label, bytes, node_buffer_name(buffer),
	))
}

// Drops one reference on `d`; unloads it (and maybe its library) when none is left.
@(private = "file")
release_def :: proc(c: ^Control, d: ^Loaded_Def) {
	d.refcount -= 1
	if d.refcount > 0 {return}
	unload_if_unused(c, d)
}

@(private = "file")
unload_if_unused :: proc(c: ^Control, d: ^Loaded_Def) {
	if d.refcount > 0 {return}
	delete_key(&c.by_hash, def_hash(d))
	lib := d.lib
	if unload_def(d) {
		for l, i in c.libs {
			if l == lib {
				unordered_remove(&c.libs, i)
				break
			}
		}
	}
}

// Binds display name `name` to `d` (the latest bind wins), moving the name's
// reference from the def it named before.
@(private = "file")
bind_name :: proc(c: ^Control, name: string, d: ^Loaded_Def) {
	hash := def_hash(d)
	if old_hash, found := c.names[name]; found {
		if old_hash == hash {return}
		old := c.by_hash[old_hash]
		c.names[name] = hash
		d.refcount += 1
		release_def(c, old)
		return
	}
	c.names[strings.clone(name)] = hash
	d.refcount += 1
}

// -1 (ASAP) -> RT_ASAP; otherwise speaker time -> render time.
speaker_to_render :: proc "contextless" (c: ^Control, time: i64) -> i64 {
	if time == -1 {return RT_ASAP}
	return time - c.engine.cfg.output_latency
}

// Takes a slot for `b` and sends it. false: no free slot or no ring space
// (nothing taken).
@(private = "file")
send_body :: proc(c: ^Control, b: Rt_Body) -> bool {
	s, ok := engine_take_slot(&c.engine, b)
	if !ok {return false}
	if !ring_write(c.to_rt, mem.ptr_to_bytes(&s)) {
		c.engine.slots[s].first_chunk = NO_CHUNK // the chunks stay with b
		engine_release_slot(&c.engine, s)
		return false
	}
	return true
}

// Flushes the backlog in order, as far as the slots and the ring allow.
@(private = "file")
flush_backlog :: proc(c: ^Control) {
	sent := 0
	for b in c.to_rt_backlog {
		if !send_body(c, b) {break}
		sent += 1
	}
	if sent > 0 {remove_range(&c.to_rt_backlog, 0, sent)}
}

// Never drops and never waits: with no free slot or ring space the message is
// queued on the control side. false only when a Set's values do not fit in the
// free array chunks (nothing is queued then).
@(private = "file")
post_to_rt :: proc(c: ^Control, m: Rt_Msg) -> bool {
	b, ok := engine_make_body(&c.engine, m)
	if !ok {return false}
	flush_backlog(c)
	if len(c.to_rt_backlog) > 0 || !send_body(c, b) {
		append(&c.to_rt_backlog, b)
	}
	return true
}

// LOAD_SYNTHDEF: validates every entry, then binds every display name in this
// one control step, so a NEW_NODE sent after the LOAD sees all of them.
// Validation opens each library once (a path named by several entries, or a
// hash loaded already, is not loaded twice); the defs it newly loads are
// registered at once, and unloaded again if any entry fails, so a failed LOAD
// leaves nothing bound and nothing loaded. The reply is one error. When any
// entry names a def whose stability check failed, it is load_check_failed: the
// node field is the index of the first such entry, and the message is that
// check's, then the other failing entries. Otherwise it is invalid_argument,
// naming every failing entry. Library defs no entry names stay unbound and are
// unloaded again; a failed check of theirs is no error.
@(private = "file")
control_load_entries :: proc(c: ^Control, rid: u64, cmd: Cmd_Load_Synthdef) {
	Opened :: struct {
		defs:   [dynamic]^Loaded_Def,
		failed: [dynamic]Failed_Check,
		err:    string, // "" when the library opened
	}
	opened: map[string]Opened // keyed by entry path (borrowed from the message)
	defer {
		for _, &o in opened {
			delete(o.defs)
			delete_failed_checks(&o.failed)
			delete(o.err)
		}
		delete(opened)
	}
	new_defs: [dynamic]^Loaded_Def // loaded by this command, refcount 0 until bound
	defer delete(new_defs)
	bound: [dynamic]^Loaded_Def // one per entry, in order; nil for a failed entry
	defer delete(bound)
	names: [dynamic]string // each entry's display name (borrowed from the message)
	defer delete(names)
	problems: strings.Builder
	strings.builder_init(&problems)
	defer strings.builder_destroy(&problems)
	failed := 0
	check_entry := -1 // the first entry whose def's stability check failed
	check_message := "" // that check's (borrowed from opened)

	pos := 0
	for i in 0 ..< int(cmd.count) {
		e, eok := next_load_entry(cmd, &pos)
		if !eok {
			// Not from decode_command (which checks): a caller built the command by hand.
			for d in new_defs {unload_if_unused(c, d)}
			reply_error(c, rid, .bad_message, 0, fmt.aprintf("LOAD_SYNTHDEF: entry %d is malformed", i))
			return
		}
		if e.path not_in opened {
			o: Opened
			defs: [dynamic]^Loaded_Def
			err, msg := load_library(e.path, &c.load_env, &defs, &o.failed, c.by_hash)
			if err != .None {
				o.err = msg
				delete(defs)
			} else {
				delete(msg)
				o.defs = defs
				new_lib: rawptr
				for d in defs {
					if def_hash(d) in c.by_hash {continue}
					c.by_hash[def_hash(d)] = d
					append(&new_defs, d)
					new_lib = d.lib
				}
				if new_lib != nil {
					append(&c.libs, new_lib)
					c.libs_opened += 1
				}
			}
			opened[e.path] = o
		}
		o := opened[e.path]
		reason := ""
		check_failed := false
		found: ^Loaded_Def
		if o.err != "" {
			reason = o.err
		} else if e.display_name == "" {
			reason = "the display name is empty"
		} else {
			for d in o.defs {
				if string(d.desc.name) == e.descriptor {
					found = d
					break
				}
			}
			if found == nil {
				reason = "the library has no such descriptor"
				for f in o.failed {
					if f.name == e.descriptor {
						reason = f.message
						check_failed = true
						break
					}
				}
			}
		}
		if check_failed || reason != "" {
			failed += 1
			if check_failed && check_entry < 0 {
				check_entry = i
				check_message = reason
			} else {
				// The client finds these lines by their start, "\n  entry N (path " (FAILED-CHECK-MESSAGE,
				// lisp/src/nodes.lisp): change both together.
				fmt.sbprintf(
					&problems, "\n  entry %d (path %q, descriptor %q, name %q): %s",
					i, e.path, e.descriptor, e.display_name, reason,
				)
			}
		}
		append(&bound, found)
		append(&names, e.display_name)
	}

	if failed > 0 {
		for d in new_defs {unload_if_unused(c, d)}
		if check_entry >= 0 {
			reply_error(c, rid, .load_check_failed, u64(check_entry), fmt.aprintf(
				"%s%s", check_message, strings.to_string(problems),
			))
			return
		}
		reply_error(c, rid, .invalid_argument, 0, fmt.aprintf(
			"LOAD_SYNTHDEF: %d of %d entries failed, nothing was bound:%s", failed, cmd.count, strings.to_string(problems),
		))
		return
	}
	// Unload the new defs no entry names while they are still unreferenced and
	// untouched by any bind: a bind can release (and free) a def, so no def may be
	// looked at after the first bind_name unless it is one an entry names.
	for d in new_defs {
		named := false
		for b in bound {
			if b == d {
				named = true
				break
			}
		}
		if !named {unload_if_unused(c, d)}
	}
	// A name bound twice in one LOAD ends up on its last entry, and bind_name frees
	// the def it leaves if nothing else holds it, which a later entry may still
	// name (x -> level, x -> ramp, y -> level). So hold every def until all binds are done.
	for d in bound {d.refcount += 1}
	for i in 0 ..< len(bound) {bind_name(c, names[i], bound[i])}
	for d in bound {release_def(c, d)}
	reply_ok(c, rid)
}

// "" when `count` values suit parameter `index` of `d`: an index below
// num_params, and a count of 1 for a scalar parameter or at most its
// max_length (and abi.MAX_ARRAY_LENGTH) for an array; else what is wrong,
// allocated (the caller frees it).
@(private = "file")
param_count_problem :: proc(d: ^abi.Synth_Desc, index: u16, count: u16) -> string {
	if int(index) >= d.num_params {
		return fmt.aprintf("it has %d parameters; index %d is out of range", d.num_params, index)
	}
	p := d.params[index]
	if p.kind == abi.PARAM_ARRAY {
		limit := min(p.max_length, abi.MAX_ARRAY_LENGTH)
		if int(count) > limit {
			return fmt.aprintf("array parameter %s (index %d) holds at most %d values, got %d", p.name, index, limit, count)
		}
	} else if count != 1 {
		return fmt.aprintf("parameter %s (index %d) is not an array and takes 1 value, got %d", p.name, index, count)
	}
	return ""
}

// The random seed of node `id` when the global seed is `global`: splitmix64
// applied once to global XOR (id * 0x9E3779B97F4A7C15), wrapping (Sebastiano
// Vigna's public-domain splitmix64; docs/spec.md, "Random numbers").
node_seed :: proc "contextless" (global, id: u64) -> u64 {
	z := (global ~ (id * 0x9E3779B97F4A7C15)) + 0x9E3779B97F4A7C15
	z = (z ~ (z >> 30)) * 0xBF58476D1CE4E5B9
	z = (z ~ (z >> 27)) * 0x94D049BB133111EB
	return z ~ (z >> 31)
}

control_handle_command :: proc(c: ^Control, request_id: u64, cmd: Command) {
	rid := request_id
	switch v in cmd {
	case Cmd_Load_Synthdef:
		control_load_entries(c, rid, v)

	case Cmd_New_Node:
		if old, exists := c.nodes[v.node_id]; exists {
			label := def_label(old.def_name, def_hash(old.def))
			defer delete(label)
			reply_error(c, rid, .bad_message, v.node_id, fmt.aprintf("node %d (%s) already exists", v.node_id, label))
			return
		}
		hash, bound := c.names[v.def_name]
		if !bound {
			reply_error(c, rid, .unknown_synthdef, v.node_id, fmt.aprintf("unknown synthdef '%s'", v.def_name))
			return
		}
		def := c.by_hash[hash]
		d := def.desc
		total := 0
		{
			pos := 0
			for _ in 0 ..< int(v.count) {
				e, _ := next_param_entry(v.params_raw, &pos) // decode_command checked the entries
				if problem := param_count_problem(d, e.index, e.count); problem != "" {
					label := def_label(v.def_name, hash)
					defer delete(label)
					defer delete(problem)
					reply_error(c, rid, .bad_param, v.node_id, fmt.aprintf("synthdef %s: %s", label, problem))
					return
				}
				total += int(e.count)
			}
		}
		// Bounding the table by max_nodes keeps the RT node list from ever refusing a Start
		// (the table holds every node the RT side still links).
		if len(c.nodes) >= c.engine.cfg.max_nodes {
			label := def_label(v.def_name, hash)
			defer delete(label)
			reply_error(c, rid, .bad_message, v.node_id, fmt.aprintf(
				"node limit reached (max_nodes %d); node %d (%s) not started", c.engine.cfg.max_nodes, v.node_id, label,
			))
			return
		}
		// Refused here, before engine_make_node: nothing is in the table, posted to RT or counted.
		params, p_err := make([]Param_Value, int(v.count))
		if p_err != nil {
			control_reply_out_of_memory(c, rid, v.node_id, v.def_name, hash, int(v.count) * size_of(Param_Value), .Start_Params)
			return
		}
		defer delete(params)
		values, v_err := make([]f64, total)
		if v_err != nil {
			control_reply_out_of_memory(c, rid, v.node_id, v.def_name, hash, total * size_of(f64), .Start_Params)
			return
		}
		defer delete(values)
		{
			pos, used := 0, 0
			for i in 0 ..< int(v.count) {
				e, _ := next_param_entry(v.params_raw, &pos)
				vs := values[used:][:e.count]
				for k in 0 ..< int(e.count) {vs[k] = param_entry_value(e.values_raw, k)}
				params[i] = {index = e.index, values = vs}
				used += int(e.count)
			}
		}
		seed := v.seed if v.has_seed else node_seed(c.global_seed, v.node_id)
		n, fail := engine_make_node(&c.engine, def, v.node_id, params, speaker_to_render(c, v.time), v.frac, seed)
		if fail.buffer != .None {
			// No budget yet (plan 3c brings :out-of-memory); refuse the synth, leaving nothing behind.
			control_reply_out_of_memory(c, rid, v.node_id, v.def_name, hash, fail.bytes, fail.buffer)
			return
		}
		n.def_name = strings.clone(v.def_name)
		c.nodes[v.node_id] = n
		post_to_rt(c, Rt_Start{node = n})
		reply_ok(c, rid)

	case Cmd_Set_Param:
		n, found := c.nodes[v.node_id]
		if !found {
			reply_error(c, rid, .unknown_node, v.node_id, fmt.aprintf("unknown node %d", v.node_id))
			return
		}
		if problem := param_count_problem(n.def.desc, v.index, v.count); problem != "" {
			label := def_label(n.def_name, def_hash(n.def))
			defer delete(label)
			defer delete(problem)
			reply_error(c, rid, .bad_param, v.node_id, fmt.aprintf("node %d (%s): %s", v.node_id, label, problem))
			return
		}
		if len(v.values_raw) != 8 * int(v.count) {
			// Not from decode_command (which checks): a caller built the command by hand.
			reply_error(c, rid, .bad_message, v.node_id, fmt.aprintf("SET_PARAM: %d values but %d bytes", v.count, len(v.values_raw)))
			return
		}
		buf: [abi.MAX_ARRAY_LENGTH]f64 // param_count_problem bounds count by this
		for k in 0 ..< int(v.count) {buf[k] = param_entry_value(v.values_raw, k)}
		m := Rt_Set{node_id = v.node_id, time = speaker_to_render(c, v.time), frac = v.frac, index = v.index, values = buf[:v.count]}
		if !post_to_rt(c, m) {
			e := &c.engine
			reply_error(c, rid, .array_pool_full, v.node_id, fmt.aprintf(
				"array pool full (%d values, %d free); SET_PARAM of %d values to node %d not sent",
				e.num_chunks * ARRAY_CHUNK_VALUES, e.free_chunk_count * ARRAY_CHUNK_VALUES, v.count, v.node_id,
			))
			return
		}
		reply_ok(c, rid)

	case Cmd_Free_Node:
		if v.node_id not_in c.nodes {
			reply_error(c, rid, .unknown_node, v.node_id, fmt.aprintf("unknown node %d", v.node_id))
			return
		}
		post_to_rt(c, Rt_Free{node_id = v.node_id, time = speaker_to_render(c, v.time), frac = v.frac})
		reply_ok(c, rid)

	case Cmd_Render:
		if !c.offline {
			reply_error(c, rid, .not_offline, 0, fmt.aprintf("RENDER needs the offline (null) driver"))
			return
		}
		format: Wav_Format
		switch v.format {
		case 0: format = .F32
		case 1: format = .F64
		case:
			reply_error(c, rid, .bad_message, 0, fmt.aprintf("unknown render format %d", v.format))
			return
		}
		kind, msg, ok := offline_render(c, v.until, v.path, format)
		if !ok {
			reply_error(c, rid, kind, 0, msg)
			return
		}
		reply_ok(c, rid)

	case Cmd_Quit:
		c.quit = true
		reply_ok(c, rid)

	case Cmd_Set_Seed:
		c.global_seed = v.seed
		reply_ok(c, rid)

	case Cmd_Hello:
		// One client per engine in plan 1, so client_id is always 1.
		if v.protocol_version != PROTOCOL_VERSION {
			reply_error(c, rid, .protocol_version, 0, fmt.aprintf(
				"protocol version mismatch: client speaks %d, engine speaks %d", v.protocol_version, PROTOCOL_VERSION,
			))
			return
		}
		ec := c.engine.cfg
		c.reply(c, rid, Reply_Hello_Ok{
			client_id        = 1,
			protocol_version = PROTOCOL_VERSION,
			sample_rate      = ec.sample_rate,
			block_size       = u32(ec.block_size),
			num_outputs      = u32(ec.num_outputs),
			output_latency   = ec.output_latency,
			device_latency   = u32(c.device_latency),
			callback_period  = u32(c.callback_period),
		})

	case Cmd_Status:
		dc := c.device_counters
		e := &c.engine
		c.reply(c, rid, Reply_Status_Ok{
			callbacks                  = u64(device_counter_read(&dc.callbacks)),
			late_callbacks             = u64(device_counter_read(&dc.late_callbacks)),
			likely_underruns           = u64(device_counter_read(&dc.likely_underruns)),
			worst_gap_ns               = u64(device_counter_read(&dc.worst_gap_ns)),
			oversized_callbacks        = u64(device_counter_read(&dc.oversized_callbacks)),
			late_events                = u64(sync.atomic_load_explicit(&e.late_events, .Relaxed)),
			late_notifications_dropped = u64(
				sync.atomic_load_explicit(&e.late_dropped, .Relaxed) +
				sync.atomic_load_explicit(&c.late_reports_dropped, .Relaxed),
			),
		})

	case:
		reply_error(c, rid, .bad_message, 0, fmt.aprintf("unsupported command"))
	}
}

// Renders from the current engine sample_time (`start`) up to the absolute render
// sample `until` into the WAV file at `path`, as fast as the CPU allows. Writes
// exactly until - start frames (0 when until <= start: a valid empty WAV).
// Whole blocks are rendered; only the frames below `until` are written, so when
// the last block is partial its tail is discarded but the engine's sample_time
// has still advanced to that block's end (the next render starts there).
// Output is streamed to disk block by block (see wav.odin), so memory use is
// independent of the render length. control_poll runs after every block:
// garbage is reclaimed and LATE replies go out while rendering.
// On failure returns the Error_Kind and an allocated message (the caller frees
// it); a file that failed mid-render is closed with a valid header for the frames
// written, and stays on disk. Offline use only: the caller must be the sole
// thread driving this Control.
// Every block also writes the timing record (if c.timing is set): sample_time =
// block start, host_ns = 0 (offline there is no wall clock), output_latency
// from the config; and once more when the render ends, with sample_time = the
// position the next block starts at, so a client's (now) is the render position
// after the render. Offline time advances only by rendering. Before
// each block it checks control_stop_requested: a stop (stdin closed, signal)
// ends the render with io_error "render aborted", the file closed with a valid
// header for the frames written so far.
offline_render :: proc(c: ^Control, until: i64, path: string, format: Wav_Format) -> (kind: Error_Kind, msg: string, ok: bool) {
	if !c.offline {
		return .not_offline, fmt.aprintf("RENDER needs the offline (null) driver"), false
	}
	e := &c.engine
	w: Wav_Writer
	if err := wav_writer_open(&w, path, len(e.outputs), int(e.cfg.sample_rate), format); err != nil {
		return .io_error, fmt.aprintf("cannot create %q: %s", path, os.error_string(err)), false
	}
	failed, aborted := false, false
	for e.sample_time < until {
		if control_stop_requested(c) {
			aborted = true
			break
		}
		t0 := e.sample_time
		if c.timing != nil {timing_write(c.timing, t0, 0, e.cfg.output_latency)}
		rt_tick(c)
		n := int(min(i64(e.cfg.block_size), until - t0))
		if !wav_writer_append(&w, e.outputs, 0, n) {
			failed = true
			break
		}
		control_poll(c)
	}
	if c.timing != nil {timing_write(c.timing, e.sample_time, 0, e.cfg.output_latency)}
	if failed {
		reason := wav_writer_error_string(&w)
		wav_writer_close(&w)
		defer delete(reason)
		return .io_error, fmt.aprintf("cannot write %q: %s", path, reason), false
	}
	if aborted {
		wav_writer_close(&w)
		return .io_error, fmt.aprintf("render aborted"), false
	}
	if err := wav_writer_close(&w); err != nil {
		return .io_error, fmt.aprintf("cannot finish %q: %s", path, os.error_string(err)), false
	}
	return {}, "", true
}

// Control side, called whenever convenient (Task 9: on wake-up and on a timeout).
// Reclaims the message slots the RT side returned, flushes the control -> RT
// backlog, then drains the RT -> control ring: garbage
// nodes are removed from the table and their memory freed (nothing in the
// synthdef is called); late reports become LATE replies (request_id 0).
control_poll :: proc(c: ^Control) {
	engine_reclaim(&c.engine)
	flush_backlog(c)
	r: Rt_Report
	for {
		n, ok := ring_read(c.from_rt, mem.ptr_to_bytes(&r))
		if !ok {break}
		assert(n == size_of(Rt_Report))
		switch r.kind {
		case .Garbage:
			node := r.node
			if cur, found := c.nodes[node.id]; found && cur == node {
				delete_key(&c.nodes, node.id)
			}
			if c.on_reclaim != nil {c.on_reclaim(c, node.id)}
			def := node.def
			engine_free_node(node) // drops the node's reference on its def
			unload_if_unused(c, def)
			c.nodes_reclaimed += 1
		case .Late:
			c.reply(c, 0, Reply_Late{node_id = r.late.node_id, late_by = r.late.late_by})
		}
	}
}

// ---------------------------------------------------------------- RT side

@(private = "file")
write_report :: #force_inline proc "contextless" (c: ^Control, r: Rt_Report) -> bool {
	r := r
	return ring_write(c.from_rt, mem.ptr_to_bytes(&r))
}

@(private = "file")
overflow_append :: proc "contextless" (c: ^Control, n: ^Node) {
	n.garbage_next = nil
	if c.overflow_tail == nil {
		c.overflow_head = n
		sync.atomic_add_explicit(&c.overflow_used, 1, .Relaxed)
	} else {
		c.overflow_tail.garbage_next = n
	}
	c.overflow_tail = n
}

// Moves one slot into the pending heap. False means "keep it and stop draining".
@(private = "file")
rt_try_post :: #force_inline proc "contextless" (e: ^Engine, s: u32) -> bool {
	if e.queue_len == len(e.queue) {return false} // heap full: don't count it as a dropped post
	return rt_post_slot(e, s)
}

// The RT thread's per-block entry. Renders one block into c.engine.outputs.
rt_tick :: proc "contextless" (c: ^Control) {
	e := &c.engine

	// 1. Control -> RT: carry first, then the ring, until the heap refuses.
	draining := true
	if c.rt_has_carry {
		if rt_try_post(e, c.rt_carry) {
			c.rt_has_carry = false
		} else {
			draining = false
		}
	}
	for draining {
		m: u32
		n, ok := ring_read(c.to_rt, mem.ptr_to_bytes(&m))
		if !ok && n == 0 {break}
		if n != size_of(u32) || int(m) >= len(e.slots) {
			// Cannot happen: only control_* writes this ring, always a slot id.
			// A shorter record is skipped; a longer one cannot be read and stays (draining stops).
			sync.atomic_add_explicit(&c.bad_rt_records, 1, .Relaxed)
			when ODIN_DEBUG {intrinsics.debug_trap()}
			if !ok {break}
			continue
		}
		if !rt_try_post(e, m) {
			c.rt_carry = m
			c.rt_has_carry = true
			break
		}
	}

	// 2.
	rt_process_block(e)

	// 3. RT -> control: overflow list first, then new garbage, then late reports.
	// Rule: no node field may be touched after its garbage report is written.
	// Once the report is published (release), the control thread may free the
	// node at any moment, so everything a node needs is read or written first,
	// and a failed write (nothing published) is the only path that touches it again.
	for c.overflow_head != nil {
		n := c.overflow_head
		next := n.garbage_next
		n.garbage_next = nil
		if !write_report(c, {kind = .Garbage, node = n}) {
			n.garbage_next = next // not published: still ours
			break
		}
		// n is the control side's now: do not touch it.
		c.overflow_head = next
		if next == nil {c.overflow_tail = nil}
	}
	for n in e.garbage_out[:e.garbage_count] {
		// garbage_next is nil here (never on a list); a failed write publishes nothing.
		if c.overflow_head != nil || !write_report(c, {kind = .Garbage, node = n}) {
			overflow_append(c, n)
		}
	}
	e.garbage_count = 0
	for l in e.late_out[:e.late_count] {
		if !write_report(c, {kind = .Late, late = l}) {
			sync.atomic_add_explicit(&c.late_reports_dropped, 1, .Relaxed)
		}
	}
	e.late_count = 0
}
