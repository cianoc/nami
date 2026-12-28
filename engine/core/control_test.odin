package core

import "core:fmt"
import "core:mem"
import "core:strings"
import "core:testing"

// Single-threaded tests of the control/RT split: each test calls
// control_handle_command, rt_tick and control_poll in turn. Every test runs
// under its own tracking allocator and fails on leaks or bad frees.

Captured :: struct {
	request_id: u64,
	reply:      Reply,
}

Harness :: struct {
	c:         Control,
	replies:   [dynamic]Captured,
	reclaimed: [dynamic]u64, // node ids in reclaim order
}

record_reclaim :: proc(c: ^Control, node_id: u64) {
	append(&(^Harness)(c.user).reclaimed, node_id)
}

// Copies every reply (error messages are freed by the control side after the sink returns).
capture_sink :: proc(c: ^Control, request_id: u64, reply: Reply) {
	h := (^Harness)(c.user)
	r := reply
	if e, ok := r.(Reply_Error); ok {
		e.message = strings.clone(e.message)
		r = e
	}
	append(&h.replies, Captured{request_id, r})
}

harness_init :: proc(h: ^Harness, cfg: Control_Config = {}) {
	cfg := cfg
	if cfg.engine == {} {
		cfg.engine = {sample_rate = 48000, block_size = BS, num_outputs = 2}
	}
	control_init(&h.c, cfg, capture_sink, h)
	h.c.on_reclaim = record_reclaim
}

harness_destroy :: proc(h: ^Harness) {
	control_destroy(&h.c)
	clear_replies(h)
	delete(h.replies)
	delete(h.reclaimed)
}

clear_replies :: proc(h: ^Harness) {
	for r in h.replies {
		if e, ok := r.reply.(Reply_Error); ok {delete(e.message)}
	}
	clear(&h.replies)
}

// The last reply, which must have request id `rid`.
last_reply :: proc(t: ^testing.T, h: ^Harness, rid: u64, loc := #caller_location) -> (r: Reply, ok: bool) {
	if !testing.expect(t, len(h.replies) > 0, "no reply", loc = loc) {return}
	c := h.replies[len(h.replies) - 1]
	testing.expect_value(t, c.request_id, rid, loc = loc)
	return c.reply, true
}

expect_ok :: proc(t: ^testing.T, h: ^Harness, rid: u64, loc := #caller_location) -> bool {
	r := last_reply(t, h, rid, loc) or_return
	_, is_ok := r.(Reply_Ok)
	return testing.expectf(t, is_ok, "want OK, got %v", r, loc = loc)
}

expect_error :: proc(t: ^testing.T, h: ^Harness, rid: u64, kind: Error_Kind, node_id: u64, loc := #caller_location) -> (msg: string, ok: bool) {
	r := last_reply(t, h, rid, loc) or_return
	e, is_err := r.(Reply_Error)
	if !testing.expectf(t, is_err, "want ERROR %v, got %v", kind, r, loc = loc) {return}
	testing.expect_value(t, e.kind, kind, loc = loc)
	testing.expect_value(t, e.node_id, node_id, loc = loc)
	return e.message, true
}

track_begin :: proc(tr: ^mem.Tracking_Allocator) -> mem.Allocator {
	mem.tracking_allocator_init(tr, context.allocator)
	return mem.tracking_allocator(tr)
}

track_end :: proc(t: ^testing.T, tr: ^mem.Tracking_Allocator) {
	for _, entry in tr.allocation_map {
		testing.expectf(t, false, "leak: %v bytes at %v", entry.size, entry.location)
	}
	for b in tr.bad_free_array {
		testing.expectf(t, false, "bad free: %p at %v", b.memory, b.location)
	}
	mem.tracking_allocator_destroy(tr)
}

// LOADs the fixture's two synthdefs under their descriptor names.
load_fixture :: proc(t: ^testing.T, h: ^Harness, loc := #caller_location) -> bool {
	path := fixture_path("fixture")
	return load_entries(
		t, h, 1, {{path, "fixture_level", "fixture_level"}, {path, "fixture_ramp", "fixture_ramp"}}, loc,
	)
}

load_entries :: proc(t: ^testing.T, h: ^Harness, rid: u64, entries: []Load_Entry, loc := #caller_location) -> bool {
	cmd, made := make_load_cmd(entries, context.temp_allocator)
	if !testing.expect(t, made, "bad entries", loc = loc) {return false}
	control_handle_command(&h.c, rid, cmd)
	return expect_ok(t, h, rid, loc)
}

// LOADs `entries` and expects the one atomic-failure error; returns its message.
load_entries_fail :: proc(t: ^testing.T, h: ^Harness, rid: u64, entries: []Load_Entry, loc := #caller_location) -> (msg: string, ok: bool) {
	cmd, made := make_load_cmd(entries, context.temp_allocator)
	if !testing.expect(t, made, "bad entries", loc = loc) {return}
	control_handle_command(&h.c, rid, cmd)
	return expect_error(t, h, rid, .invalid_argument, 0, loc)
}

// A SET_PARAM of the one value of a scalar parameter (its bytes in the temp allocator).
set_cmd :: proc(node_id: u64, index: u16, value: f64, time: i64 = -1) -> Cmd_Set_Param {
	vs := [1]f64{value}
	return set_cmd_values(node_id, index, vs[:], time)
}

// A SET_PARAM of len(values) values (its bytes in the temp allocator).
set_cmd_values :: proc(node_id: u64, index: u16, values: []f64, time: i64 = -1) -> Cmd_Set_Param {
	raw := make([]u8, 8 * len(values), context.temp_allocator)
	put_param_values(raw, values)
	return {node_id = node_id, time = time, index = index, count = u16(len(values)), values_raw = raw}
}

// One NEW_NODE parameter entry of a scalar parameter (in the temp allocator).
scalar_entry :: proc(index: u16, value: f64) -> []u8 {
	vs := [1]f64{value}
	return array_entry(index, vs[:])
}

// One NEW_NODE parameter entry of len(values) values (in the temp allocator).
array_entry :: proc(index: u16, values: []f64) -> []u8 {
	raw := make([]u8, param_entry_size(len(values)), context.temp_allocator)
	put_param_entry(raw, 0, index, values)
	return raw
}

new_node :: proc(h: ^Harness, rid: u64, id: u64, def: string, time: i64 = -1) {
	control_handle_command(&h.c, rid, Cmd_New_Node{node_id = id, def_name = def, time = time})
}

// ---------------------------------------------------------------- brief tests

@(test)
test_new_node_unknown_def :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 5, "nope")
	msg, ok := expect_error(t, &h, 2, .unknown_synthdef, 5)
	if ok {testing.expectf(t, strings.contains(msg, "nope"), "message %q does not name the def", msg)}
	testing.expect_value(t, len(h.c.nodes), 0)
}

@(test)
test_set_unknown_node :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	control_handle_command(&h.c, 3, set_cmd(99, 0, 1))
	expect_error(t, &h, 3, .unknown_node, 99)
	control_handle_command(&h.c, 4, Cmd_Free_Node{node_id = 99, time = -1})
	expect_error(t, &h, 4, .unknown_node, 99)
}

@(test)
test_bad_param_index :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 1, "fixture_level")
	expect_ok(t, &h, 2)
	control_handle_command(&h.c, 3, set_cmd(1, 7, 1))
	expect_error(t, &h, 3, .bad_param, 1)

	// NEW_NODE with an out-of-range parameter index is refused before anything is allocated.
	control_handle_command(&h.c, 4, Cmd_New_Node{node_id = 2, def_name = "fixture_level", time = -1, count = 1, params_raw = scalar_entry(7, 0.1)})
	expect_error(t, &h, 4, .bad_param, 2)
	testing.expect_value(t, len(h.c.nodes), 1)
}

@(test)
test_garbage_overflow :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2}, from_rt_ring_bytes = 2 * FROM_RT_RECORD_BYTES})
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	// Burst 1: nodes 1..10.
	burst(t, &h, 1)
	testing.expect_value(t, h.c.overflow_used, 1)
	// Burst 2, separate: a new overflow episode.
	burst(t, &h, 11)
	testing.expect_value(t, h.c.overflow_used, 2)
	testing.expect_value(t, h.c.nodes_reclaimed, 20) // each exactly once; a double free shows as a bad free
	testing.expect_value(t, h.c.engine.num_nodes, 0)
}

// Starts nodes first..first+9, frees all 10 in one block (ring holds 2, 8 overflow),
// ticks once more without polling, then polls and ticks until all are reclaimed in FIFO order.
@(private = "file")
burst :: proc(t: ^testing.T, h: ^Harness, first: u64, loc := #caller_location) {
	episodes := h.c.overflow_used
	clear(&h.reclaimed)
	for i in first ..< first + 10 {new_node(h, 1000 + i, i, "fixture_ramp")}
	testing.expect_value(t, len(h.c.nodes), 10, loc = loc)
	rt_tick(&h.c) // all start
	for i in first ..< first + 10 {control_handle_command(&h.c, 2000 + i, Cmd_Free_Node{node_id = i, time = -1})}
	rt_tick(&h.c) // all 10 done in this block: 2 fit in the ring, 8 go onto the overflow list
	testing.expect_value(t, h.c.engine.num_nodes, 0, loc = loc)
	testing.expect_value(t, h.c.overflow_used, episodes + 1, loc = loc)
	testing.expect(t, h.c.overflow_head != nil, loc = loc)
	rt_tick(&h.c) // still no poll: the list stays, same episode
	testing.expect_value(t, h.c.overflow_used, episodes + 1, loc = loc)
	testing.expect_value(t, len(h.c.nodes), 10, loc = loc)

	for _ in 0 ..< 20 {
		control_poll(&h.c)
		if len(h.c.nodes) == 0 {break}
		rt_tick(&h.c)
	}
	testing.expect_value(t, len(h.c.nodes), 0, loc = loc)
	testing.expect(t, h.c.overflow_head == nil && h.c.overflow_tail == nil, loc = loc)
	testing.expect_value(t, h.c.overflow_used, episodes + 1, loc = loc)
	if testing.expect_value(t, len(h.reclaimed), 10, loc = loc) {
		for id, k in h.reclaimed {
			if !testing.expectf(t, id == first + u64(k), "reclaim %d: got node %d, want %d", k, id, first + u64(k), loc = loc) {break}
		}
	}
}

@(test)
test_latency_conversion :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2, output_latency = 256}})
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 1, "fixture_ramp", time = 1000)
	expect_ok(t, &h, 2)
	n := h.c.nodes[1]
	testing.expect_value(t, n.start_time, 744)
	out: [dynamic]f64
	defer delete(out)
	for _ in 0 ..< 13 { // render 0..831
		rt_tick(&h.c)
		append(&out, ..h.c.engine.outputs[0])
	}
	for i in 0 ..< len(out) {
		want := i < 744 ? 0 : f64(i)
		if !testing.expectf(t, out[i] == want, "render sample %d: got %v, want %v", i, out[i], want) {break}
	}

	// Speaker time -1 is ASAP, not render time -257.
	new_node(&h, 3, 2, "fixture_ramp", time = -1)
	testing.expect_value(t, h.c.nodes[2].start_time, RT_ASAP)
}

// ---------------------------------------------------------------- further tests

@(test)
test_new_node_roundtrip :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 1, "fixture_level")
	expect_ok(t, &h, 2)
	rt_tick(&h.c)
	for v, i in h.c.engine.outputs[0] {
		if !testing.expectf(t, v == 0.5, "sample %d: got %v, want 0.5", i, v) {break}
	}

	control_handle_command(&h.c, 3, set_cmd(1, 0, 0.25))
	expect_ok(t, &h, 3)
	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.outputs[0][0], 0.25)
	control_poll(&h.c)
	testing.expect_value(t, len(h.replies), 3) // no LATE for ASAP messages
}

@(test)
test_new_node_out_of_memory :: proc(t: ^testing.T) {
	// A NEW_NODE whose state cannot be allocated is refused with bad_message
	// naming the synth and the bytes; nothing is kept or posted, and the id
	// can be used again.
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	hash := h.c.names["fixture_level"]
	def := h.c.by_hash[hash]
	state_bytes := def.desc.state_size(48000)
	refcount := def.refcount
	free_slots := h.c.engine.free_slot_count
	touched := h.c.engine.node_bytes_touched
	fa := Fail_Allocator{backing = context.allocator, fail_size = state_bytes, fail_align = max(def.desc.state_align, BUFFER_ALIGN)}
	{
		context.allocator = fail_allocator(&fa)
		new_node(&h, 2, 1, "fixture_level")
	}
	testing.expect_value(t, fa.failed, 1)
	msg, ok := expect_error(t, &h, 2, .bad_message, 1)
	if ok {
		label := def_label("fixture_level", hash)
		defer delete(label)
		bytes := fmt.tprintf("%d bytes", state_bytes)
		testing.expectf(t, strings.contains(msg, label), "message %q does not name %s", msg, label)
		testing.expectf(t, strings.contains(msg, bytes), "message %q does not give %s", msg, bytes)
		testing.expectf(t, strings.contains(msg, "out of memory"), "message %q", msg)
		testing.expectf(t, strings.contains(msg, "state"), "message %q does not name the state", msg)
	}
	testing.expect(t, 1 not_in h.c.nodes)
	testing.expect_value(t, len(h.c.to_rt_backlog), 0)
	testing.expect_value(t, h.c.engine.free_slot_count, free_slots) // no Start body taken
	testing.expect_value(t, def.refcount, refcount)
	testing.expect_value(t, h.c.engine.node_bytes_touched, touched)
	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.num_nodes, 0)

	// The same id starts normally once memory is there.
	new_node(&h, 3, 1, "fixture_level")
	expect_ok(t, &h, 3)
	testing.expect(t, 1 in h.c.nodes)
	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.num_nodes, 1)
	testing.expect_value(t, h.c.engine.outputs[0][0], 0.5)
}

@(test)
test_new_node_start_params_out_of_memory :: proc(t: ^testing.T) {
	// A NEW_NODE whose start-parameter arrays (params, then values) cannot be
	// allocated is refused with bad_message naming the synth, the buffer and the
	// bytes; nothing is kept or posted, and the id can be used again.
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	hash := h.c.names["fixture_level"]
	def := h.c.by_hash[hash]
	// One scalar parameter: params is 1 Param_Value (24 B), values is 1 f64 (8 B).
	cases := [2]struct {
		what:  string,
		bytes: int,
		align: int,
	}{{"params", 1 * size_of(Param_Value), align_of(Param_Value)}, {"values", 1 * size_of(f64), align_of(f64)}}
	for tc, i in cases {
		id := u64(10 + i)
		rid := u64(100 + 10 * i)
		refcount := def.refcount
		free_slots := h.c.engine.free_slot_count
		touched := h.c.engine.node_bytes_touched
		num_nodes := h.c.engine.num_nodes
		fa := Fail_Allocator{backing = context.allocator, fail_size = tc.bytes, fail_align = tc.align}
		{
			context.allocator = fail_allocator(&fa)
			control_handle_command(&h.c, rid, Cmd_New_Node{node_id = id, def_name = "fixture_level", time = -1, count = 1, params_raw = scalar_entry(0, 0.25)})
		}
		testing.expectf(t, fa.failed == 1, "%s: %d allocations refused, want 1", tc.what, fa.failed)
		msg, ok := expect_error(t, &h, rid, .bad_message, id)
		if ok {
			label := def_label("fixture_level", hash)
			defer delete(label)
			bytes := fmt.tprintf("%d bytes", tc.bytes)
			testing.expectf(t, strings.contains(msg, "out of memory"), "%s: message %q", tc.what, msg)
			testing.expectf(t, strings.contains(msg, label), "%s: message %q does not name %s", tc.what, msg, label)
			testing.expectf(t, strings.contains(msg, "start parameters"), "%s: message %q does not name the start parameters", tc.what, msg)
			testing.expectf(t, strings.contains(msg, bytes), "%s: message %q does not give %s", tc.what, msg, bytes)
		}
		testing.expectf(t, id not_in h.c.nodes, "%s: node %d kept", tc.what, id)
		testing.expect_value(t, len(h.c.to_rt_backlog), 0)
		testing.expect_value(t, h.c.engine.free_slot_count, free_slots) // no Start body taken
		testing.expect_value(t, def.refcount, refcount)
		testing.expect_value(t, h.c.engine.node_bytes_touched, touched)
		rt_tick(&h.c)
		testing.expect_value(t, h.c.engine.num_nodes, num_nodes)

		// The same id starts normally once memory is there.
		control_handle_command(&h.c, rid + 1, Cmd_New_Node{node_id = id, def_name = "fixture_level", time = -1, count = 1, params_raw = scalar_entry(0, 0.25)})
		expect_ok(t, &h, rid + 1)
		testing.expect(t, id in h.c.nodes)
		rt_tick(&h.c)
		testing.expect_value(t, h.c.engine.num_nodes, num_nodes + 1)
	}
	testing.expect_value(t, h.c.engine.outputs[0][0], 0.5) // two nodes at level 0.25
}

@(test)
test_free_node_reclaims :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	cycle :: proc(t: ^testing.T, h: ^Harness, id: u64) {
		new_node(h, 10 + id, id, "fixture_level")
		expect_ok(t, h, 10 + id)
		testing.expect(t, id in h.c.nodes)
		rt_tick(&h.c)
		control_handle_command(&h.c, 20 + id, Cmd_Free_Node{node_id = id, time = -1})
		expect_ok(t, h, 20 + id)
		rt_tick(&h.c) // node done -> garbage report in the ring
		testing.expect(t, id in h.c.nodes) // not reclaimed until the control side polls
		control_poll(&h.c)
		testing.expect(t, id not_in h.c.nodes)
	}

	cycle(t, &h, 1) // warm-up: the node table's map storage is allocated here
	live := len(tr.allocation_map)
	cycle(t, &h, 2)
	testing.expect_value(t, len(tr.allocation_map), live) // the node's memory was freed by control_poll
	testing.expect_value(t, h.c.nodes_reclaimed, 2)
	control_handle_command(&h.c, 30, set_cmd(2, 0, 1))
	expect_error(t, &h, 30, .unknown_node, 2)
}

@(test)
test_late_new_node_reply :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	for _ in 0 ..< 10 {rt_tick(&h.c)} // render time 640
	new_node(&h, 2, 4, "fixture_ramp", time = 100)
	expect_ok(t, &h, 2)
	rt_tick(&h.c)
	control_poll(&h.c)
	r, ok := last_reply(t, &h, 0)
	if !ok {return}
	l, is_late := r.(Reply_Late)
	if testing.expectf(t, is_late, "want LATE, got %v", r) {
		testing.expect_value(t, l.node_id, 4)
		testing.expect_value(t, l.late_by, 540)
	}
}

// Backpressure past max_pending lives in the control-side backlog: with 4
// slots, 4 messages are in flight per block and the rest wait until
// control_poll reclaims slots. (rt_carry, which this test was named after,
// now only holds a slot rt_post_slot refuses, a Start with the node list
// full, which the control side's max_nodes bound prevents; this checks it
// stays unused.)
@(test)
test_backlog_beyond_max_pending :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2, max_pending = 4}})
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	// Start + 10 sets; 4 slots (max_pending), so 4 are in flight per block and
	// the rest wait in the control-side backlog until control_poll reclaims
	// the slots the RT side returned.
	new_node(&h, 2, 1, "fixture_level")
	for i in 1 ..= 10 {
		control_handle_command(&h.c, u64(10 + i), set_cmd(1, 0, f64(i) / 10))
		expect_ok(t, &h, u64(10 + i))
	}
	testing.expect_value(t, len(h.c.to_rt_backlog), 7)
	want := [3]f64{0.3, 0.7, 1.0} // last value applied in each block
	for w, b in want {
		if b > 0 {control_poll(&h.c)}
		rt_tick(&h.c)
		testing.expectf(t, h.c.engine.outputs[0][BS - 1] == w, "block %d: got %v, want %v", b, h.c.engine.outputs[0][BS - 1], w)
	}
	testing.expect(t, !h.c.rt_has_carry)
	testing.expect_value(t, h.c.engine.posts_dropped, 0)
	testing.expect_value(t, h.c.engine.queue_len, 0)
}

@(test)
test_control_errors :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("does_not_exist")
	if msg, ok := load_entries_fail(t, &h, 1, {{path, "x", "x"}}); ok {
		testing.expectf(t, strings.contains(msg, path), "message %q does not name the file", msg)
	}
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 1, "fixture_ramp")
	expect_ok(t, &h, 2)
	new_node(&h, 3, 1, "fixture_level")
	if msg, ok := expect_error(t, &h, 3, .bad_message, 1); ok {
		testing.expectf(t, strings.contains(msg, "1"), "message %q does not name the id", msg)
	}

	control_handle_command(&h.c, 4, Cmd_Hello{protocol_version = PROTOCOL_VERSION + 1})
	expect_error(t, &h, 4, .protocol_version, 0)
	control_handle_command(&h.c, 5, Cmd_Render{until = 100, path = "x.wav"})
	expect_error(t, &h, 5, .not_offline, 0)

	testing.expect(t, !h.c.quit)
	control_handle_command(&h.c, 6, Cmd_Quit{})
	expect_ok(t, &h, 6)
	testing.expect(t, h.c.quit)
}

@(test)
test_reload_same_hash_is_a_rebind :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	new_node(&h, 2, 1, "fixture_level")
	old := h.c.nodes[1].def
	if !load_fixture(t, &h) {return}
	// The same descriptors (same hashes): nothing is loaded again.
	testing.expect_value(t, h.c.libs_opened, 1)
	testing.expect(t, h.c.by_hash["fixture_level"] == old)
	new_node(&h, 3, 2, "fixture_level")
	testing.expect(t, h.c.nodes[2].def == old)
	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.outputs[0][0], 1.0) // 0.5 + 0.5
}

HASHED_HEX :: "0b41c20000000000000000000000000000000000000000000000000000000000"
HASHED_B_HEX :: "7e57b00000000000000000000000000000000000000000000000000000000000"

// LOADs the one synthdef of fixture library `fixture` ("hashed" or "hashed_b") as `name`.
load_as :: proc(t: ^testing.T, h: ^Harness, rid: u64, fixture: string, name: string, loc := #caller_location) -> bool {
	descriptor := HASHED_HEX if fixture == "hashed" else HASHED_B_HEX
	return load_entries(t, h, rid, {{fixture_path(fixture), descriptor, name}}, loc)
}

@(test)
test_load_by_hash :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	if !load_as(t, &h, 1, "hashed", "a") {return}
	if !load_as(t, &h, 2, "hashed", "b") {return}
	// One library opened, one Loaded_Def, two names bound to its hash.
	testing.expect_value(t, h.c.libs_opened, 1)
	testing.expect_value(t, len(h.c.libs), 1)
	testing.expect_value(t, len(h.c.by_hash), 1)
	testing.expect(t, HASHED_HEX in h.c.by_hash)
	testing.expect_value(t, h.c.names["a"], HASHED_HEX)
	testing.expect_value(t, h.c.names["b"], HASHED_HEX)

	new_node(&h, 3, 1, "a")
	expect_ok(t, &h, 3)
	new_node(&h, 4, 2, "b")
	expect_ok(t, &h, 4)
	testing.expect(t, h.c.nodes[1].def == h.c.nodes[2].def)
	testing.expect_value(t, h.c.nodes[1].def_name, "a")
	testing.expect_value(t, h.c.nodes[2].def_name, "b")

	new_node(&h, 5, 3, "unbound")
	if msg, ok := expect_error(t, &h, 5, .unknown_synthdef, 3); ok {
		testing.expectf(t, strings.contains(msg, "unbound"), "message %q does not name the def", msg)
	}
	testing.expect_value(t, len(h.c.nodes), 2)

	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.outputs[0][0], 1.0) // 0.5 + 0.5
}

@(test)
test_errors_carry_node_name :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	if !load_as(t, &h, 1, "hashed", "a") {return}
	if !load_as(t, &h, 2, "hashed", "b") {return}
	new_node(&h, 3, 1, "a")
	expect_ok(t, &h, 3)
	new_node(&h, 4, 2, "b")
	expect_ok(t, &h, 4)

	control_handle_command(&h.c, 5, set_cmd(1, 1, 1))
	if msg, ok := expect_error(t, &h, 5, .bad_param, 1); ok {
		testing.expectf(t, strings.contains(msg, "a@0b41c2"), "message %q does not name a@0b41c2", msg)
	}
	control_handle_command(&h.c, 6, set_cmd(2, 1, 1))
	if msg, ok := expect_error(t, &h, 6, .bad_param, 2); ok {
		testing.expectf(t, strings.contains(msg, "b@0b41c2"), "message %q does not name b@0b41c2", msg)
	}

	// NEW_NODE with an out-of-range index names the synthdef the same way.
	control_handle_command(&h.c, 7, Cmd_New_Node{node_id = 3, def_name = "b", time = -1, count = 1, params_raw = scalar_entry(1, 0.5)})
	if msg, ok := expect_error(t, &h, 7, .bad_param, 3); ok {
		testing.expectf(t, strings.contains(msg, "b@0b41c2"), "message %q does not name b@0b41c2", msg)
	}
	testing.expect_value(t, len(h.c.nodes), 2)
}

@(test)
test_rebind_keeps_old_version_for_its_nodes :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	if !load_as(t, &h, 1, "hashed", "a") {return}
	new_node(&h, 2, 1, "a") // level 0.5
	expect_ok(t, &h, 2)
	if !load_as(t, &h, 3, "hashed_b", "a") {return}
	testing.expect_value(t, h.c.names["a"], HASHED_B_HEX)
	testing.expect_value(t, len(h.c.by_hash), 2) // the old version stays for node 1
	new_node(&h, 4, 2, "a") // level 0.25
	expect_ok(t, &h, 4)
	rt_tick(&h.c)
	testing.expect_value(t, h.c.engine.outputs[0][0], 0.75)

	// Node 1's errors still name the version it started with.
	control_handle_command(&h.c, 5, set_cmd(1, 1, 1))
	if msg, ok := expect_error(t, &h, 5, .bad_param, 1); ok {
		testing.expectf(t, strings.contains(msg, "a@0b41c2"), "message %q does not name a@0b41c2", msg)
	}

	// Once node 1 is reclaimed nothing refers to the old version: it is unloaded.
	control_handle_command(&h.c, 6, Cmd_Free_Node{node_id = 1, time = -1})
	expect_ok(t, &h, 6)
	rt_tick(&h.c)
	control_poll(&h.c)
	testing.expect_value(t, len(h.c.nodes), 1)
	testing.expect_value(t, len(h.c.by_hash), 1)
	testing.expect(t, HASHED_B_HEX in h.c.by_hash)
	testing.expect_value(t, len(h.c.libs), 1)

	// Loading the old hash again opens it again.
	if !load_as(t, &h, 7, "hashed", "b") {return}
	testing.expect_value(t, h.c.libs_opened, 3)
	testing.expect_value(t, len(h.c.by_hash), 2)
}

// A library with two synthdefs binds any subset of them, each under its own name.
@(test)
test_load_picks_descriptors :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	if !load_entries(t, &h, 1, {{path, "fixture_ramp", "r"}}) {return}
	testing.expect_value(t, len(h.c.names), 1)
	testing.expect_value(t, len(h.c.by_hash), 1) // the unnamed fixture_level is unloaded again
	new_node(&h, 2, 1, "r")
	expect_ok(t, &h, 2)
	new_node(&h, 3, 2, "fixture_level")
	expect_error(t, &h, 3, .unknown_synthdef, 2)
}

@(test)
test_load_entries_atomic :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	// Two valid entries and one naming a missing descriptor: nothing is bound or kept loaded.
	if msg, ok := load_entries_fail(t, &h, 1, {{path, "fixture_level", "a"}, {path, "no_such_descriptor", "b"}, {path, "fixture_ramp", "c"}}); ok {
		testing.expectf(t, strings.contains(msg, "no_such_descriptor"), "message %q does not name the entry", msg)
		testing.expectf(t, !strings.contains(msg, "fixture_level"), "message %q names a valid entry", msg)
		testing.expectf(t, strings.contains(msg, "entry 1"), "message %q does not number the entry", msg)
	}
	testing.expect_value(t, len(h.replies), 1) // one reply
	testing.expect_value(t, len(h.c.names), 0)
	testing.expect_value(t, len(h.c.by_hash), 0)
	testing.expect_value(t, len(h.c.libs), 0)
	new_node(&h, 2, 1, "a")
	expect_error(t, &h, 2, .unknown_synthdef, 1)

	// The same LOAD without the bad entry binds both, and a NEW_NODE right after sees both.
	if !load_entries(t, &h, 3, {{path, "fixture_level", "a"}, {path, "fixture_ramp", "c"}}) {return}
	testing.expect_value(t, len(h.c.names), 2)
	testing.expect_value(t, h.c.libs_opened, 2) // the failed LOAD opened (and closed) it once too
	new_node(&h, 4, 1, "a")
	expect_ok(t, &h, 4)
	new_node(&h, 5, 2, "c")
	expect_ok(t, &h, 5)
}

@(test)
test_load_entries_name_every_failure :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	missing := fixture_path("does_not_exist")
	if msg, ok := load_entries_fail(t, &h, 1, {{path, "nope1", "a"}, {path, "fixture_ramp", "ok"}, {missing, "x", "b"}}); ok {
		testing.expect(t, strings.contains(msg, "nope1"))
		testing.expect(t, strings.contains(msg, missing))
	}
	testing.expect_value(t, len(h.c.names), 0)
	testing.expect_value(t, len(h.c.libs), 0)
}

// load_check_reply: a LOAD with an entry whose stability check fails is refused
// with kind load_check_failed, the node field the index of the first such entry
// and the message that check's; nothing is bound, and what a name was bound to
// stays. The good def in the failing one's library is unloaded with it.
@(test)
test_load_check_reply :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 22050, block_size = BS, num_outputs = 2}})
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	checked := fixture_path("failing_check")
	fail :: proc(t: ^testing.T, h: ^Harness, rid: u64, entries: []Load_Entry, node: u64, loc := #caller_location) -> (msg: string, ok: bool) {
		cmd, made := make_load_cmd(entries, context.temp_allocator)
		if !testing.expect(t, made, "bad entries", loc = loc) {return}
		control_handle_command(&h.c, rid, cmd)
		return expect_error(t, h, rid, .load_check_failed, node, loc)
	}

	if msg, ok := fail(t, &h, 1, {{path, "fixture_level", "a"}, {checked, "failing_check", "b"}, {checked, "steady", "c"}}, 1); ok {
		testing.expect_value(t, msg, FAILING_CHECK_22050) // the check's message alone
	}
	testing.expect_value(t, len(h.replies), 1) // one reply
	testing.expect_value(t, len(h.c.names), 0)
	testing.expect_value(t, len(h.c.by_hash), 0)
	testing.expect_value(t, len(h.c.libs), 0)

	// The same LOAD without that entry succeeds.
	if !load_entries(t, &h, 2, {{path, "fixture_level", "a"}, {checked, "steady", "c"}}) {return}
	testing.expect_value(t, len(h.c.names), 2)
	testing.expect_value(t, len(h.c.by_hash), 2)
	testing.expect_value(t, len(h.c.libs), 2)

	// Other failing entries, a check's among them, follow in the usual format.
	if msg, ok := fail(t, &h, 3, {
		{path, "no_such_descriptor", "x"}, {path, "fixture_ramp", "y"},
		{checked, "failing_check", "a"}, {checked, "failing_check", "z"},
	}, 2); ok {
		want := fmt.tprintf(
			"%s\n  entry 0 (path %q, descriptor %q, name %q): %s\n  entry 3 (path %q, descriptor %q, name %q): %s",
			FAILING_CHECK_22050,
			path, "no_such_descriptor", "x", "the library has no such descriptor",
			checked, "failing_check", "z", FAILING_CHECK_22050,
		)
		testing.expect_value(t, msg, want)
	}
	// Name a keeps the version bound before, and what was loaded stays.
	testing.expect_value(t, len(h.c.names), 2)
	testing.expect_value(t, h.c.names["a"], "fixture_level")
	testing.expect_value(t, len(h.c.by_hash), 2)
	testing.expect_value(t, len(h.c.libs), 2)
	new_node(&h, 4, 1, "a")
	expect_ok(t, &h, 4)
}

// Entries of one LOAD that share a display name or a descriptor: the latest bind wins,
// and nothing is freed twice or used after it is freed (the tracking allocator checks).
@(test)
test_load_entries_sharing_names :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	// One name, two descriptors: the name ends on the last, the first is unloaded.
	if !load_entries(t, &h, 1, {{path, "fixture_level", "x"}, {path, "fixture_ramp", "x"}}) {return}
	testing.expect_value(t, len(h.c.names), 1)
	testing.expect_value(t, len(h.c.by_hash), 1)
	testing.expect_value(t, h.c.names["x"], "fixture_ramp")
	testing.expect(t, "fixture_level" not_in h.c.by_hash)
	new_node(&h, 2, 1, "x")
	expect_ok(t, &h, 2)
	testing.expect(t, string(h.c.nodes[1].def.desc.name) == "fixture_ramp")

	// The first def is freed by the rebind, then named again under another name.
	if !load_entries(t, &h, 3, {{path, "fixture_level", "a"}, {path, "fixture_ramp", "a"}, {path, "fixture_level", "b"}}) {return}
	testing.expect_value(t, h.c.names["a"], "fixture_ramp")
	testing.expect_value(t, h.c.names["b"], "fixture_level")
	testing.expect_value(t, len(h.c.by_hash), 2)

	// The same descriptor under two names, and twice under one name.
	if !load_entries(t, &h, 4, {{path, "fixture_ramp", "c"}, {path, "fixture_ramp", "d"}, {path, "fixture_ramp", "d"}}) {return}
	testing.expect_value(t, h.c.names["c"], "fixture_ramp")
	testing.expect_value(t, h.c.names["d"], "fixture_ramp")
	testing.expect_value(t, len(h.c.names), 5)
	rt_tick(&h.c)
	control_poll(&h.c)
}

@(test)
test_load_rejects_empty_name :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	path := fixture_path("fixture")
	if msg, ok := load_entries_fail(t, &h, 1, {{path, "fixture_ramp", ""}}); ok {
		testing.expectf(t, strings.contains(msg, "empty"), "message %q does not say the name is empty", msg)
	}
	testing.expect_value(t, len(h.c.names), 0)
	testing.expect_value(t, len(h.c.by_hash), 0)
	testing.expect_value(t, len(h.c.libs), 0)
}

@(test)
test_def_label :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)

	label := def_label("test-tone", "0b41c2d4e5f60718293a4b5c6d7e8f90112233445566778899aabbccddeeff00")
	defer delete(label)
	testing.expect_value(t, label, "test-tone@0b41c2")
	short := def_label("x", "ab")
	defer delete(short)
	testing.expect_value(t, short, "x@ab")
}

@(test)
test_bad_rt_record_counted :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	junk := [3]u8{1, 2, 3}
	testing.expect(t, ring_write(h.c.to_rt, junk[:]))
	new_node(&h, 2, 1, "fixture_level") // queued behind the bad record
	rt_tick(&h.c)
	testing.expect_value(t, h.c.bad_rt_records, 1)
	testing.expect_value(t, h.c.engine.outputs[0][0], 0.5) // the next record still went through
}

@(test)
test_hello :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {
		engine = {sample_rate = 44100, block_size = 128, num_outputs = 3, output_latency = 256},
		device_latency = 512, callback_period = 256,
	})
	defer harness_destroy(&h)

	control_handle_command(&h.c, 7, Cmd_Hello{protocol_version = PROTOCOL_VERSION})
	r, ok := last_reply(t, &h, 7)
	if !ok {return}
	hello, is_hello := r.(Reply_Hello_Ok)
	if !testing.expectf(t, is_hello, "want HELLO_OK, got %v", r) {return}
	testing.expect_value(t, hello, Reply_Hello_Ok{
		client_id = 1, protocol_version = PROTOCOL_VERSION,
		sample_rate = 44100, block_size = 128, num_outputs = 3, output_latency = 256,
		device_latency = 512, callback_period = 256,
	})

	control_handle_command(&h.c, 8, Cmd_Hello{protocol_version = 99})
	if msg, eok := expect_error(t, &h, 8, .protocol_version, 0); eok {
		testing.expectf(t, strings.contains(msg, "99") && strings.contains(msg, "engine speaks 8"), "message %q does not name both versions", msg)
	}
}

// Without a device (the null driver), HELLO reports 0 for both.
@(test)
test_hello_no_device :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	control_handle_command(&h.c, 1, Cmd_Hello{protocol_version = PROTOCOL_VERSION})
	r, ok := last_reply(t, &h, 1)
	if !ok {return}
	hello, is_hello := r.(Reply_Hello_Ok)
	if !testing.expectf(t, is_hello, "want HELLO_OK, got %v", r) {return}
	testing.expect_value(t, hello.device_latency, 0)
	testing.expect_value(t, hello.callback_period, 0)
}

@(private = "file")
expect_status :: proc(t: ^testing.T, h: ^Harness, rid: u64, loc := #caller_location) -> (s: Reply_Status_Ok, ok: bool) {
	control_handle_command(&h.c, rid, Cmd_Status{})
	r := last_reply(t, h, rid, loc) or_return
	st, is_status := r.(Reply_Status_Ok)
	if !testing.expectf(t, is_status, "want STATUS_OK, got %v", r, loc = loc) {return}
	return st, true
}

// STATUS with no device counters given (the null driver): every field 0.
@(test)
test_status_null :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if st, ok := expect_status(t, &h, 1); ok {
		testing.expect_value(t, st, Reply_Status_Ok{})
	}
}

// STATUS reads the Device_Counters the Control was given.
@(test)
test_status_device_counters :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	dc: Device_Counters
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2}, device_counters = &dc})
	defer harness_destroy(&h)
	device_counter_add(&dc.callbacks, 100)
	device_counter_add(&dc.late_callbacks, 2)
	device_counter_add(&dc.likely_underruns, 1)
	device_counter_set(&dc.worst_gap_ns, 25_000_000)
	device_counter_add(&dc.oversized_callbacks, 3)
	if st, ok := expect_status(t, &h, 1); ok {
		testing.expect_value(t, st, Reply_Status_Ok{
			callbacks = 100, late_callbacks = 2, likely_underruns = 1, worst_gap_ns = 25_000_000, oversized_callbacks = 3,
		})
	}
}

// Three late events while the RT -> control ring is full: every one is
// counted in late_events, and all three reports are dropped (the ring holds
// exactly two records, both taken), so the count is exact.
@(test)
test_status_late_events_ring_full :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2}, from_rt_ring_bytes = 2 * FROM_RT_RECORD_BYTES})
	defer harness_destroy(&h)
	if !load_fixture(t, &h) {return}

	for _ in 0 ..< 10 {rt_tick(&h.c)} // render time 640
	// Fill the ring with two reports nobody polls yet.
	for i in 0 ..< 2 {
		filler := Rt_Report{kind = .Late, late = {node_id = 1000 + u64(i), late_by = 1}}
		testing.expect(t, ring_write(h.c.from_rt, mem.ptr_to_bytes(&filler)))
	}
	for id in u64(1) ..= 3 {
		new_node(&h, 10 + id, id, "fixture_ramp", time = 100)
		expect_ok(t, &h, 10 + id)
	}
	rt_tick(&h.c) // all three start late; no report fits
	if st, ok := expect_status(t, &h, 20); ok {
		testing.expect_value(t, st.late_events, 3)
		testing.expect_value(t, st.late_notifications_dropped, 3)
	}
	// Once polled and with room, a fourth late event is reported, not dropped.
	control_poll(&h.c)
	new_node(&h, 21, 4, "fixture_ramp", time = 100)
	rt_tick(&h.c)
	if st, ok := expect_status(t, &h, 22); ok {
		testing.expect_value(t, st.late_events, 4)
		testing.expect_value(t, st.late_notifications_dropped, 3)
	}
}

@(test)
test_render_updates_timing :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	offline_harness(&h)
	defer harness_destroy(&h)
	timing: Timing
	h.c.timing = &timing

	render_cmd(&h, 1, 10 * BS + 1, "build/test-render-timing.wav")
	expect_ok(t, &h, 1)
	got := timing_read(&timing)
	// 11 blocks, one seqlock write each, and one when the render ends.
	testing.expect_value(t, got.seq, 2 * 12)
	// The render position the next block starts at: offline time advances only by rendering.
	testing.expect_value(t, got.sample_time, 11 * BS)
	testing.expect_value(t, got.output_latency, 0)
	testing.expect_value(t, got.host_ns, 0) // no wall clock offline
}

@(test)
test_render_abort :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	offline_harness(&h)
	defer harness_destroy(&h)

	control_request_stop(&h.c)
	testing.expect(t, control_stop_requested(&h.c))
	render_cmd(&h, 1, 48000, "build/test-render-abort.wav")
	if msg, ok := expect_error(t, &h, 1, .io_error, 0); ok {
		testing.expect_value(t, msg, "render aborted")
	}
	// The file was closed with a valid header for the frames written (none).
	got, _, ok := wav_read("build/test-render-abort.wav")
	defer wav_free(got)
	if testing.expect(t, ok, "aborted render left an invalid WAV") {
		testing.expect_value(t, len(got[0]), 0)
	}
	testing.expect_value(t, h.c.engine.sample_time, 0)
}

@(test)
test_control_rt_fields_on_own_cache_line :: proc(t: ^testing.T) {
	testing.expect_value(t, offset_of(Control, rt) % 64, 0)
	testing.expect_value(t, size_of(Control_Rt) % 64, 0)
}

// LOADs the typed_params fixture (its fifth parameter, freqs, is an array of
// up to 16) as "tp" and starts node 1 of it.
@(private = "file")
start_typed_params :: proc(t: ^testing.T, h: ^Harness) -> bool {
	if !load_entries(t, h, 1, {{fixture_path("typed_params"), "typed_params", "tp"}}) {return false}
	new_node(h, 2, 1, "tp")
	return expect_ok(t, h, 2)
}

@(test)
test_array_param_counts :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !start_typed_params(t, &h) {return}

	sixteen: [16]f64
	seventeen: [17]f64
	// An array takes 0 to max_length values.
	control_handle_command(&h.c, 3, set_cmd_values(1, 4, {}))
	expect_ok(t, &h, 3)
	control_handle_command(&h.c, 4, set_cmd_values(1, 4, sixteen[:]))
	expect_ok(t, &h, 4)
	control_handle_command(&h.c, 5, set_cmd_values(1, 4, seventeen[:]))
	if msg, ok := expect_error(t, &h, 5, .bad_param, 1); ok {
		testing.expect_value(t, msg, "node 1 (tp@typed_): array parameter freqs (index 4) holds at most 16 values, got 17")
	}
	// A scalar takes exactly one.
	control_handle_command(&h.c, 6, set_cmd_values(1, 0, {1, 2}))
	if msg, ok := expect_error(t, &h, 6, .bad_param, 1); ok {
		testing.expectf(t, strings.contains(msg, "freq") && strings.contains(msg, "not an array"), "message %q", msg)
	}
	control_handle_command(&h.c, 7, set_cmd_values(1, 1, {}))
	expect_error(t, &h, 7, .bad_param, 1)

	// NEW_NODE: the same checks, before anything is allocated.
	control_handle_command(&h.c, 8, Cmd_New_Node{node_id = 2, def_name = "tp", time = -1, count = 1, params_raw = array_entry(4, seventeen[:])})
	expect_error(t, &h, 8, .bad_param, 2)
	control_handle_command(&h.c, 9, Cmd_New_Node{node_id = 3, def_name = "tp", time = -1, count = 1, params_raw = array_entry(2, {0, 1})})
	expect_error(t, &h, 9, .bad_param, 3)
	testing.expect_value(t, len(h.c.nodes), 1)
	raw := make([]u8, param_entry_size(16) + param_entry_size(1), context.temp_allocator)
	put_param_entry(raw, put_param_entry(raw, 0, 4, sixteen[:]), 1, {64})
	control_handle_command(&h.c, 10, Cmd_New_Node{node_id = 4, def_name = "tp", time = -1, count = 2, params_raw = raw})
	expect_ok(t, &h, 10)
	testing.expect_value(t, len(h.c.nodes), 2)
	for _ in 0 ..< 3 {
		rt_tick(&h.c)
		control_poll(&h.c)
	}
}

@(test)
test_array_set_reaches_rt :: proc(t: ^testing.T) {
	// A SET_PARAM of an array becomes one slot whose values are in array chunks.
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	if !start_typed_params(t, &h) {return}
	e := &h.c.engine
	free_before := e.free_chunk_count
	control_handle_command(&h.c, 3, set_cmd_values(1, 4, {1, 2, 3}, time = 1000))
	expect_ok(t, &h, 3)
	testing.expect_value(t, e.free_chunk_count, free_before - 1)
	slot: u32
	got := 0
	for {
		n, ok := ring_read(h.c.to_rt, mem.ptr_to_bytes(&slot))
		if !ok {break}
		testing.expect_value(t, n, size_of(u32))
		b := &e.slots[slot]
		if b.kind == .Set {
			got += 1
			testing.expect_value(t, b.index, 4)
			testing.expect_value(t, b.count, 3)
			vs := chunk_values(e, b.first_chunk)
			testing.expect_value(t, vs[0], 1.0)
			testing.expect_value(t, vs[1], 2.0)
			testing.expect_value(t, vs[2], 3.0)
			testing.expect_value(t, e.chunk_next[b.first_chunk], NO_CHUNK)
			testing.expect_value(t, b.time, 1000 - e.cfg.output_latency)
		}
		// Put the slot into the engine's hands, as rt_tick would.
		rt_post_slot(e, slot)
	}
	testing.expect_value(t, got, 1)
	for _ in 0 ..< 1000 / BS + 2 {
		rt_tick(&h.c)
		control_poll(&h.c)
	}
	testing.expect_value(t, e.free_chunk_count, free_before) // the chunk came back
}

@(test)
test_array_pool_full_refused :: proc(t: ^testing.T) {
	// One chunk (64 values): a 16-value array set takes it; the next is refused
	// with an error naming the array pool, a scalar set still goes through, and
	// once the first has applied and control_poll has reclaimed its chunk an
	// array set succeeds again.
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h, {engine = {sample_rate = 48000, block_size = BS, num_outputs = 2, array_values = ARRAY_CHUNK_VALUES}})
	defer harness_destroy(&h)
	if !start_typed_params(t, &h) {return}
	vals := [16]f64{0 = 1, 15 = 16}
	control_handle_command(&h.c, 3, set_cmd_values(1, 4, vals[:], time = 10))
	expect_ok(t, &h, 3)
	control_handle_command(&h.c, 4, set_cmd_values(1, 4, vals[:], time = 20))
	if msg, ok := expect_error(t, &h, 4, .array_pool_full, 1); ok {
		testing.expect(t, strings.contains(msg, "array pool full"), msg)
		testing.expect(t, strings.contains(msg, "16 values"), msg)
	}
	control_handle_command(&h.c, 5, set_cmd(1, 0, 300, time = 20))
	expect_ok(t, &h, 5)
	rt_tick(&h.c)
	control_poll(&h.c)
	control_handle_command(&h.c, 6, set_cmd_values(1, 4, vals[:], time = 100))
	expect_ok(t, &h, 6)
	for _ in 0 ..< 3 {
		rt_tick(&h.c)
		control_poll(&h.c)
	}
	testing.expect_value(t, h.c.engine.free_chunk_count, 1)
}

// Synth ABI v5, protocol v7: a node's seed is splitmix64 once of the global
// seed XOR (node id * 0x9E3779B97F4A7C15), or NEW_NODE's seed when it has
// one; SET_SEED sets the global seed (0 at first). start receives it in
// Start_Args.seed (the seed_probe fixture keeps it in its state). Known
// answers from tools/xoshiro-ref.c (node GLOBAL ID).
@(test)
test_node_seeds :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	ID1 :: u64(0x0001000000000001)
	ID2 :: u64(0x0001000000000002)
	testing.expect_value(t, node_seed(0, ID1), 1934642756139019538)
	testing.expect_value(t, node_seed(42, ID1), 5335821781813837760)
	testing.expect_value(t, node_seed(42, ID2), 7307076197594919500)
	testing.expect_value(t, node_seed(max(u64), ID1), 16451716595997072789)

	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)
	path := fixture_path("seed_probe")
	if !load_entries(t, &h, 1, {{path, "seed_probe", "seed_probe"}}) {return}
	probe :: proc(h: ^Harness, id: u64) -> u64 {return (^u64)(h.c.nodes[id].state)^}

	new_node(&h, 2, ID1, "seed_probe")
	expect_ok(t, &h, 2)
	testing.expect_value(t, probe(&h, ID1), 1934642756139019538)
	testing.expect_value(t, h.c.nodes[ID1].seed, 1934642756139019538)

	control_handle_command(&h.c, 3, Cmd_Set_Seed{seed = 42})
	expect_ok(t, &h, 3)
	testing.expect_value(t, h.c.global_seed, 42)
	new_node(&h, 4, ID2, "seed_probe")
	expect_ok(t, &h, 4)
	testing.expect_value(t, probe(&h, ID2), 7307076197594919500)

	// An explicit seed is used as it is, whatever the global seed.
	control_handle_command(&h.c, 5, Cmd_New_Node{node_id = 3, def_name = "seed_probe", time = -1, has_seed = true, seed = max(u64)})
	expect_ok(t, &h, 5)
	testing.expect_value(t, probe(&h, 3), max(u64))
	control_handle_command(&h.c, 6, Cmd_New_Node{node_id = 4, def_name = "seed_probe", time = -1, has_seed = true, seed = 0})
	expect_ok(t, &h, 6)
	testing.expect_value(t, probe(&h, 4), 0)
	rt_tick(&h.c)
}
