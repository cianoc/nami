package core

import "core:math"
import "core:mem"
import "core:testing"
import "engine:abi"

BS :: 64

Fixture_Defs :: struct {
	all:   [dynamic]^Loaded_Def,
	level: ^Loaded_Def,
	ramp:  ^Loaded_Def,
}

load_fixture_defs :: proc(t: ^testing.T) -> (f: Fixture_Defs, ok: bool) {
	env := test_env()
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	err, msg := load_library(fixture_path("fixture"), &env, &f.all, &failed)
	defer delete(msg)
	if !testing.expect_value(t, err, Load_Error.None) {return}
	for d in f.all {
		switch string(d.desc.name) {
		case "fixture_level": f.level = d
		case "fixture_ramp":  f.ramp = d
		}
	}
	ok = testing.expect(t, f.level != nil && f.ramp != nil)
	return
}

free_fixture_defs :: proc(f: ^Fixture_Defs) {
	if len(f.all) > 0 {free(f.all[0].lib)} // library is never closed; only the bookkeeping is freed
	for d in f.all {
		free(d.shared)
		free(d)
	}
	delete(f.all)
}

test_engine :: proc(e: ^Engine, max_nodes := 0) {
	engine_init(e, {sample_rate = 48000, block_size = BS, num_outputs = 2, max_nodes = max_nodes})
}

// Runs `blocks` blocks and appends output channel 0 to `out`.
render :: proc(e: ^Engine, out: ^[dynamic]f64, blocks: int) {
	for _ in 0 ..< blocks {
		rt_process_block(e)
		append(out, ..e.outputs[0])
	}
}

in_garbage :: proc(e: ^Engine, n: ^Node) -> bool {
	for g in e.garbage_out[:e.garbage_count] {
		if g == n {return true}
	}
	return false
}

// engine_make_node for tests whose allocations cannot fail: asserts success.
test_make_node :: proc(
	e: ^Engine,
	def: ^Loaded_Def,
	id: u64,
	params: []Param_Value,
	time: i64 = RT_ASAP,
	frac: f64 = 0,
	loc := #caller_location,
) -> ^Node {
	n, fail := engine_make_node(e, def, id, params, time, frac)
	assert(fail.buffer == .None && n != nil, "engine_make_node failed", loc)
	return n
}

// An allocator that fails one chosen allocation and passes everything else to
// `backing`: the `fail_at`-th allocation counted from 1 (0 = none), and every
// allocation of exactly `fail_size` bytes at alignment `fail_align` (0 = none).
Fail_Allocator :: struct {
	backing:    mem.Allocator,
	fail_at:    int,
	fail_size:  int,
	fail_align: int,
	count:      int, // allocations seen
	failed:     int, // allocations refused
}

fail_allocator :: proc(f: ^Fail_Allocator) -> mem.Allocator {
	return {procedure = fail_allocator_proc, data = f}
}

fail_allocator_proc :: proc(
	data: rawptr,
	mode: mem.Allocator_Mode,
	size, alignment: int,
	old_memory: rawptr,
	old_size: int,
	loc := #caller_location,
) -> ([]byte, mem.Allocator_Error) {
	f := (^Fail_Allocator)(data)
	#partial switch mode {
	case .Alloc, .Alloc_Non_Zeroed, .Resize, .Resize_Non_Zeroed:
		f.count += 1
		if f.count == f.fail_at || (f.fail_size > 0 && size == f.fail_size && alignment == f.fail_align) {
			f.failed += 1
			return nil, .Out_Of_Memory
		}
	}
	return f.backing.procedure(f.backing.data, mode, size, alignment, old_memory, old_size, loc)
}

@(thread_local)
oom_prepares, oom_starts: int

// rec_desc with prepare and start counted, to show neither runs after a failed allocation.
oom_desc := abi.Synth_Desc {
	struct_size   = size_of(abi.Synth_Desc),
	abi_version   = abi.SYNTH_ABI_VERSION,
	name          = "oom",
	state_size    = proc "c" (sr: f64) -> int {return size_of(Rec_State)},
	state_align   = 64,
	num_params    = len(rec_params),
	params        = raw_data(rec_params[:]),
	num_out       = 1,
	num_out_ports = 1,
	out_ports     = raw_data(rec_out_ports[:]),
	shared_size   = proc "c" (sr: f64) -> int {return 0},
	load          = proc "c" (shared: rawptr, env: ^abi.Load_Env) {},
	prepare       = proc "c" (state: rawptr, shared: rawptr) {oom_prepares += 1},
	start         = proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {oom_starts += 1},
	process       = rec_process,
	reset         = proc "c" (state: rawptr, shared: rawptr) {},
}

@(test)
test_make_node_alloc_failure :: proc(t: ^testing.T) {
	// Each of engine_make_node's allocations, in order, fails in turn: the
	// failure names that buffer and its bytes, and nothing is left behind.
	def := Loaded_Def{desc = &oom_desc, refcount = 1}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	params := []Param_Value{{index = 0, values = {0.5}}, {index = 2, values = {1, 2, 3}}}
	want := []Node_Alloc_Failure {
		{.Node, size_of(Node)},
		{.State, size_of(Rec_State)},
		{.Channels, 1 * size_of([^]f64)},
		{.Scratch, 1 * BS * size_of(f64)},
		{.Events, NODE_EVENT_CAPACITY * param_event_size(4)},
		{.Start_Params, 2 * size_of(u16)}, // indices
		{.Start_Params, 2 * size_of(u16)}, // counts
		{.Start_Params, 4 * size_of(f64)}, // values
	}
	oom_prepares, oom_starts = 0, 0
	for w, i in want {
		tr: mem.Tracking_Allocator
		mem.tracking_allocator_init(&tr, context.allocator)
		fa := Fail_Allocator{backing = mem.tracking_allocator(&tr), fail_at = i + 1}
		n: ^Node
		fail: Node_Alloc_Failure
		{
			context.allocator = fail_allocator(&fa)
			n, fail = engine_make_node(&e, &def, 1, params)
		}
		testing.expectf(t, n == nil, "allocation %d: got a node", i + 1)
		testing.expect_value(t, fail, w)
		testing.expect_value(t, fa.failed, 1)
		testing.expect_value(t, fa.count, i + 1) // stopped at the failure
		testing.expect_value(t, len(tr.allocation_map), 0) // everything allocated was freed
		testing.expect_value(t, len(tr.bad_free_array), 0)
		testing.expect_value(t, def.refcount, 1)
		testing.expect_value(t, e.node_bytes_touched, 0)
		testing.expect_value(t, oom_prepares, 0)
		testing.expect_value(t, oom_starts, 0)
		mem.tracking_allocator_destroy(&tr)
	}

	// With nothing failing the same call makes the node.
	fa := Fail_Allocator{backing = context.allocator}
	n: ^Node
	fail: Node_Alloc_Failure
	{
		context.allocator = fail_allocator(&fa)
		n, fail = engine_make_node(&e, &def, 1, params)
	}
	testing.expect_value(t, fail, Node_Alloc_Failure{})
	testing.expect_value(t, fa.count, len(want))
	testing.expect(t, n != nil)
	testing.expect_value(t, def.refcount, 2)
	testing.expect_value(t, oom_prepares, 1)
	testing.expect_value(t, oom_starts, 1)
	engine_free_node(n)
}

@(test)
test_start_mid_block :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	n := test_make_node(&e, f.ramp, 1, nil, time = 100)
	testing.expect(t, rt_post(&e, Rt_Start{node = n}))
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 2)
	for i in 0 ..< 128 {
		want := i < 100 ? 0 : f64(i)
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
	testing.expect_value(t, n.status, Node_Status.Running)
	testing.expect_value(t, e.late_count, 0)
}

@(test)
test_free_mid_block :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	n := test_make_node(&e, f.ramp, 7, nil, time = 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Free{node_id = 7, time = 4000})
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 62) // samples 0..3967
	testing.expect(t, !in_garbage(&e, n))
	render(&e, &out, 1) // block 62: 3968..4031, contains 4000
	testing.expect(t, in_garbage(&e, n))
	testing.expect_value(t, n.status, Node_Status.Done)
	testing.expect_value(t, n.end_time, 4000)
	render(&e, &out, 2)
	for i in 0 ..< len(out) {
		want := i < 4000 ? f64(i) : 0
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
}

@(test)
test_set_param_offset :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	n := test_make_node(&e, f.level, 1, {{index = 0, values = {0.5}}}, time = 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 1000, index = 0, values = {0.25}})
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 15) // 0..959
	render(&e, &out, 1) // block 15: 960..1023
	for i in 960 ..< 1024 {
		want := i < 1000 ? 0.5 : 0.25
		if !testing.expectf(t, out[i] == want, "block 15 sample %d: got %v, want %v", i, out[i], want) {break}
	}
	render(&e, &out, 1) // block 16: 1024..1087
	for i in 0 ..< 1064 {
		want := i < 1000 ? 0.5 : 0.25
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
}

@(test)
test_late_event :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 2)
	n := test_make_node(&e, f.ramp, 3, nil, time = 10)
	rt_post(&e, Rt_Start{node = n})
	render(&e, &out, 1) // block 2: 128..191
	for i in 0 ..< 192 {
		want := i < 128 ? 0 : f64(i)
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
	if testing.expect_value(t, e.late_count, 1) {
		testing.expect_value(t, e.late_out[0].node_id, 3)
		testing.expect_value(t, e.late_out[0].late_by, 118)
	}
}

@(test)
test_two_nodes_sum :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	a := test_make_node(&e, f.level, 1, {{index = 0, values = {0.5}}}, time = 0)
	b := test_make_node(&e, f.level, 2, {{index = 0, values = {0.25}}}, time = 0)
	rt_post(&e, Rt_Start{node = a})
	rt_post(&e, Rt_Start{node = b})
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 2)
	for i in 0 ..< len(out) {
		if !testing.expectf(t, out[i] == 0.75, "sample %d: got %v", i, out[i]) {break}
	}
	for i in 0 ..< BS { 	// outputs beyond the fixture's bus stay silent
		if !testing.expect_value(t, e.outputs[1][i], 0) {break}
	}
}

@(test)
test_same_time_keeps_order :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	n := test_make_node(&e, f.level, 1, nil, time = 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 500, index = 0, values = {0.1}})
	rt_post(&e, Rt_Set{node_id = 1, time = 500, index = 0, values = {0.2}})
	// Interleave many same-time sets at two times so the heap really has to break ties.
	for k in 0 ..< 40 {
		tm := k % 2 == 0 ? i64(700) : i64(300)
		rt_post(&e, Rt_Set{node_id = 1, time = tm, index = 0, values = {f64(k) / 100}})
	}
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 12) // 0..767
	for i in 0 ..< len(out) {
		want := 0.5
		switch {
		case i >= 700: want = 0.38 // last set at 700 (k = 38)
		case i >= 500: want = 0.2
		case i >= 300: want = 0.39 // last set at 300 (k = 39)
		}
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
}

@(test)
test_free_before_start :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	// Free scheduled before the start: never produces output, garbage once its start arrives.
	a := test_make_node(&e, f.ramp, 1, nil, time = 1000)
	rt_post(&e, Rt_Start{node = a})
	rt_post(&e, Rt_Free{node_id = 1, time = 500})
	// Free at exactly the start time: zero frames, same outcome.
	b := test_make_node(&e, f.level, 2, nil, time = 1000)
	rt_post(&e, Rt_Start{node = b})
	rt_post(&e, Rt_Free{node_id = 2, time = 1000})

	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 15) // 0..959
	testing.expect_value(t, a.status, Node_Status.Pending)
	testing.expect(t, !in_garbage(&e, a))
	render(&e, &out, 3) // block 15 holds 1000
	testing.expect_value(t, a.status, Node_Status.Done)
	testing.expect_value(t, b.status, Node_Status.Done)
	testing.expect(t, in_garbage(&e, a))
	testing.expect(t, in_garbage(&e, b))
	testing.expect_value(t, e.num_nodes, 0)
	for i in 0 ..< len(out) {
		if !testing.expectf(t, out[i] == 0, "sample %d: got %v", i, out[i]) {break}
	}
}

@(test)
test_set_before_start :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	n := test_make_node(&e, f.level, 1, nil, time = 1000)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 200, index = 0, values = {0.25}}) // applies at the start offset
	out: [dynamic]f64
	defer delete(out)
	render(&e, &out, 17)
	for i in 0 ..< len(out) {
		want := i < 1000 ? 0 : 0.25
		if !testing.expectf(t, out[i] == want, "sample %d: got %v, want %v", i, out[i], want) {break}
	}
}

@(test)
test_garbage_full_retries :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e, max_nodes = 1)
	defer engine_destroy(&e)

	a := test_make_node(&e, f.ramp, 1, nil)
	testing.expect(t, rt_post(&e, Rt_Start{node = a}))
	rt_post(&e, Rt_Free{node_id = 1, time = 10})
	rt_process_block(&e)
	testing.expect_value(t, e.garbage_count, 1)
	testing.expect_value(t, e.num_nodes, 0)

	b := test_make_node(&e, f.ramp, 2, nil)
	testing.expect(t, rt_post(&e, Rt_Start{node = b}))
	rt_post(&e, Rt_Free{node_id = 2, time = 100})
	rt_process_block(&e)
	rt_process_block(&e) // b done, but garbage_out is full: b stays in the node list
	testing.expect_value(t, b.status, Node_Status.Done)
	testing.expect_value(t, e.num_nodes, 1)
	c := test_make_node(&e, f.ramp, 3, nil)
	testing.expect(t, !rt_post(&e, Rt_Start{node = c})) // node list full
	testing.expect_value(t, e.posts_dropped, 1)
	engine_free_node(c)

	// Control thread drains garbage; the next block moves b over.
	engine_free_node(e.garbage_out[0])
	e.garbage_count = 0
	rt_process_block(&e)
	testing.expect_value(t, e.num_nodes, 0)
	testing.expect(t, in_garbage(&e, b))
}

@(test)
test_process_block_does_not_allocate :: proc(t: ^testing.T) {
	f, ok := load_fixture_defs(t)
	defer free_fixture_defs(&f)
	if !ok {return}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)

	nodes: [8]^Node
	for i in 0 ..< len(nodes) {
		nodes[i] = test_make_node(&e, i % 2 == 0 ? f.level : f.ramp, u64(i + 1), nil, time = i64(i * 37))
	}
	{
		// RT side only from here: any allocation through context panics.
		context.allocator = mem.panic_allocator()
		context.temp_allocator = mem.panic_allocator()
		for n in nodes {rt_post(&e, Rt_Start{node = n})}
		for i in 0 ..< 8 {
			rt_post(&e, Rt_Set{node_id = u64(i + 1), time = i64(100 + i * 13), frac = 0.5, index = 0, values = {0.1}})
		}
		rt_post(&e, Rt_Free{node_id = 3, time = 333})
		for _ in 0 ..< 20 {rt_process_block(&e)}
	}
	testing.expect(t, in_garbage(&e, nodes[2]))
	testing.expect_value(t, e.num_nodes, 7)
}

// ---------------------------------------------------------------- recording synthdef
// A test-only synthdef whose process records every call (no allocation, contextless).
// The recorder is reached through the instance state, so parallel tests never share it.

REC_MAX_CALLS :: 64
REC_MAX_EVENTS :: 16

Rec_Event :: struct {
	offset: int,
	frac:   f32,
	port:   u16,
	value:  f64, // the first value (0 when count is 0)
	type:   u16,
	node:   u64,
	count:  u32,
	size:   u16, // header.size
	more:   [3]f64, // values 1 to 3, as many as count has
}

Rec_Call :: struct {
	start, frames: int,
	start_frac:    f64,
	sample_time:   i64,
	num_events:    int,
	events:        [REC_MAX_EVENTS]Rec_Event,
}

Recording :: struct {
	calls:    [REC_MAX_CALLS]Rec_Call,
	n:        int,
	overflow: bool,
}

Rec_State :: struct #align (64) {
	rec: ^Recording,
}

@(rodata)
rec_params := [3]abi.Param_Desc{
	{name = "a", default_value = 0, max = 1},
	{name = "b", default_value = 0, max = 1},
	{name = "c", kind = abi.PARAM_ARRAY, max_length = 4}, // an array of up to 4 values
}
@(rodata)
rec_out_ports := [1]abi.Port_Desc{{channels = 1, bus_param = -1, bus = 0, mode = abi.PORT_SUM}}

rec_desc := abi.Synth_Desc {
	struct_size   = size_of(abi.Synth_Desc),
	abi_version   = abi.SYNTH_ABI_VERSION,
	name          = "rec",
	state_size    = proc "c" (sr: f64) -> int {return size_of(Rec_State)},
	state_align   = 64,
	num_params    = len(rec_params),
	params        = raw_data(rec_params[:]),
	num_out       = 1,
	num_out_ports = 1,
	out_ports     = raw_data(rec_out_ports[:]),
	shared_size   = proc "c" (sr: f64) -> int {return 0},
	load          = proc "c" (shared: rawptr, env: ^abi.Load_Env) {},
	prepare       = proc "c" (state: rawptr, shared: rawptr) {},
	start         = proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {},
	process       = rec_process,
	reset         = proc "c" (state: rawptr, shared: rawptr) {},
}

rec_process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {
	out := ctx.outputs[0]
	for i in ctx.start ..< ctx.start + ctx.frames {out[i] = 1}
	r := (^Rec_State)(state).rec
	if r == nil {return}
	if r.n == REC_MAX_CALLS || ctx.num_events > REC_MAX_EVENTS {
		r.overflow = true
		return
	}
	c := &r.calls[r.n]
	r.n += 1
	c^ = {
		start       = ctx.start,
		frames      = ctx.frames,
		start_frac  = ctx.start_frac,
		sample_time = ctx.sample_time,
		num_events  = ctx.num_events,
	}
	ev := ctx.events
	for i in 0 ..< ctx.num_events {
		h := (^abi.Event_Header)(ev)
		pe := (^abi.Param_Event)(ev)
		vs := abi.param_event_values(pe)
		c.events[i] = {
			offset = int(h.offset),
			frac   = h.frac,
			port   = h.port,
			value  = vs[0] if pe.count > 0 else 0,
			type   = h.type,
			node   = h.node_id,
			count  = pe.count,
			size   = h.size,
		}
		for k in 1 ..< min(int(pe.count), 4) {c.events[i].more[k - 1] = vs[k]}
		ev = ev[h.size:]
	}
}

rec_def :: proc() -> Loaded_Def {
	return {desc = &rec_desc, refcount = 1}
}

make_rec_node :: proc(e: ^Engine, def: ^Loaded_Def, rec: ^Recording, id: u64, time: i64, frac: f64 = 0) -> ^Node {
	n := test_make_node(e, def, id, nil, time = time, frac = frac)
	(^Rec_State)(n.state).rec = rec
	return n
}

// Spec invariants for every recorded call.
check_invariants :: proc(t: ^testing.T, r: ^Recording, id: u64, loc := #caller_location) {
	testing.expect(t, !r.overflow, "recording overflow", loc = loc)
	bs := BS
	for ci in 0 ..< r.n {
		c := &r.calls[ci]
		testing.expectf(t, c.frames > 0 && c.start >= 0 && c.start + c.frames <= bs, "call %d: start %d frames %d", ci, c.start, c.frames, loc = loc)
		if ci > 0 {
			testing.expectf(t, c.start == 0, "call %d: start %d after the first call", ci, c.start, loc = loc)
			testing.expectf(t, c.start_frac == 0, "call %d: start_frac %v after the first call", ci, c.start_frac, loc = loc)
		}
		prev := -1
		for ei in 0 ..< c.num_events {
			ev := c.events[ei]
			testing.expectf(t, ev.offset >= c.start && ev.offset < c.start + c.frames, "call %d event %d: offset %d outside [%d, %d)", ci, ei, ev.offset, c.start, c.start + c.frames, loc = loc)
			testing.expectf(t, ev.offset >= prev, "call %d event %d: offset %d before %d", ci, ei, ev.offset, prev, loc = loc)
			testing.expectf(t, ev.frac >= 0 && ev.frac < 1, "call %d event %d: frac %v", ci, ei, ev.frac, loc = loc)
			testing.expectf(t, ev.type == abi.EVENT_PARAM && ev.node == id, "call %d event %d: type %d node %d", ci, ei, ev.type, ev.node, loc = loc)
			prev = ev.offset
		}
	}
}

@(test)
test_set_at_block_boundary :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 128, index = 1, values = {0.7}}) // exactly block 2's first sample
	for _ in 0 ..< 3 {rt_process_block(&e)}
	check_invariants(t, &rec, 1)
	testing.expect_value(t, e.late_count, 0)
	if testing.expect_value(t, rec.n, 3) {
		testing.expect_value(t, rec.calls[1].num_events, 0)
		c := rec.calls[2]
		testing.expect_value(t, c.sample_time, 128)
		if testing.expect_value(t, c.num_events, 1) {
			testing.expect_value(t, c.events[0].offset, 0)
			testing.expect_value(t, c.events[0].port, 1)
			testing.expect_value(t, c.events[0].value, 0.7)
		}
	}
}

@(test)
test_free_at_block_boundary :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Free{node_id = 1, time = 128})
	rt_process_block(&e)
	rt_process_block(&e)
	testing.expect(t, !in_garbage(&e, n))
	testing.expect_value(t, n.status, Node_Status.Running)
	rt_process_block(&e) // block 2: freed at offset 0, no call
	testing.expect(t, in_garbage(&e, n))
	testing.expect_value(t, n.end_time, 128)
	testing.expect_value(t, rec.n, 2)
	check_invariants(t, &rec, 1)
	for i in 0 ..< BS {
		if !testing.expect_value(t, e.outputs[0][i], 0) {break}
	}
}

@(test)
test_start_and_free_same_block :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 10, frac = 0.25)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Free{node_id = 1, time = 40})
	rt_process_block(&e)
	rt_process_block(&e)
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 1) {
		c := rec.calls[0]
		testing.expect_value(t, c.start, 10)
		testing.expect_value(t, c.frames, 30)
		testing.expect_value(t, c.start_frac, 0.25)
	}
	testing.expect(t, in_garbage(&e, n))
}

@(test)
test_start_frac_first_block_only :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 10, frac = 0.75)
	rt_post(&e, Rt_Start{node = n})
	for _ in 0 ..< 3 {rt_process_block(&e)}
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 3) {
		testing.expect_value(t, rec.calls[0].start, 10)
		testing.expect_value(t, rec.calls[0].start_frac, 0.75)
		testing.expect_value(t, rec.calls[1].start_frac, 0)
		testing.expect_value(t, rec.calls[2].start_frac, 0)
	}
	// start_frac is split like event fracs: floor carried into start_time.
	m := test_make_node(&e, &def, 2, nil, time = 10, frac = 1.5)
	defer engine_free_node(m)
	testing.expect_value(t, m.start_time, 11)
	testing.expect_value(t, m.start_frac, 0.5)
}

@(test)
test_late_set_and_free :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_process_block(&e)
	rt_process_block(&e)
	rt_post(&e, Rt_Set{node_id = 1, time = 100, frac = 0.5, index = 0, values = {0.3}})
	rt_process_block(&e) // block 2 (128): late by 28, offset 0, frac 0
	rt_process_block(&e)
	rt_post(&e, Rt_Free{node_id = 1, time = 150})
	rt_process_block(&e) // block 4 (256): late by 106, freed at offset 0, no call
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 4) {
		c := rec.calls[2]
		testing.expect_value(t, c.sample_time, 128)
		if testing.expect_value(t, c.num_events, 1) {
			testing.expect_value(t, c.events[0].offset, 0)
			testing.expect_value(t, c.events[0].frac, 0)
			testing.expect_value(t, c.events[0].value, 0.3)
		}
	}
	if testing.expect_value(t, e.late_count, 2) {
		testing.expect_value(t, e.late_out[0], Late{node_id = 1, late_by = 28})
		testing.expect_value(t, e.late_out[1], Late{node_id = 1, late_by = 106})
	}
	testing.expect(t, in_garbage(&e, n))
	testing.expect_value(t, n.end_time, 256)
}

@(test)
test_free_trims_events :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 30, index = 0, values = {0.1}})
	rt_post(&e, Rt_Set{node_id = 1, time = 40, index = 0, values = {0.2}}) // same time as the free, sent first
	rt_post(&e, Rt_Free{node_id = 1, time = 40})
	rt_post(&e, Rt_Set{node_id = 1, time = 50, index = 0, values = {0.3}}) // after the free: ignored
	rt_process_block(&e)
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 1) {
		c := rec.calls[0]
		testing.expect_value(t, c.frames, 40)
		if testing.expect_value(t, c.num_events, 1) {
			testing.expect_value(t, c.events[0].offset, 30)
			testing.expect_value(t, c.events[0].value, 0.1)
		}
	}
}

@(test)
test_pre_start_set_rewritten :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 1000, frac = 0.5)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 200, frac = 0.3, index = 0, values = {0.1}})
	rt_post(&e, Rt_Set{node_id = 1, time = 990, index = 1, values = {0.2}})
	rt_post(&e, Rt_Set{node_id = 1, time = 1010, index = 0, values = {0.4}})
	for _ in 0 ..< 16 {rt_process_block(&e)} // start in block 15 (960), offset 40
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 1) {
		c := rec.calls[0]
		testing.expect_value(t, c.start, 40)
		testing.expect_value(t, c.start_frac, 0.5)
		if testing.expect_value(t, c.num_events, 3) {
			testing.expect_value(t, c.events[0], Rec_Event{offset = 40, frac = 0, port = 0, value = 0.1, type = abi.EVENT_PARAM, node = 1, count = 1, size = 40})
			testing.expect_value(t, c.events[1], Rec_Event{offset = 40, frac = 0, port = 1, value = 0.2, type = abi.EVENT_PARAM, node = 1, count = 1, size = 40})
			testing.expect_value(t, c.events[2].offset, 50)
		}
	}
	testing.expect_value(t, e.late_count, 0)
}

@(test)
test_frac_carry :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 100, frac = 0.99999999, index = 0, values = {1}}) // rounds to 1.0 -> 101, 0
	rt_post(&e, Rt_Set{node_id = 1, time = 102, frac = 2.5, index = 0, values = {2}}) // -> 104, 0.5
	rt_post(&e, Rt_Set{node_id = 1, time = 108, frac = -0.25, index = 0, values = {3}}) // -> 107, 0.75
	nan := 0.0
	nan = nan / nan
	rt_post(&e, Rt_Set{node_id = 1, time = 110, frac = nan, index = 0, values = {4}}) // -> 110, 0
	inf := math.inf_f64(1)
	rt_post(&e, Rt_Set{node_id = 1, time = 112, frac = inf, index = 0, values = {5}}) // -> 112, 0
	rt_process_block(&e)
	rt_process_block(&e) // block 1: 64..127
	check_invariants(t, &rec, 1)
	want := [5]Rec_Event {
		{offset = 37, frac = 0, value = 1},
		{offset = 40, frac = 0.5, value = 2},
		{offset = 43, frac = 0.75, value = 3},
		{offset = 46, frac = 0, value = 4},
		{offset = 48, frac = 0, value = 5},
	}
	if testing.expect_value(t, rec.n, 2) && testing.expect_value(t, rec.calls[1].num_events, 5) {
		for w, i in want {
			ev := rec.calls[1].events[i]
			testing.expectf(t, ev.offset == w.offset && ev.frac == w.frac && ev.value == w.value, "event %d: got %v, want %v", i, ev, w)
		}
	}
}

@(test)
test_start_linked_once :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	testing.expect(t, rt_post(&e, Rt_Start{node = n}))
	testing.expect(t, !rt_post(&e, Rt_Start{node = n}))
	testing.expect_value(t, e.num_nodes, 1)
	rt_process_block(&e)
	testing.expect_value(t, rec.n, 1)
}

@(test)
test_asap :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	rt_process_block(&e)
	n := make_rec_node(&e, &def, &rec, 1, RT_ASAP, frac = 0.5)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = RT_ASAP, frac = 0.5, index = 0, values = {0.9}})
	rt_process_block(&e)
	check_invariants(t, &rec, 1)
	testing.expect_value(t, e.late_count, 0)
	if testing.expect_value(t, rec.n, 1) {
		c := rec.calls[0]
		testing.expect_value(t, c.start, 0)
		testing.expect_value(t, c.start_frac, 0)
		if testing.expect_value(t, c.num_events, 1) {
			testing.expect_value(t, c.events[0].offset, 0)
			testing.expect_value(t, c.events[0].frac, 0)
		}
	}
}

@(test)
test_late_start_drops_frac :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	rt_process_block(&e)
	n := make_rec_node(&e, &def, &rec, 1, 20, frac = 0.5) // late by 44 in block 1
	rt_post(&e, Rt_Start{node = n})
	rt_process_block(&e)
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 1) {
		testing.expect_value(t, rec.calls[0].start, 0)
		testing.expect_value(t, rec.calls[0].start_frac, 0)
	}
	if testing.expect_value(t, e.late_count, 1) {
		testing.expect_value(t, e.late_out[0], Late{node_id = 1, late_by = 44})
	}
}

// late_events counts every late event, including those dropped because
// late_out was full (counted in late_dropped). Without rt_tick nothing drains
// late_out, so its capacity (max_pending, 2 here) fills.
@(test)
test_late_events_counted_when_dropped :: proc(t: ^testing.T) {
	e: Engine
	engine_init(&e, {sample_rate = 48000, block_size = BS, num_outputs = 2, max_pending = 2})
	defer engine_destroy(&e)
	rt_process_block(&e)
	rt_process_block(&e) // render time 128
	for _ in 0 ..< 2 {
		// Two late Sets per block for an unknown node (ignored, but still late).
		testing.expect(t, rt_post(&e, Rt_Set{node_id = 99, time = 0}))
		testing.expect(t, rt_post(&e, Rt_Set{node_id = 99, time = 1}))
		rt_process_block(&e)
	}
	testing.expect_value(t, e.late_count, 2)
	testing.expect_value(t, e.late_dropped, 2)
	testing.expect_value(t, e.late_events, 4)
}

@(test)
test_array_set_event :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	testing.expect_value(t, max_event_size(def.desc), param_event_size(4))
	rt_post(&e, Rt_Start{node = n})
	// All four values in one event at offset 100 - 64 = 36 of block 2; then a
	// scalar at the same offset; then an empty array.
	rt_post(&e, Rt_Set{node_id = 1, time = 100, frac = 0.5, index = 2, values = {5, 6, 7, 8}})
	rt_post(&e, Rt_Set{node_id = 1, time = 100, index = 0, values = {0.5}})
	rt_post(&e, Rt_Set{node_id = 1, time = 120, index = 2, values = {}})
	for _ in 0 ..< 2 {rt_process_block(&e)}
	check_invariants(t, &rec, 1)
	if testing.expect_value(t, rec.n, 2) {
		c := rec.calls[1]
		if testing.expect_value(t, c.num_events, 3) {
			testing.expect_value(t, c.events[0], Rec_Event{
				offset = 36, frac = 0.5, port = 2, value = 5, type = abi.EVENT_PARAM, node = 1,
				count = 4, size = 64, more = {6, 7, 8},
			})
			testing.expect_value(t, c.events[1], Rec_Event{
				offset = 36, frac = 0, port = 0, value = 0.5, type = abi.EVENT_PARAM, node = 1, count = 1, size = 40,
			})
			testing.expect_value(t, c.events[2], Rec_Event{
				offset = 56, frac = 0, port = 2, value = 0, type = abi.EVENT_PARAM, node = 1, count = 0, size = 32,
			})
		}
	}
}

@(test)
test_array_events_fill_capacity :: proc(t: ^testing.T) {
	// NODE_EVENT_CAPACITY events of the largest size fit in a node's buffer;
	// one more is dropped and counted, as for scalars.
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_process_block(&e)
	for i in 0 ..< NODE_EVENT_CAPACITY + 1 {
		rt_post(&e, Rt_Set{node_id = 1, time = 64 + i64(i % 64), index = 2, values = {f64(i), 0, 0, -1}})
	}
	rt_process_block(&e)
	testing.expect_value(t, n.events_dropped, 1)
	testing.expect_value(t, e.events_dropped, 1)
	// The recorder keeps REC_MAX_EVENTS events per call; it marks larger calls as overflow.
	testing.expect(t, rec.overflow)
}

@(test)
test_free_drops_array_events_after_it :: proc(t: ^testing.T) {
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 10, index = 2, values = {1, 2, 3}})
	rt_post(&e, Rt_Set{node_id = 1, time = 30, index = 2, values = {4, 5}})
	rt_post(&e, Rt_Free{node_id = 1, time = 20})
	rt_process_block(&e)
	if testing.expect_value(t, rec.n, 1) {
		c := rec.calls[0]
		testing.expect_value(t, c.frames, 20)
		if testing.expect_value(t, c.num_events, 1) {
			testing.expect_value(t, c.events[0].count, 3)
			testing.expect_value(t, c.events[0].more, [3]f64{2, 3, 0})
		}
	}
}

// A recorder for long arrays: every EVENT_PARAM event with all its values.
BIG_MAX_EVENTS :: 64

Big_Event :: struct {
	time:   i64, // sample_time + offset
	port:   u16,
	count:  int,
	values: [abi.MAX_ARRAY_LENGTH]f64,
}

Big_Rec :: struct {
	events:   [BIG_MAX_EVENTS]Big_Event,
	n:        int,
	overflow: bool,
}

Big_State :: struct #align (64) {
	rec: ^Big_Rec,
}

@(rodata)
big_params := [2]abi.Param_Desc{
	{name = "a", default_value = 0, max = 1e9},
	{name = "v", kind = abi.PARAM_ARRAY, max_length = abi.MAX_ARRAY_LENGTH},
}

big_desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "big",
	state_size  = proc "c" (sr: f64) -> int {return size_of(Big_State)},
	state_align = 64,
	num_params  = len(big_params),
	params      = raw_data(big_params[:]),
	shared_size = proc "c" (sr: f64) -> int {return 0},
	load        = proc "c" (shared: rawptr, env: ^abi.Load_Env) {},
	prepare     = proc "c" (state: rawptr, shared: rawptr) {},
	start       = proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {},
	process     = big_process,
	reset       = proc "c" (state: rawptr, shared: rawptr) {},
}

big_process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {
	r := (^Big_State)(state).rec
	ev := ctx.events
	for _ in 0 ..< ctx.num_events {
		h := (^abi.Event_Header)(ev)
		pe := (^abi.Param_Event)(ev)
		if r.n == BIG_MAX_EVENTS {
			r.overflow = true
		} else {
			b := &r.events[r.n]
			r.n += 1
			b.time = ctx.sample_time + i64(h.offset)
			b.port = h.port
			b.count = int(pe.count)
			vs := abi.param_event_values(pe)
			for k in 0 ..< b.count {b.values[k] = vs[k]}
		}
		ev = ev[h.size:]
	}
}

make_big_node :: proc(e: ^Engine, def: ^Loaded_Def, rec: ^Big_Rec, id: u64, time: i64) -> ^Node {
	n := test_make_node(e, def, id, nil, time = time)
	(^Big_State)(n.state).rec = rec
	return n
}

// Distinct values for array `which`, element k.
big_value :: proc(which, k: int) -> f64 {return f64(which) * 10000 + f64(k) + 0.25}

@(test)
test_pending_heap_fill_and_pop :: proc(t: ^testing.T) {
	// The heap fills to max_pending; everything pops in (time, post order); the
	// slots come back and are reused.
	MAXP :: 64
	def := Loaded_Def{desc = &big_desc, refcount = 1}
	rec := new(Big_Rec)
	defer free(rec)
	e: Engine
	engine_init(&e, {sample_rate = 48000, block_size = BS, num_outputs = 2, max_pending = MAXP})
	defer engine_destroy(&e)
	n := make_big_node(&e, &def, rec, 1, 0)
	testing.expect(t, rt_post(&e, Rt_Start{node = n}))
	rt_process_block(&e) // block 0: the node starts
	testing.expect_value(t, engine_reclaim(&e), 1)

	for round in 0 ..< 2 {
		base := i64(BS * (round + 1))
		times: [MAXP]i64
		for i in 0 ..< MAXP {
			times[i] = base + i64((i * 37) % 16) // many ties
			testing.expect(t, rt_post(&e, Rt_Set{node_id = 1, time = times[i], index = 0, values = {f64(i)}}))
		}
		testing.expect_value(t, e.queue_len, MAXP)
		testing.expect_value(t, e.free_slot_count, 0)
		testing.expect(t, !rt_post(&e, Rt_Set{node_id = 1, time = base, index = 0, values = {-1}}))
		testing.expect_value(t, e.posts_dropped, round + 1)
		seen: [MAXP]bool
		for k in e.queue[:e.queue_len] {seen[k.slot] = true}
		for s, i in seen {testing.expectf(t, s, "round %d: slot %d not in use", round, i)}

		rec.n = 0
		rt_process_block(&e)
		testing.expect_value(t, e.queue_len, 0)
		if !testing.expect_value(t, rec.n, MAXP) {return}
		// Expected order: by time, then post order.
		for j in 1 ..< MAXP {
			a, b := rec.events[j - 1], rec.events[j]
			ia, ib := int(a.values[0]), int(b.values[0])
			testing.expectf(t, a.time < b.time || (a.time == b.time && ia < ib), "round %d: event %d (t %d, #%d) after (t %d, #%d)", round, j, b.time, ib, a.time, ia)
			testing.expect_value(t, b.time, times[ib])
		}
		testing.expect_value(t, engine_reclaim(&e), MAXP)
		testing.expect_value(t, e.free_slot_count, MAXP)
	}
}

@(test)
test_long_arrays_in_flight :: proc(t: ^testing.T) {
	// Several 1024-value arrays in flight at once, for three nodes at several
	// times: each arrives intact, at its sample, in order.
	def := Loaded_Def{desc = &big_desc, refcount = 1}
	testing.expect_value(t, max_event_size(def.desc), param_event_size(abi.MAX_ARRAY_LENGTH))
	recs: [3]^Big_Rec
	for &r in recs {r = new(Big_Rec)}
	defer for r in recs {free(r)}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	L :: abi.MAX_ARRAY_LENGTH
	buf := make([]f64, L)
	defer delete(buf)
	for id in 1 ..= 3 {
		testing.expect(t, rt_post(&e, Rt_Start{node = make_big_node(&e, &def, recs[id - 1], u64(id), 0)}))
	}
	chunks_free := e.free_chunk_count
	for which in 0 ..< 9 {
		id := which % 3 + 1
		for k in 0 ..< L {buf[k] = big_value(which, k)}
		tm := i64(7 + which * 50) // blocks 0 to 6
		testing.expect(t, rt_post(&e, Rt_Set{node_id = u64(id), time = tm, index = 1, values = buf}))
	}
	testing.expect_value(t, e.free_chunk_count, chunks_free - 9 * L / ARRAY_CHUNK_VALUES)
	for _ in 0 ..< 8 {rt_process_block(&e)}
	for r, ri in recs {
		testing.expect(t, !r.overflow)
		if !testing.expect_value(t, r.n, 3) {continue}
		for j in 0 ..< 3 {
			which := j * 3 + ri
			ev := &r.events[j]
			testing.expect_value(t, ev.time, i64(7 + which * 50))
			testing.expect_value(t, ev.port, 1)
			testing.expect_value(t, ev.count, L)
			bad := 0
			for k in 0 ..< L {if ev.values[k] != big_value(which, k) {bad += 1}}
			testing.expectf(t, bad == 0, "array %d: %d values differ", which, bad)
		}
	}
	engine_reclaim(&e)
	testing.expect_value(t, e.free_chunk_count, chunks_free)
	testing.expect_value(t, e.free_slot_count, len(e.slots))
}

@(test)
test_array_pool_exhausted_then_recovers :: proc(t: ^testing.T) {
	// A pool of 32 chunks holds two 1024-value arrays; a third cannot be
	// built until the first two have applied and their chunks are reclaimed.
	def := Loaded_Def{desc = &big_desc, refcount = 1}
	rec := new(Big_Rec)
	defer free(rec)
	e: Engine
	engine_init(&e, {sample_rate = 48000, block_size = BS, num_outputs = 2, array_values = 2 * abi.MAX_ARRAY_LENGTH})
	defer engine_destroy(&e)
	testing.expect_value(t, e.num_chunks, 32)
	buf := make([]f64, abi.MAX_ARRAY_LENGTH)
	defer delete(buf)
	testing.expect(t, rt_post(&e, Rt_Start{node = make_big_node(&e, &def, rec, 1, 0)}))
	testing.expect(t, rt_post(&e, Rt_Set{node_id = 1, time = 10, index = 1, values = buf}))
	testing.expect(t, rt_post(&e, Rt_Set{node_id = 1, time = 20, index = 1, values = buf}))
	_, ok := engine_make_body(&e, Rt_Set{node_id = 1, time = 30, index = 1, values = buf})
	testing.expect(t, !ok)
	testing.expect_value(t, e.free_chunk_count, 0)
	// A scalar needs no chunk.
	testing.expect(t, rt_post(&e, Rt_Set{node_id = 1, time = 30, index = 0, values = {1}}))
	rt_process_block(&e)
	testing.expect_value(t, rec.n, 3)
	for k in 0 ..< abi.MAX_ARRAY_LENGTH {buf[k] = f64(k)}
	testing.expect(t, rt_post(&e, Rt_Set{node_id = 1, time = 70, index = 1, values = buf})) // reclaims first
	rt_process_block(&e)
	if testing.expect_value(t, rec.n, 4) {
		testing.expect_value(t, rec.events[3].time, 70)
		testing.expect_value(t, rec.events[3].values[1023], 1023)
	}
}

@(test)
test_array_set_over_limit_ignored :: proc(t: ^testing.T) {
	// 5 values for "c" (max_length 4), as 17 for 16 in the control tests: the
	// control side refuses these; the RT side ignores one that gets through,
	// since the node's event buffer is sized for max_length.
	def := rec_def()
	rec: Recording
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := make_rec_node(&e, &def, &rec, 1, 0)
	rt_post(&e, Rt_Start{node = n})
	rt_post(&e, Rt_Set{node_id = 1, time = 10, index = 2, values = {1, 2, 3, 4, 5}})
	rt_post(&e, Rt_Set{node_id = 1, time = 20, index = 2, values = {1, 2, 3, 4}})
	rt_post(&e, Rt_Set{node_id = 1, time = 30, index = 0, values = {1, 2}}) // a scalar takes 1
	rt_process_block(&e)
	if testing.expect_value(t, rec.n, 1) && testing.expect_value(t, rec.calls[0].num_events, 1) {
		testing.expect_value(t, rec.calls[0].events[0].offset, 20)
		testing.expect_value(t, rec.calls[0].events[0].count, 4)
	}
}

@(test)
test_make_node_pretouches_buffers :: proc(t: ^testing.T) {
	// engine_make_node pre-touches the whole state, scratch and event
	// buffers on the control thread (the largest: 64 events of 1024 values).
	def := Loaded_Def{desc = &big_desc, refcount = 1}
	e: Engine
	test_engine(&e)
	defer engine_destroy(&e)
	n := test_make_node(&e, &def, 1, nil)
	defer engine_free_node(n)
	want := size_of(Big_State) + NODE_EVENT_CAPACITY * param_event_size(abi.MAX_ARRAY_LENGTH)
	testing.expect_value(t, e.node_bytes_touched, want)
	def2 := rec_def()
	before := e.node_bytes_touched
	m := test_make_node(&e, &def2, 2, nil)
	defer engine_free_node(m)
	testing.expect_value(t, e.node_bytes_touched - before,
		size_of(Rec_State) + 1 * BS * size_of(f64) + NODE_EVENT_CAPACITY * param_event_size(4))
}
