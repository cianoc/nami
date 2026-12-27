package harness

// Offline synthdef harness (build/libnami_harness.<ext>), loaded by the Lisp
// system nami-engine/measure. It opens a synthdef library with the engine's own
// loader (core.load_library) and calls the synthdef procs directly, block by
// block, with the contract the engine uses: the same Process_Ctx layout, the
// same packed EVENT_PARAM events (core.pack_param_event) and the same rules
// for the first block, so its output is the engine's output. No engine
// process, rings, threads or audio device. Not real-time: it allocates.
//
// Exports (all `proc "c"`, fixed-width types). Handles are opaque. Calls that
// return i32 give 0 (or a count) on success and a negative AH_ERR_* code on
// failure; ah_open and ah_new return nil on failure. After any failure the
// message is in ah_last_error (per thread).
//
//   ah_open(path, sample_rate, block_size) -> lib  loads the library: shared_size and load of every descriptor;
//                                               fails if a synthdef's stability check does ("<name>: <message>")
//   ah_block_size(lib) -> i32                   the Load_Env.block_size the library was loaded with
//   ah_close(lib)                               safe on nil; free every instance first
//   ah_num_defs(lib) -> i32
//   ah_def_info(lib, i, out: ^Def_Info) -> i32  pointers in Def_Info live as long as lib
//   ah_new(lib, def) -> inst                    aligned zeroed state, then prepare
//   ah_set_time(inst, sample_time) -> i32       the instance's sample counter at its first frame (0, the default, to 2^62); before ah_start only
//   ah_start(inst, start_offset, start_frac, nargs, idx, counts, vals, seed) -> i32
//   ah_set_ftz(inst, enabled) -> i32            flush-to-zero (default) or forced off during this instance's ah_start and ah_run
//   ah_ftz_enabled() -> i32                     1 if the calling thread flushes subnormals now
//   ah_run(inst, frames, block_size, inputs, outputs, nevents, ev_pos, ev_param, ev_count, ev_val, ev_frac) -> i32
//   ah_run_timed(inst, ...as ah_run..., block_ns) -> i32  ah_run, writing each block's `process` time (ns, monotonic)
//   ah_run_grouped(inst, frames, block_size, group_blocks, inputs, outputs, group_ns) -> i32  no events; one time per group of blocks
//   ah_free(inst)                               safe on nil
//   ah_reset(inst) -> i32                       test-only: `reset`, then the instance can be started again
//   ah_state_equals_image(inst) -> i32          test-only: 1 if the state equals the image and its delay lines are 0, else 0
//   ah_last_error() -> cstring                  "" if none; valid until the next failing call on this thread
//   ah_now_ns() -> u64                          CLOCK_MONOTONIC
//   ah_fft_real(n, x, re, im) -> i32            dsp.fft_real; re and im hold n/2+1 bins
//   ah_ifft_real(n, re, im, x) -> i32           dsp.ifft_real, the inverse, scaled by 1/n; x holds n samples
//   ah_window_fill(kind, param, n, out) -> i32  dsp.window_fill; kind is a dsp.Window value
//
// Values. Start argument i and event i carry counts[i] (ev_count[i]) values,
// back to back in vals (ev_val): 1 for a scalar parameter, 0 to max_length
// for an array parameter. A nil counts (ev_count) means every count is 1.
// The harness checks a count against its parameter as the engine's control
// thread does (1 for a scalar, at most max_length for an array).
//
// Timeline. An instance has its own sample counter, starting at 0, or at
// ah_set_time's sample_time, and advancing by `frames` with every ah_run.
// ah_start's start_offset counts from that first frame: the instance outputs
// zeros before it, and the first call of
// `process` has Process_Ctx.start = the offset within that block and
// start_frac = the sub-sample part (floor carried into the offset, as the
// engine does). Process_Ctx.sample_time is the counter at the block's frame 0.
// ah_start's seed is the node seed `start` receives (Start_Args.seed), as the
// engine computes it for a node (or a node given its own seed).
//
// ah_run splits its `frames` into calls of `block_size` frames (the last may be
// shorter, which is what a free at the end of the run gives in the engine).
// Event positions are run-relative, sorted, in [0, frames) (events at or after
// `frames` are dropped, as the engine drops events at or after a free). Each
// block's events are packed in order at offset pos - block start with the given
// frac. Events before the start offset are held and applied at the start
// offset with frac 0, in order, as the engine applies sets aimed at a pending
// node. Unlike the engine, the harness never drops events for capacity
// (the engine keeps core.NODE_EVENT_CAPACITY per node per block), and its
// events carry node_id 0. Outputs are mixed as the engine mixes into a zeroed
// bus: frames [start, end) of each call, summed into zero (PORT_SUM) or copied
// (PORT_REPLACE), zero elsewhere. Inputs are copied in; a nil `inputs`, or a nil
// channel in it, reads as zeros.
//
// Load_Env.block_size is ah_open's block_size, the block size the library was
// built for (a power of two); the Lisp side also records it and checks it
// before ah_run. ah_block_size reads it back from the Load_Env given to load.
//
// Reuse (spec, "Initialisation in three phases"). ah_reset calls the
// synthdef's `reset` (with flush-to-zero, as ah_new runs `prepare`) and returns the
// instance to the state ah_new left it in: not started, its sample counter at
// 0, no held events. Then ah_start runs `start` again; `prepare` is not rerun.
//
// The initial state image. Compiler-built synthdefs keep it as the first field
// of Shared, at offset 0: ah_state_equals_image compares the first image_size
// bytes (Synth_Desc.image_size) of the instance's state with those of the
// synthdef's shared data, and requires every state byte after them, which are
// the delay lines', to be 0. It fails (AH_ERR_ARG) when image_size is negative
// or larger than state_size or shared_size. Not meaningful for synthdefs that
// keep no image there.
//
// Every export that sets up a context frees its temporary allocator on return
// (load_library and set_error format with it).
//
// Floating-point environment. The caller may be SBCL, which enables the
// invalid, divide-by-zero and overflow traps, and they apply to foreign code
// too. Every export that runs synthdef code (ah_open, ah_new, ah_start,
// ah_run, ah_run_timed, ah_run_grouped, ah_reset, and ah_state_equals_image
// for the synthdef's two sizes) therefore saves the
// caller's environment on entry, masks those traps and sets the instance's
// flush-to-zero mode (fpenv.enable_ftz_masked or fpenv.disable_ftz_masked),
// and restores the caller's environment, traps included, on every return
// (a deferred fpenv.restore). So the synthdef computes NaN and infinity as
// values, as in the engine, and the caller's traps are as they were after.

import "base:runtime"
import "core:fmt"
import "core:mem"
import "core:strings"
import "core:time"
import "engine:abi"
import "engine:core"
import "engine:dsp"
import "engine:fpenv"

AH_ERR_ARG :: -1 // invalid argument
AH_ERR_STATE :: -2 // call out of order (e.g. ah_run before ah_start)

Def_Info :: struct {
	name:                     cstring,
	num_params, num_in, num_out: i32,
	latency:                  i64,
	params:                   [^]abi.Param_Desc,
}

Lib :: struct {
	defs:        [dynamic]^core.Loaded_Def,
	sample_rate: f64,
	env:         abi.Load_Env, // every descriptor's load is given a copy
}

Held_Event :: struct {
	index:  u16,
	values: []f64, // allocated; freed when the event is applied or the instance freed
}

Instance :: struct {
	lib:          ^Lib,
	def:          ^core.Loaded_Def,
	state:        rawptr,
	started:      bool, // ah_start was called
	running:      bool, // the start offset has been reached
	start_time:   i64, // the start on the instance's sample counter
	start_frac:   f64,
	time:         i64, // instance sample counter at the next frame to run
	held:         [dynamic]Held_Event, // events before the start, applied at it
	services:     abi.Engine_Services,
	ftz:          bool, // ah_start and ah_run flush subnormals to zero for their duration (ah_set_ftz)
}

@(thread_local)
last_error: cstring

@(private)
set_error :: proc(code: i32, format: string, args: ..any) -> i32 {
	delete(last_error)
	last_error = strings.clone_to_cstring(fmt.tprintf(format, ..args))
	return code
}

@(export)
ah_last_error :: proc "c" () -> cstring {
	return last_error if last_error != nil else ""
}

@(export)
ah_now_ns :: proc "c" () -> u64 {
	return core.host_now_ns()
}

@(export)
ah_open :: proc "c" (path: cstring, sample_rate: f64, block_size: i32) -> rawptr {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	// As the engine's main thread: descriptor `load` code runs with
	// flush-to-zero, and with traps masked (see "Floating-point environment").
	old_fp := fpenv.enable_ftz_masked()
	defer fpenv.restore(old_fp)
	if path == nil {
		set_error(AH_ERR_ARG, "ah_open: path is null")
		return nil
	}
	if !(sample_rate > 0) {
		set_error(AH_ERR_ARG, "ah_open: sample rate %v is not positive", sample_rate)
		return nil
	}
	if !is_pow2(int(block_size)) {
		set_error(AH_ERR_ARG, "ah_open: block size %d is not a power of two", block_size)
		return nil
	}
	lib := new(Lib)
	lib.sample_rate = sample_rate
	lib.env = abi.Load_Env {
		struct_size = size_of(abi.Load_Env),
		sample_rate = sample_rate,
		block_size  = int(block_size),
	}
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	err, msg := core.load_library(string(path), &lib.env, &lib.defs, &failed)
	defer delete(msg)
	if err != .None || len(failed) > 0 {
		if err != .None {
			set_error(AH_ERR_ARG, "%s", msg)
		} else {
			set_error(AH_ERR_ARG, "%s: %s", failed[0].name, failed[0].message)
		}
		close_lib(lib) // with the defs whose checks held
		return nil
	}
	return lib
}

@(export)
ah_block_size :: proc "c" (lib: rawptr) -> i32 {
	l := (^Lib)(lib)
	if l == nil {return 0}
	return i32(l.env.block_size)
}

@(export)
ah_close :: proc "c" (lib: rawptr) {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	l := (^Lib)(lib)
	if l == nil {return}
	close_lib(l)
}

@(private)
close_lib :: proc(l: ^Lib) {
	for d in l.defs {core.unload_def(d)}
	delete(l.defs)
	free(l)
}

@(export)
ah_num_defs :: proc "c" (lib: rawptr) -> i32 {
	l := (^Lib)(lib)
	if l == nil {return 0}
	return i32(len(l.defs))
}

@(export)
ah_def_info :: proc "c" (lib: rawptr, i: i32, out: ^Def_Info) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	l := (^Lib)(lib)
	if l == nil || out == nil {return set_error(AH_ERR_ARG, "ah_def_info: null argument")}
	if i < 0 || int(i) >= len(l.defs) {
		return set_error(AH_ERR_ARG, "ah_def_info: no synthdef %d (the library has %d)", i, len(l.defs))
	}
	d := l.defs[i].desc
	out^ = {
		name       = d.name,
		num_params = i32(d.num_params),
		num_in     = i32(d.num_in),
		num_out    = i32(d.num_out),
		latency    = i64(d.latency),
		params     = d.params,
	}
	return 0
}

@(export)
ah_new :: proc "c" (lib: rawptr, def: i32) -> rawptr {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	// As the engine: `state_size` and `prepare` run with flush-to-zero (the
	// instance's default), and with traps masked.
	old_fp := fpenv.enable_ftz_masked()
	defer fpenv.restore(old_fp)
	l := (^Lib)(lib)
	if l == nil {
		set_error(AH_ERR_ARG, "ah_new: library is null")
		return nil
	}
	if def < 0 || int(def) >= len(l.defs) {
		set_error(AH_ERR_ARG, "ah_new: no synthdef %d (the library has %d)", def, len(l.defs))
		return nil
	}
	ld := l.defs[def]
	inst := new(Instance)
	inst.lib = l
	inst.def = ld
	inst.services = core.default_services()
	inst.ftz = true
	if size := ld.desc.state_size(l.sample_rate); size > 0 {
		inst.state, _ = mem.alloc(size, max(ld.desc.state_align, core.BUFFER_ALIGN)) // zeroed
	}
	ld.desc.prepare(inst.state, ld.shared)
	return inst
}

@(export)
ah_free :: proc "c" (inst: rawptr) {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	n := (^Instance)(inst)
	if n == nil {return}
	free(n.state)
	clear_held(n)
	delete(n.held)
	free(n)
}

@(export)
ah_reset :: proc "c" (inst: rawptr) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	// As `prepare` in ah_new: always with flush-to-zero, traps masked.
	old_fp := fpenv.enable_ftz_masked()
	defer fpenv.restore(old_fp)
	n := (^Instance)(inst)
	if n == nil {return set_error(AH_ERR_ARG, "ah_reset: instance is null")}
	n.def.desc.reset(n.state, n.def.shared)
	n.started = false
	n.running = false
	n.start_time = 0
	n.start_frac = 0
	n.time = 0
	clear_held(n)
	return 0
}

@(export)
ah_state_equals_image :: proc "c" (inst: rawptr) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	// `state_size` and `shared_size` run as in ah_new: with flush-to-zero,
	// traps masked.
	old_fp := fpenv.enable_ftz_masked()
	defer fpenv.restore(old_fp)
	n := (^Instance)(inst)
	if n == nil {return set_error(AH_ERR_ARG, "ah_state_equals_image: instance is null")}
	d := n.def.desc
	state_size := d.state_size(n.lib.sample_rate)
	shared_size := d.shared_size(n.lib.sample_rate)
	image_size := d.image_size
	if image_size < 0 || image_size > state_size || image_size > shared_size {
		return set_error(
			AH_ERR_ARG,
			"ah_state_equals_image: image_size %d is not within state_size %d and shared_size %d",
			image_size, state_size, shared_size,
		)
	}
	if image_size > 0 && mem.compare_ptrs(n.state, n.def.shared, image_size) != 0 {return 0}
	lines := rawptr(uintptr(n.state) + uintptr(image_size)) // the delay lines follow the state
	return 1 if mem.check_zero_ptr(lines, state_size - image_size) else 0
}

// Sets the mode of this instance's ah_start and ah_run: flush-to-zero on
// (enabled nonzero, the default) or forced off, whatever the caller's mode;
// the caller's mode and trap masks are restored on return. (ah_new always runs
// prepare with flush-to-zero, as the engine does; ah_reset runs reset the
// same way.)
@(export)
ah_set_ftz :: proc "c" (inst: rawptr, enabled: i32) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	n := (^Instance)(inst)
	if n == nil {return set_error(AH_ERR_ARG, "ah_set_ftz: instance is null")}
	n.ftz = enabled != 0
	return 0
}

// 1 if the calling thread flushes subnormals to zero now, else 0.
@(export)
ah_ftz_enabled :: proc "c" () -> i32 {
	return 1 if fpenv.ftz_enabled() else 0
}

@(private)
clear_held :: proc(n: ^Instance) {
	for h in n.held {delete(h.values)}
	clear(&n.held)
}

// "" when `count` values suit parameter `index` of `d` (as the engine's
// control thread checks: 1 for a scalar, at most max_length for an array).
@(private)
count_problem :: proc(d: ^abi.Synth_Desc, index: u16, count: int) -> string {
	p := d.params[index]
	if p.kind == abi.PARAM_ARRAY {
		// The loader keeps max_length within 1 to MAX_ARRAY_LENGTH, so the
		// limit is max_length; the min guards a descriptor built by hand.
		limit := min(p.max_length, abi.MAX_ARRAY_LENGTH)
		if count > limit {
			return fmt.tprintf("array parameter %s holds at most %d values, got %d", p.name, limit, count)
		}
	} else if count != 1 {
		return fmt.tprintf("parameter %s takes 1 value, got %d", p.name, count)
	}
	return ""
}

// The largest sample time ah_set_time takes, 2^62: no render that ends in this
// lifetime reaches the counter's limit, 2^63 - 1, from there.
MAX_SAMPLE_TIME :: i64(1) << 62

// Sets the instance's sample counter, so its first frame is engine sample
// `sample_time` (0 to MAX_SAMPLE_TIME). An error once the instance is started;
// ah_reset puts the counter back at 0.
@(export)
ah_set_time :: proc "c" (inst: rawptr, sample_time: i64) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	n := (^Instance)(inst)
	if n == nil {return set_error(AH_ERR_ARG, "ah_set_time: instance is null")}
	if n.started {return set_error(AH_ERR_STATE, "ah_set_time: the instance was already started")}
	if sample_time < 0 {return set_error(AH_ERR_ARG, "ah_set_time: negative sample time %d", sample_time)}
	if sample_time > MAX_SAMPLE_TIME {return set_error(AH_ERR_ARG, "ah_set_time: sample time %d is above 2^62", sample_time)}
	n.time = sample_time
	return 0
}

@(export)
ah_start :: proc "c" (inst: rawptr, start_offset: i32, start_frac: f64, nargs: i32, idx: [^]u16, counts: [^]u16, vals: [^]f64, seed: u64) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	n := (^Instance)(inst)
	old_fp := fp_enter(n)
	defer fpenv.restore(old_fp)
	if n == nil {return set_error(AH_ERR_ARG, "ah_start: instance is null")}
	if n.started {return set_error(AH_ERR_STATE, "ah_start: the instance was already started")}
	if start_offset < 0 {return set_error(AH_ERR_ARG, "ah_start: negative start offset %d", start_offset)}
	if nargs < 0 || (nargs > 0 && (idx == nil || vals == nil)) {
		return set_error(AH_ERR_ARG, "ah_start: bad arguments (nargs %d)", nargs)
	}
	d := n.def.desc
	for i in 0 ..< int(nargs) {
		if int(idx[i]) >= d.num_params {
			return set_error(AH_ERR_ARG, "ah_start: parameter index %d, the synthdef has %d", idx[i], d.num_params)
		}
		if problem := count_problem(d, idx[i], counts != nil ? int(counts[i]) : 1); problem != "" {
			return set_error(AH_ERR_ARG, "ah_start: argument %d: %s", i, problem)
		}
	}
	ones: []u16
	if counts == nil && nargs > 0 {
		ones = make([]u16, int(nargs), context.temp_allocator)
		for &c in ones {c = 1}
	}
	// As engine_make_node: floor(frac) carried into the time, frac kept f64.
	n.start_time, n.start_frac = core.split_frac(n.time + i64(start_offset), start_frac)
	if n.start_time < n.time {
		return set_error(AH_ERR_ARG, "ah_start: start offset %d + %v is before the instance's first frame", start_offset, start_frac)
	}
	args := abi.Start_Args {
		struct_size = size_of(abi.Start_Args),
		count       = int(nargs),
		indices     = idx,
		values      = vals,
		counts      = counts != nil ? counts : raw_data(ones),
		seed        = seed,
	}
	d.start(n.state, n.def.shared, &args)
	n.started = true
	// Room for held events, so holding them does not allocate per block
	// (ah_run reserves more up front if a call brings more).
	reserve(&n.held, core.NODE_EVENT_CAPACITY)
	return 0
}

// Saves the caller's floating-point environment and sets the one synthdef code
// runs in: traps masked, and flush-to-zero as instance n's ah_set_ftz says (on
// when n is nil). Returns the saved environment, for a deferred fpenv.restore.
@(private)
fp_enter :: proc "contextless" (n: ^Instance) -> u64 {
	return fpenv.enable_ftz_masked() if n == nil || n.ftz else fpenv.disable_ftz_masked()
}

@(private)
is_pow2 :: proc "contextless" (x: int) -> bool {return x > 0 && x & (x - 1) == 0}

@(private)
out_channel_replaces :: proc "contextless" (d: ^abi.Synth_Desc, c: int) -> bool {
	ch := 0
	for p in 0 ..< d.num_out_ports {
		port := d.out_ports[p]
		if c < ch + port.channels {return port.mode == abi.PORT_REPLACE}
		ch += port.channels
	}
	return false
}

@(export)
ah_run :: proc "c" (
	inst: rawptr,
	frames: i64,
	block_size: i32,
	inputs: [^][^]f64,
	outputs: [^][^]f64,
	nevents: i32,
	ev_pos: [^]i64,
	ev_param: [^]u16,
	ev_count: [^]u16,
	ev_val: [^]f64,
	ev_frac: [^]f32,
) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	return run_blocks("ah_run", inst, frames, block_size, inputs, outputs, nevents, ev_pos, ev_param, ev_count, ev_val, ev_frac, nil)
}

// ah_run, and also writes each block's wall time in nanoseconds to
// block_ns[k] (k = 0, 1, ...: one entry per call of block_size frames, the
// last possibly shorter, so ceil(frames / block_size) entries). The time is
// that of the synthdef's `process` call alone, from the monotonic clock
// time.tick_now: clock_gettime(CLOCK_MONOTONIC_RAW) on Linux
// (core/time/time_linux.odin) and on Darwin (core/time/time_unix.odin,
// posix.Clock(4), Darwin's CLOCK_MONOTONIC_RAW). On Apple silicon both read
// the 24 MHz system counter, so readings step by 41.67 ns. A block before the start offset,
// where `process` is not called, records 0. block_ns must not be null.
@(export)
ah_run_timed :: proc "c" (
	inst: rawptr,
	frames: i64,
	block_size: i32,
	inputs: [^][^]f64,
	outputs: [^][^]f64,
	nevents: i32,
	ev_pos: [^]i64,
	ev_param: [^]u16,
	ev_count: [^]u16,
	ev_val: [^]f64,
	ev_frac: [^]f32,
	block_ns: [^]u64,
) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	if block_ns == nil {return set_error(AH_ERR_ARG, "ah_run_timed: block_ns is null")}
	return run_blocks("ah_run_timed", inst, frames, block_size, inputs, outputs, nevents, ev_pos, ev_param, ev_count, ev_val, ev_frac, block_ns)
}

// The body of ah_run and ah_run_timed (block_ns nil: untimed). `who` names
// the export in error messages.
@(private)
run_blocks :: proc(
	who: string,
	inst: rawptr,
	frames: i64,
	block_size: i32,
	inputs: [^][^]f64,
	outputs: [^][^]f64,
	nevents: i32,
	ev_pos: [^]i64,
	ev_param: [^]u16,
	ev_count: [^]u16,
	ev_val: [^]f64,
	ev_frac: [^]f32,
	block_ns: [^]u64,
) -> i32 {
	n := (^Instance)(inst)
	old_fp := fp_enter(n)
	defer fpenv.restore(old_fp)
	if n == nil {return set_error(AH_ERR_ARG, "%s: instance is null", who)}
	if !n.started {return set_error(AH_ERR_STATE, "%s: ah_start was not called", who)}
	if frames < 0 || frames > i64(max(i32)) {return set_error(AH_ERR_ARG, "%s: frames %d out of range", who, frames)}
	bs := int(block_size)
	if !is_pow2(bs) {return set_error(AH_ERR_ARG, "%s: block size %d is not a power of two", who, block_size)}
	d := n.def.desc
	if d.num_out > 0 && frames > 0 {
		if outputs == nil {return set_error(AH_ERR_ARG, "%s: outputs is null", who)}
		for c in 0 ..< d.num_out {
			if outputs[c] == nil {return set_error(AH_ERR_ARG, "%s: output %d is null", who, c)}
		}
	}
	if nevents < 0 || (nevents > 0 && (ev_pos == nil || ev_param == nil || ev_val == nil)) {
		return set_error(AH_ERR_ARG, "%s: bad events (nevents %d)", who, nevents)
	}
	for i in 0 ..< int(nevents) {
		if ev_pos[i] < 0 {return set_error(AH_ERR_ARG, "%s: event %d at negative position %d", who, i, ev_pos[i])}
		if i > 0 && ev_pos[i] < ev_pos[i - 1] {
			return set_error(AH_ERR_ARG, "%s: events not sorted (event %d at %d after %d)", who, i, ev_pos[i], ev_pos[i - 1])
		}
		if int(ev_param[i]) >= d.num_params {
			return set_error(AH_ERR_ARG, "%s: event %d: parameter index %d, the synthdef has %d", who, i, ev_param[i], d.num_params)
		}
		if ev_frac != nil && !(ev_frac[i] >= 0 && ev_frac[i] < 1) {
			return set_error(AH_ERR_ARG, "%s: event %d: frac %v not in [0, 1)", who, i, ev_frac[i])
		}
		if problem := count_problem(d, ev_param[i], ev_count != nil ? int(ev_count[i]) : 1); problem != "" {
			return set_error(AH_ERR_ARG, "%s: event %d: %s", who, i, problem)
		}
	}
	// Where each event's values start in ev_val (back to back).
	ev_first := make([]int, int(nevents) + 1)
	defer delete(ev_first)
	for i in 0 ..< int(nevents) {ev_first[i + 1] = ev_first[i] + (ev_count != nil ? int(ev_count[i]) : 1)}
	ev_n :: #force_inline proc(ev_first: []int, i: int) -> int {return ev_first[i + 1] - ev_first[i]}

	// Scratch, once per call: num_in + num_out block buffers and room for every event.
	num_ch := d.num_in + d.num_out
	scratch: [^]f64
	if num_ch > 0 {
		p, _ := mem.alloc(num_ch * bs * size_of(f64), core.BUFFER_ALIGN)
		scratch = ([^]f64)(p)
	}
	defer free(scratch)
	channels := make([][^]f64, num_ch)
	defer delete(channels)
	for c in 0 ..< num_ch {channels[c] = scratch[c * bs:]}
	max_events := int(nevents) + len(n.held)
	ev_bytes := 0
	for i in 0 ..< int(nevents) {ev_bytes += core.param_event_size(ev_n(ev_first, i))}
	for h in n.held {ev_bytes += core.param_event_size(len(h.values))}
	ev_mem, _ := mem.alloc(max(ev_bytes, core.PARAM_EVENT_SIZE), core.BUFFER_ALIGN)
	if !n.running {reserve(&n.held, max_events)} // every event of this call may be held
	defer free(ev_mem)
	events := ([^]u8)(ev_mem)

	ctx := abi.Process_Ctx {
		struct_size = size_of(abi.Process_Ctx),
		inputs      = raw_data(channels),
		outputs     = raw_data(channels[d.num_in:]),
		events      = events,
		services    = &n.services,
	}

	next_ev := 0
	total := int(frames)
	for pos := 0; pos < total; pos += bs {
		len_ := min(bs, total - pos)
		t0 := n.time

		// Inputs, then zeroed outputs.
		if num_ch > 0 {mem.zero(scratch, num_ch * bs * size_of(f64))}
		if inputs != nil {
			for c in 0 ..< d.num_in {
				if src := inputs[c]; src != nil {
					mem.copy(channels[c], src[pos:], len_ * size_of(f64))
				}
			}
		}

		// This block's events: [first, last).
		first := next_ev
		for next_ev < int(nevents) && ev_pos[next_ev] < i64(pos + len_) {next_ev += 1}
		last := next_ev

		start := 0
		first_block := false
		num_events := 0
		used := 0 // bytes of `events` packed
		if !n.running {
			if n.start_time >= t0 + i64(len_) {
				// Still pending: hold the events, output nothing.
				for i in first ..< last {
					vs := make([]f64, ev_n(ev_first, i))
					copy(vs, ev_val[ev_first[i]:][:len(vs)])
					append(&n.held, Held_Event{ev_param[i], vs})
				}
				for c in 0 ..< d.num_out {mem.zero(outputs[c][pos:], len_ * size_of(f64))}
				if block_ns != nil {block_ns[pos / bs] = 0}
				n.time += i64(len_)
				continue
			}
			start = int(n.start_time - t0)
			first_block = true
			n.running = true
			for h in n.held {
				core.pack_param_event(&events[used], h.index, raw_data(h.values), len(h.values), i32(start), 0, 0)
				used += core.param_event_size(len(h.values))
				num_events += 1
			}
			clear_held(n)
		}
		for i in first ..< last {
			off := int(ev_pos[i]) - pos
			frac := ev_frac != nil ? ev_frac[i] : 0
			if off < start {off, frac = start, 0} // before the start: applies at it, as for a pending node
			count := ev_n(ev_first, i)
			core.pack_param_event(&events[used], ev_param[i], ev_val[ev_first[i]:], count, i32(off), frac, 0)
			used += core.param_event_size(count)
			num_events += 1
		}

		ctx.frames = len_ - start
		ctx.start = start
		ctx.start_frac = first_block ? n.start_frac : 0
		ctx.sample_time = t0
		ctx.num_events = num_events
		if block_ns != nil {
			tick0 := time.tick_now()
			d.process(n.state, n.def.shared, &ctx)
			block_ns[pos / bs] = u64(time.tick_diff(tick0, time.tick_now()))
		} else {
			d.process(n.state, n.def.shared, &ctx)
		}

		// Mix as the engine does into a zeroed bus.
		for c in 0 ..< d.num_out {
			src := channels[d.num_in + c]
			dst := outputs[c][pos:]
			replace := out_channel_replaces(d, c)
			for j in 0 ..< len_ {dst[j] = 0}
			for j in start ..< len_ {
				if replace {dst[j] = src[j]} else {dst[j] += src[j]}
			}
		}
		n.time += i64(len_)
	}
	return i32(frames)
}

// Grouped timing, for cost measurements: runs the started, already running
// instance (its start offset reached, e.g. by an ah_run before) for `frames`
// more frames with no events, in groups of `group_blocks` consecutive blocks
// of `block_size` frames, and writes each group's wall time in nanoseconds to
// group_ns[g] (frames / (group_blocks * block_size) entries; frames must be
// a whole number of groups). For each group the inputs are staged and the
// output staging zeroed first; the clock (time.tick_now, as ah_run_timed) is
// read once before the group's first `process` call and once after its
// last, with only the per-block context stores (inputs, outputs, frames,
// start, sample_time) and the `process` calls between; the outputs are mixed
// after, as ah_run mixes them. So a group's time carries one clock read, not
// one per block. Output is ah_run's for the same frames, bit for bit.
@(export)
ah_run_grouped :: proc "c" (
	inst: rawptr,
	frames: i64,
	block_size: i32,
	group_blocks: i32,
	inputs: [^][^]f64,
	outputs: [^][^]f64,
	group_ns: [^]u64,
) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	n := (^Instance)(inst)
	old_fp := fp_enter(n)
	defer fpenv.restore(old_fp)
	if n == nil {return set_error(AH_ERR_ARG, "ah_run_grouped: instance is null")}
	if !n.started || !n.running {
		return set_error(AH_ERR_STATE, "ah_run_grouped: the instance is not running (start it and run past its start offset with ah_run first)")
	}
	bs := int(block_size)
	if !is_pow2(bs) {return set_error(AH_ERR_ARG, "ah_run_grouped: block size %d is not a power of two", block_size)}
	if group_blocks < 1 {return set_error(AH_ERR_ARG, "ah_run_grouped: group_blocks %d is not positive", group_blocks)}
	gf := int(group_blocks) * bs // frames per group
	if frames < 0 || frames > i64(max(i32)) || int(frames) % gf != 0 {
		return set_error(AH_ERR_ARG, "ah_run_grouped: frames %d is not a whole number of %d-frame groups", frames, gf)
	}
	if group_ns == nil {return set_error(AH_ERR_ARG, "ah_run_grouped: group_ns is null")}
	d := n.def.desc
	if d.num_out > 0 && frames > 0 {
		if outputs == nil {return set_error(AH_ERR_ARG, "ah_run_grouped: outputs is null")}
		for c in 0 ..< d.num_out {
			if outputs[c] == nil {return set_error(AH_ERR_ARG, "ah_run_grouped: output %d is null", c)}
		}
	}
	// Staging: one group of frames per channel, and each block's channel pointers.
	nb := int(group_blocks)
	num_ch := d.num_in + d.num_out
	stage: [^]f64
	if num_ch > 0 {
		p, _ := mem.alloc(num_ch * gf * size_of(f64), core.BUFFER_ALIGN)
		stage = ([^]f64)(p)
	}
	defer free(stage)
	ptrs := make([][^]f64, max(nb * num_ch, 1))
	defer delete(ptrs)
	for k in 0 ..< nb {
		for c in 0 ..< num_ch {ptrs[k * num_ch + c] = stage[c * gf + k * bs:]}
	}
	ev_mem, _ := mem.alloc(core.PARAM_EVENT_SIZE, core.BUFFER_ALIGN) // no events; a valid pointer
	defer free(ev_mem)
	ctx := abi.Process_Ctx {
		struct_size = size_of(abi.Process_Ctx),
		events      = ([^]u8)(ev_mem),
		services    = &n.services,
	}

	for pos := 0; pos < int(frames); pos += gf {
		if num_ch > 0 {mem.zero(stage, num_ch * gf * size_of(f64))}
		if inputs != nil {
			for c in 0 ..< d.num_in {
				if src := inputs[c]; src != nil {mem.copy(stage[c * gf:], src[pos:], gf * size_of(f64))}
			}
		}
		t0 := n.time
		tick0 := time.tick_now()
		for k in 0 ..< nb {
			ctx.inputs = raw_data(ptrs[k * num_ch:])
			ctx.outputs = raw_data(ptrs[k * num_ch + d.num_in:])
			ctx.frames = bs
			ctx.start = 0
			ctx.sample_time = t0 + i64(k * bs)
			d.process(n.state, n.def.shared, &ctx)
		}
		group_ns[pos / gf] = u64(time.tick_diff(tick0, time.tick_now()))
		// Mix as ah_run does into a zeroed bus.
		for c in 0 ..< d.num_out {
			src := stage[(d.num_in + c) * gf:]
			dst := outputs[c][pos:]
			replace := out_channel_replaces(d, c)
			for j in 0 ..< gf {
				dst[j] = 0
				if replace {dst[j] = src[j]} else {dst[j] += src[j]}
			}
		}
		n.time += i64(gf)
	}
	return i32(frames)
}

@(export)
ah_fft_real :: proc "c" (n: i64, x: [^]f64, re: [^]f64, im: [^]f64) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	if x == nil || re == nil || im == nil {return set_error(AH_ERR_ARG, "ah_fft_real: null buffer")}
	if n < 2 || n > 1 << dsp.MAX_FFT_LOG2 || n & (n - 1) != 0 {
		return set_error(AH_ERR_ARG, "ah_fft_real: size %d is not a power of two in [2, 2^%d]", n, dsp.MAX_FFT_LOG2)
	}
	m := int(n)
	work := make([]f64, 2 * m)
	defer delete(work)
	if !dsp.fft_real(m, x[:m], re[:m / 2 + 1], im[:m / 2 + 1], work) {
		return set_error(AH_ERR_ARG, "ah_fft_real: fft_real refused size %d", n)
	}
	return 0
}

@(export)
ah_ifft_real :: proc "c" (n: i64, re: [^]f64, im: [^]f64, x: [^]f64) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	if re == nil || im == nil || x == nil {return set_error(AH_ERR_ARG, "ah_ifft_real: null buffer")}
	if n < 2 || n > 1 << dsp.MAX_FFT_LOG2 || n & (n - 1) != 0 {
		return set_error(AH_ERR_ARG, "ah_ifft_real: size %d is not a power of two in [2, 2^%d]", n, dsp.MAX_FFT_LOG2)
	}
	m := int(n)
	work := make([]f64, 2 * m)
	defer delete(work)
	if !dsp.ifft_real(m, re[:m / 2 + 1], im[:m / 2 + 1], x[:m], work) {
		return set_error(AH_ERR_ARG, "ah_ifft_real: ifft_real refused size %d", n)
	}
	return 0
}

@(export)
ah_window_fill :: proc "c" (kind: i32, param: f64, n: i64, out: [^]f64) -> i32 {
	context = runtime.default_context()
	defer free_all(context.temp_allocator)
	if n < 0 || (n > 0 && out == nil) {return set_error(AH_ERR_ARG, "ah_window_fill: bad buffer (n %d)", n)}
	if kind < 0 || kind > i32(max(dsp.Window)) {
		return set_error(AH_ERR_ARG, "ah_window_fill: unknown window kind %d", kind)
	}
	w := dsp.Window(kind)
	if !dsp.window_param_ok(w, param) {
		return set_error(AH_ERR_ARG, "ah_window_fill: parameter %v out of range", param)
	}
	dsp.window_fill(w, out[:int(n)], param)
	return 0
}
