// Synthdef ABI v6, shared by the engine and every synthdef library.
// Natural alignment, no #packed. The structs passed one at a time (Synth_Desc,
// Load_Env, Start_Args, Process_Ctx, Engine_Services) start with their size
// and are only ever appended to. The arrays of Param_Desc and Port_Desc have
// no struct_size: their stride is fixed by SYNTH_ABI_VERSION, so changing
// either struct bumps the version, and the loader refuses any other version.
package abi

SYNTH_ABI_VERSION :: 6 // 2: reset takes shared; 3: Param_Desc gains kind and max_length; 4: EVENT_PARAM's payload is count, pad, values; 5: Start_Args gains seed; 6: Synth_Desc gains image_size, Load_Env the failed check

// CPU feature bits for Synth_Desc.cpu_features.
CPU_NEON  :: u64(1) << 0
CPU_SSE42 :: u64(1) << 1
CPU_AVX2  :: u64(1) << 2
CPU_FMA   :: u64(1) << 3

// Port modes. Outputs: sum / replace. Inputs: 0 = normal, 1 = in-feedback.
PORT_SUM     :: 0
PORT_REPLACE :: 1

// Event types. Types >= 0x8000 are for extensions and user-defined ugens.
// EVENT_PARAM: header.port is the parameter index; the payload is a
// Param_Event's count and padding, then `count` f64 values back to back, so
// header.size = 32 + 8 * count. A scalar parameter's event has count 1; an
// array parameter's sets every element at once (0 to its max_length).
EVENT_PARAM :: 1

// The fixed part of an EVENT_PARAM event; its values follow it.
Param_Event :: struct {
	using header: Event_Header,
	count:        u32,
	_:            u32,
}

// The values of the EVENT_PARAM event `e` (count of them).
param_event_values :: #force_inline proc "contextless" (e: ^Param_Event) -> [^]f64 {
	return ([^]f64)(rawptr(uintptr(e) + size_of(Param_Event)))
}

// The most elements an array parameter can hold (Param_Desc.max_length, 1 to
// this). The engine moves array values through a preallocated pool of
// fixed-size chunks; arrays are for parameter-sized data, buffers (plan 3c)
// for anything larger.
MAX_ARRAY_LENGTH :: 1024

// Opaque placeholder; completed in a later plan.
Buffer_Table :: struct {}

// Parameter kinds, Param_Desc.kind. Every value travels as f64: an INT or
// ENUM parameter is converted to an integer inside the synth (truncated
// toward zero, saturated, NaN 0), an ENUM value is its member's index, and a
// BOOL is 1 or 0.
PARAM_F64   :: 0
PARAM_INT   :: 1
PARAM_BOOL  :: 2
PARAM_ENUM  :: 3
PARAM_ARRAY :: 4

// One per parameter, in index order; an array of them has no struct_size,
// so its stride is part of the ABI version. Curve, units and description
// stay in Lisp.
Param_Desc :: struct {
	name:          cstring,
	default_value: f64,
	min, max:      f64, // the range; -inf and +inf when the parameter has none
	kind:          u32, // PARAM_*
	max_length:    int, // PARAM_ARRAY: the most elements it holds; 0 for the other kinds
}

// The most arguments a stability check's message takes.
MAX_CHECK_ARGS :: 8

// What `load` is given, a fresh copy for each synthdef. The fields after
// block_size (v6, plan 3b4) are `load`'s to write: a synthdef whose stability
// check fails sets `failed` and describes the first failure, and the loader
// refuses that synthdef. check_control is the message, static in the library:
// ~A stands for the next of the num_check_args values in check_args, ~~ for a
// tilde.
Load_Env :: struct {
	struct_size:    u32,
	sample_rate:    f64,
	block_size:     int,
	failed:         b32,
	check_control:  cstring,
	num_check_args: int,
	check_args:     [MAX_CHECK_ARGS]f64,
}

// The start arguments: `count` parameters, parameter i being index
// indices[i] with counts[i] values. The values are back to back in `values`
// (an array parameter's elements, a scalar's one value), so parameter i's
// start at the sum of the counts before it. `counts` was appended in plan 3b
// (array parameters): a synthdef reads it only when struct_size covers it,
// and otherwise takes every count as 1. `seed` (v5, plan 3b2) is the node's
// random seed: splitmix64 of the global seed and the node ID, or the seed
// given to the node (docs/spec.md, "Random numbers"); a synthdef reads it
// only when struct_size covers it, and otherwise takes 0.
Start_Args :: struct {
	struct_size: u32,
	count:       int,
	indices:     [^]u16,
	values:      [^]f64,
	counts:      [^]u16,
	seed:        u64,
}

Synth_Desc :: struct {
	struct_size:   u32, // size_of(Synth_Desc) when built; fields are only ever appended
	abi_version:   u32,
	name:          cstring,
	hash:          [32]u8, // content hash from the Lisp compiler
	cpu_features:  u64, // CPU features the code needs; checked before loading
	state_size:    proc "c" (sample_rate: f64) -> int, // bytes per instance at this rate
	state_align:   int, // fixed at build time (power of two); independent of rate
	num_params:    int,
	params:        [^]Param_Desc,
	num_in, num_out: int, // audio channels (each its own buffer)
	num_in_ports, num_out_ports: int,
	in_ports, out_ports: [^]Port_Desc, // how those channels map onto buses
	latency:       int, // samples
	shared_size:   proc "c" (sample_rate: f64) -> int, // read-only data built once per synthdef
	load:          proc "c" (shared: rawptr, env: ^Load_Env), // once per synthdef; reports a failed stability check in env
	prepare:       proc "c" (state: rawptr, shared: rawptr), // per instance, ignores arguments
	start:         proc "c" (state: rawptr, shared: rawptr, args: ^Start_Args), // per instance, uses arguments; bounded
	process:       proc "c" (state: rawptr, shared: rawptr, ctx: ^Process_Ctx),
	reset:         proc "c" (state: rawptr, shared: rawptr), // for pooled reuse: restores the initial state
	image_size:    int, // bytes of the initial state image: the state without its delay lines
}

Port_Desc :: struct { // a run of consecutive channels read from or written to one bus
	channels:  int,
	bus_param: int, // index of the bus parameter that picks the bus, or -1 for a fixed bus
	bus:       int, // the fixed bus (or the parameter's default)
	mode:      u8, // outputs: 0 = sum, 1 = replace; inputs: 0 = normal, 1 = in-feedback
}

Process_Ctx :: struct {
	struct_size: u32, // grows append-only; older synthdefs read only the fields they know
	frames:      int, // frames to process in this call, from start
	start:       int, // first frame to process; > 0 only in a node's first block
	start_frac:  f64, // sub-sample part of the start time (first block only)
	sample_time: i64, // engine sample counter at frame 0 of this block
	inputs:      [^][^]f64,
	outputs:     [^][^]f64, // planar, 64-byte aligned
	events:      [^]u8,
	num_events:  int, // sorted by offset; packed, each starting with an Event_Header whose size gives the next
	buffers:     ^Buffer_Table, // refcounted handles
	services:    ^Engine_Services,
	flags:       u32, // state at block start: gate open, releasing, first block, offline render
}

Event_Header :: struct { // 24 bytes; a typed payload follows
	size:    u16, // whole event in bytes, so readers can skip types they don't know
	type:    u16,
	flags:   u16,
	port:    u16, // channel, parameter slot or port, depending on type
	offset:  i32, // frame within this block
	frac:    f32, // sub-sample part, in [0, 1)
	node_id: u64, // target or source node, 0 if none
}

Engine_Services :: struct {
	struct_size:   u32, // append-only: new functions go at the end
	version:       u32,
	get_extension: proc "c" (id: cstring) -> rawptr, // capability query; nil if absent
}
