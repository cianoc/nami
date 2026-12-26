// Two test synthdefs. "failing_check" reports a failed stability check from its
// load below 40 kHz, as compiled code does (Load_Env, synth ABI v6); "steady"
// has no check and loads at every rate. The failing one is first, so a loader
// that gave both the same Load_Env would find the failure in steady's too.
package failing_check

import "engine:abi"

MIN_RATE :: 40000

failing_desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "failing_check",
	state_size  = state_size,
	state_align = 64,
	shared_size = shared_size,
	load        = failing_load,
	prepare     = prepare,
	start       = start,
	process     = process,
	reset       = reset,
}

steady_desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "steady",
	state_size  = state_size,
	state_align = 64,
	shared_size = shared_size,
	load        = steady_load,
	prepare     = prepare,
	start       = start,
	process     = process,
	reset       = reset,
}

descs := [2]^abi.Synth_Desc{&failing_desc, &steady_desc}

@(export)
synth_descriptors :: proc "c" (count: ^int) -> [^]^abi.Synth_Desc {
	count^ = len(descs)
	return raw_data(descs[:])
}

failing_load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {
	if env.sample_rate < MIN_RATE {
		env.failed = true
		env.check_control = "unstable at ~A Hz (needs ~A, ~~)"
		env.num_check_args = 2
		env.check_args[0] = env.sample_rate
		env.check_args[1] = MIN_RATE
	}
}

steady_load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}

state_size :: proc "c" (sample_rate: f64) -> int {return 0}
shared_size :: proc "c" (sample_rate: f64) -> int {return 64} // freed when the check fails
prepare :: proc "c" (state: rawptr, shared: rawptr) {}
start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}
reset :: proc "c" (state: rawptr, shared: rawptr) {}
