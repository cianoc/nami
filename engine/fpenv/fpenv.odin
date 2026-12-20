// Flush-to-zero and trap masks for the calling thread (engine/fpenv/fpenv.c):
// arm64 FPCR.FZ, x86-64 MXCSR FTZ and DAZ; the invalid, divide-by-zero and
// overflow trap masks (arm64 FPCR.IOE, DZE, OFE; x86-64 MXCSR.IM, ZM, OM).
// Floating-point mode is per thread, so every engine thread that runs synthdef
// code and every harness call enables it. Harness calls use the _masked
// variants: the caller may be SBCL, which enables those traps. Synthdefs never
// import this package.
package fpenv

foreign import fpenv "../../build/libnami_fpenv.a"

@(default_calling_convention = "c")
foreign fpenv {
	// Enables flush-to-zero and returns the previous mode for `restore`.
	@(link_name = "nami_fp_enable_ftz")
	enable_ftz :: proc() -> u64 ---

	// Clears flush-to-zero and returns the previous mode for `restore`.
	@(link_name = "nami_fp_disable_ftz")
	disable_ftz :: proc() -> u64 ---

	// As `enable_ftz`, and also masks the invalid, divide-by-zero and
	// overflow traps; returns the previous environment for `restore`.
	@(link_name = "nami_fp_enable_ftz_masked")
	enable_ftz_masked :: proc() -> u64 ---

	// As `disable_ftz`, and also masks the invalid, divide-by-zero and
	// overflow traps; returns the previous environment for `restore`.
	@(link_name = "nami_fp_disable_ftz_masked")
	disable_ftz_masked :: proc() -> u64 ---

	// Restores an environment returned by any of the calls here:
	// flush-to-zero and the trap masks both return to what they were.
	@(link_name = "nami_fp_restore")
	restore :: proc(old: u64) ---

	// The calling thread's environment register (arm64 FPCR, x86-64 MXCSR),
	// for tests.
	@(link_name = "nami_fp_read_env")
	read_env :: proc() -> u64 ---

	// For tests: enables (unmasks) the invalid, divide-by-zero and overflow
	// traps, as SBCL does; returns the previous environment for `restore`.
	@(link_name = "nami_fp_unmask_traps")
	unmask_traps :: proc() -> u64 ---

	@(link_name = "nami_fp_traps_masked")
	_traps_masked :: proc() -> i32 ---

	@(link_name = "nami_fp_ftz_enabled")
	_ftz_enabled :: proc() -> i32 ---
}

// Whether the calling thread flushes subnormals to zero.
ftz_enabled :: proc "c" () -> bool {
	return _ftz_enabled() != 0
}

// Whether the invalid, divide-by-zero and overflow traps are all masked on the
// calling thread.
traps_masked :: proc "c" () -> bool {
	return _traps_masked() != 0
}
