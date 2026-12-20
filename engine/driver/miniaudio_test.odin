package driver

import "core:mem"
import "core:testing"
import "engine:core"

// The device data callback, called the way miniaudio calls it (no device is
// opened: only pUserData is read), under allocators that panic on any use. The
// output matches a direct render through rt_tick.
@(test)
test_miniaudio_callback_matches_direct :: proc(t: ^testing.T) {
	TOTAL :: 6000
	BS :: 64
	rc_a, rc_d: Reply_Check
	cd: core.Control
	if !ramp_control(t, &cd, &rc_d, BS) {
		core.control_destroy(&cd)
		return
	}
	defer core.control_destroy(&cd)

	ca: core.Control
	if !ramp_control(t, &ca, &rc_a, BS) {
		core.control_destroy(&ca)
		return
	}
	defer core.control_destroy(&ca)
	d := new(Miniaudio_Driver)
	defer free(d)
	d.control = &ca
	tm: core.Timing
	d.control.timing = &tm
	adapter_init(&d.adapter, 2, BS, 48000)
	defer adapter_destroy(&d.adapter)

	// The device is only storage here: the user data is set through ma_info.c,
	// at the real C offset.
	if !testing.expect(t, ma_check_storage("test"), "the C miniaudio structs must fit the storage") {return}
	dev_storage := new(Ma_Device_Storage)
	defer free(dev_storage)
	dev := ma_device_ptr(dev_storage)
	ma_info_device_set_user_data(dev, d)
	got := make([]f32, TOTAL * 2)
	defer delete(got)
	{
		context.allocator = mem.panic_allocator()
		context.temp_allocator = mem.panic_allocator()
		sizes := [?]int{512, 471, 1, 64, 4096, 0, 333}
		done := 0
		for i := 0; done < TOTAL; i += 1 {
			n := min(sizes[i % len(sizes)], TOTAL - done)
			miniaudio_data_callback(dev, &got[done * 2], nil, u32(n))
			done += n
		}
	}
	want := direct_render(&cd, TOTAL)
	defer delete(want)
	mismatches := 0
	for i in 0 ..< len(want) {
		if got[i] != want[i] {mismatches += 1}
	}
	testing.expect_value(t, mismatches, 0)
	testing.expect_value(t, miniaudio_callbacks(d), 8) // the 0-frame call returns at once
	testing.expect_value(t, miniaudio_largest_callback(d), 4096)
	testing.expect_value(t, adapter_oversized_callbacks(&d.adapter), 0)
	testing.expect_value(t, tm.sample_time + BS, d.control.engine.sample_time)
}
