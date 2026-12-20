package tests

import "core:fmt"
import "core:os"
import "core:strings"
import "core:sys/posix"
import "core:testing"
import "core:time"
import "engine:core"

// Smoke tests of build/nami-engine (run `make engine` first; `make test-odin` does).
// Each test uses its own shm name with this process's pid, so parallel test
// runs and concurrent test procs never collide.

ENGINE_PATH :: "build/nami-engine"

Engine_Proc :: struct {
	p:        os.Process,
	stdin_w:  ^os.File,
	stdout_r: ^os.File,
	stderr_r: ^os.File,
}

engine_start :: proc(t: ^testing.T, args: ..string) -> (e: Engine_Proc, ok: bool) {
	in_r, in_w, err1 := os.pipe()
	out_r, out_w, err2 := os.pipe()
	errr, errw, err3 := os.pipe()
	if !testing.expect(t, err1 == nil && err2 == nil && err3 == nil, "pipe failed") {return}
	cmd := make([dynamic]string, context.temp_allocator)
	append(&cmd, ENGINE_PATH)
	append(&cmd, ..args)
	p, perr := os.process_start({command = cmd[:], stdin = in_r, stdout = out_w, stderr = errw})
	os.close(in_r)
	os.close(out_w)
	os.close(errw)
	if !testing.expectf(t, perr == nil, "cannot start %s: %v (run `make engine`)", ENGINE_PATH, perr) {
		os.close(in_w)
		os.close(out_r)
		os.close(errr)
		return
	}
	return {p = p, stdin_w = in_w, stdout_r = out_r, stderr_r = errr}, true
}

// Reads a whole stream until EOF (the child closed it or exited).
read_all :: proc(f: ^os.File) -> string {
	b := strings.builder_make(context.temp_allocator)
	buf: [512]u8
	for {
		n, err := os.read(f, buf[:])
		if n <= 0 || err != nil {break}
		strings.write_bytes(&b, buf[:n])
	}
	return strings.to_string(b)
}

// Reads stdout up to the first newline (or EOF).
read_line :: proc(f: ^os.File) -> string {
	b := strings.builder_make(context.temp_allocator)
	c: [1]u8
	for {
		n, err := os.read(f, c[:])
		if n <= 0 || err != nil || c[0] == '\n' {break}
		strings.write_byte(&b, c[0])
	}
	return strings.to_string(b)
}

engine_finish :: proc(t: ^testing.T, e: ^Engine_Proc, want_code: int, loc := #caller_location) -> (stderr_text: string) {
	if e.stdin_w != nil {os.close(e.stdin_w)}
	state, err := os.process_wait(e.p, 2 * time.Second)
	if err != nil {
		testing.expectf(t, false, "engine did not exit within 2 s (%v); killing it", err, loc = loc)
		_ = os.process_kill(e.p)
		_, _ = os.process_wait(e.p)
	} else {
		testing.expectf(t, state.exited && state.exit_code == want_code, "engine exit: %v, want code %d", state, want_code, loc = loc)
	}
	stderr_text = read_all(e.stderr_r)
	os.close(e.stdout_r)
	os.close(e.stderr_r)
	return
}

@(private = "file")
wake :: proc(sock_path: string) {
	fd := posix.socket(.UNIX, .DGRAM)
	if fd < 0 {return}
	defer posix.close(fd)
	addr: posix.sockaddr_un
	addr.sun_family = .UNIX
	copy(addr.sun_path[:len(addr.sun_path) - 1], sock_path)
	b := [1]u8{1}
	posix.sendto(fd, &b, 1, {}, (^posix.sockaddr)(&addr), posix.socklen_t(size_of(addr)))
}

// Sends one raw message and waits (up to 1 s) for one reply.
@(private = "file")
roundtrip :: proc(cmd, reply: ^core.Ring, sock_path: string, msg: []u8) -> (request_id: u64, r: core.Reply, ok: bool) {
	if !core.ring_write(cmd, msg) {return}
	wake(sock_path)
	buf := make([]u8, 1024, context.temp_allocator) // decoded replies borrow it
	deadline := time.tick_now()
	for time.tick_since(deadline) < time.Second {
		n, rok := core.ring_read(reply, buf)
		if rok {
			rid, rep, dok := core.decode_reply(buf[:n])
			if !dok {return}
			return rid, rep, true
		}
		time.sleep(time.Millisecond)
	}
	return
}

@(test)
test_engine_exe_smoke :: proc(t: ^testing.T) {
	name := fmt.tprintf("/nmi-xs%d", posix.getpid())
	core.shm_remove(name) // a leftover from a crashed earlier run
	e, ok := engine_start(t, "--shm", name, "--driver", "null", "--sample-rate", "44100", "--block-size", "128", "--outputs", "3")
	if !ok {return}
	sock := fmt.tprintf("/tmp/nmi-%d.sock", e.p.pid)
	defer {
		// Never leave names behind, whatever failed above.
		core.shm_remove(name)
		os.remove(sock)
	}

	line := read_line(e.stdout_r)
	testing.expect_value(t, line, fmt.tprintf("READY %s %s", name, sock))
	testing.expect(t, os.exists(sock), "socket file missing")

	base, size, aok := core.shm_attach(name)
	if testing.expect(t, aok, "cannot attach the engine's shm") {
		h := (^core.Shm_Header)(base)
		testing.expect_value(t, h.magic, core.SHM_MAGIC)
		testing.expect_value(t, h.protocol_version, u32(core.PROTOCOL_VERSION))
		testing.expect_value(t, h.sample_rate, 44100)
		testing.expect_value(t, h.block_size, 128)
		testing.expect_value(t, h.num_outputs, 3)
		testing.expect_value(t, h.output_latency, 0)
		l := core.shm_layout()
		testing.expect_value(t, h.cmd_ring_offset, u64(l.cmd_ring_offset))
		testing.expect_value(t, h.reply_ring_offset, u64(l.reply_ring_offset))
		testing.expect_value(t, h.timing_offset, u64(l.timing_offset))
		testing.expect(t, size >= l.total_size)

		cmd, reply, _, pok := core.shm_region_parts(base, size)
		if testing.expect(t, pok) {
			buf: [64]u8
			n := core.encode_command(buf[:], 42, core.Cmd_Hello{protocol_version = core.PROTOCOL_VERSION})
			rid, r, rok := roundtrip(cmd, reply, sock, buf[:n])
			if testing.expect(t, rok, "no HELLO reply") {
				testing.expect_value(t, rid, 42)
				testing.expect_value(t, r, core.Reply(core.Reply_Hello_Ok{
					client_id = 1, protocol_version = core.PROTOCOL_VERSION,
					sample_rate = 44100, block_size = 128, num_outputs = 3, output_latency = 0,
				}))
			}
			// Malformed (truncated HELLO): ERROR bad_message with the readable request id.
			n = core.encode_command(buf[:], 43, core.Cmd_Hello{protocol_version = 1})
			buf[0] = u8(n - 1)
			rid, r, rok = roundtrip(cmd, reply, sock, buf[:n - 1])
			if testing.expect(t, rok, "no reply to a malformed message") {
				testing.expect_value(t, rid, 43)
				err, is_err := r.(core.Reply_Error)
				testing.expectf(t, is_err && err.kind == .bad_message, "want ERROR bad_message, got %v", r)
			}
			// Unreadable header: request id 0.
			junk := [3]u8{1, 2, 3}
			rid, r, rok = roundtrip(cmd, reply, sock, junk[:])
			if testing.expect(t, rok, "no reply to junk") {
				testing.expect_value(t, rid, 0)
				_, is_err := r.(core.Reply_Error)
				testing.expect(t, is_err)
			}
		}
		core.shm_detach(base, size)
	}

	engine_finish(t, &e, 0) // closes stdin
	_, _, still := core.shm_attach(name)
	testing.expect(t, !still, "shm name still exists after exit")
	testing.expect(t, !os.exists(sock), "socket file still exists after exit")
}

@(test)
test_engine_exe_quit :: proc(t: ^testing.T) {
	name := fmt.tprintf("/nmi-xq%d", posix.getpid())
	core.shm_remove(name)
	e, ok := engine_start(t, "--shm", name)
	if !ok {return}
	sock := fmt.tprintf("/tmp/nmi-%d.sock", e.p.pid)
	defer {
		core.shm_remove(name)
		os.remove(sock)
	}
	testing.expect(t, strings.has_prefix(read_line(e.stdout_r), "READY "))

	base, size, aok := core.shm_attach(name)
	if testing.expect(t, aok) {
		cmd, reply, _, pok := core.shm_region_parts(base, size)
		if testing.expect(t, pok) {
			buf: [64]u8
			n := core.encode_command(buf[:], 9, core.Cmd_Quit{})
			rid, r, rok := roundtrip(cmd, reply, sock, buf[:n])
			if testing.expect(t, rok, "no QUIT reply") {
				testing.expect_value(t, rid, 9)
				testing.expect_value(t, r, core.Reply(core.Reply_Ok{}))
			}
		}
		core.shm_detach(base, size)
	}
	// Exits on QUIT with stdin still open.
	state, err := os.process_wait(e.p, 2 * time.Second)
	if testing.expectf(t, err == nil, "engine did not exit after QUIT: %v", err) {
		testing.expectf(t, state.exited && state.exit_code == 0, "exit: %v", state)
	} else {
		_ = os.process_kill(e.p)
	}
	os.close(e.stdin_w)
	os.close(e.stdout_r)
	os.close(e.stderr_r)
	_, _, still := core.shm_attach(name)
	testing.expect(t, !still, "shm name still exists after QUIT")
	testing.expect(t, !os.exists(sock), "socket file still exists after QUIT")
}

@(test)
test_engine_exe_refuses_existing_shm :: proc(t: ^testing.T) {
	name := fmt.tprintf("/nmi-xe%d", posix.getpid())
	core.shm_remove(name)
	p, cok := core.shm_create(name, 4096)
	if !testing.expect(t, cok) {return}
	defer core.shm_remove(name)
	defer core.shm_detach(p, 4096)

	e, ok := engine_start(t, "--shm", name)
	if !ok {return}
	out := read_all(e.stdout_r)
	testing.expect_value(t, out, "") // no READY
	msg := engine_finish(t, &e, 1)
	testing.expectf(t, strings.contains(msg, name) && strings.contains(msg, "exists"), "stderr %q", msg)
	_, _, still := core.shm_attach(name)
	testing.expect(t, still, "the engine must not unlink a name it did not create")
}

@(test)
test_engine_exe_bad_flags :: proc(t: ^testing.T) {
	cases := [][]string{
		{"--block-size", "100"},
		{"--sample-rate", "0"},
		{"--outputs", "0"},
		// Accepted as a driver, but refused before any device is opened (tests never open the audio device).
		{"--driver", "miniaudio", "--outputs", "300"},
		{"--driver", "nope"},
		{"--shm", "no-slash"},
		{"--shm", "/12345678901234567890123456789012"},
		{"--bogus"},
		{"--outputs"},
		{"--device", "x"}, // --device needs --driver miniaudio
		{"--driver", "null", "--device", "x"},
		{"--device", "", "--driver", "miniaudio"}, // empty name
		{"--report-latency", "-1"},
		{"--report-period", "x"},
		{"--report-period", "None"}, // only "none", exactly
		{"--report-period", "none", "--driver", "miniaudio"},
		{"--report-latency", "4294967296"}, // over u32
		{"--report-period"},
		// The reported latency and period are null-driver only (refused before any device is opened).
		{"--report-latency", "512", "--driver", "miniaudio"},
		{"--report-period", "256", "--driver", "miniaudio"},
		{"--array-pool", "63"}, // below one chunk
		{"--array-pool", "67108865"}, // over 2^26
		{"--array-pool", "x"},
	}
	for args in cases {
		e, ok := engine_start(t, ..args)
		if !ok {return}
		out := read_all(e.stdout_r)
		testing.expectf(t, out == "", "%v: stdout %q", args, out)
		msg := engine_finish(t, &e, 1)
		testing.expectf(t, len(msg) > 0, "%v: no diagnostic on stderr", args)
		if len(args) > 1 && args[1] == "miniaudio" {
			testing.expectf(t, strings.contains(msg, "at most 254 channels"), "%v: stderr %q", args, msg)
		}
	}
}

// --report-latency and --report-period (null driver) change only what HELLO_OK
// reports; STATUS on the null driver reports zero device counters.
@(test)
test_engine_exe_report_latency_and_status :: proc(t: ^testing.T) {
	name := fmt.tprintf("/nmi-xr%d", posix.getpid())
	core.shm_remove(name)
	e, ok := engine_start(t, "--shm", name, "--report-latency", "512", "--report-period", "256")
	if !ok {return}
	sock := fmt.tprintf("/tmp/nmi-%d.sock", e.p.pid)
	defer {
		core.shm_remove(name)
		os.remove(sock)
	}
	testing.expect(t, strings.has_prefix(read_line(e.stdout_r), "READY "))

	base, size, aok := core.shm_attach(name)
	if testing.expect(t, aok) {
		h := (^core.Shm_Header)(base)
		testing.expect_value(t, h.output_latency, 0) // only what HELLO reports changes
		cmd, reply, _, pok := core.shm_region_parts(base, size)
		if testing.expect(t, pok) {
			buf: [64]u8
			n := core.encode_command(buf[:], 1, core.Cmd_Hello{protocol_version = core.PROTOCOL_VERSION})
			rid, r, rok := roundtrip(cmd, reply, sock, buf[:n])
			if testing.expect(t, rok, "no HELLO reply") {
				testing.expect_value(t, rid, 1)
				testing.expect_value(t, r, core.Reply(core.Reply_Hello_Ok{
					client_id = 1, protocol_version = core.PROTOCOL_VERSION,
					sample_rate = 48000, block_size = 64, num_outputs = 2, output_latency = 0,
					device_latency = 512, callback_period = 256,
				}))
			}
			n = core.encode_command(buf[:], 2, core.Cmd_Status{})
			rid, r, rok = roundtrip(cmd, reply, sock, buf[:n])
			if testing.expect(t, rok, "no STATUS reply") {
				testing.expect_value(t, rid, 2)
				testing.expect_value(t, r, core.Reply(core.Reply_Status_Ok{}))
			}
		}
		core.shm_detach(base, size)
	}
	engine_finish(t, &e, 0)
}

// --report-period none: the null driver takes the shared "no period" path, so
// HELLO_OK reports the block size as the period and stderr warns at boot.
// Without the flag the period is 0 and there is no warning.
@(test)
test_engine_exe_report_period_none :: proc(t: ^testing.T) {
	WARNING :: "reports no callback period"
	for none in ([2]bool{true, false}) {
		name := fmt.tprintf("/nmi-xn%d-%v", posix.getpid(), none)
		core.shm_remove(name)
		e: Engine_Proc
		ok: bool
		if none {
			e, ok = engine_start(t, "--shm", name, "--block-size", "128", "--report-latency", "512", "--report-period", "none")
		} else {
			e, ok = engine_start(t, "--shm", name, "--block-size", "128")
		}
		if !ok {return}
		sock := fmt.tprintf("/tmp/nmi-%d.sock", e.p.pid)
		testing.expect(t, strings.has_prefix(read_line(e.stdout_r), "READY "))
		base, size, aok := core.shm_attach(name)
		if testing.expect(t, aok) {
			cmd, reply, _, pok := core.shm_region_parts(base, size)
			if testing.expect(t, pok) {
				buf: [64]u8
				n := core.encode_command(buf[:], 1, core.Cmd_Hello{protocol_version = core.PROTOCOL_VERSION})
				_, r, rok := roundtrip(cmd, reply, sock, buf[:n])
				hello, is_hello := r.(core.Reply_Hello_Ok)
				if testing.expectf(t, rok && is_hello, "none=%v: want HELLO_OK, got %v", none, r) {
					testing.expect_value(t, hello.callback_period, 128 if none else 0)
					testing.expect_value(t, hello.device_latency, 512 if none else 0)
				}
			}
			core.shm_detach(base, size)
		}
		msg := engine_finish(t, &e, 0)
		core.shm_remove(name)
		os.remove(sock)
		if none {
			testing.expectf(
				t, strings.contains(msg, WARNING) && strings.contains(msg, "block size 128") && strings.contains(msg, "understated"),
				"stderr %q lacks the no-period warning", msg,
			)
		} else {
			testing.expectf(t, !strings.contains(msg, WARNING), "unexpected warning: %q", msg)
		}
	}
}
