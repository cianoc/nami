package main

import "core:fmt"
import "core:math"
import "core:os"
import "core:strconv"
import "core:sync"
import "core:sys/posix"
import "core:thread"
import "core:time"
import "engine:core"
import "engine:driver"
import "engine:fpenv"

// nami-engine: the engine process. A client (the Lisp library through the C
// client library) starts it, reads one line from its stdout, and talks to it
// through the shared region (see core/shm.odin):
//
//   nami-engine [--shm NAME] [--sample-rate 48000] [--block-size 64]
//                  [--outputs 2] [--driver null|miniaudio] [--device NAME]
//                  [--report-latency FRAMES] [--report-period FRAMES|none]
//                  [--array-pool VALUES]
//
// --array-pool sets how many f64 values the array chunk pool holds (default
// core.DEFAULT_ARRAY_VALUES, 262144 = 2 MiB), from 64 to 2^26, rounded up to
// whole chunks of 64. Array parameter values wait there between SET_PARAM and
// the sample they apply at; a SET_PARAM that does not fit is refused.
//
// --device (miniaudio only) picks the playback device by a case-insensitive
// match on its name: a name equal to NAME, else the one name containing it.
// No match, or several, is an error that lists the device names.
//
// --report-latency and --report-period (null driver only, for tests) set the
// device latency D and the callback period HELLO_OK reports, in frames
// (default 0). They change nothing else. --report-period none takes the path
// of a device that reports no period (driver.resolve_callback_period): the
// block size is reported, with a warning on stderr. With miniaudio, HELLO_OK reports the
// device's D and its callback period scaled to the engine rate, and STATUS
// reads the adapter's health counters (one Device_Counters, owned by run, which
// the adapter writes and the Control reads); the null driver's stay zero.
//
// On start it creates the shm object NAME (default /nmi-<pid>; never reuses an
// existing one), binds a Unix datagram socket at /tmp/nmi-<pid>.sock and prints
// exactly one line to stdout, `READY <shm-name> <socket-path>`. All
// diagnostics go to stderr. It serves until QUIT (replies OK, exits 0), until
// stdin closes (the parent died or let go; exits 0) or until SIGTERM/SIGINT
// (exits 128 + signal). In every case it unlinks the shm name and the socket
// file before exiting. Exit status 1 means it did not start (bad flags, name
// exists, ...); nothing is left behind.
//
// Threads (null driver):
// - the main thread is the control thread. It waits in poll() on the wake
//   socket with a 10 ms timeout, drains every pending wake byte, drains the
//   command ring (decode, handle; malformed -> ERROR bad_message with the
//   request id if the header is readable, else 0), then runs control_poll.
//   The null driver has no RT thread: RENDER runs offline_render on this
//   thread, which is then the only rt_tick caller and writes the timing record
//   every block.
// - the stdin watcher blocks in read() on stdin (data is discarded). On EOF or
//   an error it requests a stop and sends a wake byte, so a long RENDER aborts
//   at the next block (ERROR io_error "render aborted") and the poll returns
//   at once. stdin is read only by the watcher; the control thread polls only
//   the socket.
//
// Threads (miniaudio driver): the same, plus the audio device's callback, which
// is the RT thread (driver/miniaudio.odin): it runs rt_tick through the block
// adapter and writes the timing record every block, concurrently with the
// control thread. The Control is created with offline = false (RENDER replies
// ERROR not_offline) and with the device's output latency, which HELLO_OK and
// the shared header report. The device is opened before the Control is
// created, started just before READY, and on every exit path stopped before
// the Control is destroyed and closed before the shared region is unlinked.
//
// Wake-up: the client sends one byte (any value) to the socket after each ring
// write. Wake bytes carry no meaning; the command ring is the only data path.
//
// Replies go into the reply ring. If it is full the control thread sleeps 1 ms
// and retries until the client drains it; a reply is dropped (with a message on
// stderr) only once a stop has been requested, when nobody will read it.

DEFAULT_SAMPLE_RATE :: 48000
DEFAULT_BLOCK_SIZE :: 64
DEFAULT_OUTPUTS :: 2
MAX_BLOCK_SIZE :: 1 << 16
MAX_OUTPUTS :: 1024
MAX_ARRAY_POOL :: 1 << 26 // values: 512 MiB
POLL_TIMEOUT_MS :: 10

Options :: struct {
	shm_name:    string, // "" = /nmi-<pid>
	sample_rate: f64,
	block_size:  int,
	outputs:     int,
	driver:      string,
	device:      string, // "" = the default playback device
	report_latency: int, // null driver: the D HELLO_OK reports
	report_period:  int, // null driver: the callback period HELLO_OK reports
	report_no_period: bool, // null driver: --report-period none
	report_given:   bool, // either was given
	array_values:   int, // --array-pool; 0 = core.DEFAULT_ARRAY_VALUES
}

Server :: struct {
	control:   core.Control,
	cmd:       ^core.Ring, // client -> engine
	reply:     ^core.Ring, // engine -> client
	sock:      posix.FD,
	sock_path: string,
	reply_buf: []u8,
}

// For the signal handler only.
g_server: ^Server
g_signal: i32 // atomic; the signal that asked us to stop, or 0

USAGE :: "usage: nami-engine [--shm NAME] [--sample-rate 48000] [--block-size 64] [--outputs 2] [--driver null|miniaudio] [--device NAME] [--report-latency FRAMES] [--report-period FRAMES|none] [--array-pool VALUES]\n"

eprintf :: proc(format: string, args: ..any) {
	fmt.eprintf("nami-engine: ")
	fmt.eprintf(format, ..args)
	fmt.eprintln()
}

// Prints a diagnostic and returns ok = false on any bad flag.
parse_options :: proc(args: []string) -> (o: Options, ok: bool) {
	o = {sample_rate = DEFAULT_SAMPLE_RATE, block_size = DEFAULT_BLOCK_SIZE, outputs = DEFAULT_OUTPUTS, driver = "null"}
	for i := 0; i < len(args); i += 1 {
		flag := args[i]
		switch flag {
		case "--shm", "--sample-rate", "--block-size", "--outputs", "--driver", "--device", "--report-latency", "--report-period", "--array-pool":
		case:
			eprintf("unknown argument %q", flag)
			fmt.eprint(USAGE)
			return
		}
		if i + 1 >= len(args) {
			eprintf("%s needs a value", flag)
			fmt.eprint(USAGE)
			return
		}
		i += 1
		v := args[i]
		switch flag {
		case "--shm":
			if vok, reason := core.shm_name_valid(v); !vok {
				eprintf("bad --shm name %q: %s", v, reason)
				return
			}
			o.shm_name = v
		case "--sample-rate":
			sr, pok := strconv.parse_f64(v)
			if !pok || !(sr > 0) || math.is_inf(sr) {
				eprintf("bad --sample-rate %q: must be a number > 0", v)
				return
			}
			o.sample_rate = sr
		case "--block-size":
			bs, pok := strconv.parse_int(v, 10)
			if !pok || bs < 1 || bs > MAX_BLOCK_SIZE || bs & (bs - 1) != 0 {
				eprintf("bad --block-size %q: must be a power of two from 1 to %d", v, MAX_BLOCK_SIZE)
				return
			}
			o.block_size = bs
		case "--outputs":
			n, pok := strconv.parse_int(v, 10)
			if !pok || n < 1 || n > MAX_OUTPUTS {
				eprintf("bad --outputs %q: must be from 1 to %d", v, MAX_OUTPUTS)
				return
			}
			o.outputs = n
		case "--array-pool":
			n, pok := strconv.parse_int(v, 10)
			if !pok || n < core.ARRAY_CHUNK_VALUES || n > MAX_ARRAY_POOL {
				eprintf("bad --array-pool %q: must be a whole number of values from %d to %d", v, core.ARRAY_CHUNK_VALUES, MAX_ARRAY_POOL)
				return
			}
			o.array_values = n
		case "--driver":
			switch v {
			case "null":
			case "miniaudio":
			case:
				eprintf("unknown --driver %q (null or miniaudio)", v)
				return
			}
			o.driver = v
		case "--device":
			if v == "" {
				eprintf("--device needs a non-empty name")
				return
			}
			o.device = v
		case "--report-latency", "--report-period":
			o.report_given = true
			if flag == "--report-period" && v == "none" {
				o.report_no_period = true
			} else {
				n, pok := strconv.parse_int(v, 10)
				if !pok || n < 0 || n > int(max(u32)) {
					eprintf("bad %s %q: must be a whole number of frames from 0 to %d%s", flag, v, max(u32), ", or none" if flag == "--report-period" else "")
					return
				}
				if flag == "--report-latency" {
					o.report_latency = n
				} else {
					o.report_period = n
					o.report_no_period = false // the last --report-period wins
				}
			}
		}
	}
	if o.report_given && o.driver != "null" {
		eprintf("--report-latency and --report-period are for the null driver only")
		return
	}
	if o.device != "" && o.driver != "miniaudio" {
		eprintf("--device needs --driver miniaudio")
		return
	}
	return o, true
}

main :: proc() {
	os.exit(run())
}

run :: proc() -> int {
	// Flush-to-zero is per thread. This one runs the control loop and the
	// offline render (the null driver's rt_tick); the miniaudio callback
	// enables it itself.
	fpenv.enable_ftz()

	opts, ok := parse_options(os.args[1:])
	if !ok {return 1}

	pid := int(posix.getpid())
	name := opts.shm_name if opts.shm_name != "" else fmt.aprintf("/nmi-%d", pid)
	sock_path := fmt.aprintf("/tmp/nmi-%d.sock", pid)

	// 1. Shared region. Created exclusively: an existing name is an error.
	layout := core.shm_layout()
	base, err := core.shm_create_errno(name, layout.total_size)
	if err == .EEXIST {
		eprintf("shared memory %s already exists (another engine, or a stale one: unlink it or pass another --shm)", name)
		return 1
	} else if err != .NONE {
		eprintf("cannot create shared memory %s: %s", name, posix.strerror(err))
		return 1
	}
	defer {
		core.shm_detach(base, layout.total_size)
		core.shm_remove(name)
	}

	// The device first: its buffer sets the output latency the Control needs.
	// Defers run in reverse order, so it is closed before the region goes.
	// device_counters outlives both the device (closed by a defer below) and
	// the Control: it is a local of this proc.
	output_latency: i64 = 0
	device_latency, callback_period := opts.report_latency, opts.report_period
	device_counters: core.Device_Counters
	if opts.report_no_period {
		callback_period, _ = driver.resolve_callback_period(0, opts.block_size) // warns
	}
	ma_driver: ^driver.Miniaudio_Driver
	if opts.driver == "miniaudio" {
		ma_driver = new(driver.Miniaudio_Driver)
		if !driver.miniaudio_open(ma_driver, opts.sample_rate, opts.block_size, opts.outputs, opts.device, &device_counters) {
			free(ma_driver)
			return 1
		}
		output_latency = ma_driver.output_latency
		device_latency = ma_driver.adapter.device_latency_frames
		callback_period = ma_driver.adapter.period_frames
	}
	defer if ma_driver != nil {
		driver.miniaudio_close(ma_driver)
		free(ma_driver)
	}

	s := new(Server)
	s.sock_path = sock_path
	s.reply_buf = make([]u8, 128 * 1024) // the longest reply: ERROR with a 65535-byte message
	core.control_init(&s.control, {
		engine = {sample_rate = opts.sample_rate, block_size = opts.block_size, num_outputs = opts.outputs, output_latency = output_latency, array_values = opts.array_values},
		offline = opts.driver == "null", // only the null driver renders offline
		device_latency = device_latency,
		callback_period = callback_period,
		device_counters = &device_counters,
	}, reply_sink, s)
	defer core.control_destroy(&s.control)

	// Rings and timing first, header (magic) last.
	core.shm_region_init(base, layout, opts.sample_rate, u32(opts.block_size), u32(opts.outputs), output_latency)
	cmd, reply, timing, pok := core.shm_region_parts(base, layout.total_size)
	assert(pok)
	s.cmd, s.reply = cmd, reply
	s.control.timing = timing

	// 2. Wake socket.
	s.sock = bind_wake_socket(sock_path)
	if s.sock < 0 {return 1}
	defer {
		posix.close(s.sock)
		remove_path(sock_path)
	}

	// 3. Signals: SIGTERM/SIGINT request a stop; SIGPIPE (stdout gone) is ignored.
	g_server = s
	install_signal_handlers()

	// 4. The RT thread (miniaudio): starts rendering into the timing record now.
	// Stopped first on the way out (this defer runs before control_destroy).
	if ma_driver != nil {
		if !driver.miniaudio_start(ma_driver, &s.control) {return 1}
	}
	defer if ma_driver != nil {driver.miniaudio_stop(ma_driver)}

	// 5. READY (unbuffered write: exactly one line, then nothing on stdout).
	if _, werr := os.write_string(os.stdout, fmt.tprintf("READY %s %s\n", name, sock_path)); werr != nil {
		eprintf("cannot write READY to stdout: %v", werr)
		return 1
	}

	// 6. stdin watcher (never joined: it may be blocked in read() at exit).
	thread.create_and_start_with_poly_data(s, stdin_watcher, self_cleanup = true)

	serve(s)

	if sig := sync.atomic_load(&g_signal); sig != 0 {return 128 + int(sig)}
	return 0
}

serve :: proc(s: ^Server) {
	c := &s.control
	msg := make([]u8, core.SHM_RING_BYTES / 2) // ring_write refuses anything longer
	defer delete(msg)
	for !c.quit && !core.control_stop_requested(c) {
		pfd := posix.pollfd{fd = s.sock, events = {.IN}}
		posix.poll(&pfd, 1, POLL_TIMEOUT_MS) // EINTR (a signal) just ends the wait
		drain_wakes(s)
		serve_commands(s, msg)
		core.control_poll(c)
		free_all(context.temp_allocator)
	}
}

// Every wake byte pending on the (non-blocking) socket.
drain_wakes :: proc(s: ^Server) {
	buf: [64]u8
	for posix.recv(s.sock, &buf, len(buf), {}) > 0 {}
}

serve_commands :: proc(s: ^Server, msg: []u8) {
	c := &s.control
	for !c.quit && !core.control_stop_requested(c) {
		n, ok := core.ring_read(s.cmd, msg)
		if !ok {
			// n > len(msg) cannot happen (ring_write refuses records over capacity/2);
			// such a message could never be read, so the ring is stuck for good.
			if n > 0 {
				eprintf("command of %d bytes exceeds the ring limit; stopping", n)
				core.control_request_stop(c)
			}
			return
		}
		rid, command, dok := core.decode_command(msg[:n])
		if !dok {
			rid, _ = core.command_request_id(msg[:n]) // 0 when even the header is unreadable
			reply_sink(c, rid, core.Reply_Error{kind = .bad_message, message = "malformed message"})
			continue
		}
		core.control_handle_command(c, rid, command)
	}
}

reply_sink :: proc(c: ^core.Control, request_id: u64, r: core.Reply) {
	s := (^Server)(c.user)
	n := core.encode_reply(s.reply_buf, request_id, r)
	if n == 0 {
		// Only an ERROR whose message exceeds the protocol's u16 string length gets here.
		if e, is_err := r.(core.Reply_Error); is_err {
			e.message = e.message[:min(len(e.message), 1024)]
			n = core.encode_reply(s.reply_buf, request_id, e)
		}
		if n == 0 {
			eprintf("cannot encode the reply to request %d; dropped", request_id)
			return
		}
	}
	for !core.ring_write(s.reply, s.reply_buf[:n]) {
		if core.control_stop_requested(c) {
			eprintf("reply ring full while stopping; reply to request %d dropped", request_id)
			return
		}
		time.sleep(time.Millisecond)
	}
}

// Returns the bound, non-blocking socket, or -1 (diagnostic printed).
bind_wake_socket :: proc(path: string) -> posix.FD {
	addr: posix.sockaddr_un
	if len(path) >= len(addr.sun_path) {
		eprintf("socket path %s is too long", path)
		return -1
	}
	addr.sun_family = .UNIX
	copy(addr.sun_path[:], path)
	fd := posix.socket(.UNIX, .DGRAM)
	if fd < 0 {
		eprintf("cannot create socket: %s", posix.strerror())
		return -1
	}
	// The path carries our own pid, so an existing file is a stale leftover.
	remove_path(path)
	if posix.bind(fd, (^posix.sockaddr)(&addr), posix.socklen_t(size_of(addr))) != .OK {
		eprintf("cannot bind %s: %s", path, posix.strerror())
		posix.close(fd)
		return -1
	}
	flags := posix.fcntl(fd, .GETFL)
	if flags < 0 || posix.fcntl(fd, .SETFL, flags | posix.O_NONBLOCK) < 0 {
		eprintf("cannot make %s non-blocking: %s", path, posix.strerror())
		posix.close(fd)
		remove_path(path)
		return -1
	}
	return fd
}

remove_path :: proc(path: string) {
	posix.unlink(fmt.ctprintf("%s", path))
}

// Sends one wake byte to the socket at `path` (best effort, never blocks).
send_wake :: proc(path: string) {
	addr: posix.sockaddr_un
	addr.sun_family = .UNIX
	copy(addr.sun_path[:len(addr.sun_path) - 1], path)
	fd := posix.socket(.UNIX, .DGRAM)
	if fd < 0 {return}
	defer posix.close(fd)
	b := [1]u8{1}
	posix.sendto(fd, &b, 1, {}, (^posix.sockaddr)(&addr), posix.socklen_t(size_of(addr)))
}

stdin_watcher :: proc(s: ^Server) {
	buf: [256]u8
	for {
		n := posix.read(posix.STDIN_FILENO, &buf[0], len(buf))
		if n > 0 {continue} // input is ignored
		if n < 0 && posix.errno() == .EINTR {continue}
		break // EOF, or stdin unusable
	}
	core.control_request_stop(&s.control)
	send_wake(s.sock_path)
}

signal_handler :: proc "c" (sig: posix.Signal) {
	sync.atomic_store(&g_signal, i32(sig))
	if g_server != nil {core.control_request_stop(&g_server.control)}
}

install_signal_handlers :: proc() {
	act: posix.sigaction_t
	act.sa_handler = signal_handler
	posix.sigemptyset(&act.sa_mask)
	posix.sigaction(.SIGTERM, &act, nil)
	posix.sigaction(.SIGINT, &act, nil)
	posix.signal(.SIGPIPE, auto_cast posix.SIG_IGN)
}
