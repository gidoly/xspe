/* wlraw.c - the Wayland wire protocol spoken by us, for the wayland_raw and wayland_raw_iouring window back ends
 * (winwlraw.c includes it): no libwayland-client.
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 * With CTIL_WINDOW_WAYLAND_RAW_IOURING (XSPE_WINDOW_HOST=wayland_raw_iouring, Linux): every socket operation, wait,
 * and optional syncobj release eventfd read runs through an io_uring owned by the connection (../unix/uring.h, raw
 * io_uring_setup / io_uring_enter system calls, no liburing): IORING_OP_CONNECT for connecting by path,
 * IORING_OP_SENDMSG (with SCM_RIGHTS) for flushes, an armed asynchronous IORING_OP_RECVMSG (with MSG_CMSG_CLOEXEC
 * and SCM_RIGHTS) into WL.in for zero-syscall idle pumps, IORING_OP_TIMEOUT / IORING_OP_TIMEOUT_REMOVE for waits,
 * and IORING_OP_READ on the DRM syncobj release eventfd (eliminating epoll_create1). The native fd is WL.ring.fd,
 * which becomes POLLIN-readable whenever a socket or eventfd completion arrives. A kernel that refuses
 * io_uring_setup is said once and refused; a run never falls back to another back end.
 *
 * [WAYLAND] "Wire Format": a message is the object's id (32 bits), then the size of the message in bytes (the high
 * 16 bits, header included) and the opcode (the low 16 bits), then its arguments, each a multiple of 32 bits in the
 * host's byte order: int, uint, fixed (24.8), object and new_id 32 bits; a string its length with the 0 (32 bits)
 * and its bytes padded to 32 bits; an array its length and its bytes padded. An fd goes out of band, in the
 * SCM_RIGHTS of the sendmsg that carries the message's bytes. Object 1 is the wl_display; the client's new ids
 * count up from 2 [WAYLAND, "Object IDs": the server reuses a client id only after delete_id; a new one is
 * the next]: wl_next_id gives them in order, never again.
 *
 * The connection [WAYLAND, "Wire Format", and libwayland's wl_display_connect, whose environment every client
 * follows]: WAYLAND_SOCKET, an fd already connected (it is unset once taken, as libwayland does, so a child does
 * not take it), else the socket WAYLAND_DISPLAY (an absolute path, or a name in XDG_RUNTIME_DIR; "wayland-0" when
 * unset).
 *
 * The output: one buffer, the requests' words appended (wl_req), with the fds to send beside; wl_flush sends them
 * (a blocking send: the messages are short and the socket's buffer large). The input: wl_read reads what the
 * socket has, never waiting, and hands each whole message to wl_on_event (the back end's). The fds that come are
 * queued in the order they came: the handler of an event with an fd argument takes it (wl_take_fd), so each such
 * event of an object the back end binds must take its fd (a format table, a lease's DRM fd, a keymap).
 *
 * The opcodes this file and winwlraw.c use are the WL_* below, each its request's or event's position in its
 * interface in the protocol's XML ([WAYLAND] wayland.xml, [XDGSHELL], [PRESTIME], [VIEWPORTER], [LINUXDMABUF],
 * [TEARING], [WLFIFO], [COMMITTIMING], [WLSYNCOBJ], [DRMLEASE]); the test
 * window_wayland_proto checks each against the XML files of the system.
 */
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
#include "../unix/uring.h"
#endif

/* ---- the opcodes: requests (the client's) ---- */
#define WL_DISPLAY_SYNC 0
#define WL_DISPLAY_GET_REGISTRY 1
#define WL_REGISTRY_BIND 0
#define WL_COMPOSITOR_CREATE_SURFACE 0
#define WL_SHM_CREATE_POOL 0
#define WL_SHM_POOL_CREATE_BUFFER 0
#define WL_SHM_POOL_DESTROY 1
#define WL_BUFFER_DESTROY 0
#define WL_SURFACE_DESTROY 0
#define WL_SURFACE_ATTACH 1
#define WL_SURFACE_DAMAGE 2
#define WL_SURFACE_COMMIT 6
#define WL_SURFACE_DAMAGE_BUFFER 9
#define WL_SEAT_GET_POINTER 0
#define WL_SEAT_GET_KEYBOARD 1
#define WL_SEAT_RELEASE 3
#define WL_KEYBOARD_RELEASE 0
#define WL_POINTER_SET_CURSOR 0
#define WL_POINTER_RELEASE 1
#define XDG_WM_BASE_PONG 3
#define XDG_WM_BASE_GET_XDG_SURFACE 2
#define XDG_SURFACE_DESTROY 0
#define XDG_SURFACE_GET_TOPLEVEL 1
#define XDG_SURFACE_ACK_CONFIGURE 4
#define XDG_TOPLEVEL_DESTROY 0
#define XDG_TOPLEVEL_SET_TITLE 2
#define XDG_TOPLEVEL_SET_APP_ID 3
#define XDG_TOPLEVEL_SET_FULLSCREEN 11
#define XDG_TOPLEVEL_UNSET_FULLSCREEN 12
#define WP_PRESENTATION_FEEDBACK 1
#define WP_VIEWPORTER_GET_VIEWPORT 1
#define WP_VIEWPORT_DESTROY 0
#define WP_VIEWPORT_SET_DESTINATION 2
#define ZWP_LINUX_DMABUF_V1_CREATE_PARAMS 1
#define ZWP_LINUX_DMABUF_V1_GET_DEFAULT_FEEDBACK 2
#define ZWP_LINUX_DMABUF_V1_GET_SURFACE_FEEDBACK 3
#define ZWP_LINUX_BUFFER_PARAMS_V1_DESTROY 0
#define ZWP_LINUX_BUFFER_PARAMS_V1_ADD 1
#define ZWP_LINUX_BUFFER_PARAMS_V1_CREATE 2
#define ZWP_LINUX_BUFFER_PARAMS_V1_CREATE_IMMED 3
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_DESTROY 0
#define WP_TEARING_CONTROL_MANAGER_V1_GET_TEARING_CONTROL 1
#define WP_TEARING_CONTROL_V1_SET_PRESENTATION_HINT 0
#define WP_TEARING_CONTROL_V1_DESTROY 1
#define WP_FIFO_MANAGER_V1_GET_FIFO 1
#define WP_FIFO_V1_SET_BARRIER 0
#define WP_FIFO_V1_WAIT_BARRIER 1
#define WP_FIFO_V1_DESTROY 2
#define WP_COMMIT_TIMING_MANAGER_V1_GET_TIMER 1
#define WP_COMMIT_TIMER_V1_SET_TIMESTAMP 0
#define WP_COMMIT_TIMER_V1_DESTROY 1
#define WP_LINUX_DRM_SYNCOBJ_MANAGER_V1_GET_SURFACE 1
#define WP_LINUX_DRM_SYNCOBJ_MANAGER_V1_IMPORT_TIMELINE 2
#define WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_DESTROY 0
#define WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_SET_ACQUIRE_POINT 1
#define WP_LINUX_DRM_SYNCOBJ_SURFACE_V1_SET_RELEASE_POINT 2
#define WP_LINUX_DRM_SYNCOBJ_TIMELINE_V1_DESTROY 0
#define WP_DRM_LEASE_DEVICE_V1_CREATE_LEASE_REQUEST 0
#define WP_DRM_LEASE_DEVICE_V1_RELEASE 1
#define WP_DRM_LEASE_CONNECTOR_V1_DESTROY 0
#define WP_DRM_LEASE_REQUEST_V1_REQUEST_CONNECTOR 0
#define WP_DRM_LEASE_REQUEST_V1_SUBMIT 1
#define WP_DRM_LEASE_V1_DESTROY 0
/* ---- the opcodes: events (the server's) ---- */
#define WL_DISPLAY_ERROR 0
#define WL_DISPLAY_DELETE_ID 1
#define WL_REGISTRY_GLOBAL 0
#define WL_CALLBACK_DONE 0
#define WL_BUFFER_RELEASE 0
#define WL_OUTPUT_MODE 1
#define WL_OUTPUT_SCALE 3
#define WL_SEAT_CAPABILITIES 0
#define WL_SEAT_NAME 1
#define WL_KEYBOARD_KEYMAP 0
#define WL_KEYBOARD_ENTER 1
#define WL_KEYBOARD_LEAVE 2
#define WL_KEYBOARD_KEY 3
#define WL_KEYBOARD_MODIFIERS 4
#define WL_KEYBOARD_REPEAT_INFO 5
#define WL_POINTER_ENTER 0
#define WL_POINTER_LEAVE 1
#define WL_POINTER_MOTION 2
#define WL_POINTER_BUTTON 3
#define WL_POINTER_AXIS 4
#define WL_POINTER_FRAME 5
#define XDG_WM_BASE_PING 0
#define XDG_SURFACE_CONFIGURE 0
#define XDG_TOPLEVEL_CONFIGURE 0
#define XDG_TOPLEVEL_CLOSE 1
#define WP_PRESENTATION_CLOCK_ID 0
#define WP_PRESENTATION_FEEDBACK_PRESENTED 1
#define WP_PRESENTATION_FEEDBACK_DISCARDED 2
#define ZWP_LINUX_BUFFER_PARAMS_V1_CREATED 0
#define ZWP_LINUX_BUFFER_PARAMS_V1_FAILED 1
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_DONE 0
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_FORMAT_TABLE 1
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_MAIN_DEVICE 2
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_DONE 3
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_TARGET_DEVICE 4
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FORMATS 5
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FLAGS 6
#define WP_DRM_LEASE_DEVICE_V1_DRM_FD 0
#define WP_DRM_LEASE_DEVICE_V1_CONNECTOR 1
#define WP_DRM_LEASE_DEVICE_V1_DONE 2
#define WP_DRM_LEASE_DEVICE_V1_RELEASED 3
#define WP_DRM_LEASE_CONNECTOR_V1_NAME 0
#define WP_DRM_LEASE_CONNECTOR_V1_DESCRIPTION 1
#define WP_DRM_LEASE_CONNECTOR_V1_CONNECTOR_ID 2
#define WP_DRM_LEASE_CONNECTOR_V1_DONE 3
#define WP_DRM_LEASE_CONNECTOR_V1_WITHDRAWN 4
#define WP_DRM_LEASE_V1_LEASE_FD 0
#define WP_DRM_LEASE_V1_FINISHED 1
/* ---- the enumerations used ---- */
#define WL_SHM_FORMAT_XRGB8888 1          /* wl_shm.format: B G R X in memory on a little-endian host */
#define WL_OUTPUT_MODE_CURRENT 0x1        /* wl_output.mode's flags */
#define WL_SEAT_CAPABILITY_POINTER 1      /* wl_seat.capability */
#define WL_SEAT_CAPABILITY_KEYBOARD 2
#define WL_KEYBOARD_KEY_STATE_RELEASED 0  /* wl_keyboard.key_state */
#define WL_KEYBOARD_KEY_STATE_PRESSED 1
#define WL_KEYBOARD_KEY_STATE_REPEATED 2
#define WL_POINTER_BUTTON_STATE_RELEASED 0 /* wl_pointer.button_state */
#define WL_POINTER_BUTTON_STATE_PRESSED 1
#define XDG_TOPLEVEL_STATE_FULLSCREEN 2   /* xdg_toplevel.state */
#define XDG_TOPLEVEL_STATE_ACTIVATED 4
#define ZWP_LINUX_DMABUF_FEEDBACK_V1_TRANCHE_FLAGS_SCANOUT 1
#define WP_TEARING_CONTROL_V1_PRESENTATION_HINT_VSYNC 0
#define WP_TEARING_CONTROL_V1_PRESENTATION_HINT_ASYNC 1

enum { WL_OUT = 65536, WL_IN = 65536, WL_FDS = 28 };

#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
enum { WL_URING_SQ = 32 };
enum {
	WL_UD_MASK    = 0xFu,
	WL_UD_SEND    = 1u,
	WL_UD_RECV    = 2u,
	WL_UD_TIMEOUT = 3u,
	WL_UD_EVFD    = 4u,
	WL_UD_SETUP   = 5u,
	WL_UD_CANCEL  = 6u
};
enum { WL_REAP_RECV = 1, WL_REAP_SEND = 2, WL_REAP_EVFD = 4 };
#endif

struct wl_conn {
	int fd, lost;
	uint32_t next_id;
	uint32_t out_n;                      /* bytes queued */
	uint32_t in_n;                       /* bytes read and not handed out */
	int nfds;                            /* fds to send with the next flush */
	int fds[WL_FDS];
	int nin;                             /* fds received and not yet taken */
	int in_fds[WL_FDS];
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
	struct uring ring;
	int ring_open, ring_refused;
	uint32_t out_sent, in_at;
	int dispatching;
	uint8_t send_inflight, recv_inflight, ev_inflight;
	int tx_nfds;
	int tx_fds[WL_FDS];                  /* fds held alive while an IORING_OP_SENDMSG is in flight */
	struct iovec tx_iov, rx_iov;
	struct msghdr tx_msg, rx_msg;
	union { char b[CMSG_SPACE(sizeof(int) * WL_FDS)]; uint64_t align; } tx_cmsg, rx_cmsg;
	struct __kernel_timespec wait_ts;
	uint64_t tmo_seq, wait_tmo_active;
	int wait_timed_out;
	int ev_fd;                           /* optional syncobj release eventfd watched via IORING_OP_READ */
	uint64_t ev_val;
	int ev_fired;
#endif
	uint8_t out[WL_OUT];
	uint8_t in[WL_IN];
};
static struct wl_conn WL = { .fd = -1 };

/* the back end's: a whole message of object ID, OPCODE, its arguments' words P (LEN bytes) */
static void wl_on_event(uint32_t id, uint32_t opcode, const uint32_t *p, uint32_t len);

static uint32_t wl_next_id(void) { return WL.next_id++; }

static inline int wl_native_fd(void)
{
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
	return WL.ring_open ? WL.ring.fd : -1;
#else
	return WL.fd;
#endif
}

/* the socket's path from the environment -> 0 with PATH filled, or -1 */
static int wl_socket_path(char *path, size_t n)
{
	const char *d = getenv("WAYLAND_DISPLAY"), *r = getenv("XDG_RUNTIME_DIR");
	if (!d || !*d)
		d = "wayland-0";
	if (d[0] == '/')
		return snprintf(path, n, "%s", d) < (int)n ? 0 : -1;
	if (!r || !*r)
		return -1;
	return snprintf(path, n, "%s/%s", r, d) < (int)n ? 0 : -1;
}

#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING

static int wl_read(void);

static inline struct io_uring_sqe *wl_uring_get_sqe(void)
{
	struct io_uring_sqe *e = uring_sqe(&WL.ring);
	if (!e) {
		if (uring_submit(&WL.ring, 0) < 0) {
			WL.lost = 1;
			return NULL;
		}
		e = uring_sqe(&WL.ring);
	}
	return e;
}

static inline void wl_uring_take_cmsg(void)
{
	struct cmsghdr *h;
	for (h = CMSG_FIRSTHDR(&WL.rx_msg); h; h = CMSG_NXTHDR(&WL.rx_msg, h))
		if (h->cmsg_level == SOL_SOCKET && h->cmsg_type == SCM_RIGHTS) {
			int k, n = (int)((h->cmsg_len - CMSG_LEN(0)) / sizeof(int));
			int fds[WL_FDS];
			if (n > WL_FDS)
				n = WL_FDS;
			memcpy(fds, CMSG_DATA(h), sizeof(int) * (size_t)n);
			for (k = 0; k < n; k++)
				if (WL.nin < WL_FDS)
					WL.in_fds[WL.nin++] = fds[k];
				else
					close(fds[k]);
		}
}

/* reap all currently available CQEs without a syscall -> bitmask of WL_REAP_* */
static inline int wl_uring_reap(void)
{
	int got = 0;
	if (!WL.ring_open)
		return 0;
	URING_EACH_CQE(&WL.ring, data, res, {
		uint64_t kind = data & WL_UD_MASK;
		uint64_t gen = data >> 4;
		switch (kind) {
		case WL_UD_SEND:
			WL.send_inflight = 0;
			got |= WL_REAP_SEND;
			if (res > 0) {
				int k;
				for (k = 0; k < WL.tx_nfds; k++)
					close(WL.tx_fds[k]);
				WL.tx_nfds = 0;
				WL.out_sent += (uint32_t)res;
				if (WL.out_sent == WL.out_n)
					WL.out_sent = WL.out_n = 0;
			} else if (res == 0) {
				WL.lost = 1;
			} else if (res != -EINTR && res != -EAGAIN && res != -EWOULDBLOCK) {
				WL.lost = 1;
			}
			break;
		case WL_UD_RECV:
			WL.recv_inflight = 0;
			got |= WL_REAP_RECV;
			if (res > 0) {
				wl_uring_take_cmsg();
				WL.in_n += (uint32_t)res;
			} else if (res == 0) {
				WL.lost = 1;
			} else if (res != -EINTR && res != -EAGAIN && res != -EWOULDBLOCK && res != -ECANCELED) {
				WL.lost = 1;
			}
			break;
		case WL_UD_EVFD:
			WL.ev_inflight = 0;
			got |= WL_REAP_EVFD;
			if (res == (int32_t)sizeof(uint64_t) && WL.ev_val > 0)
				WL.ev_fired = 1;
			break;
		case WL_UD_TIMEOUT:
			if (WL.wait_tmo_active && gen == WL.wait_tmo_active && res == -ETIME)
				WL.wait_timed_out = 1;
			break;
		case WL_UD_CANCEL:
		default:
			break;
		}
	});
	return got;
}

static inline void wl_uring_arm_recv(void)
{
	struct io_uring_sqe *e;
	if (!WL.ring_open || WL.lost || WL.recv_inflight)
		return;
	if (!WL.dispatching && WL.in_at > 0) {
		if (WL.in_at < WL.in_n)
			memmove(WL.in, WL.in + WL.in_at, WL.in_n - WL.in_at);
		WL.in_n -= WL.in_at;
		WL.in_at = 0;
	}
	if (WL.in_n >= WL_IN) {
		WL.lost = 1;
		return;
	}
	WL.rx_iov.iov_base = WL.in + WL.in_n;
	WL.rx_iov.iov_len = WL_IN - WL.in_n;
	memset(&WL.rx_msg, 0, sizeof WL.rx_msg);
	WL.rx_msg.msg_iov = &WL.rx_iov;
	WL.rx_msg.msg_iovlen = 1;
	memset(&WL.rx_cmsg, 0, sizeof WL.rx_cmsg);
	WL.rx_msg.msg_control = WL.rx_cmsg.b;
	WL.rx_msg.msg_controllen = sizeof WL.rx_cmsg.b;
	e = wl_uring_get_sqe();
	if (!e)
		return;
	e->opcode = IORING_OP_RECVMSG;
	e->fd = WL.fd;
	e->addr = (uint64_t)(uintptr_t)&WL.rx_msg;
	e->msg_flags = MSG_CMSG_CLOEXEC;
	e->user_data = WL_UD_RECV;
	WL.recv_inflight = 1;
}

static inline void wl_uring_arm_send(void)
{
	struct io_uring_sqe *e;
	if (!WL.ring_open || WL.lost || WL.send_inflight || WL.out_sent >= WL.out_n)
		return;
	if (WL.tx_nfds == 0 && WL.nfds > 0) {
		memcpy(WL.tx_fds, WL.fds, sizeof(int) * (size_t)WL.nfds);
		WL.tx_nfds = WL.nfds;
		WL.nfds = 0;
	}
	WL.tx_iov.iov_base = WL.out + WL.out_sent;
	WL.tx_iov.iov_len = WL.out_n - WL.out_sent;
	memset(&WL.tx_msg, 0, sizeof WL.tx_msg);
	WL.tx_msg.msg_iov = &WL.tx_iov;
	WL.tx_msg.msg_iovlen = 1;
	if (WL.tx_nfds) {
		struct cmsghdr *h;
		memset(&WL.tx_cmsg, 0, sizeof WL.tx_cmsg);
		WL.tx_msg.msg_control = WL.tx_cmsg.b;
		WL.tx_msg.msg_controllen = CMSG_SPACE(sizeof(int) * (size_t)WL.tx_nfds);
		h = CMSG_FIRSTHDR(&WL.tx_msg);
		h->cmsg_level = SOL_SOCKET;
		h->cmsg_type = SCM_RIGHTS;
		h->cmsg_len = CMSG_LEN(sizeof(int) * (size_t)WL.tx_nfds);
		memcpy(CMSG_DATA(h), WL.tx_fds, sizeof(int) * (size_t)WL.tx_nfds);
	}
	e = wl_uring_get_sqe();
	if (!e)
		return;
	e->opcode = IORING_OP_SENDMSG;
	e->fd = WL.fd;
	e->addr = (uint64_t)(uintptr_t)&WL.tx_msg;
	e->msg_flags = MSG_NOSIGNAL;
	e->user_data = WL_UD_SEND;
	WL.send_inflight = 1;
}

static inline void wl_uring_arm_evfd(void)
{
	struct io_uring_sqe *e;
	if (!WL.ring_open || WL.lost || WL.ev_fd < 0 || WL.ev_inflight)
		return;
	e = wl_uring_get_sqe();
	if (!e)
		return;
	e->opcode = IORING_OP_READ;
	e->fd = WL.ev_fd;
	e->addr = (uint64_t)(uintptr_t)&WL.ev_val;
	e->len = (uint32_t)sizeof WL.ev_val;
	e->off = 0;
	e->user_data = WL_UD_EVFD;
	WL.ev_inflight = 1;
}

/* register the syncobj release eventfd on WL.ring so WL.ring.fd wakes on releases without epoll */
static inline void wl_watch_evfd(int fd)
{
	WL.ev_fd = fd;
	WL.ev_fired = 0;
	WL.ev_inflight = 0;
	if (fd >= 0 && WL.ring_open && !WL.lost) {
		wl_uring_arm_evfd();
		uring_submit(&WL.ring, 0);
	}
}

/* 1 when the release eventfd fired since the last check (re-arms IORING_OP_READ); 0 with zero syscalls otherwise */
static inline int wl_take_evfd(void)
{
	if (WL.ev_fd < 0 || !WL.ring_open)
		return 0;
	wl_uring_reap();
	if (!WL.ev_fired)
		return 0;
	WL.ev_fired = 0;
	if (!WL.lost) {
		wl_uring_arm_evfd();
		uring_submit(&WL.ring, 0);
	}
	return 1;
}

/* wait up to MS milliseconds for a socket send/recv completion via IORING_OP_TIMEOUT -> 1 activity/lost, 0 timeout */
static inline int wl_uring_wait(int ms)
{
	struct io_uring_sqe *e;
	uint64_t tmo;
	int got;
	if (!WL.ring_open || WL.lost)
		return 1;
	got = wl_uring_reap() & (WL_REAP_RECV | WL_REAP_SEND);
	if (got || WL.lost)
		return 1;
	wl_uring_arm_send();
	wl_uring_arm_recv();
	if (WL.lost)
		return 1;
	WL.wait_ts.tv_sec = ms / 1000;
	WL.wait_ts.tv_nsec = (long long)(ms % 1000) * 1000000LL;
	tmo = ++WL.tmo_seq;
	WL.wait_tmo_active = tmo;
	WL.wait_timed_out = 0;
	e = wl_uring_get_sqe();
	if (e) {
		e->opcode = IORING_OP_TIMEOUT;
		e->fd = -1;
		e->addr = (uint64_t)(uintptr_t)&WL.wait_ts;
		e->len = 1;
		e->off = 0; /* pure timer: never prematurely ended by stale or eventfd CQEs */
		e->timeout_flags = 0;
		e->user_data = (tmo << 4) | WL_UD_TIMEOUT;
	}
	while (!got && !WL.wait_timed_out && !WL.lost) {
		int r = uring_submit(&WL.ring, 1);
		if (r < 0) {
			WL.lost = 1;
			break;
		}
		got |= wl_uring_reap() & (WL_REAP_RECV | WL_REAP_SEND);
	}
	WL.wait_tmo_active = 0;
	if (!WL.wait_timed_out && !WL.lost) {
		e = wl_uring_get_sqe();
		if (e) {
			e->opcode = IORING_OP_TIMEOUT_REMOVE;
			e->fd = -1;
			e->addr = (tmo << 4) | WL_UD_TIMEOUT;
			e->timeout_flags = 0;
			e->user_data = WL_UD_CANCEL;
		}
		if (!(got & WL_REAP_RECV))
			uring_submit(&WL.ring, 0);
	}
	return got || WL.lost ? 1 : 0;
}

static inline int wl_uring_connect(int fd, const struct sockaddr *sa, socklen_t salen)
{
	for (;;) {
		struct io_uring_sqe *e = uring_sqe(&WL.ring);
		int32_t out = -EIO;
		int done = 0;
		if (!e)
			return -ENOMEM;
		e->opcode = IORING_OP_CONNECT;
		e->fd = fd;
		e->addr = (uint64_t)(uintptr_t)sa;
		e->off = (uint64_t)salen;
		e->user_data = WL_UD_SETUP;
		while (!done) {
			int r = uring_submit(&WL.ring, 1);
			if (r < 0)
				return r;
			URING_EACH_CQE(&WL.ring, data, res, {
				if (data == WL_UD_SETUP) {
					out = res;
					done = 1;
				}
			});
		}
		if (out == -EINTR)
			continue;
		return out;
	}
}

/* connect as the environment says, on an io_uring -> 0, or -1 (refused or nothing to connect to) */
static int wl_connect(void)
{
	const char *s = getenv("WAYLAND_SOCKET");
	struct sockaddr_un a;
	int r;
	WL.lost = 0;
	WL.next_id = 2;
	WL.out_n = WL.out_sent = WL.in_n = WL.in_at = 0;
	WL.nfds = WL.tx_nfds = WL.nin = 0;
	WL.dispatching = 0;
	WL.send_inflight = WL.recv_inflight = WL.ev_inflight = 0;
	WL.wait_tmo_active = 0;
	WL.wait_timed_out = 0;
	WL.ev_fd = -1;
	WL.ev_fired = 0;
	r = uring_open(&WL.ring, WL_URING_SQ);
	if (r < 0) {
		if (!WL.ring_refused) {
			const char *why = r == -ENOSYS ? "no io_uring in this kernel" :
			                  r == -EPERM  ? "kernel.io_uring_disabled, a seccomp filter or SELinux" :
			                                 strerror(-r);
			fprintf(stderr, "window: XSPE_WINDOW_HOST is wayland_raw_iouring, and this host refuses "
			                "io_uring_setup (%d, %s)\n", r, why);
			WL.ring_refused = 1;
		}
		return -1;
	}
	WL.ring_open = 1;
	if (s && *s) {
		char *end;
		long v = strtol(s, &end, 10);
		int fl;
		unsetenv("WAYLAND_SOCKET");
		if (*end || v < 0 || v > 0x7FFFFFFF)
			goto fail;
		WL.fd = (int)v;
		fcntl(WL.fd, F_SETFD, FD_CLOEXEC);
		/* blocking socket so IORING_OP_RECVMSG arms internal poll rather than completing -EAGAIN */
		fl = fcntl(WL.fd, F_GETFL);
		if (fl >= 0 && (fl & O_NONBLOCK))
			fcntl(WL.fd, F_SETFL, fl & ~O_NONBLOCK);
	} else {
		memset(&a, 0, sizeof a);
		a.sun_family = AF_UNIX;
		if (wl_socket_path(a.sun_path, sizeof a.sun_path) < 0)
			goto fail;
		WL.fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
		if (WL.fd < 0 || wl_uring_connect(WL.fd, (struct sockaddr *)&a, sizeof a) < 0)
			goto fail;
	}
	wl_uring_arm_recv();
	if (uring_submit(&WL.ring, 0) < 0)
		goto fail;
	return 0;
fail:
	if (WL.ring_open) {
		uring_close(&WL.ring);
		WL.ring_open = 0;
	}
	WL.recv_inflight = WL.send_inflight = WL.ev_inflight = 0;
	if (WL.fd >= 0)
		close(WL.fd);
	WL.fd = -1;
	return -1;
}

static int wl_flush(void);

static void wl_disconnect(void)
{
	int k;
	if (WL.fd >= 0) {
		wl_flush();
		while (WL.send_inflight && !WL.lost)
			if (!wl_uring_wait(1000))
				break;
	}
	if (WL.ring_open) {
		uring_close(&WL.ring);
		WL.ring_open = 0;
	}
	WL.send_inflight = WL.recv_inflight = WL.ev_inflight = 0;
	WL.wait_tmo_active = 0;
	WL.ev_fd = -1;
	WL.ev_fired = 0;
	for (k = 0; k < WL.tx_nfds; k++)
		close(WL.tx_fds[k]);
	WL.tx_nfds = 0;
	if (WL.fd >= 0)
		close(WL.fd);
	for (k = 0; k < WL.nfds; k++)
		close(WL.fds[k]);
	for (k = 0; k < WL.nin; k++)
		close(WL.in_fds[k]);
	WL.fd = -1;
	WL.nfds = WL.nin = 0;
	WL.out_n = WL.out_sent = WL.in_n = WL.in_at = 0;
}

/* send what is queued, with its fds, via non-blocking IORING_OP_SENDMSG -> 0, or -1 (the connection lost) */
static int wl_flush(void)
{
	if (!WL.ring_open)
		return WL.lost ? -1 : 0;
	for (;;) {
		uint32_t prev_sent;
		int r;
		wl_uring_reap();
		if (WL.lost)
			return -1;
		if (!WL.send_inflight && WL.out_sent == WL.out_n) {
			WL.out_sent = WL.out_n = 0;
			break;
		}
		if (WL.send_inflight)
			break;
		prev_sent = WL.out_sent;
		wl_uring_arm_send();
		if (WL.lost)
			return -1;
		r = uring_submit(&WL.ring, 0);
		if (r < 0) {
			WL.lost = 1;
			return -1;
		}
		wl_uring_reap();
		if (WL.lost)
			return -1;
		if (WL.send_inflight || WL.out_sent == WL.out_n) {
			if (!WL.send_inflight)
				WL.out_sent = WL.out_n = 0;
			break;
		}
		if (WL.out_sent == prev_sent)
			break;
	}
	if (!WL.lost && !WL.recv_inflight && !WL.dispatching)
		wl_read();
	return WL.lost ? -1 : 0;
}

/* ensure outgoing buffer / fd queue has room (never moves WL.out while IORING_OP_SENDMSG is in flight) */
static inline void wl_uring_drain_send(uint32_t bytes, int need_fd)
{
	while (!WL.lost && (WL.out_n + bytes > WL_OUT || (need_fd && WL.nfds == WL_FDS))) {
		wl_flush();
		if (!WL.send_inflight && WL.out_sent > 0) {
			if (WL.out_sent < WL.out_n)
				memmove(WL.out, WL.out + WL.out_sent, WL.out_n - WL.out_sent);
			WL.out_n -= WL.out_sent;
			WL.out_sent = 0;
		}
		if (WL.out_n + bytes <= WL_OUT && (!need_fd || WL.nfds < WL_FDS))
			return;
		if (!wl_uring_wait(1000)) {
			WL.lost = 1;
			return;
		}
		if (!WL.dispatching)
			wl_read();
	}
}

#else /* POSIX connect / sendmsg / recvmsg / poll (wayland_raw, wayland_lease, tools/wlprobe) */

/* connect as the environment says -> 0, or -1 (nothing to connect to) */
static int wl_connect(void)
{
	const char *s = getenv("WAYLAND_SOCKET");
	struct sockaddr_un a;
	WL.lost = 0;
	WL.next_id = 2;
	WL.out_n = WL.in_n = 0;
	WL.nfds = WL.nin = 0;
	if (s && *s) {
		char *end;
		long v = strtol(s, &end, 10);
		unsetenv("WAYLAND_SOCKET");
		if (*end || v < 0 || v > 0x7FFFFFFF)
			return -1;
		WL.fd = (int)v;
		fcntl(WL.fd, F_SETFD, FD_CLOEXEC);
		return 0;
	}
	memset(&a, 0, sizeof a);
	a.sun_family = AF_UNIX;
	if (wl_socket_path(a.sun_path, sizeof a.sun_path) < 0)
		return -1;
	WL.fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
	if (WL.fd < 0)
		return -1;
	if (connect(WL.fd, (struct sockaddr *)&a, sizeof a) < 0) {
		close(WL.fd);
		WL.fd = -1;
		return -1;
	}
	return 0;
}

static void wl_disconnect(void)
{
	int k;
	if (WL.fd >= 0)
		close(WL.fd);
	for (k = 0; k < WL.nfds; k++)
		close(WL.fds[k]);
	for (k = 0; k < WL.nin; k++)
		close(WL.in_fds[k]);
	WL.fd = -1;
	WL.nfds = WL.nin = 0;
	WL.out_n = WL.in_n = 0;
}

/* send what is queued, with its fds -> 0, or -1 (the connection lost) */
static int wl_flush(void)
{
	uint32_t at = 0;
	while (at < WL.out_n && !WL.lost) {
		struct iovec v = { WL.out + at, WL.out_n - at };
		struct msghdr m;
		union {
			char b[CMSG_SPACE(sizeof(int) * WL_FDS)];
			struct cmsghdr align;
		} c;
		ssize_t r;
		memset(&m, 0, sizeof m);
		m.msg_iov = &v;
		m.msg_iovlen = 1;
		if (WL.nfds && at == 0) {
			struct cmsghdr *h;
			memset(&c, 0, sizeof c);
			m.msg_control = c.b;
			m.msg_controllen = CMSG_SPACE(sizeof(int) * WL.nfds);
			h = CMSG_FIRSTHDR(&m);
			h->cmsg_level = SOL_SOCKET;
			h->cmsg_type = SCM_RIGHTS;
			h->cmsg_len = CMSG_LEN(sizeof(int) * WL.nfds);
			memcpy(CMSG_DATA(h), WL.fds, sizeof(int) * WL.nfds);
		}
		r = sendmsg(WL.fd, &m, MSG_NOSIGNAL);
		if (r < 0 && errno == EINTR)
			continue;
		if (r <= 0) {
			WL.lost = 1;
			break;
		}
		if (at == 0) {
			int k;
			for (k = 0; k < WL.nfds; k++)
				close(WL.fds[k]);
			WL.nfds = 0;
		}
		at += (uint32_t)r;
	}
	WL.out_n = 0;
	return WL.lost ? -1 : 0;
}
#endif

/* a request of NWORDS argument words on object ID, OPCODE -> its argument words, to fill (sent with the next
   flush; flushed first when the buffer is full) */
static uint32_t *wl_req(uint32_t id, uint32_t opcode, uint32_t nwords)
{
	uint32_t bytes = 8 + 4 * nwords, *q;
	if (WL.out_n + bytes > WL_OUT) {
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
		wl_uring_drain_send(bytes, 0);
		if (WL.out_n + bytes > WL_OUT) {
			static uint32_t sink[WL_OUT / 4];
			memset(sink, 0, bytes);
			return sink + 2;
		}
#else
		wl_flush();
#endif
	}
	q = (uint32_t *)(void *)(WL.out + WL.out_n);
	q[0] = id;
	q[1] = bytes << 16 | (opcode & 0xFFFF);
	memset(q + 2, 0, 4 * nwords);
	WL.out_n += bytes;
	return q + 2;
}

/* the words a string argument takes, its length word included */
static uint32_t wl_str_words(const char *s) { return 1 + (uint32_t)(strlen(s) + 1 + 3) / 4; }

/* a string argument at Q -> the word after it */
static uint32_t *wl_put_str(uint32_t *q, const char *s)
{
	uint32_t n = (uint32_t)strlen(s) + 1;
	q[0] = n;
	memcpy(q + 1, s, n);
	return q + 1 + (n + 3) / 4;
}

/* an fd sent with the next flush (dup'd: the caller keeps its own) -> 0, or -1 */
static int wl_put_fd(int fd)
{
	int d;
	if (WL.nfds == WL_FDS) {
#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING
		wl_uring_drain_send(0, 1);
		if (WL.nfds == WL_FDS)
			return -1;
#else
		wl_flush();
#endif
	}
	d = dup(fd);
	if (d < 0)
		return -1;
	WL.fds[WL.nfds++] = d;
	return 0;
}

/* the next fd received, for the event being handled that has one -> the fd (the caller's to close), or -1 */
static int wl_take_fd(void)
{
	int fd;
	if (!WL.nin)
		return -1;
	fd = WL.in_fds[0];
	memmove(WL.in_fds, WL.in_fds + 1, sizeof(int) * (size_t)--WL.nin);
	return fd;
}

/* a string argument of an event at P (WORDS left) -> its text (0-terminated in place), or "" */
static const char *wl_get_str(const uint32_t *p, uint32_t words)
{
	if (words < 1 || p[0] == 0 || (p[0] + 3) / 4 > words - 1)
		return "";
	return (const char *)(p + 1);
}

#ifdef CTIL_WINDOW_WAYLAND_RAW_IOURING

static inline int wl_dispatch(void)
{
	int got = 0;
	WL.dispatching++;
	while (WL.in_n - WL.in_at >= 8) {
		const uint32_t *w = (const uint32_t *)(void *)(WL.in + WL.in_at);
		uint32_t size = w[1] >> 16;
		if (size < 8 || size % 4) {
			WL.lost = 1;
			break;
		}
		if (WL.in_n - WL.in_at < size)
			break;
		WL.in_at += size;
		wl_on_event(w[0], w[1] & 0xFFFF, w + 2, size - 8);
		got++;
	}
	WL.dispatching--;
	if (!WL.recv_inflight && !WL.dispatching && WL.in_at > 0) {
		if (WL.in_at < WL.in_n)
			memmove(WL.in, WL.in + WL.in_at, WL.in_n - WL.in_at);
		WL.in_n -= WL.in_at;
		WL.in_at = 0;
	}
	return got;
}

/* read what the socket has, never waiting; each whole message to wl_on_event -> the messages handed out, or -1 */
static int wl_read(void)
{
	int got = 0;
	if (!WL.ring_open || WL.lost)
		return WL.lost ? -1 : 0;
	for (;;) {
		uint32_t prev_n = WL.in_n;
		int r;
		wl_uring_reap();
		got += wl_dispatch();
		if (WL.lost || WL.recv_inflight)
			break;
		wl_uring_arm_recv();
		if (WL.lost || !WL.recv_inflight)
			break;
		r = uring_submit(&WL.ring, 0);
		if (r < 0) {
			WL.lost = 1;
			break;
		}
		wl_uring_reap();
		got += wl_dispatch();
		if (WL.lost || WL.recv_inflight)
			break;
		if (WL.in_n == prev_n)
			break;
	}
	return WL.lost ? -1 : got;
}

/* wait (at most MS milliseconds) until the socket has something, then read it -> as wl_read, 0 when nothing came */
static int wl_read_wait(int ms)
{
	int got;
	if (WL.lost)
		return -1;
	got = wl_read();
	if (got != 0)
		return got;
	if (!wl_uring_wait(ms))
		return 0;
	return wl_read();
}

#else

/* read what the socket has, never waiting; each whole message to wl_on_event -> the messages handed out, or -1
   when the connection is lost */
static int wl_read(void)
{
	int got = 0;
	for (;;) {
		struct pollfd q = { WL.fd, POLLIN, 0 };
		struct iovec v;
		struct msghdr m;
		union {
			char b[CMSG_SPACE(sizeof(int) * WL_FDS)];
			struct cmsghdr align;
		} c;
		struct cmsghdr *h;
		ssize_t r;
		uint32_t at = 0;
		if (WL.lost || poll(&q, 1, 0) <= 0)
			break;
		if (q.revents & (POLLERR | POLLHUP | POLLNVAL) && !(q.revents & POLLIN)) {
			WL.lost = 1;
			break;
		}
		v.iov_base = WL.in + WL.in_n;
		v.iov_len = WL_IN - WL.in_n;
		memset(&m, 0, sizeof m);
		m.msg_iov = &v;
		m.msg_iovlen = 1;
		m.msg_control = c.b;
		m.msg_controllen = sizeof c.b;
		r = recvmsg(WL.fd, &m, MSG_CMSG_CLOEXEC);
		if (r < 0 && (errno == EINTR || errno == EAGAIN))
			continue;
		if (r <= 0) {
			WL.lost = 1;
			break;
		}
		for (h = CMSG_FIRSTHDR(&m); h; h = CMSG_NXTHDR(&m, h))
			if (h->cmsg_level == SOL_SOCKET && h->cmsg_type == SCM_RIGHTS) {
				int k, n = (int)((h->cmsg_len - CMSG_LEN(0)) / sizeof(int));
				int fds[WL_FDS];
				if (n > WL_FDS)
					n = WL_FDS;
				memcpy(fds, CMSG_DATA(h), sizeof(int) * (size_t)n);
				for (k = 0; k < n; k++)
					if (WL.nin < WL_FDS)
						WL.in_fds[WL.nin++] = fds[k];
					else
						close(fds[k]);   /* more than the queue holds: the connection is broken */
			}
		WL.in_n += (uint32_t)r;
		while (WL.in_n - at >= 8) {
			const uint32_t *w = (const uint32_t *)(void *)(WL.in + at);
			uint32_t size = w[1] >> 16;
			if (size < 8 || size % 4) {
				WL.lost = 1;
				break;
			}
			if (WL.in_n - at < size)
				break;
			wl_on_event(w[0], w[1] & 0xFFFF, w + 2, size - 8);
			got++;
			at += size;
		}
		memmove(WL.in, WL.in + at, WL.in_n - at);
		WL.in_n -= at;
	}
	return WL.lost ? -1 : got;
}

/* wait (at most MS milliseconds) until the socket has something, then read it -> as wl_read, 0 when nothing came */
static int wl_read_wait(int ms)
{
	struct pollfd q = { WL.fd, POLLIN, 0 };
	if (WL.lost)
		return -1;
	if (poll(&q, 1, ms) <= 0)
		return 0;
	return wl_read();
}
#endif
