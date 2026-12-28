#include <stdint.h>
#include <stddef.h>
#include <string.h>
#include <stdio.h>
#include <atomic>

#ifdef _WIN64
	#include <winsock2.h>
	#include <ws2tcpip.h>
	#include <windows.h>
	typedef SOCKET socket_t;
	#define SOCK_INVALID INVALID_SOCKET
	#define SOCK_ERR SOCKET_ERROR
#else
	#include <sys/types.h>
	#include <sys/socket.h>
	#include <netinet/in.h>
	#include <netinet/tcp.h>
	#include <arpa/inet.h>
	#include <netdb.h>
	#include <unistd.h>
	#include <fcntl.h>
	#include <poll.h>
	#include <signal.h>
	#include <errno.h>
	#include <pthread.h>
	typedef int socket_t;
	#define SOCK_INVALID (-1)
	#define SOCK_ERR (-1)
#endif

#define MAX_NET_HANDLES 256

// what host_net_poll answers, and the room for an address as text,
// +net_poll and +net_ip_size of service/net/struct.inc
enum {
	net_poll_in = 1,
	net_poll_out = 2,
	net_poll_error = 4
};
enum { net_ip_size = 64 };

enum SockState {
	SOCK_STATE_FREE = 0,
	SOCK_STATE_RESOLVING,
	SOCK_STATE_CONNECTING,
	SOCK_STATE_CONNECTED,
	SOCK_STATE_LISTENING,
	SOCK_STATE_UDP,
	SOCK_STATE_FAILED,
	SOCK_STATE_CANCELLED
};

// a slot's state is shared by the node's thread and, while it resolves, the
// worker that resolves and connects it: an atomic, so on every CPU a state
// read is after the fd written before it. Who leaves RESOLVING decides, by
// one compare and exchange each: the worker done, to what it came to, or
// the node closing it, to CANCELLED, which the worker then frees. net.cpp
// is in every host, one with no SDL too, so not SDL's atomics
struct NetSlot {
	socket_t fd;
	std::atomic<int> state;
	char host[256];
	uint32_t port;
};

static NetSlot slots[MAX_NET_HANDLES];

static void set_nonblocking(socket_t fd) {
#ifdef _WIN64
	u_long mode = 1;
	ioctlsocket(fd, FIONBIO, &mode);
#else
	int flags = fcntl(fd, F_GETFL, 0);
	fcntl(fd, F_SETFL, flags | O_NONBLOCK);
	// a socket is this process's own. A node that is started from this
	// one, pii_spawn, is not to have it: a listener it was left holding
	// kept the port after the node that listened had gone
	fcntl(fd, F_SETFD, FD_CLOEXEC);
#endif
}

static void set_nodelay(socket_t fd) {
	//send what is written when it is written. A link writes a small header
	//and then the data of each message, and TCP would hold the second till
	//the first was acknowledged, which the other end puts off, so every
	//message waited 20 to 50ms
	int opt = 1;
#ifdef _WIN64
	setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, (const char *)&opt, sizeof(opt));
#else
	setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &opt, sizeof(opt));
#endif
}

static void close_fd(socket_t fd) {
#ifdef _WIN64
	closesocket(fd);
#else
	close(fd);
#endif
}

int64_t host_net_init();
int64_t host_net_close(uint32_t handle);
static int net_initialized = 0;

static uint32_t alloc_slot(socket_t fd, int state) {
	if (!net_initialized) host_net_init();
	for (uint32_t i = 1; i < MAX_NET_HANDLES; ++i) {
		if (slots[i].state == SOCK_STATE_FREE) {
			slots[i].fd = fd;
			slots[i].state = state;
			return i;
		}
	}
	if (fd != SOCK_INVALID) close_fd(fd);
	return 0;
}

static void resolve_done(NetSlot *slot, socket_t fd, int state) {
	// the worker's last touch of its slot: the fd, then the state it came
	// to, unless the node closed it while it resolved, CANCELLED, when the
	// slot is the worker's to free, its socket closed
	slot->fd = fd;
	int resolving = SOCK_STATE_RESOLVING;
	if (slot->state.compare_exchange_strong(resolving, state)) return;
	if (fd != SOCK_INVALID) close_fd(fd);
	slot->fd = SOCK_INVALID;
	slot->state = SOCK_STATE_FREE;
}

static void resolve_and_connect_worker(uint32_t handle) {
	NetSlot *slot = &slots[handle];

	char p_str[16];
	snprintf(p_str, sizeof(p_str), "%u", slot->port);
	struct addrinfo h_hints, *res = nullptr;

	memset(&h_hints, 0, sizeof(h_hints));
	h_hints.ai_family = AF_INET;
	h_hints.ai_socktype = SOCK_STREAM;

	int gai_err = getaddrinfo(slot->host, p_str, &h_hints, &res);

	if (gai_err != 0 || !res || slot->state == SOCK_STATE_CANCELLED) {
		if (res) freeaddrinfo(res);
		resolve_done(slot, SOCK_INVALID, SOCK_STATE_FAILED);
		return;
	}

	socket_t fd = SOCK_INVALID;
	int ret = SOCK_ERR;

	for (struct addrinfo *p = res; p != nullptr; p = p->ai_next) {
		fd = socket(p->ai_family, p->ai_socktype, p->ai_protocol);
		if (fd == SOCK_INVALID) continue;

		set_nonblocking(fd);
		if (p->ai_socktype == SOCK_STREAM) set_nodelay(fd);
		ret = connect(fd, p->ai_addr, (int)p->ai_addrlen);

#ifdef _WIN64
		if (ret == 0 || WSAGetLastError() == WSAEWOULDBLOCK) {
			break;
		}
#else
		if (ret == 0 || errno == EINPROGRESS) {
			break;
		}
#endif
		close_fd(fd);
		fd = SOCK_INVALID;
	}
	freeaddrinfo(res);

	if (fd == SOCK_INVALID) resolve_done(slot, SOCK_INVALID, SOCK_STATE_FAILED);
	else resolve_done(slot, fd, (ret == 0) ? SOCK_STATE_CONNECTED : SOCK_STATE_CONNECTING);
}

#ifdef _WIN64
static DWORD WINAPI resolve_worker_win(LPVOID arg) {
	resolve_and_connect_worker((uint32_t)(uintptr_t)arg);
	return 0;
}

static void start_resolve_thread(uint32_t handle) {
	HANDLE th = CreateThread(nullptr, 0, resolve_worker_win, (LPVOID)(uintptr_t)handle, 0, nullptr);
	if (th) {
		CloseHandle(th);
	} else {
		slots[handle].state = SOCK_STATE_FAILED;
	}
}
#else
static void* resolve_worker_posix(void* arg) {
	resolve_and_connect_worker((uint32_t)(uintptr_t)arg);
	return nullptr;
}

static void start_resolve_thread(uint32_t handle) {
	pthread_t th;
	pthread_attr_t attr;
	pthread_attr_init(&attr);
	pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
	if (pthread_create(&th, &attr, resolve_worker_posix, (void*)(uintptr_t)handle) != 0) {
		slots[handle].state = SOCK_STATE_FAILED;
	}
	pthread_attr_destroy(&attr);
}
#endif

int64_t host_net_init() {
	if (!net_initialized) {
#ifdef _WIN64
		WSADATA wsaData;
		if (WSAStartup(MAKEWORD(2, 2), &wsaData) != 0) return -1;
#else
		signal(SIGPIPE, SIG_IGN);
#endif
		for (int i = 0; i < MAX_NET_HANDLES; ++i) {
			slots[i].fd = SOCK_INVALID;
			slots[i].state = SOCK_STATE_FREE;
		}
		net_initialized = 1;
	}
	return 0;
}

int64_t host_net_deinit() {
	if (!net_initialized) return 0;
	for (int i = 1; i < MAX_NET_HANDLES; ++i) host_net_close(i);
#ifdef _WIN64
	WSACleanup();
#endif
	net_initialized = 0;
	return 0;
}

uint32_t host_net_connect(const char *host, uint32_t port) {
	uint32_t h = alloc_slot(SOCK_INVALID, SOCK_STATE_RESOLVING);
	if (h == 0) return 0;

	slots[h].port = port;
	strncpy(slots[h].host, host ? host : "", sizeof(slots[h].host) - 1);
	slots[h].host[sizeof(slots[h].host) - 1] = '\0';

	start_resolve_thread(h);
	return h;
}

uint32_t host_net_listen(uint32_t port) {
	// Windows gives no socket till its sockets have been started, and to
	// listen may be the first thing a node does with one
	if (!net_initialized) host_net_init();
	socket_t fd = socket(AF_INET, SOCK_STREAM, 0);
	if (fd == SOCK_INVALID) return 0;

	int opt = 1;
#ifdef _WIN64
	// on Windows SO_REUSEADDR lets a second socket listen on a port that
	// one is listening on already, and the two share what comes. The first
	// to listen is to have the port and the next to be told it has not, as
	// it is elsewhere: that is SO_EXCLUSIVEADDRUSE there
	setsockopt(fd, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, (const char *)&opt, sizeof(opt));
#else
	setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
#endif

	set_nonblocking(fd);

	struct sockaddr_in addr;
	memset(&addr, 0, sizeof(addr));
	addr.sin_family = AF_INET;
	addr.sin_addr.s_addr = INADDR_ANY;
	addr.sin_port = htons((uint16_t)port);

	if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) == SOCK_ERR) {
		close_fd(fd);
		return 0;
	}

	if (listen(fd, 32) == SOCK_ERR) {
		close_fd(fd);
		return 0;
	}

	return alloc_slot(fd, SOCK_STATE_LISTENING);
}

uint32_t host_net_accept(uint32_t handle) {
	if (handle == 0 || handle >= MAX_NET_HANDLES || slots[handle].state != SOCK_STATE_LISTENING) {
		return 0;
	}

	struct sockaddr_in client_addr;
#ifdef _WIN64
	int addr_len = sizeof(client_addr);
#else
	socklen_t addr_len = sizeof(client_addr);
#endif
	socket_t client_fd = accept(slots[handle].fd, (struct sockaddr *)&client_addr, &addr_len);
	if (client_fd == SOCK_INVALID) return 0;

	set_nonblocking(client_fd);
	set_nodelay(client_fd);
	return alloc_slot(client_fd, SOCK_STATE_CONNECTED);
}

int64_t host_net_send(uint32_t handle, const void *buf, size_t len) {
	if (handle == 0 || handle >= MAX_NET_HANDLES || slots[handle].state != SOCK_STATE_CONNECTED) {
		return -1;
	}

	int ret = send(slots[handle].fd, (const char *)buf, (int)len, 0);
	if (ret >= 0) return ret;

#ifdef _WIN64
	if (WSAGetLastError() == WSAEWOULDBLOCK) return 0;
#else
	if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
#endif
	return -1;
}

int64_t host_net_recv(uint32_t handle, void *buf, size_t max_len) {
	if (handle == 0 || handle >= MAX_NET_HANDLES || slots[handle].state != SOCK_STATE_CONNECTED) {
		return -1;
	}

	int ret = recv(slots[handle].fd, (char *)buf, (int)max_len, 0);
	if (ret > 0) return ret;
	if (ret == 0) return -1; // Graceful EOF / shutdown

#ifdef _WIN64
	if (WSAGetLastError() == WSAEWOULDBLOCK) return 0;
#else
	if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
#endif
	return -1;
}

int64_t host_net_close(uint32_t handle) {
	if (handle == 0 || handle >= MAX_NET_HANDLES) return -1;
	// one still resolving is told, and its worker frees it when it is done
	int state = SOCK_STATE_RESOLVING;
	if (slots[handle].state.compare_exchange_strong(state, SOCK_STATE_CANCELLED)) return 0;
	if (state == SOCK_STATE_FREE || state == SOCK_STATE_CANCELLED) return -1;
	if (slots[handle].fd != SOCK_INVALID) close_fd(slots[handle].fd);
	slots[handle].fd = SOCK_INVALID;
	slots[handle].state = SOCK_STATE_FREE;
	return 0;
}

int64_t host_net_poll(uint32_t handle) {
	if (handle == 0 || handle >= MAX_NET_HANDLES) return net_poll_error;
	int state = slots[handle].state;
	if (state == SOCK_STATE_RESOLVING) return 0; // Still resolving in background
	// gone, closed, or its resolve or connect failed
	if (state == SOCK_STATE_FREE || state == SOCK_STATE_CANCELLED || state == SOCK_STATE_FAILED) return net_poll_error;

#ifdef _WIN64
	WSAPOLLFD local_pfd;
	local_pfd.fd = slots[handle].fd;
	local_pfd.events = POLLIN | POLLOUT;
	local_pfd.revents = 0;
	int ret = WSAPoll(&local_pfd, 1, 0);
#else
	struct pollfd local_pfd;
	local_pfd.fd = slots[handle].fd;
	local_pfd.events = POLLIN | POLLOUT;
	local_pfd.revents = 0;
	int ret = poll(&local_pfd, 1, 0);
#endif
	if (ret <= 0) return 0;

	// Check for socket-level errors via getsockopt
	int so_err = 0;
#ifdef _WIN64
	int err_len = sizeof(so_err);
	getsockopt(slots[handle].fd, SOL_SOCKET, SO_ERROR, (char *)&so_err, &err_len);
#else
	socklen_t err_len = sizeof(so_err);
	getsockopt(slots[handle].fd, SOL_SOCKET, SO_ERROR, &so_err, &err_len);
#endif

	if (so_err != 0) {
		return net_poll_error;
	}

	int64_t flags = 0;
	if (local_pfd.revents & (POLLERR | POLLHUP | POLLNVAL)) flags |= net_poll_error;
	if (local_pfd.revents & POLLIN) flags |= net_poll_in;
	if (local_pfd.revents & POLLOUT) {
		if (slots[handle].state == SOCK_STATE_CONNECTING) {
			slots[handle].state = SOCK_STATE_CONNECTED;
		}
		flags |= net_poll_out;
	}
	return flags;
}

uint32_t host_net_udp_bind(uint32_t port) {
	if (!net_initialized) host_net_init();
	socket_t fd = socket(AF_INET, SOCK_DGRAM, 0);
	if (fd == SOCK_INVALID) return 0;

	set_nonblocking(fd);

	int opt = 1;
#ifdef _WIN64
	setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, (const char *)&opt, sizeof(opt));
	setsockopt(fd, SOL_SOCKET, SO_BROADCAST, (const char *)&opt, sizeof(opt));
#else
	setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
	#ifdef SO_REUSEPORT
	setsockopt(fd, SOL_SOCKET, SO_REUSEPORT, &opt, sizeof(opt));
	#endif
	setsockopt(fd, SOL_SOCKET, SO_BROADCAST, &opt, sizeof(opt));
#endif

	struct sockaddr_in addr;
	memset(&addr, 0, sizeof(addr));
	addr.sin_family = AF_INET;
	addr.sin_port = htons((uint16_t)port);
	addr.sin_addr.s_addr = htonl(INADDR_ANY);

	if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) == SOCK_ERR) {
		close_fd(fd);
		return 0;
	}

	return alloc_slot(fd, SOCK_STATE_UDP);
}

int64_t host_net_udp_send(uint32_t handle, const char *host, uint32_t port, const void *buf, size_t len) {
	if (handle == 0 || handle >= MAX_NET_HANDLES || slots[handle].state != SOCK_STATE_UDP) {
		return -1;
	}

	struct sockaddr_in dest;
	memset(&dest, 0, sizeof(dest));
	dest.sin_family = AF_INET;
	dest.sin_port = htons((uint16_t)port);
	if (inet_pton(AF_INET, host, &dest.sin_addr) <= 0) {
		return -1;
	}

	int ret = sendto(slots[handle].fd, (const char *)buf, (int)len, 0,
		(struct sockaddr *)&dest, sizeof(dest));
	if (ret >= 0) return ret;

#ifdef _WIN64
	if (WSAGetLastError() == WSAEWOULDBLOCK) return 0;
#else
	if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
#endif
	return -1;
}

int64_t host_net_udp_recv(uint32_t handle, void *buf, size_t max_len, char *out_ip, uint64_t *out_port) {
	if (handle == 0 || handle >= MAX_NET_HANDLES || slots[handle].state != SOCK_STATE_UDP) {
		return -1;
	}

	struct sockaddr_in src;
#ifdef _WIN64
	int addr_len = sizeof(src);
#else
	socklen_t addr_len = sizeof(src);
#endif
	memset(&src, 0, sizeof(src));

	int ret = recvfrom(slots[handle].fd, (char *)buf, (int)max_len, 0,
		(struct sockaddr *)&src, &addr_len);
	if (ret > 0) {
		if (out_ip) {
			inet_ntop(AF_INET, &src.sin_addr, out_ip, net_ip_size);
		}
		if (out_port) {
			*out_port = ntohs(src.sin_port);
		}
		return ret;
	}
	if (ret == 0) return 0;

#ifdef _WIN64
	if (WSAGetLastError() == WSAEWOULDBLOCK) return 0;
#else
	if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
#endif
	return -1;
}

void (*host_net_funcs[]) = {
	(void*)host_net_init,
	(void*)host_net_deinit,
	(void*)host_net_connect,
	(void*)host_net_listen,
	(void*)host_net_accept,
	(void*)host_net_send,
	(void*)host_net_recv,
	(void*)host_net_close,
	(void*)host_net_poll,
	(void*)host_net_udp_bind,
	(void*)host_net_udp_send,
	(void*)host_net_udp_recv
};