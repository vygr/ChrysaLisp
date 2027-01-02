//////////////////////////////////////
// ChrysaLisp pii interface structures
//////////////////////////////////////

#ifndef PII_H
#define PII_H

#include <inttypes.h>
#include <stddef.h>

enum
{
	mmap_data,
	mmap_exec,
	mmap_shared,
	mmap_none
};

enum
{
	file_open_read,
	file_open_write,
	file_open_append
};

//what this host program was built for, the names the build and the object
//folders have for them, obj/<cpu>/<abi>/<os>. The compiler knows, so the
//program can say, and nothing has to be left in a file for it
#if defined(_WIN64)
	#define PII_HOST_CPU "x86_64"
	#define PII_HOST_ABI "WIN64"
	#define PII_HOST_OS "Windows"
#else
	#if defined(__aarch64__) || defined(__arm64__)
		#define PII_HOST_CPU "arm64"
		#define PII_HOST_ABI "ARM64"
	#elif defined(__riscv)
		#define PII_HOST_CPU "riscv64"
		#define PII_HOST_ABI "RISCV64"
	#elif defined(__loongarch64)
		#define PII_HOST_CPU "la64"
		#define PII_HOST_ABI "LA64"
	#else
		#define PII_HOST_CPU "x86_64"
		#define PII_HOST_ABI "AMD64"
	#endif
	#if defined(__APPLE__)
		#define PII_HOST_OS "Darwin"
	#else
		#define PII_HOST_OS "Linux"
	#endif
#endif

//how new this host program is, the fourth word of what pii_host says, by
//what came in each: 2 has pii_kill, 3 pii_tick, 4 pii_rename, 5 pii_fsync,
//6 pii_post and pii_events, events.h, and a sleep a post wakes, 7 the
//audio's calls as they are, a voice asked of by the one, mixer.h, 8 buffers
//a pixel shader reads, 9 a list of kernels given at once, gpu_sdl3.cpp, 10
//pii_ahead. One with no fourth word is from before there was one. +host_can of
//sys/pii/struct.inc is these by name
#define PII_HOST_VERSION "10"

//the function tables main.cpp hands to the boot image, by their place in
//host_calls, ld_host of sys/load/class.inc
enum
{
	host_table_os,
	host_table_gui,
	host_table_audio,
	host_table_net,
	host_table_gpu
};

struct pii_stat_info
{
	int64_t mtime;
	int64_t fsize;
	uint16_t mode;
};

//what a function starts with, +fn_header of the VP side
struct fn_header
{
	uint64_t ln_fnode;
	uint16_t length;
	uint16_t entry;
	uint16_t links;
	uint16_t paths;
	uint16_t stack;
	uint16_t pathname;
};

//a post as the kernel takes it, longs, +kn_event of sys/kernel/struct.inc
enum
{
	pii_event_mbox,
	pii_event_value,
	pii_event_size
};

//a value mailed to a mailbox of this node, from any thread of the host,
//events.h: 0, or -1 if too many wait
int64_t pii_post(uint64_t mbox, int64_t value);

#endif
