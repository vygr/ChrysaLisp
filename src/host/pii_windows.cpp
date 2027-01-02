#ifdef _WIN64

#define _CRT_INTERNAL_NONSTDC_NAMES 1
#include <sys/stat.h>
#if !defined(S_ISREG) && defined(S_IFMT) && defined(S_IFREG)
	#define S_ISREG(m) (((m) & S_IFMT) == S_IFREG)
#endif
#if !defined(S_ISDIR) && defined(S_IFMT) && defined(S_IFDIR)
	#define S_ISDIR(m) (((m) & S_IFMT) == S_IFDIR)
#endif

#include "pii.h"
#include <sys/types.h>
#include <fcntl.h>
#include <string.h>
#include <stdio.h>
#include <stdlib.h>
#define _CRT_SECURE_NO_WARNINGS
#define DELTA_EPOCH_IN_MICROSECS 11644473600000000ULL
#include <time.h>
#include <io.h>
#include <windows.h>
#include <tchar.h>
#include <direct.h>
#include <conio.h>
//after the system headers and their defines: first, it put mingw's own
//stdio in the program, 38 KB, in place of the C runtime's
#include "events.h"
#undef max

static char pii_path_buf[4096];
static char pii_rmdir_buf[4096];
static char pii_win_buf[4096];

int64_t pii_dirlist(const char *path, char *buf, size_t buf_len)
{
	size_t path_len = strlen(path);
	//a path from the root, of this drive or of one it names, is as it is,
	///tmp is where a file written to /tmp/... went; any other is from the
	//folder this node was started in. The folder was put before every
	//path, so /tmp was listed as a folder of the tree, which is not there,
	//and the machine's member never saw a job left for it
	size_t cwd_len = 0;
	if (!(path[0] == '/' || path[0] == '\\' || (path[0] && path[1] == ':')))
	{
		cwd_len = GetCurrentDirectoryA(sizeof(pii_win_buf), pii_win_buf);
		if (cwd_len == 0 || cwd_len + 1 >= sizeof(pii_win_buf)) return 0;
		pii_win_buf[cwd_len++] = '\\';
	}
	if (cwd_len + path_len + 3 >= sizeof(pii_win_buf)) return 0;
	memcpy(pii_win_buf + cwd_len, path, path_len);
	cwd_len += path_len;
	pii_win_buf[cwd_len++] = '\\';
	pii_win_buf[cwd_len++] = '*';
	pii_win_buf[cwd_len++] = 0;

    // Made static to keep it off the tiny 8KB ChrysaLisp stack
	static WIN32_FIND_DATAA FindData;
	HANDLE hFind = FindFirstFileA(pii_win_buf, &FindData);
	if (hFind == INVALID_HANDLE_VALUE) return 0;

	//each entry as its name, a comma, its kind, a comma: 'f' a file, 'd' a
	//folder, 'l' a link to a file. "." and "..", and a link to a folder, are
	//left out, a walk that went into one could go round for ever
	int64_t total_len = 0;
	do
	{
		const char *name = FindData.cFileName;
		if (name[0] == '.' && (name[1] == 0 || (name[1] == '.' && name[2] == 0))) continue;
		DWORD attr = FindData.dwFileAttributes;
		char kind = (attr & FILE_ATTRIBUTE_DIRECTORY) ? 'd' : 'f';
		if (attr & FILE_ATTRIBUTE_REPARSE_POINT)
		{
			if (kind == 'd') continue;
			kind = 'l';
		}
		size_t len = strlen(name);
		size_t entry_len = len + 3; // name,kind,

		if (buf && total_len + entry_len <= buf_len)
		{
			memcpy(buf + total_len, name, len);
			buf[total_len + len] = ',';
			buf[total_len + len + 1] = kind;
			buf[total_len + len + 2] = ',';
		}
		total_len += entry_len;
	} while (FindNextFileA(hFind, &FindData) != 0);
	FindClose(hFind);
	return total_len;
}

static void rmkdir(const char *path)
{
	char *p = NULL;
	size_t len = strlen(path);
	if (len >= sizeof(pii_rmdir_buf)) return;
	memcpy(pii_rmdir_buf, path, len + 1);
	for (p = pii_rmdir_buf + 1; *p; p++)
	{
		if(*p == '/' || *p == '\\')
		{
			char old = *p;
			*p = 0;
			_mkdir(pii_rmdir_buf);
			*p = old;
		}
	}
}

int64_t pii_open(const char *path, uint64_t mode)
{
	int fd;
	switch (mode)
	{
	case file_open_read: return open(path, O_RDONLY | O_BINARY);
	case file_open_write:
	{
		fd = open(path, O_CREAT | O_RDWR | O_BINARY | O_TRUNC, _S_IREAD | _S_IWRITE);
		if (fd != -1) return fd;
		rmkdir(path);
		return open(path, O_CREAT | O_RDWR | O_BINARY | O_TRUNC, _S_IREAD | _S_IWRITE);
	}
	case file_open_append:
	{
		fd = open(path, O_CREAT | O_RDWR | O_BINARY, _S_IREAD | _S_IWRITE);
		if (fd != -1)
		{
			lseek(fd, 0, SEEK_END);
			return fd;
		}
		else
		{
			rmkdir(path);
			fd = open(path, O_CREAT | O_RDWR | O_BINARY, _S_IREAD | _S_IWRITE);
			if (fd != -1) return fd;
			lseek(fd, 0, SEEK_END);
		}
		return fd;
	}
	}
	return -1;
}

char link_buf[128];
//the 64 bit forms: on Windows a long, and the plain ones, are 32 bits,
//and a seek or a size past 2GB, a store image, is wrong
static struct _stat64 pii_stat_fs;

int64_t pii_open_shared(const char *path, size_t len)
{
	return (int64_t)CreateFileMappingA(INVALID_HANDLE_VALUE, NULL, PAGE_READWRITE, 0, (DWORD)len, path);
}

int64_t pii_close_shared(const char *path, int64_t hndl)
{
	//a mapping has no name to take away, it goes with its last handle, so
	//with a path or without it is only closed
	if (CloseHandle((HANDLE)hndl)) return 0;
	return -1;
}

// shared memory for pixels that several nodes of this machine draw on, see
// pii_darwin.cpp. Windows keeps it in memory, and lets go of it when the
// last node closes its handle, so there is nothing to sweep.

int64_t pii_shm_open(uint64_t key, size_t len, uint64_t create)
{
	// 1 to make it, 0 to find one that is there. Returns a handle for
	// pii_mmap, or -1. A key that is taken can not be made
	HANDLE hndl;
	char name[64];
	snprintf(name, sizeof(name), "clpx-%016llx", (unsigned long long)key);
	if (create)
	{
		hndl = CreateFileMappingA(INVALID_HANDLE_VALUE, NULL, PAGE_READWRITE,
			(DWORD)((uint64_t)len >> 32), (DWORD)len, name);
		if (hndl && GetLastError() == ERROR_ALREADY_EXISTS)
		{
			CloseHandle(hndl);
			hndl = NULL;
		}
	}
	else hndl = OpenFileMappingA(FILE_MAP_ALL_ACCESS, FALSE, name);
	return hndl ? (int64_t)hndl : -1;
}

int64_t pii_shm_close(uint64_t key, int64_t hndl, uint64_t owner)
{
	CloseHandle((HANDLE)hndl);
	return 0;
}

void pii_shm_sweep()
{
}

int64_t pii_read(int64_t fd, void *addr, size_t len)
{
	if (!fd)
	{
		//a pipe or a file is read as it is, 0 at its end and -1 if it has nothing
		//yet, only a console has keys. One whose other end has closed may still
		//have some left, the read says
		HANDLE in = (HANDLE)_get_osfhandle(0);
		DWORD type = GetFileType(in), many = 0;
		if (type == FILE_TYPE_PIPE && PeekNamedPipe(in, nullptr, 0, nullptr, &many, nullptr) && !many) return -1;
		if (type == FILE_TYPE_PIPE || type == FILE_TYPE_DISK) return read(0, addr, (unsigned int)len);
		//no echo here, the terminal app has a line editor of its own, and
		//draws the line. An echo as well showed each command line twice.
		if (!_kbhit()) return -1;
		int ch = _getch();
		*((char*)addr) = (char)ch;
		return 1;
	}
	return read((int)fd, addr, (unsigned int)len);
}

int64_t pii_write(int64_t fd, void *addr, size_t len)
{
	return write((int)fd, addr, (unsigned int)len);
}

int64_t pii_seek(int64_t fd, int64_t pos, unsigned char offset)
{
	return (_lseeki64((int)fd, pos, offset));
}

int64_t pii_stat(const char *path, struct pii_stat_info *st)
{
	if (_stat64(path, &pii_stat_fs) != 0) return -1;
	st->mtime = pii_stat_fs.st_mtime;
	st->fsize = pii_stat_fs.st_size;
	st->mode = pii_stat_fs.st_mode;
	return 0;
}

#define FOLDER_PRE 0
#define FOLDER_POST 1
#define MAX_DIR_DEPTH 64

struct WalkState {
	HANDLE hFind;
	size_t path_len;
};

static WalkState walk_stack[MAX_DIR_DEPTH];

int walk_directory(char* path, size_t max_len,
	int (*filevisitor)(const char*),
	int (*foldervisitor)(const char*, int))
{
	int stack_ptr = 0;
	size_t initial_len = strlen(path);
	
	if (initial_len + 5 >= 4096) return -1;
	
	strcpy(path + initial_len, "\\*.*");
    // Made static to keep it off the tiny 8KB stack
	static WIN32_FIND_DATAA fd;
	HANDLE h = FindFirstFileA(path, &fd);
	path[initial_len] = '\0';
	
	if (h == INVALID_HANDLE_VALUE) return -1;
	
	if (foldervisitor(path, FOLDER_PRE))
	{
		FindClose(h);
		return -1;
	}
	
	walk_stack[stack_ptr].hFind = h;
	walk_stack[stack_ptr].path_len = initial_len;
	stack_ptr++;
	
	while (stack_ptr > 0)
	{
		WalkState* s = &walk_stack[stack_ptr - 1];
		BOOL found = FindNextFileA(s->hFind, &fd);
		
		if (!found)
		{
			FindClose(s->hFind);
			path[s->path_len] = '\0';
			int res = foldervisitor(path, FOLDER_POST);
			stack_ptr--;
			if (res && stack_ptr > 0)
			{
				while (stack_ptr > 0) FindClose(walk_stack[--stack_ptr].hFind);
				return -1;
			}
			continue;
		}
		
		if (strcmp(fd.cFileName, ".") == 0 || strcmp(fd.cFileName, "..") == 0) continue;
		
		size_t next_len = s->path_len + 1 + strlen(fd.cFileName);
		if (next_len >= max_len) return -1;

		path[s->path_len] = '\\';
		strcpy(path + s->path_len + 1, fd.cFileName);
		
		if (fd.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY)
		{
			if (stack_ptr >= MAX_DIR_DEPTH)
			{
				while (stack_ptr > 0) FindClose(walk_stack[--stack_ptr].hFind);
				return -1;
			}
			
			size_t sub_len = strlen(path);
			if (sub_len + 5 >= 4096)
			{
				while (stack_ptr > 0) FindClose(walk_stack[--stack_ptr].hFind);
				return -1;
			}
			
			if (foldervisitor(path, FOLDER_PRE))
			{
				while (stack_ptr > 0) FindClose(walk_stack[--stack_ptr].hFind);
				return -1;
			}

			strcpy(path + sub_len, "\\*.*");
			HANDLE sub = FindFirstFileA(path, &fd);
			path[sub_len] = '\0';
			
			if (sub != INVALID_HANDLE_VALUE)
			{
				walk_stack[stack_ptr].hFind = sub;
				walk_stack[stack_ptr].path_len = sub_len;
				stack_ptr++;
			}
		}
		else
		{
			if (filevisitor(path))
			{
				while (stack_ptr > 0) FindClose(walk_stack[--stack_ptr].hFind);
				return -1;
			}
		}
	}
	return 0;
}

int file_visit_remove(const char *fname)
{
	return unlink(fname);
}

int folder_visit_remove(const char *fname, int state)
{
	return ( state == FOLDER_PRE ) ? 0 : rmdir(fname);
}

int64_t pii_remove(const char *fqname)
{
	if(_stat64(fqname, &pii_stat_fs) == 0)
	{
		if(S_ISDIR(pii_stat_fs.st_mode) != 0 )
		{
			size_t len = strlen(fqname);
			if (len >= sizeof(pii_path_buf)) return -1;
			memcpy(pii_path_buf, fqname, len + 1);
		return walk_directory(pii_path_buf, sizeof(pii_path_buf), file_visit_remove, folder_visit_remove);
		}
		else if (S_ISREG(pii_stat_fs.st_mode) != 0)
		{
			return unlink(fqname);
		}
	}
	return -1;
}

int gettimeofday(struct timeval *tv, struct timezone *tz)
{
	if (tv != NULL)
	{
		FILETIME ft = { 0 };
		unsigned __int64 tmpres = 0;
		GetSystemTimePreciseAsFileTime(&ft);
		tmpres |= ft.dwHighDateTime;
		tmpres <<= 32;
		tmpres |= ft.dwLowDateTime;
		tmpres /= 10;
		tmpres -= DELTA_EPOCH_IN_MICROSECS;
		tv->tv_sec = (long)(tmpres / 1000000UL);
		tv->tv_usec = (long)(tmpres % 1000000UL);
	}
	return 0;
}

struct timeval tv;

int64_t pii_gettime()
{
	gettimeofday(&tv, NULL);
	return (((int64_t)tv.tv_sec * 1000000) + tv.tv_usec);
}

bool run_emu = false;
extern bool vp64_validate;

int64_t pii_mprotect(void *addr, size_t len, uint64_t mode)
{
	int old;
	switch (mode)
	{
	case mmap_exec:
		if (!run_emu)
		{
			if (VirtualProtect(addr, len, PAGE_EXECUTE_READ, (PDWORD)&old)) return 0;
			else return -1;
		}
	case mmap_data:
		if (VirtualProtect(addr, len, PAGE_READWRITE, (PDWORD)&old)) return 0;
		else return -1;
	case mmap_none: if (VirtualProtect(addr, len, PAGE_NOACCESS, (PDWORD)&old)) return 0;
	}
	return -1;
}

void *pii_mmap(size_t len, int64_t fd, uint64_t mode)
{
	switch (mode)
	{
	case mmap_exec:
		if (!run_emu) return VirtualAlloc(0, len, MEM_COMMIT, PAGE_EXECUTE_READ);
	case mmap_data:
		return VirtualAlloc(0, len, MEM_COMMIT, PAGE_READWRITE);
	case mmap_shared:
		return MapViewOfFile((HANDLE)fd, FILE_MAP_ALL_ACCESS, 0, 0, len);
	}
	return (void*)-1;
}

int64_t pii_munmap(void *addr, size_t len, uint64_t mode)
{
	switch (mode)
	{
	case mmap_data:
	case mmap_exec:
	{
		if (VirtualFree(addr, 0, MEM_RELEASE)) return 0;
		break;
	}
	case mmap_shared:
		if (UnmapViewOfFile(addr)) return 0;
		break;
	}
	return -1;
}

void *pii_flush_icache(void* addr, size_t len)
{
	FlushInstructionCache(GetCurrentProcess(), addr, len);
	return addr;
}

// the system's own source of random bytes, RtlGenRandom, in advapi32
extern "C" BOOLEAN NTAPI SystemFunction036(PVOID buffer, ULONG length);

void pii_random(char* addr, size_t len)
{
	// what a key or a nonce is made from has to be from the system, not rand()
	size_t done = 0;
	while (done < len)
	{
		ULONG part = (ULONG)((len - done) > 0x10000000 ? 0x10000000 : (len - done));
		if (!SystemFunction036(addr + done, part)) break;
		done += part;
	}
	if (done == len) return;
	static bool seeded = false;
	if (!seeded) {
        // XOR Time and PID guarantees concurrent nodes won't generate the same ID
		srand((unsigned int)pii_gettime() ^ (unsigned int)GetCurrentProcessId());
		seeded = true;
	}
	for (size_t i = 0; i < len; ++i) addr[i] = rand() & 0xff;
}

void pii_sleep(uint64_t usec)
{
	//asleep for usec, or till a thread of the host posts, events.h: the
	//kernel sleeps here when it has nothing to run, and a post wakes it
	if (ev_any()) return;
	if (usec < 300) {
		SwitchToThread();
		return;
	}

    // High precision hybrid spin/sleep for Windows
	static LARGE_INTEGER freq = { 0 };
	if (freq.QuadPart == 0) {
		QueryPerformanceFrequency(&freq);
	}

	LARGE_INTEGER start, current;
	QueryPerformanceCounter(&start);
	uint64_t wait_ticks = (usec * freq.QuadPart) / 1000000;

	while (!ev_any()) {
		QueryPerformanceCounter(&current);
		uint64_t elapsed = current.QuadPart - start.QuadPart;
		if (elapsed >= wait_ticks) break;

		uint64_t remaining_usec = ((wait_ticks - elapsed) * 1000000) / freq.QuadPart;
		if (remaining_usec > 2000) {
			//a ms, or till a post
			EV_LOCK();
			if (!ev_count) SleepConditionVariableSRW(&ev_cond, &ev_lock, 1, 0);
			EV_UNLOCK();
		} else {
			SwitchToThread();
		}
	}
}

uint64_t pii_close(uint64_t fd)
{
	return close((int)fd);
}

uint64_t pii_unlink(const char *path)
{
	return unlink(path);
}

int64_t pii_sysid(char *buf, size_t len)
{
	if (!buf || len < 16) return -1;

	// 1. Try Linux /etc/machine-id
	int fd = open("/etc/machine-id", O_RDONLY);
	if (fd >= 0) {
		char hex[33];
		ssize_t n = read(fd, hex, 32);
		close(fd);
		if (n == 32) {
			for (size_t i = 0; i < 16; ++i) {
				unsigned int byte_val;
				if (sscanf(&hex[i * 2], "%02x", &byte_val) == 1) {
					buf[i] = (char)byte_val;
				}
			}
			return 0;
		}
	}

	// 2. Fallback: persistent local file .system_id
	//binary, or a byte of the id that text mode takes as the end of the file,
	//or as a line end, gives a short or a different read
	fd = open(".system_id", O_RDONLY | O_BINARY);
	if (fd >= 0) {
		ssize_t n = read(fd, buf, 16);
		close(fd);
		if (n == 16) return 0;
	}

	// 3. Fallback: generate and persist random 16-byte ID
	pii_random(buf, 16);
	fd = open(".system_id", O_CREAT | O_WRONLY | O_BINARY | O_TRUNC, S_IRUSR | S_IWUSR);
	if (fd >= 0) {
		write(fd, buf, 16);
		close(fd);
	}
	return 0;
}

extern char **host_argv;
static char pii_spawn_buf[8192];

int64_t pii_spawn(const char *args)
{
	//start another node, this host and this boot image, with these args.
	//returns its process id, or -1. CreateProcess needs far more stack than
	//a VP task has, so this must be called on the kernel task's stack, see
	//:host_os :lisp_spawn.
	if (!host_argv) return -1;
	const char *host = host_argv[0];
	int n = snprintf(pii_spawn_buf, sizeof(pii_spawn_buf), "\"%s\" %s %s%s",
		host, host_argv[1], args, run_emu ? (vp64_validate ? " -V" : " -e") : "");
	if (n < 0 || n >= (int)sizeof(pii_spawn_buf)) return -1;
	//it does not share the console input
	SECURITY_ATTRIBUTES sa;
	memset(&sa, 0, sizeof(sa));
	sa.nLength = sizeof(sa);
	sa.bInheritHandle = TRUE;
	HANDLE nul = CreateFileA("NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, &sa, OPEN_EXISTING, 0, NULL);
	STARTUPINFOA si;
	PROCESS_INFORMATION pi;
	memset(&si, 0, sizeof(si));
	memset(&pi, 0, sizeof(pi));
	si.cb = sizeof(si);
	si.dwFlags = STARTF_USESTDHANDLES;
	si.hStdInput = nul;
	si.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
	si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
	BOOL ok = CreateProcessA(NULL, pii_spawn_buf, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi);
	if (nul != INVALID_HANDLE_VALUE) CloseHandle(nul);
	if (!ok) return -1;
	CloseHandle(pi.hThread);
	CloseHandle(pi.hProcess);
	return (int64_t)pi.dwProcessId;
}

int64_t pii_pid()
{
	return (int64_t)GetCurrentProcessId();
}

int64_t pii_alive(int64_t pid)
{
	//is this process running ? 1 if so, else 0
	if (pid <= 0) return 0;
	HANDLE h = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, (DWORD)pid);
	if (!h) return 0;
	DWORD code = 0;
	BOOL ok = GetExitCodeProcess(h, &code);
	CloseHandle(h);
	return (ok && code == STILL_ACTIVE) ? 1 : 0;
}

int64_t pii_cpus()
{
	//the number of processors this machine has online
	SYSTEM_INFO info;
	GetSystemInfo(&info);
	return info.dwNumberOfProcessors < 1 ? 1 : (int64_t)info.dwNumberOfProcessors;
}

int64_t pii_memory()
{
	//the physical memory this machine has, in bytes
	MEMORYSTATUSEX ms;
	ms.dwLength = sizeof(ms);
	if (!GlobalMemoryStatusEx(&ms)) return 0;
	return (int64_t)ms.ullTotalPhys;
}

int64_t pii_host(char *buf, size_t len)
{
	//what this host program is, "cpu abi os", as the build names them
	//and a fourth word, how new it is, pii.h
	const char *s = PII_HOST_CPU " " PII_HOST_ABI " " PII_HOST_OS " " PII_HOST_VERSION;
	size_t n = strlen(s);
	if (len == 0) return 0;
	if (n >= len) n = len - 1;
	memcpy(buf, s, n);
	buf[n] = 0;
	return (int64_t)n;
}

int64_t pii_chmod(const char *path, uint64_t mode)
{
	//what runs is told by its name here, of a mode all there is to set
	//is whether a file may be written
	return _chmod(path, (mode & 0200) ? _S_IREAD | _S_IWRITE : _S_IREAD);
}

int64_t pii_tick()
{
	//a clock that is cheap to ask, in usec from some time before, that
	//never goes back: to ask if a slice of time is up, which is asked a
	//great many times. It may step by a part of a ms. Not the time of day
	//no cheaper clock is used here yet: the one there is
	return pii_gettime();
}

int64_t pii_kill(int64_t pid)
{
	//end a process, one that can not be asked to go. 0 if it was told to
	//end, or was not there, else -1. Not this process
	if (pid <= 0 || pid == (int64_t)GetCurrentProcessId()) return -1;
	HANDLE h = OpenProcess(PROCESS_TERMINATE, FALSE, (DWORD)pid);
	if (!h) return GetLastError() == ERROR_INVALID_PARAMETER ? 0 : -1;
	BOOL ok = TerminateProcess(h, 1);
	CloseHandle(h);
	return ok ? 0 : -1;
}

int64_t pii_save(const char *path, const void *addr, size_t len)
{
	//the file is this and nothing else. Not opened with O_TRUNC, cut to the
	//length after, if it was longer, see pii_darwin.cpp. 0 if all of it was
	//written, else -1
	int fd = open(path, O_CREAT | O_WRONLY | O_BINARY, _S_IREAD | _S_IWRITE);
	if (fd == -1)
	{
		rmkdir(path);
		fd = open(path, O_CREAT | O_WRONLY | O_BINARY, _S_IREAD | _S_IWRITE);
		if (fd == -1) return -1;
	}
	const char *p = (const char*)addr;
	size_t left = len;
	while (left)
	{
		int n = _write(fd, p, (unsigned int)(left > 0x40000000 ? 0x40000000 : left));
		if (n <= 0) break;
		p += n;
		left -= n;
	}
	int64_t err = (left || _chsize_s(fd, (__int64)len)) ? -1 : 0;
	close(fd);
	return err;
}

int64_t pii_rename(const char *from, const char *to)
{
	//from given the name to, to replaced if there is one
	return MoveFileExA(from, to, MOVEFILE_REPLACE_EXISTING) ? 0 : -1;
}

int64_t pii_fsync(const char *path)
{
	//what is written to the file made to reach the disk before this returns
	HANDLE h = CreateFileA(path, GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
		NULL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
	if (h == INVALID_HANDLE_VALUE) return -1;
	BOOL ok = FlushFileBuffers(h);
	CloseHandle(h);
	return ok ? 0 : -1;
}

int64_t pii_ahead(const char *path, const int64_t *spans, int64_t count)
{
	//parts of a file that are to be read soon, each where it is and how long
	//Windows has no such thing for a file that is read, and it is read as it is
	return 0;
}

void (*host_os_funcs[]) = {
	(void*)exit,
	(void*)pii_stat,
	(void*)pii_open,
	(void*)pii_close,
	(void*)pii_unlink,
	(void*)pii_read,
	(void*)pii_write,
	(void*)pii_mmap,
	(void*)pii_munmap,
	(void*)pii_mprotect,
	(void*)pii_gettime,
	(void*)pii_open_shared,
	(void*)pii_close_shared,
	(void*)pii_flush_icache,
	(void*)pii_dirlist,
	(void*)pii_remove,
	(void*)pii_seek,
	(void*)pii_random,
	(void*)pii_sleep,
	(void*)pii_sysid,
	(void*)pii_spawn,
	(void*)pii_pid,
	(void*)pii_alive,
	(void*)pii_cpus,
	(void*)pii_memory,
	(void*)pii_shm_open,
	(void*)pii_shm_close,
	(void*)pii_host,
	(void*)pii_chmod,
	(void*)pii_kill,
	(void*)pii_tick,
	(void*)pii_save,
	(void*)pii_rename,
	(void*)pii_fsync,
	(void*)pii_post,
	(void*)pii_events,
	(void*)pii_ahead,
};

#endif