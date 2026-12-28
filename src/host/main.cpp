#include "pii.h"
#include <stdint.h>
#include <string.h>
#include <sys/stat.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>

#ifdef _WIN64
#include <io.h>
#include <windows.h>
#else
#include <unistd.h>
#include <termios.h>
#endif

#define VP64_STACK_SIZE 8192
extern int vp64(uint8_t *data, int64_t *stack, int64_t *argv, void **host_calls);
extern bool vp64_validate;
extern bool run_emu;

extern int64_t pii_open(const char *path, uint64_t mode);
extern uint64_t pii_close(uint64_t fd);
extern void *pii_mmap(size_t len, int64_t fd, uint64_t mode);
extern int64_t pii_munmap(void *addr, size_t len, uint64_t mode);
extern int64_t pii_mprotect(void *addr, size_t len, uint64_t mode);
extern void *pii_flush_icache(void* addr, size_t len);
extern void (*host_os_funcs[]);
extern void pii_shm_sweep();

#ifdef _HOST_GUI
extern void (*host_gui_funcs[]);
#endif

#ifdef _HOST_AUDIO
extern void(*host_audio_funcs[]);
#endif

//a host on SDL3 loads it as it starts, see sdl3_load.h
#if defined(_HOST_GUI) && (_HOST_GUI == 3 || _HOST_GUI == 4)
extern bool host_sdl3_load(void);
#endif

extern void (*host_net_funcs[]);

//the GPU, of a host whose GUI is on SDL3, see gpu_sdl3.cpp
#if defined(_HOST_GUI) && _HOST_GUI == 3
extern void (*host_gpu_funcs[]);
#endif

//how this host was started, so it can start another like itself
char **host_argv = nullptr;

#ifdef _WIN64
DWORD old_mode;

void disableRawMode() {
    HANDLE hStdin = GetStdHandle(STD_INPUT_HANDLE);
    SetConsoleMode(hStdin, old_mode);
}

void enableRawMode() {
    HANDLE hStdin = GetStdHandle(STD_INPUT_HANDLE);
    GetConsoleMode(hStdin, &old_mode);
    atexit(disableRawMode);
    DWORD new_mode = old_mode;
    new_mode &= ~(ENABLE_LINE_INPUT | ENABLE_ECHO_INPUT);
    SetConsoleMode(hStdin, new_mode);
}
#else
struct termios orig_termios;

void disableRawMode() {
	tcsetattr(STDIN_FILENO, TCSAFLUSH, &orig_termios);
}

void enableRawMode() {
	tcgetattr(STDIN_FILENO, &orig_termios);
	atexit(disableRawMode);
	struct termios raw = orig_termios;
	raw.c_lflag &= ~(ECHO | ICANON);
	tcsetattr(STDIN_FILENO, TCSAFLUSH, &raw);
}
#endif

//in the order of host_table_os and the rest, pii.h
void *host_calls[] = {
	(void*)host_os_funcs,
#ifdef _HOST_GUI
	(void*)host_gui_funcs,
#else
	nullptr,
#endif
#ifdef _HOST_AUDIO
	(void*)host_audio_funcs,
#else
	nullptr,
#endif
	(void*)host_net_funcs,
#if defined(_HOST_GUI) && _HOST_GUI == 3
	(void*)host_gpu_funcs,
#else
	nullptr,
#endif
};

int main(int argc, char *argv[])
{
	int ret_val = 0;
	host_argv = argv;
	if (argc > 1)
	{
		//let go of the shared memory dead nodes left behind, and no more
		if (!strcmp(argv[1], "-shm_sweep"))
		{
			pii_shm_sweep();
			return 0;
		}

	#if defined(_HOST_GUI) && (_HOST_GUI == 3 || _HOST_GUI == 4)
		//no SDL3, no GUI, no audio and no GPU, this node has none of them
		if (!host_sdl3_load()) host_calls[host_table_gui] = host_calls[host_table_audio] = host_calls[host_table_gpu] = nullptr;
	#endif

		//check for -e option, or -V, the emulator in validation mode
		for (int i = 0; i < argc; ++i)
		{
			if (!strcmp(argv[i], "-e") || !strcmp(argv[i], "-V"))
			{
				if (argv[i][1] == 'V') vp64_validate = true;
				//override boot image to emu image
				run_emu = true;
				argv[1] = (char*)"obj/vp64/VP64/sys/boot_image";
				break;
			}
		}

		int64_t fd = pii_open(argv[1], file_open_read);
		if (fd != -1)
		{
			struct stat st;
			stat(argv[1], &st);
			size_t data_size = st.st_size;
			uint16_t *data = (uint16_t*)pii_mmap(data_size, -1, mmap_data);
			if (data != (uint16_t*)-1)
			{
				if (read((int)fd, data, data_size) == data_size)
				{
					pii_close((int)fd);
					// Enable raw mode (no echo, no line buffering)
					enableRawMode();
				#ifndef _WIN64
					fcntl(0, F_SETFL, fcntl(0, F_GETFL, 0) | O_NONBLOCK);
				#else
					timeBeginPeriod(1);
				#endif
					if (run_emu)
					{
						int64_t* stack = (int64_t*)pii_mmap(VP64_STACK_SIZE, -1, mmap_data);
						if (stack)
						{
							ret_val = vp64((uint8_t*)data, (int64_t*)((char*)stack + VP64_STACK_SIZE), (int64_t*)argv, host_calls);
							pii_munmap(stack, VP64_STACK_SIZE, mmap_data);
						}
					}
					else
					{
						//swap to RX
						pii_flush_icache(data, data_size);
						pii_mprotect(data, data_size, mmap_exec);
						ret_val = ((int(*)(char* [], void* []))((char*)data + ((fn_header*)data)->entry))(argv, host_calls);
					}
					pii_munmap(data, data_size, mmap_exec);
					disableRawMode();
				}
				else
				{
					pii_close((int)fd);
					printf("Error, failed reading boot_image!\n");
				}
			}
			else
			{
				pii_close((int)fd);
				printf("Error, READ/WRITE/EXEC pages failed!\n");
			}
		}
		else printf("Error, boot_image not found!\n");
	}
	else printf("Error, no boot_image arg!\n");
#ifdef _WIN64
	timeEndPeriod(1);
#endif
	return ret_val;
}
