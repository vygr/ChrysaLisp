#if defined(_HOST_AUDIO)
#if _HOST_AUDIO == 0

// SDL2 AUDIO driver. SDL2 gives the device and reads a wav file, the mixing
// is done by the mixer in mixer.h, as the SDL3 and ALSA drivers do, so there
// is no mixer library to depend on. The lock held round every call to the
// mixer is the lock of the device.

#include <SDL.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include "mixer.h"

static SDL_AudioDeviceID device = 0;

static void logAudioError(const char *msg)
{
	fprintf(stderr, "%s error: %s\n", msg, SDL_GetError());
}

// SDL asks for more, on its audio thread, with the device locked

static void mix_callback(void *userdata, Uint8 *out, int size)
{
	mixer_mix((float*)out, size / (int)(sizeof(float) * MIXER_CHANNELS));
}

// -hidden in the args, a desktop that is never seen plays to SDL's dummy
// driver, and needs no device

extern char **host_argv;

static bool host_audio_hidden(void)
{
	if (host_argv) for (char **arg = host_argv; *arg; arg++) if (!strcmp(*arg, "-hidden")) return true;
	return false;
}

int host_audio_init()
{
	SDL_SetMainReady();
	if (host_audio_hidden()) SDL_SetHint(SDL_HINT_AUDIODRIVER, "dummy");
	if (SDL_Init(SDL_INIT_AUDIO) < 0)
	{
		logAudioError("SDL_Init");
		return -1;
	}
	mixer_reset();
	SDL_AudioSpec want, have;
	memset(&want, 0, sizeof(want));
	want.freq = MIXER_RATE;
	want.format = AUDIO_F32SYS;
	want.channels = MIXER_CHANNELS;
	want.samples = 1024;
	want.callback = mix_callback;
	device = SDL_OpenAudioDevice(nullptr, 0, &want, &have, 0);
	if (!device)
	{
		logAudioError("SDL_OpenAudioDevice");
		return -1;
	}
	SDL_PauseAudioDevice(device, 0);
	return 0;
}

int host_audio_deinit()
{
	if (device) SDL_CloseAudioDevice(device);
	device = 0;
	while (float *samples = mixer_take()) SDL_free(samples);
	SDL_QuitSubSystem(SDL_INIT_AUDIO);
	return 0;
}

int64_t host_audio_add_sfx(const char *filePath)
{
	const char *ext = strrchr(filePath, '.');
	if (!ext || (strcmp(ext, ".wav") != 0 && strcmp(ext, ".WAV") != 0))
	{
		fprintf(stderr, "Invalid file extension. Only .wav files are supported.\n");
		return -1;
	}
	// read it, and turn it into what the mix works in
	SDL_AudioSpec spec;
	Uint8 *data = nullptr;
	Uint32 size = 0;
	if (!SDL_LoadWAV(filePath, &spec, &data, &size))
	{
		logAudioError("SDL_LoadWAV");
		return -1;
	}
	SDL_AudioStream *convert = SDL_NewAudioStream(spec.format, spec.channels, spec.freq, AUDIO_F32SYS, MIXER_CHANNELS, MIXER_RATE);
	bool ok = convert && !SDL_AudioStreamPut(convert, data, (int)size) && !SDL_AudioStreamFlush(convert);
	SDL_FreeWAV(data);
	int bytes = ok ? SDL_AudioStreamAvailable(convert) : 0;
	float *samples = bytes > 0 ? (float*)SDL_malloc(bytes) : nullptr;
	if (samples) bytes = SDL_AudioStreamGet(convert, samples, bytes);
	if (convert) SDL_FreeAudioStream(convert);
	if (!samples || bytes <= 0)
	{
		logAudioError("SDL_AudioStream");
		SDL_free(samples);
		return -1;
	}
	SDL_LockAudioDevice(device);
	uint32_t handle = mixer_add(samples, bytes / (int)(sizeof(float) * MIXER_CHANNELS));
	SDL_UnlockAudioDevice(device);
	if (!handle)
	{
		SDL_free(samples);
		fprintf(stderr, "Maximum number of sound effects reached.\n");
		return -1;
	}
	return handle;
}

int64_t host_audio_voice(const void *ask, int64_t size)
{
	// what is asked of a voice, or of a stream's level and pan, see
	// mixer_voice, mixer.h: nothing to say back
	if (!device) return -1;
	SDL_LockAudioDevice(device);
	mixer_asked(ask, size);
	SDL_UnlockAudioDevice(device);
	return 0;
}

int host_audio_remove_sfx(uint32_t handle)
{
	SDL_LockAudioDevice(device);
	float *samples = mixer_remove(handle);
	SDL_UnlockAudioDevice(device);
	if (!samples)
	{
		fprintf(stderr, "Invalid handle\n");
		return -1;
	}
	SDL_free(samples);
	return 0;
}

// the microphone is of the other drivers, each call says so, -1

int64_t host_audio_mic_open() { return -1; }
int64_t host_audio_mic_read(int16_t *samples, int max) { return -1; }
int64_t host_audio_mic_close() { return 0; }

// a stream played as it comes, see mixer.h. Open, of a rate and 1 or 2
// channels, gives its handle, 0 if there is no room or no device; write
// how many samples it took; left how many frames are still to be played

int64_t host_audio_stream_open(uint64_t rate, uint64_t channels)
{
	if (!device) return 0;
	SDL_LockAudioDevice(device);
	uint32_t handle = mixer_stream_open(rate, channels);
	SDL_UnlockAudioDevice(device);
	return handle;
}

int64_t host_audio_stream_write(uint32_t handle, const int16_t *samples, int frames)
{
	if (!device) return -1;
	SDL_LockAudioDevice(device);
	int result = mixer_stream_write(handle, samples, frames);
	SDL_UnlockAudioDevice(device);
	return result;
}

int64_t host_audio_stream_close(uint32_t handle)
{
	if (!device) return -1;
	SDL_LockAudioDevice(device);
	int result = mixer_stream_close(handle);
	SDL_UnlockAudioDevice(device);
	return result;
}

int64_t host_audio_stream_left(uint32_t handle)
{
	if (!device) return -1;
	SDL_LockAudioDevice(device);
	int result = mixer_stream_left(handle);
	SDL_UnlockAudioDevice(device);
	return result;
}

void (*host_audio_funcs[]) = {
	(void*)host_audio_init,
	(void*)host_audio_deinit,
	(void*)host_audio_add_sfx,
	(void*)host_audio_voice,
	(void*)host_audio_remove_sfx,
	(void*)host_audio_mic_open,
	(void*)host_audio_mic_read,
	(void*)host_audio_mic_close,
	(void*)host_audio_stream_open,
	(void*)host_audio_stream_write,
	(void*)host_audio_stream_close,
	(void*)host_audio_stream_left,
};

#endif
#endif
