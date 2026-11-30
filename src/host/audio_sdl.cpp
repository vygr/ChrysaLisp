#if defined(_HOST_AUDIO)
#if _HOST_AUDIO == 0

#include <SDL.h>
#include <SDL_mixer.h>
#include <SDL_rwops.h>

#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define MAX_SFX 256

struct SoundEffect {
    uint32_t handle;
    Mix_Chunk* chunk;
};

static SoundEffect soundEffects[MAX_SFX];
static int sfxCount = 0;
static uint32_t nextHandle = 0x1000;

// a voice is a channel and how many times it has been played on, so a
// voice that has ended and whose channel plays another is not that one
#define MAX_CHANNELS 256
static uint32_t channelPlays[MAX_CHANNELS];

static void setGains(int channel, int pan, int volume) {
    if (pan < -255) pan = -255;
    if (pan > 255) pan = 255;
    // 255, 255 also clears any pan left on a reused channel
    Mix_SetPanning(channel, pan > 0 ? 255 - pan : 255, pan < 0 ? 255 + pan : 255);
    if (volume < 0) volume = 0;
    if (volume > 255) volume = 255;
    Mix_Volume(channel, volume * MIX_MAX_VOLUME / 255);
}

void logSDLError(const char* msg) {
    fprintf(stderr, "%s error: %s\n", msg, Mix_GetError());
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
    if (SDL_Init(SDL_INIT_AUDIO) < 0) {
        logSDLError("SDL_Init");
        return -1;
    }

    if (Mix_OpenAudio(44100, MIX_DEFAULT_FORMAT, 2, 2048) < 0) {
        logSDLError("Mix_OpenAudio");
        return -1;
    }

    sfxCount = 0;
    nextHandle = 0x1000;
    memset(channelPlays, 0, sizeof(channelPlays));
    return 0;
}

int host_audio_deinit()
{
    for (int i = 0; i < sfxCount; ++i) {
        Mix_FreeChunk(soundEffects[i].chunk);
    }
    sfxCount = 0;
    Mix_CloseAudio();
    SDL_QuitSubSystem(SDL_INIT_AUDIO);

    return (0);
}

uint32_t host_audio_add_sfx(const char* filePath) {
    const char* ext = strrchr(filePath, '.');
    if (!ext || (strcmp(ext, ".wav") != 0 && strcmp(ext, ".WAV") != 0)) {
        logSDLError("Invalid file extension. Only .wav files are supported.");
        return -1;
    }

    if (sfxCount >= MAX_SFX) {
        logSDLError("Maximum number of sound effects reached.");
        return -1;
    }

    Mix_Chunk* chunk = Mix_LoadWAV(filePath);
    if (!chunk) {
        logSDLError("Mix_LoadWAV");
        return -1;
    }

    uint32_t handle = nextHandle++;
    soundEffects[sfxCount].handle = handle;
    soundEffects[sfxCount].chunk = chunk;
    sfxCount++;
    return handle;
}

int host_audio_play_sfx(uint32_t handle, int pan, int volume) {
    // pan is -255 (full left) to 255 (full right), 0 is centre, volume 0
    // (none) to 255 (all of it); returns the voice it plays on, its plays
    // and its channel, or 0 if none was free
    for (int i = 0; i < sfxCount; ++i) {
        if (soundEffects[i].handle == handle) {
            int channel = Mix_PlayChannel(-1, soundEffects[i].chunk, 0); // Play on any available channel
            if (channel < 0 || channel >= MAX_CHANNELS) return 0;
            setGains(channel, pan, volume);
            uint32_t plays = (channelPlays[channel] + 1) & 0x7fffff;
            if (!plays) plays = 1;
            channelPlays[channel] = plays;
            return (int)((plays << 8) | channel);
        }
    }
    
    logSDLError("Invalid handle");
    return -1;
}

int host_audio_change_sfx(uint32_t voice, int state, int pan, int volume) {
    // a voice that is playing, as play gave it, 1 pause, 0 play on, -1
    // stop, and with a volume of 0 or more, its pan and volume made those;
    // -2 if it is not playing, it has ended
    int channel = voice & 0xff;
    if (!voice || channelPlays[channel] != (voice >> 8) || !Mix_Playing(channel)) return -2;

    switch (state) {
    case 1: // Pause
        Mix_Pause(channel);
        break;
    case 0: // Play on
        Mix_Resume(channel);
        break;
    case -1: // Stop
        Mix_HaltChannel(channel);
        return 0;
    default:
        logSDLError("Invalid state");
        return 0;
    }
    if (volume >= 0) setGains(channel, pan, volume);
    return 0;
}

int host_audio_remove_sfx(uint32_t handle) {
    for (int i = 0; i < sfxCount; ++i) {
        if (soundEffects[i].handle == handle) {
            Mix_FreeChunk(soundEffects[i].chunk);
            // Swap with the last element to keep array packed
            soundEffects[i] = soundEffects[sfxCount - 1];
            sfxCount--;
            return 0;
        }
    }
    
    logSDLError("Invalid handle");
    return -1;
}

// the microphone and streams are of the other drivers, this one built on
// SDL_mixer has neither, each says so, -1, and a stream's open 0

int64_t host_audio_mic_open() { return -1; }
int64_t host_audio_mic_read(int16_t *samples, int max) { return -1; }
int64_t host_audio_mic_close() { return 0; }
int64_t host_audio_stream_open(uint64_t rate, uint64_t channels) { return 0; }
int64_t host_audio_stream_write(uint32_t handle, const int16_t *samples, int frames) { return -1; }
int64_t host_audio_stream_close(uint32_t handle) { return -1; }
int64_t host_audio_stream_left(uint32_t handle) { return -1; }

void (*host_audio_funcs[]) = {
	(void*)host_audio_init,
	(void*)host_audio_deinit,
    (void*)host_audio_add_sfx,
    (void*)host_audio_play_sfx,
    (void*)host_audio_change_sfx,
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