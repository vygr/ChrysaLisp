#ifndef HOST_MIXER_H
#define HOST_MIXER_H

// The sound mixer of the host AUDIO drivers. Nothing here knows of SDL, or
// of any other library. Sounds are held as float stereo at the mix rate,
// up to 32 of them play at once, each with its pan, and the mix is limited,
// looking a little ahead, not clipped.
//
// A driver gives three things. It opens a device that plays float stereo at
// MIXER_RATE, and when the device wants more it calls mixer_mix, most likely
// on a thread of the host. It reads a sound file into float stereo at
// MIXER_RATE for mixer_add. And it holds a lock of its own round every call
// here, mixer_mix as well, there is no locking in the mixer.
//
// The mixing is on a thread of the host and not a task of ChrysaLisp for
// good reason. A task is only run when the tasks before it let go, and a
// device that is not fed in time is heard.
//
// A stream is a sound that comes as it is made, a voice from far away or
// the sound of a film: 16 bit, mono or stereo, at a rate of its own,
// MIXER_STREAM_RATE if it says none, written in pieces as they come and
// played as it goes. Each holds what is to come, up to a second at the
// most it may be, MIXER_STREAM_HOLD, and starts, and starts again after
// it has run dry, only once it has a little, 60ms, so a piece that is
// late is not a gap.

#include <stdint.h>
#include <string.h>
#include <math.h>

#define MIXER_MAX_SFX 256
#define MIXER_MAX_VOICES 32
#define MIXER_RATE 44100
#define MIXER_CHANNELS 2

// a sound effect, held as float stereo at the mix rate
struct MixerSound
{
	uint32_t handle;
	float *samples;
	int frames;
};

// a sound effect that is playing
struct MixerVoice
{
	const MixerSound *sfx;
	int position;
	float left, right;
	bool paused;
	uint64_t started;
};

static MixerSound mixer_sounds[MIXER_MAX_SFX];
static int mixer_sound_count = 0;
static uint32_t mixer_next_handle = 0x1000;
static MixerVoice mixer_voices[MIXER_MAX_VOICES];
static uint64_t mixer_play_count = 0;

#define MIXER_MAX_STREAMS 8
#define MIXER_STREAM_RATE 16000
#define MIXER_STREAM_MAX_RATE 48000
#define MIXER_STREAM_HOLD (MIXER_STREAM_MAX_RATE * 2)

// a stream, what is to come of it in a ring, its frames, each a sample of
// each of its channels, and where it is between two of them, as its rate
// is not the mix rate
struct MixerStream
{
	uint32_t handle;
	int16_t ring[MIXER_STREAM_HOLD];
	int head, count, rate, channels, hold;
	float frac;
	bool playing;
};

static MixerStream mixer_streams[MIXER_MAX_STREAMS];
static uint32_t mixer_next_stream = 0x100000;

// the limiter. The mix is held back a little, MIXER_LIMIT_AHEAD frames,
// under 6ms, so a peak is seen before it is heard. The gain of the whole
// mix is brought down, smoothly in that time, to what takes the loudest
// frame held under the ceiling, then let back up slowly. A loud moment is
// only ever turned down, never bent: the gain does not follow the wave,
// so a sound is not clipped at its front, the hardest of it. What it
// wants of each frame held is kept, and the least of them, till it goes.
#define MIXER_LIMIT_AHEAD 256
#define MIXER_LIMIT_CEILING 0.95f
#define MIXER_LIMIT_ATTACK (5.0f / MIXER_LIMIT_AHEAD)
#define MIXER_LIMIT_RELEASE (1.0f / (0.25f * MIXER_RATE))
static float mixer_limit_held[MIXER_LIMIT_AHEAD * MIXER_CHANNELS];
static float mixer_limit_wants[MIXER_LIMIT_AHEAD];
static int mixer_limit_at = 0, mixer_limit_hold = 0;
static float mixer_limit_least = 1.0f;
static float mixer_limiter_gain = 1.0f;

static void mixer_limit_reset()
{
	memset(mixer_limit_held, 0, sizeof(mixer_limit_held));
	for (int i = 0; i < MIXER_LIMIT_AHEAD; ++i) mixer_limit_wants[i] = 1.0f;
	mixer_limit_at = 0;
	mixer_limit_hold = 0;
	mixer_limit_least = 1.0f;
	mixer_limiter_gain = 1.0f;
}

static void mixer_limit(float *mix, int frames)
{
	for (int i = 0; i < frames; ++i)
	{
		// this frame in, and what it wants, the one held longest out
		float l = mix[i * 2], r = mix[i * 2 + 1];
		float peak = fabsf(l) > fabsf(r) ? fabsf(l) : fabsf(r);
		float want = peak > MIXER_LIMIT_CEILING ? MIXER_LIMIT_CEILING / peak : 1.0f;
		const int at = mixer_limit_at;
		float out_l = mixer_limit_held[at * 2], out_r = mixer_limit_held[at * 2 + 1];
		float out_want = mixer_limit_wants[at];
		mixer_limit_held[at * 2] = l;
		mixer_limit_held[at * 2 + 1] = r;
		mixer_limit_wants[at] = want;
		mixer_limit_at = (at + 1) % MIXER_LIMIT_AHEAD;
		// the least gain of those held: this one's if less, else the least
		// till it goes out, then the least of what is left, the latest of
		// them, so it stands the longest
		if (want <= mixer_limit_least)
		{
			mixer_limit_least = want;
			mixer_limit_hold = MIXER_LIMIT_AHEAD;
		}
		else if (--mixer_limit_hold <= 0)
		{
			float least = 1.0f;
			int age = 0;
			for (int k = 0; k < MIXER_LIMIT_AHEAD; ++k)
			{
				float w = mixer_limit_wants[(mixer_limit_at + k) % MIXER_LIMIT_AHEAD];
				if (w <= least)
				{
					least = w;
					age = k;
				}
			}
			mixer_limit_least = least;
			mixer_limit_hold = age + 1;
		}
		// down to it in the time it is held, up slowly
		float rate = mixer_limit_least < mixer_limiter_gain ? MIXER_LIMIT_ATTACK : MIXER_LIMIT_RELEASE;
		mixer_limiter_gain += (mixer_limit_least - mixer_limiter_gain) * rate;
		// and never more than the frame going out wants, should it not be
		// down all the way yet
		float g = mixer_limiter_gain < out_want ? mixer_limiter_gain : out_want;
		mix[i * 2] = out_l * g;
		mix[i * 2 + 1] = out_r * g;
	}
}

static const MixerSound *mixer_find(uint32_t handle)
{
	for (int i = 0; i < mixer_sound_count; ++i)
	{
		if (mixer_sounds[i].handle == handle) return &mixer_sounds[i];
	}
	return nullptr;
}

// no sounds, and nothing playing. It does not free the samples, see mixer_take

static void mixer_reset()
{
	memset(mixer_voices, 0, sizeof(mixer_voices));
	memset(mixer_streams, 0, sizeof(mixer_streams));
	mixer_sound_count = 0;
	mixer_next_handle = 0x1000;
	mixer_limit_reset();
}

static MixerStream *mixer_stream_find(uint32_t handle)
{
	for (int i = 0; i < MIXER_MAX_STREAMS; ++i)
	{
		if (handle && mixer_streams[i].handle == handle) return &mixer_streams[i];
	}
	return nullptr;
}

// a stream added into the mix, both sides, from its rate up to the mix's
// by a line between its samples
static void mixer_stream_mix(MixerStream *st, float *mix, int frames)
{
	if (!st->playing)
	{
		if (st->count < st->rate * 60 / 1000) return;
		st->playing = true;
		st->frac = 0.0f;
	}
	const float step = (float)st->rate / (float)MIXER_RATE;
	const int ch = st->channels;
	for (int i = 0; i < frames; ++i)
	{
		if (st->count < 2)
		{
			// run dry, it waits to have a little again
			st->playing = false;
			return;
		}
		// this frame and the next, mono to both sides, stereo each its own
		const int16_t *a = &st->ring[st->head * ch];
		const int16_t *b = &st->ring[((st->head + 1) % st->hold) * ch];
		float l = (a[0] + (b[0] - a[0]) * st->frac) / 32768.0f;
		float r = ch == 2 ? (a[1] + (b[1] - a[1]) * st->frac) / 32768.0f : l;
		mix[i * 2] += l;
		mix[i * 2 + 1] += r;
		st->frac += step;
		while (st->frac >= 1.0f)
		{
			st->frac -= 1.0f;
			st->head = (st->head + 1) % st->hold;
			st->count--;
		}
	}
}

// a new stream, its handle, or 0 if there is no room for another. Of a
// rate, 8000 to 48000, and 1 or 2 channels; a rate or channels out of
// those is MIXER_STREAM_RATE mono, as a stream was before it had them

static uint32_t mixer_stream_open(uint64_t rate, uint64_t channels)
{
	if (rate < 8000 || rate > MIXER_STREAM_MAX_RATE || channels < 1 || channels > 2)
	{
		rate = MIXER_STREAM_RATE;
		channels = 1;
	}
	for (int i = 0; i < MIXER_MAX_STREAMS; ++i)
	{
		if (mixer_streams[i].handle) continue;
		memset(&mixer_streams[i], 0, sizeof(MixerStream));
		mixer_streams[i].handle = mixer_next_stream++;
		mixer_streams[i].rate = (int)rate;
		mixer_streams[i].channels = (int)channels;
		mixer_streams[i].hold = MIXER_STREAM_HOLD / (int)channels;
		return mixer_streams[i].handle;
	}
	return 0;
}

// the next of a stream, 16 bit samples, each frame a sample of each of its
// channels, left first. What does not fit is left out, the newest; returns
// how many samples it took, or -1 for no such stream

static int mixer_stream_write(uint32_t handle, const int16_t *samples, int count)
{
	MixerStream *st = mixer_stream_find(handle);
	if (!st) return -1;
	const int ch = st->channels;
	int frames = count / ch;
	int room = st->hold - st->count;
	if (frames > room) frames = room;
	for (int i = 0; i < frames; ++i)
	{
		int at = ((st->head + st->count) % st->hold) * ch;
		for (int c = 0; c < ch; ++c) st->ring[at + c] = samples[i * ch + c];
		st->count++;
	}
	return frames * ch;
}

// how many frames of a stream are still to be played, -1 for no such
// stream: a player keeps what it sends so far ahead, and its pictures to
// what is heard

static int mixer_stream_left(uint32_t handle)
{
	MixerStream *st = mixer_stream_find(handle);
	return st ? st->count : -1;
}

// a stream stopped and forgotten, 0, or -1 for no such stream

static int mixer_stream_close(uint32_t handle)
{
	MixerStream *st = mixer_stream_find(handle);
	if (!st) return -1;
	st->handle = 0;
	st->count = 0;
	st->playing = false;
	return 0;
}

// the next frames of the mix, float stereo, each voice added in and the
// whole limited. This is what the device is fed.

static void mixer_mix(float *mix, int frames)
{
	memset(mix, 0, sizeof(float) * MIXER_CHANNELS * frames);
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		MixerVoice *voice = &mixer_voices[v];
		if (!voice->sfx || voice->paused) continue;
		int left = voice->sfx->frames - voice->position;
		int count = left < frames ? left : frames;
		const float *src = voice->sfx->samples + voice->position * MIXER_CHANNELS;
		for (int i = 0; i < count; ++i)
		{
			mix[i * 2] += src[i * 2] * voice->left;
			mix[i * 2 + 1] += src[i * 2 + 1] * voice->right;
		}
		voice->position += count;
		if (voice->position >= voice->sfx->frames) voice->sfx = nullptr;
	}
	for (int i = 0; i < MIXER_MAX_STREAMS; ++i)
	{
		if (mixer_streams[i].handle) mixer_stream_mix(&mixer_streams[i], mix, frames);
	}
	mixer_limit(mix, frames);
}

// a sound, float stereo at the mix rate. The mixer keeps the samples till
// mixer_remove or mixer_take hands them back. Returns its handle, or 0 if
// there is no room for another.

static uint32_t mixer_add(float *samples, int frames)
{
	if (mixer_sound_count >= MIXER_MAX_SFX) return 0;
	uint32_t handle = mixer_next_handle++;
	mixer_sounds[mixer_sound_count].handle = handle;
	mixer_sounds[mixer_sound_count].samples = samples;
	mixer_sounds[mixer_sound_count].frames = frames;
	mixer_sound_count++;
	return handle;
}

// play a sound, pan is -255 (full left) to 255 (full right), 0 is centre,
// volume 0 (none) to 255 (all of it): the gains of its two sides, the pan
// the share of each, the volume of both. Returns the voice it plays on, a
// number never 0 nor less, for mixer_change, or -1 for a handle that is not
// a sound.

static void mixer_gains(MixerVoice *voice, int pan, int volume)
{
	if (pan < -255) pan = -255;
	if (pan > 255) pan = 255;
	if (volume < 0) volume = 0;
	if (volume > 255) volume = 255;
	float gain = volume / (255.0f * 255.0f);
	voice->left = (pan > 0 ? 255 - pan : 255) * gain;
	voice->right = (pan < 0 ? 255 + pan : 255) * gain;
}

// a voice's number, of the count of plays when it began, so a voice that
// has ended and been played again is another number
#define MIXER_VOICE_ID(started) ((int)((started) & 0x7fffffff))

static int mixer_play(uint32_t handle, int pan, int volume)
{
	const MixerSound *sfx = mixer_find(handle);
	if (!sfx) return -1;
	// a free voice, or else the one that has played the longest
	MixerVoice *voice = &mixer_voices[0];
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		if (!mixer_voices[v].sfx)
		{
			voice = &mixer_voices[v];
			break;
		}
		if (mixer_voices[v].started < voice->started) voice = &mixer_voices[v];
	}
	mixer_gains(voice, pan, volume);
	voice->sfx = sfx;
	voice->position = 0;
	voice->paused = false;
	voice->started = ++mixer_play_count;
	if (!MIXER_VOICE_ID(voice->started)) voice->started = ++mixer_play_count;
	return MIXER_VOICE_ID(voice->started);
}

// a voice that is playing, as mixer_play gave it: 1 paused, 0 played on,
// -1 stopped, and with a volume of 0 or more, its pan and volume made
// those, as it plays. Returns 0, or -2 if it is not playing, it has ended.

static int mixer_change(int id, int state, int pan, int volume)
{
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		MixerVoice *voice = &mixer_voices[v];
		if (!voice->sfx || MIXER_VOICE_ID(voice->started) != id) continue;
		if (state == -1) voice->sfx = nullptr;
		else
		{
			voice->paused = state == 1;
			if (volume >= 0) mixer_gains(voice, pan, volume);
		}
		return 0;
	}
	return -2;
}

// stop a sound and forget it. Returns its samples, for the driver to free,
// or 0 for a handle that is not a sound.

static float *mixer_remove(uint32_t handle)
{
	for (int i = 0; i < mixer_sound_count; ++i)
	{
		if (mixer_sounds[i].handle != handle) continue;
		// stop it, then swap with the last element to keep the array packed
		for (int v = 0; v < MIXER_MAX_VOICES; ++v)
		{
			if (mixer_voices[v].sfx == &mixer_sounds[i]) mixer_voices[v].sfx = nullptr;
			else if (mixer_voices[v].sfx == &mixer_sounds[mixer_sound_count - 1]) mixer_voices[v].sfx = &mixer_sounds[i];
		}
		float *samples = mixer_sounds[i].samples;
		mixer_sounds[i] = mixer_sounds[mixer_sound_count - 1];
		mixer_sound_count--;
		return samples;
	}
	return nullptr;
}

// stop everything and forget a sound, any one. Returns its samples, for the
// driver to free, or 0 when there are none left. For when the driver closes.

static float *mixer_take()
{
	memset(mixer_voices, 0, sizeof(mixer_voices));
	memset(mixer_streams, 0, sizeof(mixer_streams));
	if (mixer_sound_count == 0) return nullptr;
	return mixer_sounds[--mixer_sound_count].samples;
}

#endif
