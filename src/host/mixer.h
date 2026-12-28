#ifndef HOST_MIXER_H
#define HOST_MIXER_H

// The sound mixer of the host AUDIO drivers. Nothing here knows of SDL, or
// of any other library. Sounds are held as float stereo at the mix rate,
// up to 64 voices of them play at once, and the mix is limited, looking a
// little ahead, not clipped.
//
// A voice does all that a sound is told as it is started, to the sample,
// and nothing is asked of who started it: where in the sound it begins and
// how long it lasts, running round from its end to its start, its rise,
// fall, hold and dying away, how late it starts, how loud, from which side
// and at what pitch. The app names the voice, so it can change it as it
// plays, or let it go, with no answer waited for. See mixer_voice.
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
// late is not a gap. What it holds is finished by who made it, all there
// is to change of it here is how loud it is and its side.

#include <stdint.h>
#include <string.h>
#include <math.h>

#define MIXER_MAX_SFX 256
#define MIXER_MAX_VOICES 64
#define MIXER_RATE 44100
#define MIXER_CHANNELS 2

// a time given in microseconds in frames, and one of 65536 in 1.0
#define MIXER_FRAMES(us) ((us) * MIXER_RATE / 1000000)
#define MIXER_ONE 65536.0f
// a cut part way through a sound is eased over 3ms, not a click; a change
// of how loud, which side or what pitch is come to over 50ms; a held voice
// nothing is heard of for 1s is let go, who held it has gone or stands
// still; and one that has been silent for a second gives up its place
#define MIXER_EASE 132
#define MIXER_GLIDE 2205
#define MIXER_LEASE MIXER_RATE
#define MIXER_SILENT MIXER_RATE
// the end of a sound that was not cut to loop is faded into its start over
// 10ms as it runs round
#define MIXER_SEAM 441

// a sound effect, held as float stereo at the mix rate, and over how many
// of its last frames it is faded into its start as it runs round, 0 for
// one whose end runs on into its start as it is
struct MixerSound
{
	uint32_t handle;
	float *samples;
	int frames, seam;
};

// what is asked of a voice, service/audio/app.inc's +audio_voice from its
// op on, each field MIXER_UNSAID if it was not said: times in microseconds,
// levels and the pitch 65536 to 1.0, the pan -65536 the left to 65536
#define MIXER_UNSAID INT64_MIN
enum { mixer_op_play, mixer_op_hold, mixer_op_change, mixer_op_release, mixer_op_stop };
struct MixerAsk
{
	int64_t op, voice, sound, offset, duration, delay;
	int64_t attack, decay, sustain, release;
	int64_t volume, pan, pitch;
};

// a voice's envelope goes from one of these to the next, from a level to
// a level over so many frames, up in a straight line, down fast and then
// slower, as a sound dies away, held for as long as is left, or till it is
// let go
enum { mixer_attack, mixer_decay, mixer_sustain, mixer_release };

// a level that is on its way to another, so many frames to go
struct MixerGlide
{
	float now, want;
	int to_go;
};

// how loud the two sides are, of the volume and pan that were asked
struct MixerSides
{
	MixerGlide left, right;
	float volume, pan;
};

// a sound effect that is playing
struct MixerVoice
{
	const MixerSound *sfx;
	int64_t id;
	uint64_t started;
	bool held, wraps, timed, pitched;
	// where it is in the sound, and how many frames till it starts
	double position;
	int64_t delay;
	// where it is in its envelope, at of count frames, count under 0 for
	// as long as it is held, and the levels it goes from and to; and how
	// long each part is
	int phase;
	int64_t at, count;
	float from, to;
	int64_t attack, decay, hold, release;
	float sustain;
	MixerSides sides;
	MixerGlide step;
	// how long since it was last told of, and how long silent
	int64_t unheard, silent;
};

static MixerSound mixer_sounds[MIXER_MAX_SFX];
static int mixer_sound_count = 0;
static uint32_t mixer_next_handle = 0x1000;
static MixerVoice mixer_voices[MIXER_MAX_VOICES];
static uint64_t mixer_play_count = 0;

#define MIXER_MAX_STREAMS 8
// +audio_rate of service/audio/app.inc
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
	MixerSides sides;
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

// a level set at once, sent toward another, and moved on a frame

static inline void mixer_glide_set(MixerGlide *glide, float to)
{
	glide->now = glide->want = to;
	glide->to_go = 0;
}

static inline void mixer_glide_to(MixerGlide *glide, float to)
{
	if (to == glide->want) return;
	glide->want = to;
	glide->to_go = MIXER_GLIDE;
}

static inline void mixer_glide_on(MixerGlide *glide)
{
	if (!glide->to_go) return;
	glide->now += (glide->want - glide->now) / glide->to_go;
	if (!--glide->to_go) glide->now = glide->want;
}

static inline bool mixer_gliding(const MixerSides *sides)
{
	return sides->left.to_go || sides->right.to_go;
}

// the volume and pan asked, each if it was said, as how loud the two sides
// are, the pan the share of each, all of both in the middle. A volume goes
// past 1.0, to make up for a recording made quiet, the limiter sees to the
// rest. At once as a voice starts, else come to

static void mixer_sides_to(MixerSides *sides, int64_t volume, int64_t pan, bool at_once)
{
	if (volume != MIXER_UNSAID) sides->volume = volume < 0 ? 0.0f : volume > 16 * 65536 ? 16.0f : volume / MIXER_ONE;
	if (pan != MIXER_UNSAID) sides->pan = pan < -65536 ? -1.0f : pan > 65536 ? 1.0f : pan / MIXER_ONE;
	const float left = sides->pan > 0.0f ? sides->volume * (1.0f - sides->pan) : sides->volume;
	const float right = sides->pan < 0.0f ? sides->volume * (1.0f + sides->pan) : sides->volume;
	if (at_once)
	{
		mixer_glide_set(&sides->left, left);
		mixer_glide_set(&sides->right, right);
		return;
	}
	mixer_glide_to(&sides->left, left);
	mixer_glide_to(&sides->right, right);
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
		mix[i * 2] += l * st->sides.left.now;
		mix[i * 2 + 1] += r * st->sides.right.now;
		mixer_glide_on(&st->sides.left);
		mixer_glide_on(&st->sides.right);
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
		mixer_sides_to(&mixer_streams[i].sides, 65536, 0, true);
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

// a frame of a sound that runs round, its last frames faded into its
// first ones, so the frame after its last is the one after those

static inline void mixer_round(const MixerSound *sfx, int at, float *l, float *r)
{
	const int turn = sfx->frames - sfx->seam;
	if (at >= sfx->frames) at = (at - sfx->frames) % turn + sfx->seam;
	const float *src = sfx->samples + at * MIXER_CHANNELS;
	*l = src[0];
	*r = src[1];
	if (at < turn) return;
	const float share = (float)(at - turn) / sfx->seam;
	src = sfx->samples + (at - turn) * MIXER_CHANNELS;
	*l += (src[0] - *l) * share;
	*r += (src[1] - *r) * share;
}

// a frame of a voice from between the frames of its sound, for one at a
// pitch: the mean of four across its step, so what is too high to be heard
// at that pitch is taken out, not folded back down, all four the one for
// a pitch no higher than it was made at

static inline void mixer_between(const MixerVoice *voice, float *l, float *r)
{
	const MixerSound *sfx = voice->sfx;
	const bool one = voice->step.now <= 1.0f;
	const double spread = (voice->step.now - 1.0) * 0.25;
	const float share = one ? 1.0f : 0.25f;
	*l = *r = 0.0f;
	for (int k = 0; k < (one ? 1 : 4); ++k)
	{
		const double at = voice->position + spread * k;
		const int i = (int)at;
		const float f = (float)(at - i);
		float al = 0.0f, ar = 0.0f, bl = 0.0f, br = 0.0f;
		if (voice->wraps)
		{
			mixer_round(sfx, i, &al, &ar);
			mixer_round(sfx, i + 1, &bl, &br);
		}
		else
		{
			const float *src = sfx->samples + (size_t)i * MIXER_CHANNELS;
			if (i < sfx->frames) al = src[0], ar = src[1];
			if (i + 1 < sfx->frames) bl = src[2], br = src[3];
		}
		*l += (al + (bl - al) * f) * share;
		*r += (ar + (br - ar) * f) * share;
	}
}

// a voice's envelope put at the start of a part of it, from the level it
// is at

static void mixer_phase(MixerVoice *voice, int phase, float from)
{
	voice->phase = phase;
	voice->at = 0;
	voice->from = from;
	voice->to = phase == mixer_attack ? 1.0f : phase == mixer_release ? 0.0f : voice->sustain;
	voice->count = phase == mixer_attack ? voice->attack : phase == mixer_decay ? voice->decay
		: phase == mixer_sustain ? voice->hold : voice->release;
}

static inline float mixer_level(const MixerVoice *voice)
{
	if (voice->count <= 0 || voice->from == voice->to) return voice->to;
	const float left = 1.0f - (float)voice->at / (float)voice->count;
	return voice->to + (voice->from - voice->to) * (voice->from > voice->to ? left * left : left);
}

// a voice let go, dying away from the level it is at over so many frames

static void mixer_let_go(MixerVoice *voice, int64_t release)
{
	const float level = voice->delay ? 0.0f : mixer_level(voice);
	voice->release = release;
	voice->held = false;
	voice->delay = 0;
	mixer_phase(voice, mixer_release, level);
}

// the next frames of a voice added into the mix

static void mixer_voice_mix(MixerVoice *voice, float *mix, int frames)
{
	const MixerSound *sfx = voice->sfx;
	if (voice->delay)
	{
		const int64_t wait = voice->delay < frames ? voice->delay : frames;
		voice->delay -= wait;
		mix += wait * MIXER_CHANNELS;
		frames -= (int)wait;
	}
	if (voice->held && (voice->unheard += frames) > MIXER_LEASE) mixer_let_go(voice, voice->release);
	for (int i = 0; i < frames;)
	{
		// on to the part of the envelope it is in, none after the last
		while (voice->count >= 0 && voice->at >= voice->count)
		{
			if (voice->phase == mixer_release)
			{
				voice->sfx = nullptr;
				return;
			}
			mixer_phase(voice, voice->phase + 1, voice->to);
		}
		const int position = (int)voice->position;
		if (position >= sfx->frames)
		{
			if (!voice->wraps)
			{
				voice->sfx = nullptr;
				return;
			}
			voice->position -= sfx->frames - sfx->seam;
			continue;
		}
		// a run of frames with nothing changing but the sound, at the pitch
		// it was made at, is the sound times its gains
		int64_t run = frames - i;
		if (voice->count >= 0 && voice->count - voice->at < run) run = voice->count - voice->at;
		const bool steady = voice->count < 0 || voice->from == voice->to;
		if (!voice->pitched && steady && !mixer_gliding(&voice->sides))
		{
			const int end = voice->wraps && position < sfx->frames - sfx->seam ? sfx->frames - sfx->seam : sfx->frames;
			if (end - position < run) run = end - position;
			const float left = voice->sides.left.now * voice->to, right = voice->sides.right.now * voice->to;
			if (!voice->wraps || position < sfx->frames - sfx->seam)
			{
				const float *src = sfx->samples + (size_t)position * MIXER_CHANNELS;
				for (int k = 0; k < run; ++k)
				{
					mix[(i + k) * 2] += src[k * 2] * left;
					mix[(i + k) * 2 + 1] += src[k * 2 + 1] * right;
				}
			}
			else for (int k = 0; k < run; ++k)
			{
				float l, r;
				mixer_round(sfx, position + k, &l, &r);
				mix[(i + k) * 2] += l * left;
				mix[(i + k) * 2 + 1] += r * right;
			}
			voice->position += (double)run;
			voice->at += run;
			i += (int)run;
			continue;
		}
		// else a frame at a time
		float l, r;
		if (voice->pitched) mixer_between(voice, &l, &r);
		else if (voice->wraps) mixer_round(sfx, position, &l, &r);
		else l = sfx->samples[(size_t)position * 2], r = sfx->samples[(size_t)position * 2 + 1];
		const float level = mixer_level(voice);
		mix[i * 2] += l * level * voice->sides.left.now;
		mix[i * 2 + 1] += r * level * voice->sides.right.now;
		voice->position += voice->pitched ? (double)voice->step.now : 1.0;
		mixer_glide_on(&voice->sides.left);
		mixer_glide_on(&voice->sides.right);
		mixer_glide_on(&voice->step);
		++voice->at;
		++i;
	}
	// a held one turned down to nothing gives up its place in a while, and
	// is started again by its next hold that is heard
	const bool quiet = voice->sides.volume == 0.0f && !mixer_gliding(&voice->sides);
	voice->silent = quiet ? voice->silent + frames : 0;
	if (voice->silent > MIXER_SILENT) voice->sfx = nullptr;
}

// the next frames of the mix, float stereo, each voice and stream added in
// and the whole limited. This is what the device is fed.

static void mixer_mix(float *mix, int frames)
{
	memset(mix, 0, sizeof(float) * MIXER_CHANNELS * frames);
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		if (mixer_voices[v].sfx) mixer_voice_mix(&mixer_voices[v], mix, frames);
	}
	for (int i = 0; i < MIXER_MAX_STREAMS; ++i)
	{
		if (mixer_streams[i].handle) mixer_stream_mix(&mixer_streams[i], mix, frames);
	}
	mixer_limit(mix, frames);
}

// over how many of its last frames a sound is faded into its start as it
// runs round: none if the step from its last frame to its first is no more
// than those it has near there, it was cut to loop

static int mixer_seam(const float *samples, int frames)
{
	if (frames < 64) return 0;
	float most = 0.0f, step = 0.0f;
	for (int c = 0; c < MIXER_CHANNELS; ++c)
	{
		const float jump = fabsf(samples[c] - samples[(frames - 1) * MIXER_CHANNELS + c]);
		if (jump > step) step = jump;
		for (int i = 1; i < 32; ++i)
		{
			const float a = fabsf(samples[i * MIXER_CHANNELS + c] - samples[(i - 1) * MIXER_CHANNELS + c]);
			const int at = frames - i;
			const float b = fabsf(samples[at * MIXER_CHANNELS + c] - samples[(at - 1) * MIXER_CHANNELS + c]);
			if (a > most) most = a;
			if (b > most) most = b;
		}
	}
	if (step <= most * 1.5f) return 0;
	return frames / 4 < MIXER_SEAM ? frames / 4 : MIXER_SEAM;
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
	mixer_sounds[mixer_sound_count].seam = mixer_seam(samples, frames);
	mixer_sound_count++;
	return handle;
}

static MixerVoice *mixer_voice_find(int64_t id)
{
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		if (mixer_voices[v].sfx && mixer_voices[v].id == id) return &mixer_voices[v];
	}
	return nullptr;
}

// a place for a voice as loud as loud: a free one, or with none the
// quietest of those that play by themselves, the longest playing of
// them if as quiet, never a held one, nor one louder than it; or none

static MixerVoice *mixer_voice_place(float loud)
{
	MixerVoice *best = nullptr;
	float least = 0.0f;
	for (int v = 0; v < MIXER_MAX_VOICES; ++v)
	{
		MixerVoice *voice = &mixer_voices[v];
		if (!voice->sfx) return voice;
		if (voice->held) continue;
		float heard = voice->sides.volume;
		if (voice->phase == mixer_release) heard *= mixer_level(voice);
		if (heard > loud) continue;
		if (best && (heard > least || (heard == least && voice->started > best->started))) continue;
		best = voice;
		least = heard;
	}
	return best;
}

static inline int64_t mixer_said(int64_t value, int64_t other)
{
	return value == MIXER_UNSAID ? other : value < 0 ? 0 : value;
}

static inline float mixer_pitch(int64_t pitch)
{
	const float step = pitch == MIXER_UNSAID ? 1.0f : pitch / MIXER_ONE;
	return step < 0.0625f ? 0.0625f : step > 16.0f ? 16.0f : step;
}

// the most microseconds a time is taken to be, an hour
#define MIXER_LONGEST 3600000000ll

static inline int64_t mixer_time(int64_t us, int64_t other)
{
	us = mixer_said(us, -1);
	if (us < 0) return other;
	return MIXER_FRAMES(us < MIXER_LONGEST ? us : MIXER_LONGEST);
}

// a voice started: from its offset, past the end of the sound run round
// from its start, for its duration, running round as often as that takes,
// or to the end of the sound if none was said; held, till it is let go.
// Its envelope is within its duration, its release done as that is, made
// shorter, all of it alike, if it is longer. A start or an end part way
// through the sound is eased if no attack or release was said

static void mixer_start(const MixerAsk *ask, bool held)
{
	const MixerSound *sfx = mixer_find((uint32_t)ask->sound);
	MixerSides sides;
	memset(&sides, 0, sizeof(sides));
	sides.volume = 1.0f;
	mixer_sides_to(&sides, ask->volume, ask->pan, true);
	if (!sfx || sfx->frames <= 0 || sides.volume == 0.0f) return;
	MixerVoice *voice = mixer_voice_place(held ? 16.0f : sides.volume);
	if (!voice) return;
	memset(voice, 0, sizeof(MixerVoice));
	voice->sfx = sfx;
	voice->id = ask->voice;
	voice->started = ++mixer_play_count;
	voice->held = held;
	voice->sides = sides;
	mixer_glide_set(&voice->step, mixer_pitch(ask->pitch));
	voice->pitched = voice->step.now != 1.0f;
	const int64_t offset = mixer_time(ask->offset, 0) % sfx->frames;
	voice->position = (double)offset;
	voice->delay = mixer_time(ask->delay, 0);
	const int64_t ends = (int64_t)ceil((sfx->frames - offset) / (double)voice->step.now);
	const int64_t said = mixer_time(ask->duration, -1);
	const int64_t length = said < 0 ? ends : said;
	voice->timed = said >= 0;
	voice->wraps = held || length > ends;
	voice->attack = mixer_time(ask->attack, offset ? MIXER_EASE : 0);
	voice->decay = mixer_time(ask->decay, 0);
	voice->sustain = mixer_said(ask->sustain, 65536) / MIXER_ONE;
	if (voice->sustain > 1.0f) voice->sustain = 1.0f;
	voice->release = mixer_time(ask->release, held || length != ends ? MIXER_EASE : 0);
	voice->hold = -1;
	if (!held)
	{
		const int64_t all = voice->attack + voice->decay + voice->release;
		if (all > length)
		{
			voice->attack = voice->attack * length / all;
			voice->decay = voice->decay * length / all;
			voice->release = voice->release * length / all;
		}
		voice->hold = length - voice->attack - voice->decay - voice->release;
	}
	mixer_phase(voice, mixer_attack, 0.0f);
}

// a voice that is playing made as loud, from the side and at the pitch
// that was said

static void mixer_voice_to(MixerVoice *voice, const MixerAsk *ask)
{
	voice->unheard = 0;
	mixer_sides_to(&voice->sides, ask->volume, ask->pan, false);
	if (ask->pitch == MIXER_UNSAID) return;
	const float step = mixer_pitch(ask->pitch);
	if (step == voice->step.want) return;
	mixer_glide_to(&voice->step, step);
	voice->pitched = true;
	// lasting as long as was said, it may now come to the end of the sound
	if (voice->timed) voice->wraps = true;
}

// all that is asked of a voice, with no answer: play, a sound by itself for
// as long as it lasts; hold, a voice kept going, started if it is not, made
// as said if it is, and said again before MIXER_LEASE is out, so who holds
// it says the one thing each time and need not know; change, one that is
// playing, or a stream, by its handle; release, let go to die away over its
// release, or the one said; stop, at once, eased. A voice that has ended
// is no fault, it is past changing

static void mixer_voice(const MixerAsk *ask)
{
	MixerVoice *voice = mixer_voice_find(ask->voice);
	switch (ask->op)
	{
	case mixer_op_play:
		mixer_start(ask, false);
		break;
	case mixer_op_hold:
		// a voice made to play another sound lets go of the one it had
		if (voice && voice->sfx->handle != (uint32_t)ask->sound)
		{
			voice->id = 0;
			mixer_let_go(voice, MIXER_EASE);
			voice = nullptr;
		}
		if (!voice)
		{
			mixer_start(ask, true);
			break;
		}
		voice->release = mixer_time(ask->release, voice->release);
		mixer_voice_to(voice, ask);
		// one dying away rises again from where it is, eased if it had no
		// attack
		if (!voice->held)
		{
			voice->held = voice->wraps = true;
			voice->hold = -1;
			mixer_phase(voice, mixer_attack, mixer_level(voice));
			if (voice->count < MIXER_EASE) voice->count = MIXER_EASE;
		}
		break;
	case mixer_op_change:
		if (voice) mixer_voice_to(voice, ask);
		// a stream's handle is 32 bits, what is more is a voice that has ended
		else if (ask->voice > UINT32_MAX) break;
		else if (MixerStream *st = mixer_stream_find((uint32_t)ask->voice)) mixer_sides_to(&st->sides, ask->volume, ask->pan, false);
		break;
	case mixer_op_release:
		if (voice && voice->phase != mixer_release) mixer_let_go(voice, mixer_time(ask->release, voice->release));
		break;
	case mixer_op_stop:
		if (voice && !(voice->phase == mixer_release && voice->count - voice->at <= MIXER_EASE)) mixer_let_go(voice, MIXER_EASE);
		break;
	}
}

// what was asked as it came, so many bytes of it: fields the asker did not
// send are ones it did not say

static void mixer_asked(const void *data, int64_t size)
{
	MixerAsk ask;
	int64_t *fields = (int64_t*)&ask;
	for (size_t i = 0; i < sizeof(ask) / sizeof(int64_t); ++i) fields[i] = MIXER_UNSAID;
	if (size < (int64_t)(2 * sizeof(int64_t))) return;
	memcpy(&ask, data, size < (int64_t)sizeof(ask) ? (size_t)size : sizeof(ask));
	if (ask.voice > 0) mixer_voice(&ask);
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
