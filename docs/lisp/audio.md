# Sound

A sound that is there, a recording, is played. A sound that is made as it
goes is streamed. An app says the once what it wants of the first, and has
nothing to feed, to time or to look after; only of the second does it, or
the library it uses, make each piece.

## Who Does What

| who | does |
| --- | --- |
| the app | says what is to be heard: which sound, from where in it, for how long, its envelope, how loud, which side, its pitch; and changes it as it plays, if it wants to |
| the audio service, `@Audio`, `service/audio/` | loads each recording into the host the once, however many apps play it, counts who holds it, and hands what is asked on to the host as it came |
| the host, `src/host/mixer.h` | plays: all that was asked of every sound, to the sample, and every stream, into the one mix, limited, on the sound device's own thread |

The host does the work for it has the only clock that is never late. A task
is run when the ones before it let go, so what a task has to do in time, the
next piece of a loop, the end of a fade, is late on a node that is busy, and
late is heard, a click or a gap. The mixer is called by the device itself.

A command is one message and has no answer. The app names the voice, so it
has the handle before the sound has begun, and a sound costs its frame the
sending of a message, about 8 microseconds.

## Recordings

```vdu
(import "service/audio/app.inc")

(sfx-load file) -> :nil | sound
(sfx-free sound)
(sfx-play sound [options]) -> :nil | voice
(sfx-hold voice sound [options]) -> :nil | voice
(sfx-change voice [:volume v :pan p :pitch n]) -> :nil | voice
(sfx-release voice [seconds]) -> :nil | voice
(sfx-stop voice) -> :nil | voice
(sfx-side off right) -> (side far)
(sfx-heard off right half) -> (heard side)
```

`(sfx-side)` and `(sfx-heard)` are for a sound in a world: given the way to it
from who hears it and the way to their right, its `:pan` and how far off it is,
or how loud it is, half as loud so far off as `half`, and its `:pan`. How a
sound fades is an app's own to say where that is not how.

`(sfx-load)` and `(sfx-free)` are the two of these that wait for an answer, so
an app loads its sounds as it starts and lets go of them as it closes. A file
that is not there, or no audio service, is `:nil`, and every other call takes a
`:nil` and does nothing, so an app has no test of its own for a machine with no
sound.

Each option may be left out, and a sound with none is the whole of it, as it
was recorded. Times are seconds, and any kind of number will do.

| option | is | if not said |
| --- | --- | --- |
| `:offset` | where in the sound it begins, round from its end if past it | its start |
| `:duration` | how long it lasts | to its end |
| `:delay` | how long from now it begins | at once |
| `:adsr` | a list, attack, decay, sustain from 0 to 1, release | all of it, no envelope |
| `:volume` | how loud, over the envelope, 1 as it was recorded, more for one recorded quiet | 1 |
| `:pan` | from -1, the left, to 1, the right | 0, the middle |
| `:pitch` | 1 as it was recorded, 2 an octave up, a half one down, from a 16th to 16 | 1 |

### What is seen to without being asked

* A sound told to last longer than there is of it runs round from its end to
  its start, as often as that takes. One that was cut to loop does it as it
  is; any other has its last 10 ms faded into its first.

* A sound cut part way in or part way out is eased over 3 ms, so it does not
  click, unless its envelope does it already.

* The envelope is within the duration: the release ends as the sound does. One
  too long for its duration is made to fit. The attack rises in a straight
  line; the decay and the release fall fast and then slower, as a sound dies
  away.

* Played faster than it was recorded, what would be too high to hear is taken
  out, so it does not ring.

* A volume, a pan or a pitch that is changed is come to over 50 ms.

* The whole mix looks a little ahead and is turned down before it would be
  too loud, so no app keeps count of how much it plays at once.

### A sound played

```vdu
;a thud
(sfx-play thud :volume loud :pan side)

;a section of a long recording, from a place in it at random, never twice the
;same: a building coming down
(sfx-play collapse :offset (* (rnd-unit) +collapse_long) :duration long
	:adsr (list rise 0 1 die) :volume loud :pan side)

;a sonar's echo, as late as its stone is far, sent as the ping is
(sfx-play echo :delay (/ far +sound_speed) :pan side :volume near)
```

### A sound held

An engine, a tank's tracks, thrust: it goes on, round and round, till it is
let go of. `(sfx-hold)` starts it, changes it and keeps it, the one call said
each frame with how it is to be now:

```vdu
(setq roar (sfx-hold roar thrust :volume loud :pitch revs :adsr shape))
...
(sfx-release roar)
```

* The first has a voice of `:nil` and gives the one to say again.

* One that is let go dies away over its release, and held again before it has
  gone comes up from where it was.

* One not heard of for a second is let go by the host: its app has closed,
  has stopped, or stands still. So an app that fails leaves nothing playing.

* One with a volume of 0 takes no voice, so a thing too far off to hear may
  be held the same as a near one. It starts again as it is heard.

`Loop`, `lib/audio/loop.inc`, is an engine of three of them: two half the loop
apart, fading from one to the other, so it is never heard come round, and the
third a little late, its echo. Trench's and Drive's are each a `Loop`.

### How many

64 play at once. With all of them taken a new one has the place of the
quietest, never of one that is held, and is not played if it would be the
quietest itself.

## Streams

For what is made as it goes, and so is not there to be loaded: a song
mixed from its notes, a film's sound, a voice from far away, an emulator's, an
app's own mix. Each piece is 16 bit samples, written a little ahead of what
is heard.

```vdu
(audio-stream-open-rpc [rate channels]) -> :nil | stream
(audio-stream-write-rpc stream data)
(audio-stream-left-rpc stream) -> :nil | frames
(audio-stream-close-rpc stream)
(sfx-change stream [:volume v :pan p])
```

Who makes it has finished it: its envelope, its pitch and its mixing are in the
samples. All that is left to change of one is how loud it is and which side it
is on, by its handle, as a voice's are.

8 at once, each of its own rate, 8000 to 48000, and 1 or 2 channels. One starts
with 60 ms written, and again so after it has run dry. One not written to for 5
seconds is closed.

Which is it? If there is a file of it, it is a sound to play, however long and
however many pieces of it are heard. An app that finds itself feeding a
recording to a stream is doing the host's work.

## The Host

`src/host/mixer.h` is all of the mixing, with no library under it, and each
driver is a device, a lock and a reader of files over it: SDL3's,
`audio_sdl3.cpp`, SDL2's, `audio_sdl.cpp`, and ALSA's, `audio_alsa.cpp`, for a
machine with no desktop under it. So a sound is the same on every one. The
microphone is of the first and the last, not of SDL2's.

A command is a `MixerAsk`, 13 whole numbers of 64 bits: what is asked, the
voice, the sound, and the rest in microseconds and in 65536ths. It is the tail
of the message the app sent, `+audio_voice` of `service/audio/app.inc`, so the
service does not read it.

64 voices take about a quarter of one percent of a core of an Apple M4 Max as
they were recorded, and under three percent with every one at a pitch.

Tests: `system/test_audio_service`, what each call sends, to a stand in for the
service.
