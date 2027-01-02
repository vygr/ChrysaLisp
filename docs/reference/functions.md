# Functions

### Body

```code
(Body world thing [scale ox oy]) -> comp

the figure is where a thing of a world is, lib/physics/world.inc: its
x and y times scale, 1 if not said, plus ox and oy, and turned about z
as it tumbles. The rostrum's world goes on first each tick,
:ros_world, so this has where it is now. Over when the thing goes; a
thing's number is used again for the next made, so one that goes as
the figure stays is told, (def body 'thing :nil)
```

### CPM-info

```code
(CPM-info stream) -> (width height type) | (-1 -1 -1)
```

### CPM-load

```code
(CPM-load stream) -> :nil | canvas
```

### CPM-save

```code
(CPM-save canvas stream type [rle lz4 ident]) -> canvas
```

### CWB-info

```code
(CWB-info stream) -> (width height type) | (-1 -1 -1)
```

### CWB-load

```code
(CWB-load stream [scale]) -> :nil | canvas

each pixel is scale by scale samples, default 1
```

### Cues

```code
(Cues comp ...) -> comp

the components each in turn, the next when the last is over. The cue
list of the one figure, what it is to do and in what order
```

### Custom

```code
(Custom fnc [then]) -> comp

a routine, (fnc figure dt), that says :t to go on
```

### Emit

```code
(Emit rate fnc [secs then]) -> comp

(fnc figure) so many times a second, to make sparks, bubbles, bits of
mail, what it likes. For ever, or for so many seconds. Its rate can be
changed as it goes, (def comp 'rate rate)
```

### FLM-info

```code
(FLM-info stream) -> (width height type) | (-1 -1 -1)
```

### FLM-load

```code
(FLM-load stream) -> :nil | canvas
```

### Follow

```code
(Follow line secs [ease then wait]) -> comp

x and y go along a path, x y x y, over those seconds by that ease, after
waiting so many. An ease that goes past the ends stays on the line
```

### JPG-info

```code
(JPG-info stream) -> (width height type) | (-1 -1 -1)
```

### JPG-load

```code
(JPG-load stream) -> :nil | canvas
```

### Morph

```code
(Morph from to) -> morph

the two outlines made ready, a list of (closed start change) for each
line. (morph-at) gives the outline at a part of the way
It is made in the one turn of a tween that starts, on the node the GUI
is on, and of words it is long: the GUI is let in at each line
```

### PNG-info

```code
(PNG-info stream) -> (width height type) | (-1 -1 -1)
```

### PNG-load

```code
(PNG-load stream) -> :nil | canvas
```

### PNG-save

```code
(PNG-save canvas stream) -> canvas

the canvas as a PNG of 8 bits of red, green, blue and alpha, the rows
filtered by none, a stage of a pipeline each as the load is: its rows,
deflate and the chunks
```

### Points

```code
(Points to secs [ease then wait]) -> comp

the outline to another whose points are its own, each point straight to
its place, over those seconds by that ease, after waiting so many: a
chart's line, a graph, a mesh that keeps its points. A line with more
points grows them out of its last, one with fewer drops its end, a line
it had not is there from the first. A corner stays one all the way, where a Tween's
morph spreads the points along the line and slides it
```

### Rate

```code
(Rate key rate [accel secs then]) -> comp

the attribute changes by so much a second, and that by so much a second.
For ever, or for so many seconds. Its rate can be changed as it goes,
(def comp 'rate rate)
```

### S

```code
a double to a slot the pixel shader reads, as the nearest single, and

a single it gave to a double
```

### SVG-info

```code
(SVG-info stream) -> (width height type) | (-1 -1 -1)
```

### SVG-load

```code
(SVG-load stream [scale most_w most_h]) -> :nil | canvas

the picture drawn at scale times its pixels and made its own size, or
given most_w, and most_h, drawn straight at the size that fits, no
larger than its own, as a preview wants it: no pixels made to be
thrown away
```

### Shake

```code
(Shake key size secs [then]) -> comp

the attribute jolted about what it was, up to size either way, dying
away over those seconds, then back where it was. A jolt, on a group of
all there is a camera shake
```

### TGA-info

```code
(TGA-info stream) -> (width height type) | (-1 -1 -1)
```

### TGA-load

```code
(TGA-load stream) -> :nil | canvas
```

### TGA-save

```code
(TGA-save canvas stream type) -> canvas

a canvas as a .tga, not packed, 32 bits a pixel whatever type is,
the top row first. It is the pixels as they are with a header of 18
bytes before them, so it is quick, and most things that show
pictures show it
```

### Tie

```code
(Tie other keys [offset scale]) -> comp

each of these attributes is that of another figure, times scale and
plus offset, as long as the other is there. When it goes this is over
```

### Tween

```code
(Tween key to secs [ease then wait]) -> comp

the attribute goes from what it is when this starts to that value, over
those seconds by that ease, after waiting so many seconds
```

### WAV-head

```code
(WAV-head stream rate) -> stream

the head of a 16 bit mono file whose length is not known yet
```

### WAV-info

```code
(WAV-info stream) -> (rate channels bits byte_count) | (-1 -1 -1 -1)

the stream is left at the first sample
```

### WAV-tail

```code
(WAV-tail stream rate byte_count) -> stream

the length put in the head, once it is known
```

### Wait

```code
(Wait secs [then]) -> comp

nothing for so many seconds, then it is over
```

### Wave

```code
(Wave key size period [phase secs then]) -> comp

the attribute swings about what it was by size, each swing so many
seconds. For ever, or for so many seconds and then back where it was
```

### XML-parse

```code
(XML-parse stream fnc_in fnc_out fnc_text)

each element to (fnc_in name keys vals) as it opens, its attributes,
and to (fnc_out name) as it closes, and each run of text to (fnc_text
text), in the order they are in the stream. keys and vals are the
parser's own, cleared for the next element, a callback that keeps
them keeps a copy. Values and text with their entities made what they
stand for, (xml-entities); the tokens are of lib/text/xml.vp. An element
still open at the end of the stream, a file cut short, is closed there,
the last opened first, as near as it can be taken
```

### aac-block

```code
(aac-block decoder packet) -> (channel ...) | :nil

the channels of a raw data block, the elements read till END, and how
many bits it took
```

### aac-book-values

```code
(aac-book-values kind) -> (values kind)

of a book, each code's values for the native reader, lib/media/lisp.vp
media_aac_values: 6 bits each and 16 more than it is, the first highest,
signed as the book has them; and what kind of book it is to that reader
```

### aac-channel

```code
(aac-channel reader info rate_index [common]) -> channel

an individual channel stream: its gain, window, unless it has the one
of its pair, sections, scales, pulses, TNS and spectrum
```

### aac-config

```code
(aac-config setup) -> :nil | (type rate_index rate channels sbr ps)

what an AudioSpecificConfig says: the object type, the index of its
rate, the rate, the channels, and if SBR and parametric stereo are
there, HE-AAC and its v2, the core then the type, ps :no if it is said
not to be, :nil if it is not said. They are said first, their types
before the core's, or after its config by the sync extensions, which a
decoder of AAC-LC alone does not read
```

### aac-decode

```code
(aac-decode decoder packet) -> ((doubles) ...)

the 1024 samples of each channel of a packet
```

### aac-decoder

```code
(aac-decoder config) -> decoder

what a channel carries from one block to the next: the half of its
window that overlaps the next, and the shape of its window. The native
of the DCT-IV is taken now, not as this is read
```

### aac-dequant

```code
(aac-dequant channel tables) -> doubles

the 1024 lines of a channel, each |v|^(4/3) by the gain of its band,
the pulses added to them first; noise and intensity bands left 0
```

### aac-descriptor

```code
(aac-descriptor str at) -> (tag len body_at)

a descriptor of an esds, its tag, and its length of 1 to 4 bytes of
7 bits each, the top bit set but in the last
```

### aac-esds

```code
(aac-esds str) -> :nil | str

the AudioSpecificConfig of what is in an esds box, past its version
```

### aac-huff

```code
(aac-huff reader table) -> index

the code next, what it stands for, by the native reader of a book's
table, lib/media/lisp.vp media_huff
```

### aac-ics-info

```code
(aac-ics-info reader rate_index) -> info

its window, its shape, how many bands are coded, and the groups of
short windows, how many windows in each, and the bands' bounds
```

### aac-imdct

```code
(aac-imdct decoder lines info channel) -> doubles

the 1024 samples of a channel's lines: the IMDCT, windowed, its first
half added to what the block before left, its second half left
```

### aac-noise

```code
(aac-noise channel lines tables decoder)

each band of noise filled, random lines of the band's energy
```

### aac-pulses

```code
(aac-pulses reader) -> (start (offset amp) ...)
```

### aac-root

```code
(aac-root x n) -> double

the nth root of a double of 1 or more, by Newton's steps, from above it,
so each is less than the one before till it is there: a step that is
not less ends it, as the last bit may go to and fro
```

### aac-sbr

```code
(aac-sbr decoder element) -> sbr

the SBR of an element, made as it is first wanted
```

### aac-scales

```code
(aac-scales reader info sections global) -> ((scale ...) ...)

the scale of each band of each group: of a spectral book, from the
global gain by the differences; of intensity, its position; of noise,
its energy, the first of 9 bits of its own
```

### aac-sections

```code
(aac-sections reader info) -> ((book ...) ...)

the book of each band of each group, in runs
```

### aac-spectrum

```code
(aac-spectrum reader info sections) -> nums

the 1024 quantised lines, of a long window, or of 8 short ones one
after the other, 128 each. A group's lines are sent band by band, each
band of each of its windows in turn
each band of each window by the native reader, lib/media/lisp.vp
media_aac_values
```

### aac-stereo

```code
(aac-stereo left right l_lines r_lines tables)

of a pair: M/S, L = M + S and R = M - S, sent only with a common
window, :ms :nil without one; and intensity, R the L of the band by
its position, its sign by its book and by the M/S mask, by the right's
window, which is the left's when common
```

### aac-tables

```code
(aac-tables) -> tables

made the once, as the first decoder is
```

### aac-tns

```code
(aac-tns reader info) -> (((length direction (coef ...)) ...) ...)

the filters of each window, each over so many bands down from the top,
its direction and its coefficients, as the indices they were sent as
```

### aac-tns-apply

```code
(aac-tns-apply channel lines rate_index)

each filter of each window, its parcor coefficients to those of a
filter, run over its bands, up or down
```

### aac-track-config

```code
(aac-track-config track) -> :nil | config

of a sound track of an mp4, from its esds, or one in a QuickTime wave,
or as Matroska has it, the AudioSpecificConfig alone, :asc
```

### aac-type

```code
(aac-type reader) -> type
```

### aac-unfold

```code
(aac-unfold decoder lines n) -> doubles
```

### aac-windows

```code
(aac-windows n) -> (sine kbd)

the rising halves of the windows, alpha 4 for the long, 6 for the short
```

### abi

```code
(abi) -> sym
```

### ac3-aht

```code
(ac3-aht decoder reader channel) -> doubles

the mantissas of a channel of AHT for all 6 blocks, all sent in the
first: the gains of the gain adaptive quantisation read here, then by
the native reader, lib/media/lisp.vp media_ac3_aht, each bin by its high
efficiency bap, 0 noise, 1 to 7 a vector of 6 by one code, 8 and more 6
numbers, the DCT of 6 back across the blocks, by 2^-exponent, the
exponents the same in all 6: a doubles of 6 blocks of 256
```

### ac3-aht-coeffs

```code
(ac3-aht-coeffs decoder reader channel blk) -> doubles

a block's coefficients of a channel of AHT, its mantissas read in the
first block, by 2^-exponent
```

### ac3-bands

```code
(ac3-bands reader blk eac3 start end default struct) -> (struct sizes)

which subbands of 12 bins are in the band before, of coupling or of
spectral extension, read or left as they were, and the bands' sizes
```

### ac3-bap

```code
(ac3-bap decoder psd mask start end snr tab) -> bap

the bits of each mantissa, the address of the power above the mask,
by the table of AC-3 or of AHT. Native, lib/media/lisp.vp media_ac3_bap
```

### ac3-block

```code
(ac3-block decoder reader header blk) -> (doubles ...)

a block: its strategies, coupling, exponents, the bit allocation where
it changes, and the mantissas, made coefficients, those of the coupled
channels by their coordinates; a doubles of 256 a channel, 1 to fbw and
the LFE, by 2^-exponent
```

### ac3-bsi

```code
the rest of AC-3's: dialogue level, compression, language, production,

time codes or the other syntax of id 6, and more to step over
```

### ac3-decoder

```code
(ac3-decoder header) -> decoder

what is carried from block to block, and frame to frame, of each
channel: 0 the coupling channel, 1 to fbw the full ones, fbw+1 the LFE
```

### ac3-drc

```code
(ac3-drc code) -> double

a gain of dynamic range, 2^x by 1 to 2 in 32nds, x signed of 3 bits
```

### ac3-eac3-bsi

```code
the rest of E-AC-3's header, its stream id, dialogue level and

compression, the channel map of a dependent stream, mixing and
information metadata, all stepped over
```

### ac3-frame

```code
(ac3-frame decoder packet) -> ((doubles ...) ...)

the samples of a frame, 256 a block a channel, each channel's blocks
one after another: the header, the frame's strategies, and each
block's coefficients through the IMDCT of 512, or two of 256 where a
channel switched to short blocks, the KBD window of alpha 5, and half
overlapped with the block before, as A/52 has it in its halves
```

### ac3-frame-info

```code
(ac3-frame-info reader header) -> header

of E-AC-3, the strategies for all the blocks of a frame: which syntax
each block has, coupling, the exponent strategy of each channel in
each block, AHT, SNR offset, and what is stepped over
```

### ac3-grouped

```code
(ac3-grouped codes per levels) -> (double ...)

the levels of each code of a grouped bap, per to a code, of a code v the
first v mod levels, the next of v by levels, the last what is left, in
the order a list of them is popped, the last first
```

### ac3-groups

```code
(ac3-groups reader strategy groups prev) -> (exp ...)

exponents sent as differences of 5 values, 3 to 7 bits, each from the
one before, each so many bins wide by its strategy
```

### ac3-header

```code
(ac3-header reader) -> :nil | header

the sync word, and what the frame is: AC-3 if the stream id is 10 or
less, E-AC-3 if 11 to 16; the size of the frame in bytes, the rate,
the blocks, the channels and if there is an LFE. What is only to
inform or to mix is stepped over
of AC-3 ids 9 and 10 are its half and quarter rates, not here, the
masking of the bit allocation by the rate's own bands
```

### ac3-mantissas

```code
(ac3-mantissas decoder reader channel groups) -> doubles

the coefficients of a channel's bins, each its mantissa by 2^-exponent:
bap 1 2 and 4 are levels sent three or two to a code, those codes
shared by the channels of the block, groups; 3 and 5 levels of 3 and 4
bits; 6 to 15 numbers of so many bits; 0 is dither or nothing. Read by
the native reader, lib/media/lisp.vp media_ac3_mantissas
```

### ac3-mask

```code
(ac3-mask decoder band_psd start end fast_gain lfe dba) -> mask

the masking curve of each band: the excitation by fast and slow leaks
and low frequency compensation, the hearing threshold, native, lib/media/
lisp.vp media_ac3_mask, and the deltas
```

### ac3-psd

```code
(ac3-psd exps start end) -> (psd band_psd)

the power of each bin from its exponent, and of each band, the first 28
bins a band each, the bins of the others added as logs are, by the
table. Native, lib/media/lisp.vp media_ac3_psd
```

### ac3-spx

```code
(ac3-spx decoder header out)

the bins of spectral extension of each channel using it: the bins from
its start copied up, again from the start each time the copying comes
to where they are copied to, each band blended with noise to the
energy it is said to have, and a notch where a copy begins
```

### ac3-stereo

```code
(ac3-stereo decoder chans) -> (left right)

the full channels of a frame made two, as 16 bit samples are: by
-2^24, the sign the standard's, the size of mantissas by 2^-exponent
through the IMDCT as 16 bit samples, matched to afconvert's decode;
and of more than two the centre and the surrounds in
each side at 0.707, the sum held to full scale; the LFE left out
```

### action-failed

```code
(action-failed err)

an action's error, told of: printed. An app or a test may have its own,
it is looked up as it is called
```

### action-maximise

```code
step zoom up to +zoom_max (3x)
```

### action-minimise

```code
step zoom down to +zoom_min (1x)
```

### action-mouse-button-down

```code
the host gives the number of the one button, not those held
```

### action-msg

```code
(action-msg target_id source_id) -> msg

an action event, for the id of a view or an event of an app's, from a view
```

### action-pointer

```code
a pen or a finger. It goes to the view it is on, or the one it went

down on while it is down. The mouse is not moved by it
```

### action-quit

```code
launch logout app. A desktop never seen, -hidden, a test's, has nobody to

ask: its host says so, x 1, as SDL makes a TERM signal a quit, and all its
apps are closed and it goes, the node with it
```

### action-resized

```code
the host window is a new size, kept when it has been so for a while
```

### action-shown

```code
the host window is on show again
```

### adam-go

```code
(adam-go rlg vals to bufs rate least most)
```

### adam-make

```code
(adam-make params) -> state

the state of Adam for params, (means squares beta1^t beta2^t), the
means 0 and of the params' kind
```

### adam-step

```code
(adam-step params grads state rate) -> params

the params a step of Adam down their gradients, of their kind, in
place, at rate, a double, the state moved on with them
```

### adler32

```code
(adler32 data [adler]) -> adler
```

### adpcm-ima-block

```code
(adpcm-ima-block str channels) -> (left right)

a block of IMA ADPCM, as WAV has it
```

### adpcm-ms-block

```code
(adpcm-ms-block str channels coefs) -> (left right)

a block of Microsoft ADPCM
```

### adpcm-ms-coefs

```code
(adpcm-ms-coefs extra) -> (coef1 coef2 ...)

the pairs of coefficients a format of Microsoft ADPCM says, after its
samples a block and how many pairs, or the seven every one has
```

### adpcm-pcm

```code
(adpcm-pcm str channels bits) -> (left right)

PCM of 8 bits, offset by 128, or of 16 or 24 signed, low byte first,
channels one after another in each frame
```

### aead-open

```code
(aead-open key nonce aad sealed) -> :nil | str
```

### aead-open-lisp

```code
(aead-open-lisp key nonce aad sealed) -> :nil | str
```

### aead-seal

```code
(aead-seal key nonce aad data) -> str
```

### aead-tag

```code
the tag of what was encrypted and what goes with it. The key of the

tag is the start of block 0 of the stream, and is for this nonce
alone. Each of the two is made up with 0 to a whole 16 bytes, and
how long they were comes last
```

### aes-block

```code
(aes-block keys block) -> str
```

### aes-count

```code
(aes-count counter n) -> str

the counter n blocks on, its last 4 bytes counted up, high first
```

### aes-ctr

```code
(aes-ctr keys counter data) -> str
```

### aes-key

```code
(aes-key key) -> keys

the round keys, 4 numbers of 32 bits a round, as a str
```

### aes-sbox

```code
(aes-sbox) -> str

what each byte becomes, its inverse in the field turned by the affine
map of the standard: 3 is a generator, so its powers and their
logarithms give each inverse
```

### aes-sub

```code
each byte of a word through the box
```

### aes-tables

```code
(aes-tables) -> str

the four tables of a round, 256 numbers of 4 bytes each, then the box
itself, as the native code wants them. A byte of row r of a column
goes to the four rows as the column mixing has it
```

### aes-xtime

```code
b times x in the field of AES
```

### age

```code
(age path) -> 0 | time seconds
```

### agent-edits?

```code
(agent-edits? line) -> :nil | :t

does a command line end in an edit
```

### agent-names

```code
(agent-names line) -> (str ...)

the command of each part of a pipe
```

### agent-picture?

```code
(agent-picture? path) -> :nil | :t
```

### agent-piece

```code
(agent-piece line) -> (from to)

what is in quotes in a show: the text its first line has, :nil if none is said, and the one of the line after its last
```

### agent-refuses

```code
(agent-refuses line [edits]) -> :nil | str

why a command line is not run, :nil if it may be: of one that edits, what comes before that
```

### agent-run

```code
(agent-run line lambda) -> str

what a command line prints, run to its end, or for as long as it may go on, or till (agent_wait) gives :stop
```

### agent-shows

```code
(agent-shows line) -> :nil | (path ...)

the pictures a command line would have shown, if it is a show
```

### agent-words

```code
(agent-words str) -> (str ...)

the words of a command, but not what is in quotes
```

### ahx-audio

```code
(ahx-audio player voice)

what a voice gives the mixer, hvl_set_audio: its volume, its step if its
period changed, and its buffer if its waveform did, the waveform
repeated to 640, and so its ring's
```

### ahx-clip

```code
(ahx-clip v) -> num

a filter's value, 8.16, held to a byte's range
```

### ahx-delayed

```code
(ahx-delayed player voice)

a frame of a note delay: its step read once its wait is over
```

### ahx-delta

```code
(ahx-delta player period) -> num

the step a frame, 16.16, round a buffer of 640, of an Amiga's period
```

### ahx-filter-block

```code
(ahx-filter-block wave freq mids lows) -> (low high)

a block of the waveforms filtered by one of the filters, low and high
passed, each wave from where its filter was left, (mids lows)
```

### ahx-frame

```code
(ahx-frame player voice)

a frame of a voice, hvl_process_frame: a delayed note, a cut, its
envelope, slides, vibrato, its instrument's list, the square and the
filter moved, and the waveform and the period it plays at
```

### ahx-frames

```code
(ahx-frames player) -> frames

how long a frame of the replayer is, 50 a second times the song's
speed, whole frames of the rate
```

### ahx-fx1

```code
(ahx-fx1 player voice fx param)

a step's effects of the song and the volume, the first of three passes
```

### ahx-fx2

```code
(ahx-fx2 voice fx param note) -> note

a step's slides to a note, the second pass, and the note left to play
```

### ahx-fx3

```code
(ahx-fx3 player voice fx param)

a step's other effects, the third pass
```

### ahx-instrument

```code
(ahx-instrument voice ins)

a voice set going by an instrument: its envelope, waveform, vibrato,
square and filter from it, and its list from the start
```

### ahx-note-delay

```code
(ahx-note-delay player voice fx param) -> :go | :held | :done

an effect's note delay, EDx: :held, the step left to a later frame of
the row, :done, come to again now its wait is over, else :go
```

### ahx-pans

```code
(ahx-pans) -> (left right)

the 256 of each side's share of a pan, a quarter of a sine, as the
replayer works them out
```

### ahx-period

```code
(ahx-period voice note fixed) -> period

the period a voice plays a note of its own at: on the track's note and
its transpose, or fixed, not, and with the slides and the vibrato
```

### ahx-player

```code
(ahx-player player song) -> player

a player of an AHX or a HivelyTracker's: a voice each of its channels, a
buffer each of the mixer's, and one each for their rings after them
```

### ahx-plist-fx

```code
(ahx-plist-fx voice fx param)

a command of an instrument's list
```

### ahx-read

```code
(ahx-read data [bare]) -> :nil | song

the song of an AHX or a HivelyTracker module's bytes, :nil if they are
not one. HivelyTracker's, HVL, has 4 to 16 voices, a second effect a
step, a step of none a byte, each voice's place left to right, a gain,
and lines of 5 bytes in an instrument's list, of more commands
```

### ahx-repeat

```code
(ahx-repeat byte_data) -> str

a waveform repeated to 640, the mixer's 16 bits
```

### ahx-s32

```code
(ahx-s32 v) -> num

the low 32 bits of a number, signed
```

### ahx-s8

```code
(ahx-s8 v) -> num

the low byte of a number, -128 to 127
```

### ahx-step

```code
(ahx-step player voice)

a voice's step of its track this row, hvl_process_step: a note delay
held back to a later frame of the row, by either effect, and each pass
of the effects of the first then the second
```

### ahx-step-at

```code
(ahx-step-at player voice row) -> (note ins fx param fx2 param2)

a voice's step of its track at a row
```

### ahx-text

```code
(ahx-text data at) -> (str next)

a name to its 0, of 128 at most, and where the one after it starts:
past the file's end there is none, and none after it
```

### ahx-tick

```code
(ahx-tick player)

one frame of the replayer, hvl_play_irq: a row's steps at its first,
every voice's frame, on to the next row at the end of its last, and
what each voice gives the mixer, (ahx-voices) of lib/media/tracker.inc
puts it there. For a length only, the steps and the delayed ones
alone, no frames, no mixer
```

### ahx-voice

```code
(ahx-voice index pan) -> voice
```

### ahx-voices

```code
(ahx-voices player)

each voice's place in the mixer: its buffer round and round, from its
start when an instrument began it, its step, its share each side of
the song's gain, and its ring if it has one
```

### ahx-wave-make

```code
(ahx-wave-make) -> str

the 63 blocks of waveforms, the 31 low passed, the plain, the 31 high
passed: in a block the triangles and sawtooths of 4 to 128, the 32
squares of 128 each wider, and 1920 of white noise
```

### ahx-waves

```code
(ahx-waves) -> str

the waveforms, made the first time they are needed by this task
```

### align

```code
(align num div) -> num
```

### amiga-period

```code
(amiga-period note fin) -> period

the Amiga's period of a note, 0 C-0 and on, and so many 128ths more, 64
times libxmp's, 13696 at C-0
```

### angle-near

```code
(angle-near a) -> double

an angle as the same one from -pi to pi, half a turn either way at most
```

### angle-round

```code
(angle-round a) -> double

an angle as the same one from 0 up to 2 pi. One less than 0 by less than
a double can tell from a whole turn is 0
```

### app-bars-best

```code
(app-bars-best (group ...) wide) -> ((group ...) ...)

one row if it goes in that. Else a new one at each that says it begins one, if those go in it. And else as few
as do, and those as near as wide as each other as they can be: no wider than the widest of them, and then less
than that for as long as it takes no more rows, and one of them is not as wide by itself
```

### app-bars-fold

```code
(app-bars-fold wide)

the bars of tools, if they are (ui-app-bars)'s, in rows no wider than that, if it can be, (app-bars-best). What a
label is of stays by it, and a bar, or the label of one, that is :row_start begins a row if there is to be more
than one
```

### app-bars-rows

```code
(app-bars-rows (group ...) wide) -> ((group ...) ...)

some bars in rows, each row all there is room for
```

### app-bars-wide

```code
(app-bars-wide (group ...)) -> num
```

### app-canvas

```code
(app-canvas size) -> canvas

only ever shown, every frame of it the render's, so it has no pixmap,
+canvas_flag_free; opaque, black till the first
```

### app-canvas-new

```code
(app-canvas-new)

a canvas of the size wanted, if that is not the size there is, not on
show till a frame of it is whole, (app-canvas-show)
```

### app-canvas-show

```code
(app-canvas-show)

a frame of the new canvas is whole: it goes on show, the old let go of
```

### app-common

```code
(app-common id sizes) -> :t | :nil

what every such app does of an event of its window: a size up or down,
the GUI resized, when the size it is set to is fitted again,
(view-room), and the music's buttons. :nil if it is none of these
```

### app-detail-set

```code
(app-detail-set)

what the GPU's rung of the ladder says, of an app with shadows of its own and no more to
draw less of: the sub-frames first, then the shade's
```

### app-frame

```code
(app-frame making going draw) -> :t | :nil

the next frame, if there is to be one: the last is whole, all that the first
wants is made, (making), (hold-on?), and the app goes, or something of it
has changed, (app-still?). The new canvas if another size is wanted, and it
drawn, (draw), how long that took kept. :t if there was one
```

### app-frame-clock

```code
(app-frame-clock going) -> (dt seconds)

how long since the last frame, a tenth of a second at the most, and what
the clock says, a frame begun. Held, not going, nothing moves, dt is 0,
and the clock waits
```

### app-frame-due?

```code
(app-frame-due?) -> :t | :nil

the last frame is whole, and was given a tick or more ago, or its
(app-frame-pace) if that is more: the next is given at once
```

### app-frame-pace

```code
(app-frame-pace took) -> us

how long a frame that took so long here is given: that long if the GPU
draws it, or +app_nodes_pace times it if the nodes do, so they have the rest
```

### app-frame-rate

```code
(app-frame-rate waiting) -> :nil | rate

how many frames were given a second, once a second, else :nil. None are
counted while waiting, as the app's name is up, (hold-up?), and what the GPU is
building then is said, (hold-wait)
```

### app-frame-whole?

```code
(app-frame-whole?) -> :t | :nil

the last frame is whole, and if it is of a new size that goes on show. What an
app asks before it changes what it draws, as nothing reads the last then
```

### app-held?

```code
(app-held? key ...) -> :nil | :t

is any of these keys held
```

### app-key-held

```code
(app-key-held msg) -> :nil | key

held as a key gone down or let go leaves it, and the key, if it is one
that was not held before: one held down comes again and again, and does
its work the once
```

### app-key?

```code
(app-key? msg) -> :t | :nil

is it a key gone down or let go
```

### app-loop-close

```code
(app-loop-close)

the loop is over, and all the app has of its own let go of
```

### app-loop-open

```code
(app-loop-open tip tick)

all is ready for the loop: the music on if it was, the tips of its window
told to one mailbox and the first tick to the other, (app-tick)
```

### app-music-flip

```code
(app-music-flip)

the play button pressed: the music on if it was off, or off
```

### app-music-show

```code
(app-music-show)

the play button a pause while the music is on, its tip what it does
```

### app-music-status

```code
(app-music-status) -> str

the song that is on, for the end of a status line, "" if none is, and the
play button as that is, as the music may have ended by itself
```

### app-on-view?

```code
(app-on-view? msg type) -> :t | :nil

is an event of this type, +ev_type_mouse say, and of the picture
```

### app-place-keep

```code
(app-place-keep place saved)

(saved) called if the place is not the one kept, +app_keep_every after that
was, so where one is and what is seen are kept as it goes, and not only
as the app quits. (saved) sets kept and kept_at
```

### app-pointer

```code
(app-pointer msg) -> :nil | (fresh buttons)

an event of the pointer over the picture: where it is, stick, and off it none, its
buttons held, pressed, as it is then none of them. What is newly pressed, and
what is held, for the app to do what those do. :nil if it is no such event
```

### app-run-show

```code
(app-run-show bar on)

the first button of a bar an arrow stopped at a wall while what the app
plays goes, to hold it, and one gone through it while it is held: not
the music's play and pause. The toolbar's row is laid out again, as a symbol is as wide
as it is
```

### app-size-set

```code
(app-size-set wanted)

the window the size of the frame wanted, now; the canvas of it is made
when the next frame is given, (app-canvas-new). No bigger than the screen
has room for with the window's title and toolbars, its shape kept,
(view-room); its border and shadow may be off the screen. Where the
toolbars hold the window wider than that, it is as wide as they do. The app's
name, if it is up, is drawn again to fit it, (hold-resize)
```

### app-stick

```code
(app-stick msg) -> (x y)

where the pointer of a mouse event of the canvas is over it, from its
middle, 1 its right edge and its top
```

### app-still?

```code
(app-still? going) -> :t | :nil

held, and nothing of it changed for a while: no frame is to be given, the
clock waiting, (app-frame-clock), and the render lets its farm go if that
is long, (:tick), the next frame making it again. Never while the app's
name is up, (hold-up?), so one that opens held has its first frame
```

### app-tick

```code
(app-tick going ladder began said [ladder_set]) -> :nil | rate

the timer's tick over, (app-tick-next), that began then. The ladder, a (Details) or
a (Smooth), if it has one, is told how long the last frame took here, and what the GPU took, and
not of the tick, that makes none if each comes as the last is whole. Held, it is
at its best, as there is no rate to keep up, and (ladder_set) called for the app to
draw by that, and again as it goes on. Once it is
still, what is said of that is in the line of status, if anything, and the song.
The frames given a second, once a second, for the app to go by and say
```

### app-tick-next

```code
(app-tick-next took)

the timer's tick over, it having took so long here: the next, a tick on from
when this one was due, so one that is late does not make all after it late, or
its (app-frame-pace) if that is more; and the render's own look round
```

### app-wake

```code
(app-wake)

something of what is seen has changed, or may have: frames are given for
a while, though the app is held
```

### app-zoom-set

```code
(app-zoom-set sizes at)

the view the size of sizes, ((w h) ...), at, a size up or down, none
past the ends
```

### arc-at

```code
(arc-at from vel pull t) -> doubles

where one launched from a place is after t seconds, pull :nil if
straight
```

### arc-to

```code
(arc-to from to speed [pull far]) -> (vel took)

the flight from a place to another, how fast it is launched and how
long it takes: straight at a speed, or lobbed if pulled all the way by
pull, a velocity a second, launched so it lands there, the further the
higher; as long in the air as that is far, faster beyond far, if
given, by the root of how much further, so one sent a long way is not
lobbed too high nor long
```

### arc-trail

```code
(arc-trail out from vel pull t dt gone seconds long apart most size) -> gone

the discs of exhaust its motor leaves in the last dt of the t it has
flown, put in out, (particle-trail) from where its tail was to where
it is, gone how far it had gone since the last, behind it long from
its nose and as far again as one is big, so seen from behind one is in
front of the tail, not in it; the arc of a frame is the line between
its ends to the eye. How far it has gone since the last, for the next
```

### arc-vel

```code
(arc-vel vel pull t) -> doubles

how fast it goes then
```

### array?

```code
(array? form) -> :t | :nil
```

### ascii-lower

```code
(ascii-lower num) -> num
```

### ascii-upper

```code
(ascii-upper num) -> num
```

### ask

```code
the children are handed a str of their own
```

### assert-asks

```code
(assert-asks elem) -> (before after)

what an element asks of the character before a place, and after
```

### assert-holds?

```code
(assert-holds? elem before after) -> :t | :nil

a group's edge always
```

### atom?

```code
(atom? o) -> :t | :nil
```

### audio-ask-of

```code
(audio-ask-of type handle) -> :nil | num

one thing asked of the service about a sound or a stream it has
```

### audio-hush-rpc

```code
(audio-hush-rpc who)
```

### audio-listen-rpc

```code
(audio-listen-rpc who) -> :t | :nil

who is to be sent what the microphone hears, again before the lease is
out to go on being. :nil if there is no microphone
```

### audio-service

```code
(audio-service) -> :nil | net_id

the audio service to use. Each desktop has one of its own, on its
node, sound is played by the host of the node. An app with a window
is on its desktop's node and has that one, so a desktop that quits
takes its own sound with it and nobody else's. A task on a node with
no desktop has any one there is on the machine
```

### audio-stream-close-rpc

```code
(audio-stream-close-rpc handle)
```

### audio-stream-left-rpc

```code
(audio-stream-left-rpc handle) -> :nil | frames

how many frames of a stream are still to be played, what was written
less what has been heard: a player keeps its pictures to its sound so.
The service says -1 of no such stream
```

### audio-stream-open-rpc

```code
(audio-stream-open-rpc [rate channels]) -> :nil | handle

a stream to play as it comes, :nil if there is no room or no sound. Of
16 bit samples, 1 or 2 channels, left first, at a rate of 8000 to
48000; +audio_rate mono if not said
```

### audio-stream-write-rpc

```code
(audio-stream-write-rpc handle data)

the next of a stream, 16 bit samples, a frame each of its channels,
no answer
```

### avi-avc

```code
(avi-avc stream video)

of a stream of H.264, its avcC, made of its first SPS and PPS if its
format has none, and the order its frames are shown in: by IDR, each
frame from one to the next in the order of its picture order count
```

### avi-avc-key?

```code
(avi-avc-key? str) -> :t | :nil

has a frame of H.264, its NALs each after a start code, an IDR slice
```

### avi-avc-packet

```code
(avi-avc-packet reel n) -> :nil | str

a frame of H.264 of Annex B as the host's decoder takes it, as an mp4
has it: each NAL after four bytes of its length, the delimiters left out
```

### avi-avc-poc

```code
(avi-avc-poc str nals sps) -> :nil | (idr ref lsb)

of a frame's first slice, is it an IDR, is it a reference, and its
picture order count's low bits
```

### avi-avcc-sps

```code
(avi-avcc-sps avcc) -> :nil | rbsp

the first SPS of an avcC, its bytes after its header
```

### avi-children

```code
(avi-children str at end) -> ((id body stop kind) ...)

the chunks of a str from at to end: its four letters, where what it
holds begins and ends, and of a LIST or RIFF the four letters of what
kind. A length past the end is the end, a file cut short
```

### avi-chunk

```code
(avi-chunk track offset size key)

a chunk of a stream's into its tables, where what it holds is in the
file, how long, a key or not
```

### avi-close

```code
(avi-close codec) -> :nil
```

### avi-codec

```code
(avi-codec reel [scale]) -> :nil | codec

Motion JPEG by the host's, the hardware's, if it has one, else ours
```

### avi-frame

```code
(avi-frame codec n) -> :nil | canvas
```

### avi-idx1

```code
(avi-idx1 stream at stop movi tracks) -> :t | :nil

the chunks of idx1, each 16 bytes, its id, flags, where it is and how
long. Where, from the movi's four letters as it should be, or of some
writers from the start of the file: the first is looked at to see
```

### avi-mjpeg-codec

```code
(avi-mjpeg-codec reel [scale]) -> codec

a picture of each frame by lib/image/jpg.inc, put on a canvas of its own
```

### avi-mjpeg-frame

```code
(avi-mjpeg-frame codec n) -> :nil | canvas

frame n, a picture of its own, made the size of the canvas and put on
it. One that does not decode leaves the one before
```

### avi-mp4v-headers

```code
(avi-mp4v-headers stream track) -> str

the VOS, VO and VOL of MPEG-4 Part 2: the extra bytes of its format if
they have its VOL, else the start of its first frame, all before its
first VOP
```

### avi-mp4v-key?

```code
(avi-mp4v-key? str) -> :t | :nil

has a frame of MPEG-4 Part 2 a VOP coded as I: its start code, 0x1b6,
and the two bits after it 0
```

### avi-nals

```code
(avi-nals str [prefix]) -> ((type at end) ...)

the NALs of a frame: each after a start code, Annex B, or with prefix,
of an avcC, each after a number of that many bytes high first
```

### avi-number

```code
(avi-number id) -> :nil | num

the stream a chunk of the movi is of, the two digits it begins with
```

### avi-odml

```code
(avi-odml stream track) -> :t | :nil

the OpenDML index of a stream: its indx, of the ix chunks each of a
part of it, each a base and the chunks from it, a top bit set not a key
```

### avi-odml?

```code
(avi-odml? track) -> :t | :nil

has a stream an OpenDML index, an indx of indexes of chunks
```

### avi-packet

```code
(avi-packet reel n) -> :nil | str

the bytes of frame n of the pictures, as the file has them
```

### avi-rbsp

```code
(avi-rbsp str at end) -> str

a NAL's bytes after its header, each 3 that follows two 0s taken out
```

### avi-read

```code
(avi-read stream at len) -> str

bytes of the file, as many as it has from at
```

### avi-reel

```code
(avi-reel stream [few]) -> :nil | reel

the reel of the first stream of pictures of an AVI, every stream in
:tracks. Its chunks from the OpenDML index if there is one, else idx1,
else as the movi are read. Each a time a frame of its own, the rate
its strh says, in the order they are in the file
```

### avi-scan

```code
(avi-scan stream movis tracks)

the chunks of each movi read one after another, as there is no index
to say: a file cut short, or one whose index is lost. A LIST rec in it
is gone in to. Which are keys is not said: of a picture of one frame
each, Motion JPEG, all are, of the rest what their own bytes say
```

### avi-scan-keys

```code
(avi-scan-keys stream track) -> (n ...)

the keys of a stream of pictures from their own bytes: of Motion JPEG
each, of MPEG-4 a VOP coded as I, of H.264 an IDR slice, of DivX 3 a
frame whose first bit is 0
```

### avi-se

```code
(avi-se reader) -> num
```

### avi-sps

```code
(avi-sps rbsp) -> (frame_bits poc_type poc_bits frame_mbs_only)

of an SPS what a slice header's widths are
```

### avi-start-code

```code
(avi-start-code str byte) -> :nil | index

where a start code, 00 00 01 and that byte, is first in a str
```

### avi-stream

```code
(avi-stream str body stop) -> track

a strl: its strh, strf and indx, what kind, its codec as an mp4's,
its size or its sound
```

### avi-tops

```code
(avi-tops stream end) -> ((id at stop kind) ...)

the chunks at the top of each RIFF of the file, where each begins in
the file, its hdrl and the movi of each read later as they are wanted
```

### avi-track-stream

```code
(avi-track-stream reel track) -> stream

all of a stream's chunks, one after the other, as a stream of its own
that can be seeked, wherever they are in the file: a new one each time
```

### avi-ts-fill

```code
(avi-ts-fill st) -> :nil | str

what is next, the rest of the chunk it is in, no more than 64KB
```

### avi-ts-piece

```code
(avi-ts-piece st at) -> index

the chunk that byte at of the stream is in, by halves of the starts
```

### avi-ts-seek

```code
(avi-ts-seek st offset whence) -> pos
```

### avi-ue

```code
(avi-ue reader) -> num

a number of Exp-Golomb: so many 0s, a 1, and that many bits
```

### away-value

```code
(away-value msg) -> value

what the form came to, of the mail (task-away) sends
```

### back

```code
(back) -> canvas

the canvas the GPU draws a frame into, off the screen, the size the
app's is shown at: a frame is put on show when it is whole, the two
exchange their textures, (whole), so what is shown is never a frame
part drawn, nor a texture nothing has been drawn into yet. Only ever
shown, +canvas_flag_free, it has no pixmap, the GPU never wants one.
Kept, and made again only when the size changes: two textures, the
one on show and this, change places each frame, none made or let go
of per frame
```

### back-in

```code
(back-in net work ins) -> doubles

how a loss grows with what a net was given, after (nn-backward-error)
```

### backdrop-lines

```code
(backdrop-lines origin gap extent) -> (pos ...)

where the lines of a ruling fall across an extent of pixels, 0 up to
it: one is at origin, and the rest are gap apart each way from it.
origin and gap can be whole numbers or have parts, a line is on the
pixel nearest where it falls. None if they are too close to tell apart
```

### bake-across

```code
(bake-across a) -> mat3
```

### bake-axes

```code
(bake-axes m) -> (x y z)

the axes a symmetric 3x3 matrix holds, its eigenvectors, by Jacobi's
turns: each turn takes a part off the diagonal to nothing, and the
turns made one are the axes, its columns; z made x across y so the
three turn as the world's do
```

### bake-ball

```code
(bake-ball verts stride) -> (centre radius volume)

the less of two balls the vertices are in: round the middle of their
box out to the furthest, (vec-bounds-ball), and Ritter's,
(vec-bounds-sphere)
```

### bake-box

```code
(bake-box verts stride axes) -> (centre half volume)

the box square to three axes the vertices are in: its middle, its half
sizes, none less than +bake_thin of the most, and its volume. Their
least and most along the axes, (vec-extents)
```

### bake-mesh

```code
(bake-mesh verts stride [centred shape]) -> str

a mesh's shape baked where the mesh is made, its bytes, (bake-str),
to send with the mesh: verts a floats, stride the numbers of a vertex,
its x y z first, and how far the mesh reaches from the middle of its
bound. centred, the mesh is moved, in place, so the middle of its
bound is its own, a thing of it then tumbling about its middle, the
shape's middle 0. shape, what (bound-bake) gave of these vertices
already, not baked again
```

### bake-mul

```code
(bake-mul a b) -> mat3

two 3x3 matrices, rows first, multiplied
```

### bake-of

```code
(bake-of data) -> (shape reach)

the shape of the bytes of (bake-str), and how far its mesh reaches
```

### bake-one

```code
(bake-one) -> mat3
```

### bake-place

```code
(bake-place baked at turn) -> (centre turn)

where a thing's bound is in the world, and its turn, the thing at at,
turned by turn, :nil if not
```

### bake-str

```code
(bake-str shape [reach]) -> str

a shape, (bound-bake), as bytes to send, and how far its mesh reaches
from its middle, 0 if not said, (bake-of)
```

### ball-rows

```code
(ball-rows centre radius mat4x4_obj mat4x4_frust height) -> (y y1)

the rows of a frame of that height a ball may be on, as it is seen.
All of them if it is at the eye or behind it. The ball is as big as
the most the matrix of its object stretches anything
```

### base64-decode

```code
(base64-decode text) -> :nil | str

:nil if what is left at the end is not whole bytes
```

### base64-encode

```code
(base64-encode data) -> str
```

### battery-aim

```code
(battery-aim b host_at host_turn place) -> (yaw lift)

how far its house turns and its guns lift to look at a place in the world,
its host there and turned so
```

### battery-between

```code
(battery-between ways) -> doubles

of the least its guns lift each way round, (battery-clear), the most
of each way and the next, for a yaw between them, (battery-least)
```

### battery-clear

```code
(battery-clear make at up host [out mount]) -> doubles

the least a battery's guns lift, each of +yaw_ways ways round, so none
goes through its host, (battery-host), its mount turned so, or as
(battery-facing) has it, or with out, so no line of them
meets it so far out from the axle, its line of fire clear: of each
triangle near it, not all below the least its guns lift, the highest
it could lift them first, and none that could not lift them more than
they are each way round it is across, the other tasks of the node given a
turn between them, (task-slice), cut
by the planes along each gun, its line and either side of it by its
radius, the most of the lift that takes the gun over each end of the
cut, where along the gun it is, and of each corner between those
planes; more than its make lifts, a way it can not face
```

### battery-facing

```code
(battery-facing up) -> quat

the turn of a battery's mount on its host, standing out of it the way
up, its guns ahead at no turn the host's -z, or its x if it stands
along z, which is no way across it
```

### battery-host

```code
(battery-host verts stride) -> ((middle radius p0 p1 p2) ...)

a host's triangles, of the corners of a solid, verts, each stride long,
its place first: each its middle, how far its corners are from it at
most, and its corners, (battery-clear)
```

### battery-least

```code
(battery-least ways yaw) -> double

the least a battery's guns lift turned yaw, no more than a turn and a
half either way, of ways, its +battery_clear, or its +battery_fire, to
fire, each of (battery-between)
```

### battery-muzzles

```code
(battery-muzzles b host_at host_turn) -> ((at way) ...)

where each of a battery's guns' muzzles is now in the world, its host
there and turned so, and the way its guns look
```

### battery-new

```code
(battery-new make at mount clear fire [own]) -> battery

a battery of a make at at on its host, its mount turned so, the least
its guns lift each way round, and to fire, (battery-between): its guns
ahead, lifted as little as they may there; own the app's
```

### battery-path

```code
(battery-path ways from off) -> double

the most its guns must lift turning from from by off, of every way
round on the way, more than they lift if one of them it can not face
```

### battery-places

```code
(battery-places b [frame]) -> ((at turn) ...)

where each storey of a battery is now, its base, its house and its
guns, and how it is turned, in its host's frame, or in the one that
frame is there, the host's place in it, (at turn)
```

### battery-pose

```code
(battery-pose b) -> (house_turn guns_at guns_turn)

a battery as it is now in its host's frame: how its house is turned,
on its +battery_base, where its guns' axle is and how they are turned
```

### battery-turn

```code
(battery-turn b to_yaw to_lift dt) -> b

a battery turned toward to_yaw and lifted toward to_lift, no faster
than its make does: the short way round, or the long way if the short
crosses a way it can not face, or not at all if both do; its guns
lifted over all that is in the way first, and never lower than they
clear where they are
```

### beacons-as

```code
(beacons-as beacons ((at_name beam_name tone_name) ...)) -> ((name val) ...)

each beacon as its own inputs of (beacon-one), by an app's names for
them, none for those names there is no beacon for
```

### beacons-vals

```code
(beacons-vals beacons) -> ((name val) ...)

four beacons, (push (light-of eye at bright beam) colour), as the
inputs of beacon.shader
```

### begin

```code
the child of a node asked for, and the entry of it made
```

### begin-list

```code
(begin-list n whole)

open a list, and its frame, how it is to be laid out
```

### best-by

```code
the most of each row in order, in lists one after another, and where the last of those is, one a row
```

### best-of

```code
the most likely of so many tokens, the first there are, for so many rows of how much each is, and where they are. The most of each part is

looked at first: a number less than the last of the best of those is not one of the best of all, which is nearly all
```

### best-sizes

```code
(best-sizes num num) -> (num ...)

how many lists are made of so many numbers, the first time of so many each, and then of those lists, till it is the one
```

### big?

```code
(big? k i) -> :t | :nil

will the form be over more than one line, even on a fresh line indented i
```

### bindings-default

```code
(bindings-default) -> bindings

how a board starts out. A pen draws, and rubs out with its other end
or with the button on its side held, Chris: "I frequently had left
pen bound to draw and right pen button bound to erase !" The mouse
draws with its left button, moves things with its right and the
board itself with its middle. A finger moves things. A main button
holds the board's first pen, black, a second button its second,
white, which is the fill of what the device draws, Chris: "I would
have left/right default to black/white"
```

### bit-mask

```code
(bit-mask mask ...) -> val
```

### bitcnt

```code
(bitcnt n) -> num bits
```

### bits-at

```code
(bits-at reader) -> num
```

### bits-huff

```code
(bits-huff reader table) -> index

the native gives where it ends in the low 32 bits and the index above
```

### bits-of

```code
(bits-of str) -> reader
```

### bits-seek

```code
(bits-seek reader at) -> reader
```

### bits-skip

```code
(bits-skip reader n) -> reader
```

### bits-str

```code
(bits-str reader) -> str
```

### blobs-pack

```code
(blobs-pack blobs [had to_str]) -> str

some strs as one, for (blobs-unpack). had is a list as long, what was last sent of
each, or :nil: one that is still the same is not sent, and had is as it is now. Then
they may be other than strs, a floats say, each made one by (to_str blob) if it is to
be sent; one that is written to in its place is to be a copy
```

### blobs-unpack

```code
(blobs-unpack data at had) -> num

what (blobs-pack) made at a place of a str, in had, as many as that is long, one
that was not sent as it was; and where that ends
```

### bn-add

```code
(bn-add a b) -> nums
```

### bn-addmod

```code
(bn-addmod a b modulus) -> nums

a and b each less than the modulus
```

### bn-bit

```code
(bn-bit a i) -> 0 | 1
```

### bn-bits

```code
(bn-bits a) -> num

how many bits a has, to its top bit that is set
```

### bn-bytes

```code
(bn-bytes a len) -> str

len bytes of a, the top byte first, 0s in front as need be
```

### bn-cmp

```code
(bn-cmp a b) -> -1 | 0 | 1
```

### bn-from-bytes

```code
(bn-from-bytes data) -> nums

a number from its bytes, the top byte first, as DER and TLS have them
```

### bn-from-mont

```code
(bn-from-mont x mont) -> nums

the number of a form
```

### bn-from-num

```code
(bn-from-num n) -> nums
```

### bn-inv-mont

```code
(bn-inv-mont a mont) -> nums

the form of 1 over a, a a form, m a prime: a to the prime less 2
```

### bn-invmod

```code
(bn-invmod a modulus) -> nums

1 over a, mod a prime: a to the prime less 2
```

### bn-mod

```code
(bn-mod x modulus) -> nums
```

### bn-modulus

```code
(bn-modulus m) -> modulus

what (bn-mod) takes a number mod: m, and m moved up till the top bit
of its top limb is set, and by how much
```

### bn-mont

```code
(bn-mont m) -> mont

what numbers are worked with mod m, m odd: m, its limbs, -1 over m mod
2 to the 26, R mod m, the form of 1, R squared mod m, and m as
(bn-mod) has it
```

### bn-mul

```code
(bn-mul a b) -> nums

each limb of the product a dot of a part of a and a part of b turned
round, then the carries
```

### bn-mul-mont

```code
(bn-mul-mont a b mont) -> nums

a times b over R, mod m, each less than m: of two forms the form of
their product
```

### bn-mulmod

```code
(bn-mulmod a b modulus) -> nums
```

### bn-norm

```code
(bn-norm a [from]) -> a

each limb back to 26 bits, the carry, or the borrow, taken on up from
limb from, and new limbs at the top for what is over. A number that
has gone under 0 is an error
```

### bn-pad

```code
(bn-pad a n) -> nums

a with limbs of 0 at the top, to n limbs
```

### bn-pow-mont

```code
(bn-pow-mont a e mont) -> nums

the form of a to the power e, a a form, e a big number, from its top bit
down, each giving way to the other tasks of the node
```

### bn-powmod

```code
(bn-powmod a e modulus) -> nums

a to the power e, mod. e a big number, from its top bit down
```

### bn-reduce

```code
(bn-reduce x up) -> nums

x mod up, the top bit of up's top limb set. A digit of the quotient
at a time, from x's top two limbs and up's top limb and 1, so never
too big, and what it times up is taken from x
```

### bn-shl

```code
(bn-shl a s) -> nums

a moved up s bits, whole limbs of them and then the rest
```

### bn-shr

```code
(bn-shr a s) -> nums

a moved down s bits, s less than 26, what falls off gone
```

### bn-sub

```code
(bn-sub a b) -> nums

a less b, b not more than a
```

### bn-submod

```code
(bn-submod a b modulus) -> nums

a and b each less than the modulus
```

### bn-to-mont

```code
(bn-to-mont x mont) -> nums

the form of x, x R mod m
```

### bn-trim

```code
(bn-trim a) -> nums

without the limbs of 0 at the top, one left at least
```

### bn-zero?

```code
(bn-zero? a) -> :t | :nil
```

### bn-zeros

```code
(bn-zeros n) -> nums

n limbs of 0
```

### board-bite

```code
(board-bite doc swept [lines but tol user]) -> :nil | (made gone swaps)

user, whose eraser it is: a shape another made is left as it is, but
by the teacher's, +board_teacher, or with no user said. Chris: "students
could not erase things the teacher or the other student had written"
swaps is what stands in the place of each thing that was bitten,
(pmap id (shape ...) ...), for whoever had hold of it
tol, how near a line a point of a thing may be and be left out, see
(board-bite-shape)
but, the ids of things that are left as they are whatever covers
them: what somebody has hold of is theirs till they let it go
with lines :t a line, a thing part of which can be rubbed out as a
line, (cwb-rub?), is left as it is, it is cut another way
what swept covers, paths in the space of the document, taken out of
every thing of the layers that can be changed. The ids of the shapes
that were made, and of those they stand in the place of, :nil if
nothing was touched. A group whose things have all gone goes. A list
of what is left to do, no function here calls itself
```

### board-bite-shape

```code
(board-bite-shape item full m swept [tol]) -> :nil | (shape ...)

a shape with what swept covers taken out of it. swept is paths in
the space of the document, full the matrix that puts the shape there,
m the one that puts the space the shape is in there. :nil if it is
not touched. What is to stand in its place, in the space it is in:
nothing if all of it went, or all but a sliver, and the shape is then
out of the document.

What a line drawn by hand is drawn with has a great many points, ten
for each of its own, the round of every join: a long squiggle has
twenty thousand, and all that is done here is by how many there are.
So those that are within tol of the line between their neighbours
are left out first, a quarter of a pixel if not given, which is not
seen and is most of them
```

### board-copy-items

```code
(board-copy-items items) -> items

items that can be changed and leave those they were copied from as
they were. What a shape is flattened to goes with it, it is the same
```

### board-covered?

```code
(board-covered? doc ids) -> :t | :nil

is anything that is not one of these in front of one of them, and
over it, of the things of the document that are not in a group
```

### board-ghost-line

```code
(board-ghost-line paths zoom col) -> (shape shape)

a closed line of what is someone else's, a hold, a finger: of a color
with white dashes along it, 6 on and 6 off on the screen whatever the
zoom, so that it is seen over anything, dark or light
```

### board-hull

```code
(board-hull item) -> :nil | path

the hull of all a shape draws, in its own space, a path with no dent
in it that the shape is inside. Kept with what else is kept of the
shape, (cwb-flat), and worked out only when first asked for
```

### board-item-corners

```code
(board-item-corners item) -> :nil | (x y x y x y x y)

the four corners of the box of an item, (board-item-frame), where
they are in the space it is in. :nil if it draws nothing
```

### board-item-frame

```code
(board-item-frame item) -> :nil | (matrix (x y x1 y1))

the box of an item, and the matrix that puts it where it is: its own
box and its own matrix, turned and sized as it is. A box is always a
rectangle: a place has no slant, lib/cwb/doc.inc. :nil if it draws
nothing
```

### board-may-rub?

```code
(board-may-rub? user item) -> :t | :nil

may that user rub out or delete what that item is: the teacher's, or
one with no user said, takes anything, any other only what it made.
Chris: "students could not erase things the teacher or the other
student had written", and of a delete, the same
```

### board-none?

```code
(board-none? ink) -> :t | :nil

an ink that is wholly see through is none, whatever its colour
```

### board-pen-d

```code
(board-pen-d points) -> d

the path of a line drawn by hand, points is x y x y ... It goes
from the first to the last, and between is curved: each point is
where the line turns toward, and it passes half way between each two
```

### board-rub-group

```code
(board-rub-group doc group x y r) -> :nil | items

the items of a group with what of its lines is within r of a point,
of the space the group is in, rubbed out. :nil if none was touched.
What is in it that is not a line, or is a group itself, is left
```

### board-rub-look

```code
(board-rub-look paths zoom) -> shape

what an eraser is shown as, as far as it reaches, or the area it will
rub out: pale, with a grey line of dashes round it, 8 on and 4 off on
the screen whatever the zoom, a look nothing else has
```

### board-rubs?

```code
(board-rubs? bindings event mode) -> :t | :nil

does the pointer rub out: an eraser, or bound to, by its tool or by
its mode, the board's mode if it has none. Along an instrument's edge
what rubs out rubs out and all else draws, a finger too, Chris: "you
can hold an instrument with 2 fingers and draw your third or forth down
the edges, and they WILL draw !"
```

### board-snap

```code
(board-snap v step) -> v

to the nearest step, as it is if the step is 0
```

### board-tap?

```code
(board-tap? board state x y) -> :t | :nil

did a contact lift as a tap: soon, and near where it landed. A board
that is told no time, (:tick), goes by the distance alone
```

### board-theirs?

```code
(board-theirs? board id user) -> :t | :nil

held by a user other than that one. What no one holds, anyone may
take
```

### board-tool-of

```code
(board-tool-of board event) -> tool

what a pointer is bound to do: its tool, :hand :eraser :pan, or a pen
of what its mode draws, the board's if it has none, and select mode the
hand, so a mouse alone can do everything
```

### body-update

```code
where the thing is now, its world gone on this tick, and its turn

about z if it tumbles; over when the thing has gone from the world,
or it is told to be, 'thing :nil
```

### bolt-coming?

```code
(bolt-coming? eye at way) -> :t | :nil

is a bolt at a place, flying along way, coming toward the eye: its
trail then is behind it, further off than its glow, so drawn before
it, and one going away the other way round
```

### bolt-draw

```code
(bolt-draw mesh lens eye at way wide long colour files [angle tip]) -> draw

a bolt or a missile, its head at a place, going along the unit way, so
wide and long: turned about its way by angle, so one rifled spins as
it flies, angle its rate by its age, clockwise seen from behind it if
more than 0 and the other way if less, or if none a side of it square
to the eye; white hot at its head, or at its tail, a missile's motor,
if tip is -1, nowhere if 0. Its own x y z are the world's way round,
so its faces are not turned inside out
```

### bolt-glow

```code
(bolt-glow mesh lens eye at way wide long colour files [most]) -> draw

the glow about a bolt or a missile (bolt-draw) draws at a place, along
the unit way, so wide and long, the width it is drawn at that distance:
a strip from its tail to its head, each end where it is, so it is as
long as the bolt as it is seen, short end on, past each end square to
the eye, its colour fading out from the bolt's edge to +glow_more of
its width past it, round the line it is seen as, hiding most of what
is behind it at the bolt's edge, +glow_most if not said
```

### bolt-mark

```code
(bolt-mark way true spread least more [wander]) -> doubles

how far off an eye that looks along the unit way a foe's next shot
goes: the share true of them at it, within spread, (bolt-near), the
rest across its view, (bolt-past). What moves is led as well, by
(lead-at) or the app
```

### bolt-near

```code
(bolt-near spread) -> doubles

how far off a thing a shot at it goes, any way, so far at most
```

### bolt-past

```code
(bolt-past way least more [wander]) -> doubles

how far off an eye that looks along the unit way a shot to be seen,
not felt, goes, so it streaks across the view: at random out along
the line it looks, least and up to more further, most of them near the
least, and about that line by wander at most, none if not said
```

### bolt-verts

```code
(bolt-verts [sides]) -> floats

a bolt, a box a unit out across and up, or of so many sides a unit
round, 3 a triangle, 6 a hexagon, along from 0 to minus 1, each
corner where it is, 1 and its normal, lib/mesh/member.inc's
```

### bolts-draws

```code
(bolts-draws shots lens eye files) -> draws

shots in flight, a list of (mesh at way wide long colour [angle tip]), each as
(bolt-draw) takes them
```

### bolts-glows

```code
(bolts-glows shots mesh lens eye files) -> (going coming)

the glow about each of those shots, (bolt-glow), of a mesh of (glow-verts),
seen through, so drawn after all that is not: those going away from the eye,
drawn before the trails, which are then nearer, and those coming toward it,
drawn after, (bolt-coming?)
```

### bones-make

```code
(bones-make ((name parent at) ...)) -> bones

a skeleton: each bone's name, the name of the one it is joined to, one
before it, :nil the first's, and where its joint is in that one's frame
```

### bot-breathe

```code
(bot-breathe now)

(task-breathe) of a task that is a bot, given the time: every bot of
the node rests at once, from the time it is due till +bot_rest after,
and one that comes to it in that time rests to its end
and only if an app of the node is ready, there is nobody to rest for
```

### bound-bake

```code
(bound-bake verts [stride]) -> (centre turn bound)

the least of the three fits, in the mesh's own space, stride how many
numbers a vertex is, its x y z first, 3 if not said. The vertices
singles, as a mesh holds them, or doubles; the bound doubles, as the
world is
the other tasks of the node given a turn between each of its parts,
(task-slice): a stone's mesh is 60,000 points, and a farm's child
baking one may be on a desktop's node
```

### bracket-cursors

```code
(bracket-cursors cursors start_y end_y) -> (si ei)

find range of cursors intersecting [start_y, end_y].
we bracket the range by including one extra cursor before and after
to ensure merges are handled correctly.
```

### bsp-cells

```code
(bsp-cells bsp (x0 y0 x1 y1)) -> (doubles ...)

the cell of every leaf, by its index: the box cut by each line on the
way down to it, the side the leaf is on, a convex polygon of corners
x y, counter clockwise, or empty where a leaf has none in the box
```

### bsp-corner

```code
(bsp-corner out x y) -> out

a corner put on the end of a polygon made, unless it is the one before
```

### bsp-cut

```code
(bsp-cut poly x y dx dy) -> doubles

what of a convex polygon, the doubles of its corners, x y, is in front
of a line, of a point x y and a way dx dy: a corner within +bsp_on of
the line is kept, one a line crosses made where it crosses, and two
within +bsp_on of each other are the one. Empty if less than three
corners are left, or it was empty
```

### bsp-cut-poly

```code
(bsp-cut-poly poly x y dx dy) -> doubles

(bsp-cut) of a polygon with corners
```

### bsp-front?

```code
(bsp-front? lines node x y) -> :t | :nil

a point in front of a node's line, on its right
```

### bsp-kid-leaf

```code
(bsp-kid-leaf kid) -> leaf

the leaf a kid under 0 is
```

### bsp-leaf

```code
(bsp-leaf bsp x y) -> leaf

the leaf a point is in, x and y doubles
```

### bsp-leaf-kid

```code
(bsp-leaf-kid leaf) -> kid

a leaf as a kid of a node, a number under 0
```

### bsp-near?

```code
(bsp-near? ax ay bx by) -> :t | :nil
```

### bsp-order

```code
(bsp-order bsp x y) -> nums

every leaf, in the order a point sees them: at each node the side the
point is on before the other, so a leaf is never behind one after it,
as seen from there. Not by how far: a leaf far off on the point's side
of a line comes before one just over it
```

### buckets-empty

```code
(buckets-empty this count width per) -> :t | :nil

about count items let go of, a bucket at a time in turn from where it
stopped last, so a big one is let go of a part at a time: width lists
to a bucket, per elements of its first to an item. :t while there is
more. A bucket found empty is a step of the count, so a call is short
even when most are
```

### buf-key

```code
(buf-key buffer) -> key
```

### buf-size

```code
(buf-size buffer) -> bytes
```

### buf?

```code
(buf? form) -> :t | :nil
```

### build-method-overrides

```code
initialize :overrides as an empty list for ALL existing method entries
```

### by-few

```code
(by-few tokens matrix rows wide from stride to) -> num

a matrix, of that many rows and so wide, by the numbers of each of less than +product_least tokens, and how many parts
each answer is in
```

### byte-s8

```code
(byte-s8 data at) -> num

a byte of -128 to 127, 0 past the file's end; of bytes known to be
there it is the core's (get-byte)
```

### byte-to-hex-str

```code
(byte-to-hex-str num) -> str
```

### byte-u16

```code
(byte-u16 data at) -> num

two bytes, low first, 0 past the file's end
```

### byte-u16-be

```code
(byte-u16-be data at) -> num

two bytes high first, 0 past the file's end
```

### byte-u32

```code
(byte-u32 data at) -> num

four bytes, low first, 0 past the file's end
```

### byte-u32-be

```code
(byte-u32-be data at) -> num

four bytes high first, 0 past the file's end
```

### byte-u8

```code
(byte-u8 data at) -> num

a byte of a file, 0 past its end: a file cut short, or one that points
where it has nothing, reads as nothing there, and is no error
```

### bytes?

```code
(bytes? form) -> :t | :nil
```

### cache-file

```code
(cache-file app what sources) -> path

the file a thing is kept in: its key, (cache-key), then what it is,
each letter and digit of the first +cache_what of it, any other a _
```

### cache-find

```code
(cache-find what sources) -> :nil | obj

a thing kept in this node's memory, for all its tasks: what it is, a
str, and sources the files whose code made it
```

### cache-flush

```code
(cache-flush)

the things kept in this node's memory that nothing else holds let go
of: those held as often as a thing put in for the walk, held by the
map alone, its count what the map and the walk hold of each
```

### cache-imports

```code
(cache-imports file) -> paths

a file and all it imports, on through what those import, the shaders
they load and the natives they bind: the sources of what a file's
code makes. Kept by
the node while none of them has changed its age
```

### cache-keep

```code
(cache-keep what sources obj) -> obj

a thing made kept in this node's memory, while one of its tasks holds it
```

### cache-kept

```code
(cache-kept what sources make) -> obj

a thing kept in this node's memory, or made and kept: make, a
function of none, that makes it
```

### cache-key

```code
(cache-key what sources) -> str

the name of a thing made, by what it is and the text of its sources,
hex
```

### cache-made

```code
(cache-made app what sources make keep_most [rank]) -> str

the bytes of a thing an app makes, kept under cache/ and the app's
name, "space": what it is, a str, sources the files whose code makes
it, and make, a function of none, that makes the bytes if they are
not kept or are of other sources; keep_most the bytes the app keeps
there, the same at every call of the app. A node trims the folder at
its first write, and again after it has written its share of the
quarter a trim leaves free, so all the nodes of the machine together
take it no further than its most. It was each node's eighth of the
most, counted from the node's start: nodes that each wrote less in a
run never trimmed, and 16 of them could take it to three times it. A
file read is written again if it is not fresh, (cache-used), and the
folder trimmed by rank if given, (cache-trim), the same at every call
```

### cache-read

```code
(cache-read file) -> :nil | str

the bytes kept in a file, if it is whole
```

### cache-source

```code
(cache-source file) -> str

the hash of a file's text, kept till its age changes, and trusted only
of a file older than when it was hashed by +cache_settle
```

### cache-trim

```code
(cache-trim folder keep_most [spare rank])

a folder's files over keep_most bytes in all let go of till they are
three quarters of it, but spare, the file just written: the least by
rank first, a function (what time size) -> num, what a file is,
(cache-what), and when it was last written, seconds, and its size,
by default its time, the least lately used first; a file's time is in
seconds, so many are as old as it. The folder with or without a / on
its end
```

### cache-used

```code
(cache-used folder file data)

a file read written again, under the lock of its folder, if it was
last written more than *cache_fresh* seconds ago, so its time is when
it was last used
```

### cache-uses

```code
(cache-uses file text) -> paths

the files a file's text imports, the shaders it loads, the fields
among them, and the natives of the folder of one it binds them from,
its lisp.vp, any form so begun, a comment's too
```

### cache-what

```code
(cache-what name) -> str

what a kept file is, by its name, (cache-file): the part after its
key, or all of a name of no key
```

### call-ask-up

```code
as (call-ask), the service of this desktop started first if it has

none: it is there only once a call is started or joined, a desktop
that never calls has none
```

### call-headphones

```code
(call-headphones on)

with headphones what is heard is not heard by the microphone, so all
may talk at once: half duplex off
```

### call-join

```code
(call-join id)

the call of that id, hex, (call-list)
```

### call-leave

```code
(call-leave)
```

### call-list

```code
(call-list) -> ((id name) ...)

the calls of the mesh
```

### call-mute

```code
(call-mute on)
```

### call-name

```code
a comma is not of a name, the mesh keeps one after one
```

### call-play

```code
(call-play path)

the sound file at path sent to the call in place of the microphone
till it ends, "" to stop it, a note played to the others
```

### call-put-away

```code
(call-put-away)

the app that showed the call is closed: out of it, unless another app
shows it as its own. A live microphone is never with nothing on the
screen to say so
```

### call-record

```code
(call-record on)

this desktop is recording the call, or not: all in it are told
```

### call-service

```code
(call-service) -> :nil | net_id

the voice service of this desktop, on its node, or any on the machine
```

### call-start

```code
(call-start name)

a new call, of that name, that this desktop is in
```

### call-state-read

```code
(call-state-read msg) -> :nil | state

what a watcher is sent: an Emap of :id, hex or :nil if in no call,
:name, :muted, :recording, :headphones, :inbox, where this one hears,
:members, a list of (name inbox rec) of all in it, rec 1 for one that
records, and :talking, the inboxes of those talking now
```

### call-tap

```code
(call-tap mbox)

mbox is sent all that is said and heard in the call, to be mixed,
lib/media/voice.inc (voice-mix); :nil for none
```

### call-unwatch

```code
(call-unwatch mbox)
```

### call-user

```code
(call-user) -> name

who is asking, as the others in a call see them: the user of the app,
a service has none
```

### call-watch

```code
(call-watch mbox [shows])

mbox is sent the state of the call each time it changes, (call-state-read),
and now. Again within +call_lease to go on being. shows, if the app shows
the call as its own, a Whiteboard in its session's call: then the call
is not left when another that showed it is put away, (call-put-away)
```

### canvas-attach

```code
(canvas-attach held width height scale key [flags]) -> :nil | canvas

the canvas of the shared pixels of a key, (canvas-shared), given the
canvas flags, kept in held as (pixmap-attach) keeps a pixmap, and
found again only when the key or the size is not the one it was
found by. :nil if the key is 0 or the pixels can not be reached
```

### canvas-brighter

```code
(canvas-brighter col) -> col
```

### canvas-clip

```code
(canvas-clip canvas kind data) -> canvas

a clip put on the canvas over its span, its paint: kind 1 each run of
a fill kept to a run set, data, (canvas-clip-runs), kind 2 the runs of
a fill recorded on the end of data, a nums, kind 0 neither, the span
as it was, gui/canvas/clip.vp. Put on after (canvas-paint), and off
before another. Bound as it is first called, as (canvas-paint) is
```

### canvas-clip-blur

```code
(canvas-clip-blur runs sx sy [clip]) -> runs

a run set blurred, as SVG's feGaussianBlur, sx and sy the deviations
across and down in pixels, by three boxes each way, gui/canvas/blur.vp:
the coverage of a fill made soft, its paint drawn through it, kind 1
of (canvas-clip), never its colours. Each way out by as far as its
boxes reach. Given a clip, a run set, kept to it as it is blurred, as
(canvas-clip-merge) :and would after
```

### canvas-clip-bounds

```code
(canvas-clip-bounds runs) -> :nil | (x y x1 y1)

the box of a run set's runs, :nil if it has none
```

### canvas-clip-boxes

```code
(canvas-clip-boxes s) -> nums

the three boxes of a Gaussian of deviation s pixels, SVG's: each its
width, d = s * 3 * sqrt(2 pi) / 4 nearest, and how far back it
reaches; an odd d centred three times, an even two off centre each
way and one of d + 1; none, 1 1 1, under a deviation of half a pixel
```

### canvas-clip-merge

```code
(canvas-clip-merge a b op) -> runs

two run sets as one: op :and where both are, the coverage of each
times the other's, a clip in a clip; :or where either is, their sum
at most all, the shapes of one clip
```

### canvas-clip-reach

```code
(canvas-clip-reach boxes) -> num

how far out three boxes spread a run, none for a box of 1
```

### canvas-clip-row

```code
(canvas-clip-row runs y) -> nums

the runs of a row of a run set, x x1 coverage each, none if not in it
```

### canvas-clip-row-merge

```code
(canvas-clip-row-merge ra rb op out) -> out

the runs of two rows as one on the end of out, by op, :and or :or
```

### canvas-clip-runs

```code
(canvas-clip-runs rec) -> runs

the run set, a +clip nums, of what one fill recorded, (canvas-clip)
kind 2: its rows in order down, each row's runs in order along it,
gui/canvas/lisp_clip.vp. Bound as it is first called
```

### canvas-darker

```code
(canvas-darker col) -> col
```

### canvas-flush

```code
(canvas-flush)

flush any shared pixmaps that have no users.
4 refs are held by the cache Lmap and this loop !
```

### canvas-gradient

```code
(canvas-gradient canvas kind stops head) -> canvas

a gradient's +paint, and the canvas told to draw with it, (canvas-paint):
its head, a nums, (spread a0 ax ay b0 bx by focus), its lut, each written
whole by the one call, and after them a row as wide as the canvas's
pixmap, for the span to work in, of whatever is there
```

### canvas-gradient-lut

```code
(canvas-gradient-lut stops) -> nums

the 256 colors of a gradient's stops, ((offset argb) ...), step i at t
i over 255, each channel mixed straight between the stops either side,
not premultiplied, to the nearest. An offset is kept to 0 to 1 and to no
less than the one before, as SVG has it, and before the first and after
the last is their color. All in integers, an offset in 255 by 65536ths.
The colors between two stops are a line, so they are made together, a
vector a channel, not one at a time
```

### canvas-gradient-matrix

```code
(canvas-gradient-matrix canvas kind spread stops g m focus) -> :nil | canvas

a gradient whose own space, u along its line or out from its centre, v
across, g takes to the space m takes to the pixels, both (a b tx c d
ty), m none or a mat3x2. Of the two together the one back from a pixel
to u and v, in doubles, then two rows of 32 bits of fraction of the
pixel's centre, the head of its +paint, (canvas-gradient), with a
radial's focus after them, a double, 0 of one about its centre. :nil if
it flattens all to a line
```

### canvas-info

```code
(canvas-info file) -> (width height type) | (-1 -1 -1)
```

### canvas-key

```code
(canvas-key canvas) -> 0 | key

the key of the shared memory the pixels of a canvas are in, 0 if
they are its own
```

### canvas-load

```code
(canvas-load file flags [swap_mode stream]) -> :nil | canvas

the picture of a file, its kind by its name, read from the stream if
given, as for an object of a store, lib/files/names.inc
```

### canvas-loader

```code
(canvas-loader ext info load [save])

files whose names end ext are read by these, (info stream) and
(load stream), and written by (save canvas stream type ...) if given
```

### canvas-loader-of

```code
(canvas-loader-of file) -> :nil | (ext info load save)
```

### canvas-new

```code
(canvas-new width height) -> canvas

the canvas a loader reads a picture into: its pixels in shared memory,
(canvas-shared), if (canvas-load) was asked for that, +load_flag_nodes,
and the host has it, so the nodes all read the one copy and it is
never copied there after; its own pixels if not
```

### canvas-paint

```code
(canvas-paint canvas kind data) -> canvas

the canvas's span made a paint's, gui/canvas/paint.vp. Bound as it is
first called, not as this is imported, as a (const (ffi)) would be: a
program that never paints loads none of the paints
```

### canvas-save

```code
(canvas-save canvas file type [optionals...]) -> :nil | canvas
```

### canvas-shade

```code
(canvas-shade col) -> col

a little darker, a quarter of the way to black, the edge of a thing
that is in shadow
```

### canvas-shared

```code
(canvas-shared width height scale [key]) -> :nil | canvas

a canvas with its pixels in shared memory, that the nodes of this
machine can all draw on. With no key the pixels are made, and
(canvas-key) is the key of them. Given that key, and the same size,
a task on another node has a canvas on the same pixels. :nil if the
host has no shared memory, or there are no pixels of that key.
```

### canvas-target

```code
(canvas-target canvas) -> 0 | handle

the texture of a canvas as the GUI of this node has it, made one the
GPU can draw triangles into if it is not: what a frame names for the
GPU's child of lib/gpu/tris.inc to draw straight into. What it holds
is not set till it is drawn into, so it is of a canvas that is not on
show, which gives one that is what it has when a frame is whole,
(:exchange). 0 on a node with no GUI, or whose GUI has none. Asked
each frame, an (:exchange) or a (:swap) gives a canvas another texture
```

### canvas-tint

```code
(canvas-tint col) -> col

a little brighter, a quarter of the way to white, the edge of a thing
that the light is on
```

### cell-rows

```code
(cell-rows rows cols cell) -> (cells w h)

cells of a size, each row of (what val) starting a new line and going
on to the next after cols of them, from 0 0
```

### cell-width

```code
(cell-width c) -> num
```

### chacha20

```code
(chacha20 key nonce counter data) -> str
```

### chain

```code
(chain graph) -> :nil | (prog classes looked)

the graph as a chain the native runs with no thread and no step taken
back, four longs a step: a test its class, then the fewest and most it
takes, -1 no most; a literal of two or more characters its class, the
text; a group's edge its slot; a word's edge the class of no word. :nil
unless every test that chooses its count is followed by what makes its
longest count the only one that can match, chain-follow, a lazy one by
a test that must take a character, or by the end, where it takes fewest.
The classes a character is looked up in come first, looked of them, then
the literals' texts, that need no table
```

### chain-disjoint?

```code
(chain-disjoint? a b) -> :t | :nil

two tests that no character passes both of
```

### chain-follow

```code
(chain-follow steps i) -> :nil | :t | :end | :assert

what follows step i, a test taking a count of characters it chooses:
:t a test that must take one, :end the end with only groups' edges
between, :assert the end past an assert; :nil if a shorter count could
let a match on that the longest would not, a test it is not disjoint
from, ^, $ of a test that takes a line feed, or a word's edge of one
that may take none, or that takes some of a word and some not, or \B
```

### chain-program

```code
(chain-program steps classes) -> (prog classes)

a chain's steps as the program they were made from, or one that finds
the same: a step that takes a count of characters is a test and the
splits round it, the most first, and a literal a test each character.
The classes are those of the tests and of a word's edges, each the once
```

### chain-steps

```code
(chain-steps graph) -> :nil | steps

the graph as a chain of steps, each (kind arg min max lazy), when it is
nothing but tests, each once or repeated by +, *, ? or their lazy
forms, asserts and groups' edges: no alternative, no group repeated
```

### chan-delay-due

```code
(chan-delay-due chan) -> :t | :nil

a tick of a note delay: :t at the tick its cell is to be read
```

### chan-flag

```code
(chan-flag chan key bits)

bits of a key of a channel, or of the player, set
```

### chan-fx

```code
(chan-fx chan bit)

what a channel does this row, a bit of its :fx
```

### chan-gslide

```code
(chan-gslide chan param)

a slide of the global volume, by its number: x0 up and 0y down each
tick, xF up and Fy down at a row's first
```

### chan-mem

```code
(chan-mem chan key param) -> param

an effect's memory of its number, under a key of the channel: 0 is the
last that was not
```

### chan-porta-way

```code
(chan-porta-way chan)

which way a slide to a note goes, from its :period to its :target
```

### chan-tremor-off

```code
(chan-tremor-off chan) -> :t | :nil

a tick of a tremor, so many ticks on then so many off, Scream Tracker's
and Impulse Tracker's: :t while it is off
```

### chan-unflag

```code
(chan-unflag chan key bits)
```

### change-broke

```code
(change-broke files lambda) -> :nil | str

what brackets says of the first copy of a source file whose brackets do not match, if those of the file did, or it is new
```

### change-do

```code
(change-do change) -> :nil | why

the copies put in the place of the files, if each is still as it was, or none of them
```

### change-drop

```code
(change-drop files)

the copies let go of
```

### change-line

```code
(change-line stages) -> (script paths) | str

an edit, the last of a pipe, as (pipe-split) has it: its script and the files named, or why it can not be had
```

### change-look

```code
(change-look files mark lambda) -> change | str

what the copies have that the files have not, by diff
```

### change-make

```code
(change-make line lambda) -> change | str

what an edit would do, done to copies: a pmap, :files ((path copy was) ...), a file's copy and the hash of what it
was, :nil for a new one, :sum in a line and :shown, the diffs; or why there is none
```

### change-path

```code
(change-path path) -> :nil | path

a file that may be changed, as it is from the root of the system
```

### change-run

```code
(change-run line str lambda) -> :nil | str

what a command line prints, all of it, given input to read, :nil if it is left off or takes too long
```

### char-beside

```code
(char-beside code) -> bits
```

### char-class

```code
(char-class key) -> str

create char class
these are sorted interned char strings
can be searched with (bfind)
```

### char-kinds

```code
(char-kinds classes) -> (kinds firsts)

the kind of each character there is, two that no class tells apart of
one kind, and the first of each. The 0 is by itself, the first kind, as
it is what is past the end of a text
```

### charge-bars

```code
(charge-bars levels mesh files lens eye right up forward pixel spread_x spread_y at [scales]) -> draws

two charges, 0 to 1, as bars along the top of the view, the first
growing in from the left, the second from the right, and a third if
given in the middle, from its left, none drawn of one that is :nil;
pixel how big one
is at 1 from the eye, spread_x and spread_y half the view's width and
height there, and at how far in front of it they are, no nearer than
the view begins; scales what the whole of each stands for, 1 if not
said, its last colour on to that
```

### chart-label

```code
(chart-label chart text x y size) -> figure

words with their left at x and their foot at y, of the chart
```

### chart-range

```code
(chart-range series [first]) -> :nil | (lo hi)

the least and most of the values of series, (id colour points [dim]),
points ((step value) ...), of the steps from first on: what a chart
fits, given to charts side by side so they read alike
```

### chart-say

```code
(chart-say fig text)

a chart's words made to say other words, only if they do
```

### chat-ask

```code
(chat-ask url body lambda [key]) -> reply

a question put to a server, or to this machine's own model if url is the folder it is in
```

### chat-ask-own

```code
(chat-ask-own folder body lambda) -> reply

as (chat-ask), of a model that this machine runs itself
```

### chat-ask-server

```code
(chat-ask-server url body lambda [key]) -> reply

a question put, a pmap of the model, the messages and what else there is to say, and its answer, :why in it if
there is none. As it comes it is told, (Chat-reply), and (chat_told :wait "") now and then till it does: if any
of those gives :stop it is left off there
```

### chat-heads

```code
(chat-heads url key) -> pmap

what says who asks, if there is a key and it may go there
```

### chat-model

```code
(chat-model url [key]) -> :nil | str

the name of what a server has, the first of them, :nil if there is no server
```

### chat-models

```code
(chat-models url [key]) -> :nil | (str ...)

the names of all a server has, :nil if there is none there or it does not say. Of a folder that a model was given out
in, which this machine runs itself, it is that one
```

### chat-state

```code
(chat-state url) -> :nil | str

if the model is in memory, for a server that has a /status with its weights, :nil of any other: "model loaded",
"model loading 42%", "model unloaded", it is loaded again by the next question, or "no server". One of this
machine's own says "model reading the talk 42%" too
```

### check-date

```code
(check-date td) -> :t | :nil
```

### child-loop

```code
(child-loop timeout child_fn) -> :t | :nil

each message that comes is given to child_fn, (child_fn msg mbox), with
the mailbox it came to, till the child is told to go, :t, or has had
nothing for timeout us, :nil
```

### child-said

```code
(child-said) -> :nil | msg

the first a child is told, what it is to do, ten seconds waited for:
who started it may be gone before it says
```

### choice-chances

```code
(choice-chances outs which may) -> doubles

the chance of none, and then of each, by what the judge said of it of one of the choices
```

### chooser-back

```code
(chooser-back net rows outs_e value_e made view)

a loss taken back through all of it, after (chooser-outs): how it grows with each
thing the judge said, and with what was to be earned, added to the gradients
```

### chooser-choice-error

```code
(chooser-choice-error net choice advantage return) -> loss

one choice taken back, (rl-sample-error) of any number of choices, by how much more it earned than
it was to, and what it did
```

### chooser-choose

```code
(chooser-choose net rows may rnd) -> (choice outs)

choices made as it learns, by their chances, (rnd) a number from 0 to 1, and what the
judge says of each row. may is what may be chosen for each: :t any, a list of :t or :nil
for each row those, or :nil if that is no choice to make now
```

### chooser-copy-error

```code
(chooser-copy-error net rows picks [may]) -> loss

how unlikely a choice is, taken back: to learn to do as another does
```

### chooser-learn

```code
(chooser-learn net runs rate passes [copy later trace]) -> (net loss many)

all that was chosen learnt from so many times over, in an order of chance; copy, to do
as was done, whatever came of it
```

### chooser-models

```code
(chooser-models inputs choices [wide]) -> models

of rows of so many numbers, and so many choices of them, the eye making 32 numbers of
each, and the judge as many of that, if it is not said
```

### chooser-net

```code
(chooser-net models params) -> net
```

### chooser-none

```code
(chooser-none outs) -> (doubles ...)

no loss, of all the judge said
```

### chooser-outs

```code
(chooser-outs net rows) -> (outs value made view)

of each row what the judge says, a number for each choice, and what is to be
earned; and what the eye made of each, and the overview
```

### chooser-params

```code
(chooser-params models [lean]) -> doubles

the numbers of a new one, at random, the judge's last layer near 0, so any is as
likely, or each worth about lean: at -4 none is chosen as often as fifty others
```

### chooser-samples

```code
(chooser-samples runs later trace) -> ((choice advantage return) ...)

how much more each choice earned than it was to, as many spreads from their mean as
that is. A run is choices one after another, :nil an end, what comes after it no doing
of theirs; later is how much what is earned a choice later is worth now, and trace how
far on what was earned is laid to a choice, (rl-advantages)
```

### chooser-step

```code
(chooser-step net adam rate many) -> net

a step of Adam down the gradients of so many choices, that are 0 again
```

### circle

```code
(circle r) -> path

cached circle generation, quantised to 1/4 pixel
```

### civil-from-days

```code
(civil-from-days days) -> (year month day)

O(1) arithmetic calendar conversion (month 0..11, day 1..31)
```

### clamp

```code
(clamp x lo hi) -> x

x, no lower than lo and no higher than hi
```

### class-at

```code
(class-at cls classes) -> index

the place of a class in the list of classes, put on its end if new
```

### class-table

```code
(class-table cls) -> str

a class as a byte for each character there is, 1 one of the class, so
the native looks a character up, no search. A chain's literal is in
the list of classes too, its characters in any order
```

### classes-stale?

```code
(classes-stale?) -> :t | :nil

is any source the classes were read from newer than what is kept of
them: this file, each .vp, and each class.inc, where the methods are
declared. The time of a file is to the second. A source written in the
second the cache was made in is taken to be newer than it: trace -w
writes sources just after it reads them, and the cache then said, to the
next that asked, what they had been
```

### classify

```code
(classify nodes)

what each node of the tree is, worked out the once, from the tree
alone: the rule of each list, from the top down, then how wide each is
on one line, and whether it must be over more than one, from the bottom
up. A list of what is left to do, it does not call itself
```

### clip-get-rpc

```code
(clip-get-rpc) -> string
```

### clip-put-rpc

```code
(clip-put-rpc string)
```

### clip-service

```code
(clip-service) -> :nil | net_id

the clipboard service to use. Each desktop has one of its own, on its
node, it talks to the clipboard of the host through the GUI driver of
the node. An app with a window is on its desktop's node and has that
one, so a desktop that quits does not take the clipboard of another.
On a host with a clipboard of its own they are all that one clipboard.
A task on a node with no desktop has any one there is on the machine
```

### collide-after

```code
(collide-after turn fit) -> :nil | quaternion

a turn of its own, fit, after another, either :nil for none
```

### collide-attach

```code
(collide-attach collide owner centre offset bound type sensor turn fit mask) -> id

a body of an owner made, (:attach), not yet filed for the sweep
```

### collide-bits

```code
(collide-bits given) -> given

a type or a mask as given, of a bit at least, never none or 0
```

### collide-body

```code
(collide-body collide centre bound type sensor turn mask) -> id

a body made, (:add), not yet filed for the sweep: what makes it files
it the once, (:reflat), when all of it is said
```

### collide-broad

```code
(collide-broad collide all) -> grid

the grid of the broad phase, made again if it is old, in VP,
collide-file: the bodies were moved in place, (:refile) (:stale), or
more were made or moved one by one than a look takes as fresh; or, the
sweep's, all, every time, as every body must be in it where it is.
With still bodies, (:add_shape) :still, it holds only the rest, and
the still ones are in a grid of their own, (:broad_still), made again
only as more are made or moved than go with its wide ones; one let go of is not taken again till
then, as that grid still has its number
```

### collide-cands

```code
(collide-cands collide p half) -> nums

the bodies that may be in a box square to the world, p its centre and
half its half sizes, by the grid, and the grid of the still ones if
there are any, collide-look
```

### collide-fresh

```code
(collide-fresh collide id)

a body the grid does not have where it is: a look takes it as it is,
till there are too many, then the grid is made again
```

### collide-held

```code
(collide-held collide id held)

a body among those turned as it refiles, :t, or not, :nil: each held
one awake, where it is in them kept, so it comes and goes at once
```

### collide-holds

```code
(collide-holds region qr b qb d) -> :t | :nil

is a bound b turned by qb, d from the middle of a region turned by qr,
a bound too, all in it
```

### collide-local

```code
(collide-local q v) -> doubles

a way of the world as it is to a thing turned by q
```

### collide-near-of

```code
(collide-near-of d wrap) -> doubles

a way from one place to another, the shortest round a world that
wraps, in place: each number less the nearest whole of the world's
widths, a way it does not wrap, a width of 0, as it is
```

### collide-rank

```code
(collide-rank collide id) -> num

a body's rank: a leads b, its being due testing the pair, if a's is
the less: a sensor first, then the one tested more often, then a big
one, then the less; a still one last of all, never due, as the one it
meets leads
```

### collide-reach

```code
(collide-reach bound) -> double

how far from its centre a bound reaches at most, however turned
```

### collide-slots

```code
(collide-slots grid cells n) -> grid

as many slots as twice the bodies it holds, a power of two the cells
are hashed to; a slot a cell if the world wraps every way and has no
more cells than that
```

### collide-still

```code
(collide-still collide id)

a still body the still grid does not have where it is, put with the
wide ones of it, which every look and every body due has, till there
are too many, or no grid yet, then that grid is made again. Making it
is of every still one, so never for one: a wreck opening puts dozens
in and looks about each
```

### collide-world

```code
(collide-world q v) -> doubles

a way of a thing turned by q as it is to the world
```

### comp-over

```code
(comp-over comp figure)

what it was told to do when it is over
```

### compile

```code
the graph, a list of elements, each its kind then what it takes: a test

its class, a split the offsets of its ways on, a group's edge its slot
```

### config-keep

```code
(config-keep file config) -> config

the settings written to file, for (config-kept) the next run
```

### config-kept

```code
(config-kept file version defaults) -> emap

the defaults, an Emap, with what was kept in file laid over them but
its :version. A file of a later version than this, from a newer copy,
or older than +config_since, of the .tre encoding before, or none, or
one that does not read, edited by hand and broken, gives the defaults
```

### copy-selected

```code
what is selected to the clipboard
```

### count-bars

```code
(count-bars counts colours mesh files lens eye right up forward pixel spread_x spread_y at) -> draws

counts going down, ((left from) ...), nums, as bars in the middle of
the view under what is gathered, (charge-bars), the first highest:
each from its left as far as what is left is of what it was counted
from, and past that; none left, all of it lit; colours, (left past
lit). The rest as (charge-bars) has it
```

### cpm-bits

```code
(cpm-bits format) -> bits

the bits a pixel of a format takes in the stream, those of 12 and 15
padded to 16
```

### cpu

```code
(cpu) -> sym
```

### crc32

```code
(crc32 data [crc]) -> crc
```

### create

```code
a child is started, the word that it has comes to the task mailbox.

If the children are to be away from this node, and there is another,
it is on one of the others, each in turn, and off the nodes named too
if there are others still; if they are to be here, it is on this one;
if off the desktops, where the farm puts it, but on a node that shows
none, nor this one if another is clear: a herd's node, (Local), that
is, the next of this machine's that is not
```

### create-word

```code
tail is what follows the word, a space, or nothing for a part of a

word that goes on in the next line. With a link, where it goes, the
word is a Link, and is connected to the :link_event of the Md, if
whoever made the Md gave it one
```

### cross-send

```code
the mouse has come on to a view, or gone off it, the event's type
```

### crowd-free

```code
(crowd-free crowd) -> :nil
```

### crowd-make

```code
(crowd-make worlds many solids dt steps [joints_least]) -> :nil | crowd

so many of the things that are in some Jointeds, a kind in each, among
solids, a list as (. jointed :solids) has it, a step of dt seconds cut into
so many small ones. Which kind each is, is its +ground_row's design, a
number of +crowd_kinds, the first's if not said. There may be more solids
than in a Jointed, but no more of them in the range of one. The +aim_rows of
each thing are as many as the most joints of a kind, or as joints_least, for
a kernel that writes them so far apart whatever kinds there are. :nil with no
GPU, or one that does not build the solver in a while, a Pi 4's would be
most of an hour at it: the first time a machine is asked it is tried
```

### crowd-step

```code
(crowd-step crowd) -> ticket

all of them on by a step, given to the GPU and not waited for
```

### crypto-same?

```code
(crypto-same? a b) -> :nil | :t
```

### crypto-xor

```code
(crypto-xor a b) -> str

two strs as long as each other, a byte at a time
```

### csr-cmp

```code
(csr-cmp csr1 csr2) -> + 0 -
```

### csr-floor

```code
(csr-floor csr) -> csr

floor cursor to line boundaries
sorted cursor with point towards the bottom
```

### csr-map-delete

```code
(csr-map-delete px py cx cy ax ay) -> (nx ny)

map a point (px py) against a deletion from (cx cy) to (ax ay)
```

### csr-map-insert

```code
(csr-map-insert px py icx icy ecx ecy dy ax ay) -> (nx ny)

map a point (px py) against an insertion at (icx icy) ending at (ecx ecy)
```

### csr-sort

```code
(csr-sort csr) -> csr

sort cursor so (cx cy) <= (ax ay)
```

### csr-within

```code
(csr-within csr1 csr2) -> :t | :nil

returns :t if csr2 is enclosed within (or equal to) csr1
```

### curve-apart

```code
(curve-apart i j n) -> num

how many samples apart two are, round the loop
```

### curve-clear?

```code
(curve-clear? xs zs grid cell gap far crosses near) -> :t | :nil

do no two parts of the line far apart along it come nearer than gap,
but within near samples of where it crosses, (curve-grid)
```

### curve-controls

```code
(curve-controls shape lobes n radius spread skew picks wander wide swell) -> ((x z) ...)

n control points, in turn round a :loop, or a :knot, a Lissajous
figure, x across wide times radius by its turn, z of lobes times the
turn, so many lobes up and down, one crossing fewer; skew moves the two
out of step, a quarter turn the most open. A knot's points are moved
the less near its middle, where it crosses, so it still does. Or a
:ring, twice round as far out as radius, swelling and shrinking swell
of it so many times, lobes, crossing itself as often; skew turns it,
its points moved half as much out and in. Each point's angle wanders
up to wander of the step between them, and how far out it is up to
spread of radius, by two picks each from 0 to 1
```

### curve-crosses

```code
(curve-crosses xs zs grid cell far) -> ((i j) ...)

where the line crosses itself, each pair of segments that cross, i
the less, of parts at least far samples apart, (curve-grid)
```

### curve-dense

```code
(curve-dense controls fine fine_most) -> (xs zs)

the closed spline through the control points, fine points of each
segment at least, none more than fine_most apart along it, centripetal
so it neither loops nor cusps
```

### curve-grid

```code
(curve-grid xs zs cell) -> Fmap

the samples in each cell of a grid of that size, by "cx cz"
```

### curve-knot

```code
(curve-knot a b) -> double

the step of a centripetal knot, the root of the distance
```

### curve-lengths

```code
(curve-lengths xs zs) -> (lens total)

how far along the closed line each point is, and the last back to the
first, and how far round it is
```

### curve-lerp

```code
(curve-lerp a b ta tb t) -> (x z)

a point between two at knots ta tb, at knot t
```

### curve-near

```code
(curve-near grid cell x z) -> (i ...)

the samples of the cells round a place
```

### curve-resample

```code
(curve-resample xs zs step_most) -> (xs zs step)

the closed line at a whole number of samples round, each step apart,
no more than most, along the straights between its points
```

### curve-resample-spline

```code
(curve-resample-spline xs zs step_most) -> (xs zs step)

the closed line of samples near a step apart sampled again a whole
number of them round, each step apart, no more than most, along the
Catmull-Rom curve through them, not the straight between, so no bend
is made a polygon
```

### curve-round

```code
(curve-round xs zs step step_most least span look passes) -> (xs zs step)

the closed line of samples step apart with none turning tighter than
least round: the stretch round each run of those that do, span either
side, or less on a line too short to hold it, eased a pass at a time, each of its samples moved toward the
middle of its two by a share that grows from none at the stretch's
ends to half at its middle, so the turn spreads along it as a smooth
swell with no edge, till none turns too tight, looked at every look
passes, or passes; then sampled again along the curve through it, no
more than most apart, (curve-resample-spline). A line with none as it
was, xs and zs eased in place
```

### curve-sine

```code
(curve-sine txs tzs i j) -> double

the sine of the angle two samples cross at, of their ways along
```

### curve-smooth?

```code
(curve-smooth? xs zs kink) -> :t | :nil

no step turns more than kink, a cos, from the one before: past it the
line doubles back on itself, which a smoothed sharpness misses
```

### curve-through

```code
(curve-through (key ...) sub) -> (doubles ...)

the keys, lists of as many numbers, and sub steps from each to the next,
on the Catmull-Rom curve through them all, not closed, its keys evenly
apart: the cross sections of a hull, a camera's path
```

### curve-turn

```code
(curve-turn xs zs i) -> double

how sharp the closed line turns at sample i, 1 over its radius, plus
to the left: the turn from the step before to the step after, over
half their length
```

### curve-ways

```code
(curve-ways xs zs step smooth) -> (txs tzs ks)

the way along at each sample, of length 1, and how sharp it bends, 1
over its radius, plus to the left, smoothed over smooth samples either
way
```

### cwb-add

```code
(cwb-add doc item [index]) -> item

put an item on top of a layer, default the top one
```

### cwb-adopt

```code
(cwb-adopt doc item) -> item

give an item, and each item in it if it is a group, an id of this
document, if it has none
a list that grows as it is gone along, so ids are in the order of
the items, a group and then what is in it
```

### cwb-bounds

```code
(cwb-bounds items [m]) -> (x y x1 y1) | :nil

the box round all that the items draw, :nil if they draw nothing: the
boxes they keep, (cwb-box), put through m if one is given. A group
that is turned has the box round its turned box, a little more than
what it draws, as a turned shape has round its own
```

### cwb-box

```code
(cwb-box item) -> (x y x1 y1) | :nil

the box round what an item draws, in the space of what holds it, the
document or its group, as kept. :nil if it draws nothing. Those not
kept are worked out, the groups in it before the group, each once
```

### cwb-box-forget

```code
(cwb-box-forget doc id) -> doc

what an item draws has changed and nothing was told, a list in a group
in a group: its box, and that of each group it is in, are let go of.
A look through the document for it
```

### cwb-box-keep

```code
an item's box worked out and kept, :none if it draws nothing: a

shape's from what it is flattened to, a group's from what is in it,
whose boxes are kept already if they are groups, (cwb-box). Not a
(reduce) from :nil, that starts from the first of them
```

### cwb-box-put

```code
an item's box, of its own space, put through its matrix and kept,

:none if it draws nothing
```

### cwb-d

```code
(cwb-d [cmd | num] ...) -> d

a path from its commands and numbers, (cwb-d "M" 0 0 "L" 10 5 "Z")
```

### cwb-d-arc

```code
(cwb-d-arc cx cy r a0 a1 [pie]) -> d

part of a circle about a point, from one angle round to another the
way the angle grows, in radians from the x axis. A slice of pie, with
the two lines to the middle, if pie. Once round or more is a circle.

It is written as arcs of no more than a third of a turn each. The A
of a path says where an arc ends and not where its middle is, that
is worked out from the two ends, and when they are close together,
an arc most of the way round, or across from each other, half way,
there is little to work it out from: the arc came off its circle
```

### cwb-d-dashes

```code
(cwb-d-dashes points dash gap [closed]) -> d

a line through each point in turn, points is x y x y ..., as dashes,
each dash long with a gap after it, as (path-dash) makes them
```

### cwb-d-ellipse

```code
(cwb-d-ellipse cx cy rx [ry]) -> d

an ellipse about a point, a circle if only one radius is given
```

### cwb-d-line

```code
(cwb-d-line x y x1 y1) -> d
```

### cwb-d-paths

```code
(cwb-d-paths paths [closed]) -> d

a line through the points of each path in turn, each closed if said,
the dashes of (path-dash) say
```

### cwb-d-points

```code
(cwb-d-points points [closed]) -> d

a line through each point in turn, points is x y x y ..., back to
the first if closed
```

### cwb-d-rect

```code
(cwb-d-rect x y x1 y1 [r]) -> d

a box from one corner to the other, its corners round by r if given
```

### cwb-doc

```code
(cwb-doc [width height]) -> doc

a new document, of one empty layer. The background is a colour, 0
for none, what is behind shows. The style is what the app draws
behind it to work on, :plain :grid :lines or :axis, with :grid the
gap, it is not part of the picture. Nor is :view, how it was last
looked at, (x y zoom turn): the point of it at the top left of what
showed it, how big, and how many quarters turned. The things of a document are anywhere, what
shows it is a view of some of that, and :nil is from 0 0 at 1
```

### cwb-doc-bounds

```code
(cwb-doc-bounds doc) -> (x y x1 y1) | :nil

the bounds of the document as it is now, the box round all that every
layer draws, :nil if nothing: the boxes its items keep, joined
```

### cwb-draw

```code
(cwb-draw canvas doc [m clip skip]) -> count

draw every layer that is not hidden, the first at the back. skip is
ids, of items of the layers, that are not drawn, those being moved
about, which are drawn over the rest
```

### cwb-draw-items

```code
(cwb-draw-items canvas items [m clip]) -> count

draw items on a canvas, by a matrix, as they are if not given. With
a clip, a box in the canvas's space, a shape that is nowhere in it
is not drawn. How many shapes were drawn
```

### cwb-each

```code
(cwb-each doc fnc)

call (fnc item layer_index holder) for every item of the document,
those in groups too, the holder is the list it is in
```

### cwb-find

```code
(cwb-find doc id) -> :nil | (item layer_index holder)

an item by its id, with the layer it is in and the list that holds it
```

### cwb-fit

```code
(cwb-fit doc [pad]) -> :nil | (dx dy)

make the document the size of what is in it: every item of every
layer is moved, all by the same, so that the box round them all is
pad in from the top left, default 16, and the width and height are
that box and pad all round. How far they were moved, :nil for a
document with nothing in it, which is left as it is
```

### cwb-flat

```code
(cwb-flat shape) -> (fills strokes (x y x1 y1) | :nil)

there may be more after those three, kept with them: take it apart
with &ignore last. (board-hull) keeps the hull of a shape there
the polygons a shape is drawn with, those of its fill and those of
its stroke, and the box they are all in, in its own space, as
(outline-flat) gives them. :nil for the box of a shape that draws
nothing. Worked out once and kept
```

### cwb-get

```code
(cwb-get item key) -> value
```

### cwb-group

```code
(cwb-group items [key val] ...) -> group
```

### cwb-hit

```code
(cwb-hit doc x y [tol m]) -> :nil | (item layer_index shape)

the item of a layer a point is on, the one on top, in a layer that is
not hidden or locked. The item is one of the layer's own, a group if
the shape that was hit is in one. m is the matrix the document is
seen by, if the point is in the space of a view of it. Only an item
whose box is near the point is looked into, and in it only the groups
near it, (cwb-walk)
```

### cwb-id-set

```code
(cwb-id-set ids) -> ids | set

ids as what is quick to ask of: the list if it is short, or a set of
them. One that is a set already is that set
a set says it is a list too, so it is asked if it is a set, first
```

### cwb-id?

```code
(cwb-id? ids id) -> :nil | found

is an id one of these, a list or what (cwb-id-set) made of one
```

### cwb-in

```code
(cwb-in data) -> :nil | doc

a document from the tree of one, (cwb-out), of this version. Anything
else is not a document
```

### cwb-in-box

```code
(cwb-in-box doc box [m]) -> ((item layer_index) ...)

the items of the layers that are wholly in a box, as a drag round
them has it, not those of a layer that is hidden or locked
```

### cwb-inv

```code
(cwb-inv item) -> matrix

the inverse of an item's matrix, kept with it
```

### cwb-item

```code
(cwb-item type key_vals) -> item
```

### cwb-item-in

```code
(cwb-item-in tree) -> item

an item from what a file has of it. A key that is not known is kept,
in others, to be written back as it was.
Each item is put in its place in the list that is to hold it, which
is made first, with a place for each
```

### cwb-item-out

```code
(cwb-item-out item) -> tree

an item as it is in a file: its type, then each thing it has that is
not what it would have anyway, a key and its value. A group has its
items the same way. What is left to do is a list
```

### cwb-items

```code
(cwb-items doc [index]) -> items

the items of a layer, default the top one, the list itself
```

### cwb-items!

```code
(cwb-items! group items) -> group

what is in a group is that list now, and its box is not what it was.
A group that holds it is not told: who changes what is in a group in
a group says so to each that holds it, (cwb-box-forget)
```

### cwb-layer

```code
(cwb-layer doc [index]) -> (name flags items)

a layer, default the top one
```

### cwb-load

```code
(cwb-load stream) -> :nil | doc

a document from a .cwb file
a file that is not a tree at all throws as it is read, where there
are errors to throw
```

### cwb-mat-paths

```code
(cwb-mat-paths m paths) -> paths

new paths, each moved by the matrix
```

### cwb-mat-place

```code
(cwb-mat-place m) -> (place slant)

a matrix as a place, and the slant that is left over, the part of it a
place can not say: m is the place's matrix by (1 slant 0 0 1 0). It is
0.0 for a matrix made of moves, turns and sizes alone
```

### cwb-new-id

```code
(cwb-new-id doc) -> id
```

### cwb-num

```code
(cwb-num n) -> str

a number as a path has it, no more of it than there is
```

### cwb-out

```code
(cwb-out doc) -> emap

a document as the tree a .cwb file is, to be saved by itself or as a
part of something else that is
```

### cwb-outline

```code
(cwb-outline shape) -> ((closed path) ...)

the lines of a shape, each open or closed, in its own space. The
letters of a :text are closed. A line of less than two points is
left out
```

### cwb-paper

```code
(cwb-paper canvas width height back style gap [y y1]) -> canvas

on a canvas that is width by height: back, a colour, 0 for plain
paper, and the lines of the style, gap apart. Only rows y up to y1 if
given. It is all boxes, so that a clip, if the canvas has one, holds
```

### cwb-pick

```code
(cwb-pick items ids [out]) -> items

those of the items whose id is one of the ids, in the order they are
in, or with out those whose id is not
```

### cwb-place

```code
(cwb-place item) -> place
```

### cwb-place!

```code
(cwb-place! item place) -> item

put an item in a place, and work out its matrix and the inverse of that.
Its box is not where it was, (cwb-box)
```

### cwb-place-mat

```code
(cwb-place-mat place) -> matrix

the matrix that does what a place says: sized, turned, then moved
```

### cwb-remove

```code
(cwb-remove doc id) -> :nil | item

take an item out of the document, a group goes with all in it. The
groups it was in are not the size they were
```

### cwb-remove-ids

```code
(cwb-remove-ids doc ids) -> doc

take many items out at once. Those that are items of a layer, as
what is selected is, go in one pass of each layer. Any that are not,
inside a group, are then taken out one by one
```

### cwb-rub

```code
(cwb-rub item x y r) -> :nil | items

an item that (cwb-rub?) with what of it is within r of a point, of
the space it is in, rubbed out. The lines that are left, each a new
item like it, none if all of it went. :nil if none of it was that
near. An end that was its own keeps how that end was drawn, an arrow
say, and an end that was cut is round
```

### cwb-rub-points

```code
(cwb-rub-points p cx cy r) -> :nil | ((x y x y ...) ...)

a line through points, x y x y ..., with what of it is within r of a
point taken out. What is left, each a line of two points or more,
cut where it meets the circle, to the nearest sixteenth, a root is
not exact and a path is text. :nil if none of it was within r
```

### cwb-rub?

```code
(cwb-rub? item) -> :t | :nil

can part of it be rubbed out: a line, one that is drawn and not
filled, and has an end. A box, a filled thing, words and a group can
not, each is all there or not there
```

### cwb-save

```code
(cwb-save doc stream) -> stream
```

### cwb-set

```code
(cwb-set item [key val] ...) -> item

set what an item has. What it was flattened to is let go of, and its
box, unless all that was set was its place, its name, its props or its
user, which do not change what it is flattened to. :place is a place, :m a
matrix, which is made a place, (cwb-mat-place), and its slant, if it
has any, left out: nothing is slanted
```

### cwb-shape

```code
(cwb-shape d [key val] ...) -> shape

a shape of that path, black, 2 wide and not filled unless it is said.
The keys are :fill :stroke, each a colour, 0 for none, :width, :rule,
:nonzero or :evenodd, :join, :miter :bevel or :round, :cap1 and :cap2,
its two ends, :butt :square :tri :arrow or :round, :m, :name, :props
```

### cwb-shape-hit?

```code
(cwb-shape-hit? shape m x y [tol]) -> :t | :nil

is a point on what a shape draws, its fill or its stroke, or within
tol of it, default 0
```

### cwb-shape-touch?

```code
(cwb-shape-touch? shape m box) -> :t | :nil

does what a shape draws, its fill or its stroke, touch a box of the
space m puts it in: is in it, crosses it, or has it inside. Not the
box round the shape: a line that goes corner to corner of its box is
not touched by a box in one of the other corners
```

### cwb-slot

```code
(cwb-slot key) -> index
```

### cwb-text

```code
(cwb-text text x y [key val] ...) -> shape

words, their left end and the line they sit on at that point. :font
and :font_size say which letters, they are filled, black unless it is said
```

### cwb-text-mid

```code
(cwb-text-mid text x y [key val] ...) -> shape

words with their middle at a point, to label a box by its middle say
```

### cwb-touch-box

```code
(cwb-touch-box doc box [m]) -> ((item layer_index) ...)

the items of the layers that a box touches, as a box dragged out to
select has it: an item any shape of which is in it, crosses it or has
it inside. Not those of a layer that is hidden or locked. Only an item
whose box is near it is looked into, (cwb-walk)
```

### cwb-unslant

```code
(cwb-unslant item m) -> items

put an item where a matrix of what holds it says, as an ungroup puts
what was in a group: the group's matrix and the item's together. Most
are a place, and the item is put there, and is all there is. One that
slants, an item turned in a group that was sized more one way than the
other, is a place and a slant, and a place can not slant: the slant is
put into what it is. A group's is put into its items, the same way, and
a shape is made what it draws, its fill and its line, each a polygon,
slanted, as a bite makes it. Those new ones have no id. No function
here calls itself: what is still to do is a list, each an item, its
matrix and the list what it makes goes into
```

### cwb-walk

```code
(cwb-walk items m fnc [near])

call (fnc shape matrix) for each shape of the items, and of the
groups in them, the one at the back first. The matrix is the one that
puts the shape where it is in the space the items are in, given one
for that space, +mat3x2_unity for none. A list of what is left to do, no function
here calls itself.

With near, a box of the space m puts them in, an item whose box,
(cwb-box), is nowhere in it is passed by, and all that is in it: only
what is near is gone into. near is taken into the space of what holds
each item, once for each group gone into, so no item's box is moved:
a box round it there, bigger if the group is turned, so nothing near
is missed
its own names are of no caller's: a function given it that names one
has the walk's
```

### database-read

```code
(database-read file) -> db

as many as want to may read it at once
```

### date

```code
(date [secs]) -> (sec min hour day month year dotw)
```

### date-dos

```code
(date-dos stamp) -> (time date)

a (date) as MS-DOS keeps it, as zips and exFAT do: two seconds at a
time, months from 1, years from 1980, none before
```

### day-blend

```code
(day-blend a b ka kb) -> doubles

a times ka and b times kb, two ways or colours added
```

### day-clock

```code
(day-clock at) -> minutes

the day so many seconds into it as a clock's time, minutes past
midnight: its day 07:00 to 19:00, dusk to 21:00, night to 05:00 and
dawn to 07:00
```

### day-mix

```code
(day-mix day night dusk d k) -> doubles

a colour of the day, from day to night by d, and to dusk's by k
```

### day-of-the-week

```code
(day-of-the-week dotw) -> str
```

### day-on

```code
(day-on seconds)

the day as it is so many seconds on from where it started, of an app that
has it as day, a Day, put in its own vars, (day-state): sun_at moon_way sun
haze above daylight shine night
```

### day-round

```code
(day-round at total) -> at

a time brought round into a day, from 0 up to total
```

### day-state

```code
(day-state at) -> (sun_at moon_way sun haze above daylight shine night)

the day at so many seconds into it, round and round: the way to the
sun, the way to the moon, the way the light comes from, the sun's or
the moon's, as long as it is strong, 1 or less, the colours of the haze, the sky above, the light on the
land and how it shines, and how much it is night, 0 to 1
```

### days-from-civil

```code
(days-from-civil year month day) -> days
```

### days-in-month

```code
(days-in-month month year) -> days (28..31)
```

### days-in-year

```code
(days-in-year year) -> 365 | 366
```

### decode-date

```code
(decode-date str) -> td
```

### deflate-compress

```code
(deflate-compress in_stream out_stream [zlib]) -> :t

the bytes of in as DEFLATE, raw, or with zlib's head and sum round it.
32KB a block, of the fixed codes, a match looked for by native code at
the place the 3 bytes from each were last, as far back as 32KB
```

### der-at

```code
(der-at data at) -> :nil | (tag start end head)

the thing of DER at a place: its tag, where what is in it starts and
ends, and where its head starts, at
```

### der-bytes

```code
(der-bytes data item) -> str

what is in a thing, without its head
```

### der-in

```code
(der-in data item) -> ((tag start end head) ...)

the things inside a thing
```

### der-kids

```code
(der-kids data from to) -> ((tag start end head) ...)

the things one after the other from one place to another
```

### der-oid

```code
(der-oid byte_data) -> str

an object identifier as it is written, 1.2.840.10045.2.1
```

### der-whole

```code
(der-whole data item) -> str

a thing with its head, as it was signed
```

### desktop-keep

```code
(desktop-keep home size)

what it is opened at from now on
```

### desktop-left

```code
(desktop-left size width height full) -> (width height full)

what a window of that size is, now it is told to be this one
```

### desktop-size

```code
(desktop-size home width height) -> (width height full)

as it was left, or the size given. It is read before there is a lock
service to ask, so with no lock, and a file that does not read is one
never written
```

### desktop?

```code
(desktop? node) -> :t | :nil

a node of this machine that shows a desktop, by its @Gui; one of
another machine's is not seen, its services are its own
```

### destroy

```code
a child is told to go, the job it had goes back on the queue
```

### dia-arrow

```code
(dia-arrow x y x1 y1 [heads]) -> group

a line from a point to a point, an arrow at its far end, or with
heads :none no arrow, :both one at each
```

### dia-box

```code
(dia-box text w h [fill size bold]) -> (group width height)

a box of a size that is given, with words in the middle of it. text
is a str, or a list of them for lines one under another, the first
bold if bold is :first
```

### dia-card

```code
(dia-card title under sections [fill]) -> (group width height)

a card: a band with a title and a line of smaller words under it,
then sections, each a heading and its rows, ((heading (row ...)) ...).
A section of many rows is set in columns. Its top left is at 0 0
```

### dia-class

```code
(dia-class name under chain kids sections) -> doc

the diagram of a class: what it comes of, from the first to it,
along the top, its card, name under and sections as (dia-card), and
below that the classes that come of it. chain and kids are names
```

### dia-cube

```code
(dia-cube (x y z) (w h d) unit fill [cuts line]) -> group

a box, its top and the two sides that are seen, the page's 0 0 where
the place 0 0 0 is. cuts is how many each side is cut in, by lines, and
line how wide all of them are. Those further off are to be put first
```

### dia-doc

```code
(dia-doc parts [pad]) -> doc

a document of parts, each a group or a shape, as big as they are and
pad round them, default 12. Its paper is put in as it is saved,
(diagram-save), or is a :background put in the doc before. It is
one picture, so its parts are one group, as a board inserting it or
opening it has it, and taken apart by an ungroup
```

### dia-elbow

```code
(dia-elbow x y x1 y1 [heads]) -> shape

from a point across, down or up, and across to a point, as the
branches of a tree are drawn
```

### dia-head

```code
(dia-head x y x1 y1) -> shape

the head of an arrow that comes from a point and ends at another, a
filled triangle big enough to be seen at the width a diagram's lines are
```

### dia-hierarchy

```code
(dia-hierarchy nodes [alone]) -> doc

the tree of nodes, ((name parent) ...), and under it, in rows, those
that come of nothing and have nothing come of them, with alone, a
line of words, over them. They are not in the tree, a tree of one each
```

### dia-iso

```code
(dia-iso x y z unit) -> (x y)

where a place is on the page, unit how long 1 is
```

### dia-join

```code
(dia-join scene from to [label heads bend]) -> scene

a line from one named box to another, with an arrow at the far end,
heads :none or :both for none or two. It leaves and arrives at the
sides that face each other. label, words at its middle. bend :elbow
for a line that goes across, then up or down, then across
```

### dia-move

```code
(dia-move items x y) -> group

items as one thing, put at a point
```

### dia-pill

```code
(dia-pill text [size bold fill]) -> (group width height)

words in a box with round corners, its top left at 0 0
```

### dia-put

```code
(dia-put scene name part x y) -> scene

put a part, (group width height), with its top left at a point. With
a name it can be joined to, :nil for one that is only there
```

### dia-row

```code
(dia-row pills gap max_width) -> (group width height)

pills, each (group width height), set left to right, onto another
line when they would be wider than max_width. Top left at 0 0
```

### dia-say

```code
(dia-say scene text x y [size bold color]) -> scene

words on the scene, their left end and the line they sit on at a point
```

### dia-scene

```code
(dia-scene) -> scene

nothing yet: the lines, the boxes, where each box that has a name
is, and what lies under it all
```

### dia-scene-doc

```code
(dia-scene-doc scene [pad]) -> doc

the document of a scene, its lines under its boxes
```

### dia-shade

```code
(dia-shade argb k) -> argb

a colour as a side has it that gets k of the light, 0.0 to 1.0
```

### dia-shape

```code
(dia-shape scene d [key val] ...) -> scene

put a shape, a (cwb-d) path and its keys, :fill :stroke :width and the
rest of (cwb-shape), over the parts of the scene, where its boxes are
```

### dia-shape-under

```code
(dia-shape-under scene d [key val] ...) -> scene

put a shape under everything, as (dia-under) a part
```

### dia-side

```code
(dia-side box way) -> (x y)

the middle of a side of a box, (x y w h): :left :right :top :bottom
```

### dia-tree

```code
(dia-tree nodes [here]) -> (group width height)

a tree, its root at the left and what comes of each thing to the
right of it. nodes is ((name parent) ...), parent :nil or a name not
among them for a root. here, a name, is marked. Top left at 0 0
```

### dia-under

```code
(dia-under scene part x y) -> scene

put a part under everything, the lines too: a box that others are
in, a node with its tasks, which a line to one of them crosses
```

### dia-width

```code
(dia-width text size [bold]) -> width

how wide words are in letters of that size
```

### dia-words

```code
(dia-words text x y size [bold color]) -> shape

words, their left end at x and the line they sit on at y
```

### diagram

```code
(diagram name doc)

what a script of docs/diagrams/ saves its scene with, beside itself by
its own name, as make all docs runs it
```

### diagram-save

```code
(diagram-save doc file)

a diagram saved, a document of a whiteboard, on the paper its inks are
for, whatever the page it is shown on: white, or a background of its own
```

### diff-hunk

```code
one change, the lines of a that go and the lines of b that come, from

after line ha of a and line hb of b. The ironed path has them in
blocks, so they are written as blocks, a run of lines deleted, a run
added, or the one changed for the other
```

### diff-range

```code
a line, or the first and last of a run of them
```

### dir-list

```code
(dir-list path) -> (names kinds)

what is in a folder, each name and what the host says it is, "f" a
file, "d" a folder, "l" a link to a file, as two lists. Not "." nor "..",
nor a link to a folder, nor what is none of them. Nothing for a folder
that is not there
```

### double-to-str

```code
(double-to-str double [precision]) -> str
```

### double?

```code
(double? form) -> :t | :nil
```

### double??

```code
(double?? form) -> :t | :nil
```

### doubles-of

```code
(doubles-of (num ...)) -> doubles

numbers as they are written, of any kind, as a doubles
```

### doubles-str

```code
(doubles-str doubles) -> str

the bytes of a doubles, to send in a message, every bit kept, for
places in the world that stay doubles, not a mesh's singles,
(shader-verts-str); (push (doubles) str) is the doubles again
```

### doubles?

```code
(doubles? form) -> :t | :nil
```

### doubles??

```code
(doubles?? form) -> :t | :nil
```

### draft-layer

```code
a layer of the drafter: a full attention and then a gate, each between two convolutions
```

### draft-sized

```code
each token's numbers brought to the one size
```

### draft-tensors

```code
(draft-tensors) -> ((key name ...) ...)
```

### draft-told

```code
what the big model was at after some of its layers, as the drafter keeps it of each token
```

### drafter-right

```code
(drafter-right path) -> :nil | path

the folder of a drafter, if there is one there that these kernels can run
```

### drop-selected

```code
what is selected out of the text, the cursor where it was, if any is
```

### each-mergeable

```code
(each-mergeable lambda seq) -> seq
```

### ease-anticipate

```code
(ease-anticipate u) -> fixed

draws back first, then goes
```

### ease-back

```code
(ease-back u) -> fixed

goes past the end and settles back
```

### ease-bounce

```code
(ease-bounce u) -> fixed

drops to the end and bounces on it, each bounce smaller
```

### ease-elastic

```code
(ease-elastic u) -> fixed

shoots past and rings about the end, dying away
```

### ease-in

```code
(ease-in u) -> fixed

slow in, fast out
```

### ease-in-out

```code
(ease-in-out u) -> fixed

slow in, slow out
```

### ease-in3

```code
(ease-in3 u) -> fixed

slower in, faster out
```

### ease-linear

```code
(ease-linear u) -> fixed

the same speed all the way
```

### ease-out

```code
(ease-out u) -> fixed

fast in, slow out
```

### ease-out3

```code
(ease-out3 u) -> fixed

faster in, slower out
```

### ease-unit

```code
(ease-unit k) -> double

0 to 1 as k is, slow at both ends, 0 below and 1 above: the shaders'
(ease) of 0 to 1, lib/gpu/shaders/noise.shader
```

### ec-add

```code
(ec-add p1 p2 fm) -> :nil | pt
```

### ec-affine

```code
(ec-affine pt fm) -> :nil | (x y)

a point of Montgomery's forms as x and y
```

### ec-dbl

```code
(ec-dbl pt fm) -> :nil | pt

twice a point, :nil the point at infinity, in Montgomery's form
```

### ec-mul

```code
(ec-mul k pt fm) -> :nil | pt

a point times a number, a bit at a time from the top, giving way to
the other tasks of the node
```

### ec-on-curve?

```code
(ec-on-curve? x y curve) -> :t | :nil

y^2 = x^3 - 3x + b, and each less than the prime
```

### ec-secret

```code
(ec-secret curve secret) -> nums

a secret of random bytes as a number from 1 to n - 1, mod n, and 1
for the one in 2 to the 256 that is 0
```

### ec-small

```code
(ec-small a k fm) -> nums

a times a small number, mod, by doubling and adding
```

### ec-to-mont

```code
(ec-to-mont pt fm) -> pt

a point's coordinates in Montgomery's form
```

### ecdh-public

```code
(ecdh-public curve secret) -> str
```

### ecdh-shared

```code
(ecdh-shared curve secret public) -> :nil | str
```

### ecdsa-curve

```code
(ecdsa-curve p n b x y len) -> curve

a curve from its numbers in hex: the prime, the order of the base
point, b, the base point, and how many bytes a number of it is, and
the prime and the order for Montgomery's forms, and the base point in
them
```

### ecdsa-verify

```code
(ecdsa-verify curve public digest r s) -> :t | :nil
```

### ed-add

```code
(ed-add p q) -> p

the point p and the point q, added, into p. A point is 4 numbers
```

### ed-car

```code
(ed-car o) -> o

each part down to 16 bits, what is over going on to the next, and
what is over the top coming back in at the bottom 38 times
```

### ed-copy

```code
(ed-copy a) -> a new number of the field, the same as a
```

### ed-decode-neg

```code
(ed-decode-neg byte_data) -> :nil | point

the point of 32 bytes, with its x the other way, which is what a
check wants. :nil if they are not a point of the curve
```

### ed-encode

```code
(ed-encode p) -> str

a point as 32 bytes, its y, with whether its x is odd in the top bit
```

### ed-inv

```code
(ed-inv a) -> 1 over a, a new number
```

### ed-mod-l

```code
(ed-mod-l x) -> str

a list of 64 numbers, the bytes of a number, the low one first, less
every multiple of the order of the base point that will come off it,
as 32 bytes. The list is changed
```

### ed-odd?

```code
(ed-odd? a) -> 0 | 1
```

### ed-pack

```code
(ed-pack n) -> str

a number of the field as its 32 bytes, the low byte first, and less
than the prime, the prime is taken off twice if it will come off
```

### ed-point

```code
(ed-point x y) -> a point, of its x and y
```

### ed-pow2523

```code
(ed-pow2523 a) -> a to the power of (p-5)/8, a new number
```

### ed-reduce

```code
(ed-reduce hash) -> str

the 64 bytes of a hash as a number, less the order of the base point
as often as it will come off, 32 bytes
```

### ed-scalarmult

```code
(ed-scalarmult q scalar) -> point

the point q added to itself the number of times the 32 bytes of the
scalar say, the low byte first. q is not changed
```

### ed-secret

```code
(ed-secret seed) -> (scalar prefix)

the number a seed stands for, and the other half of its hash
```

### ed-unpack

```code
(ed-unpack byte_data) -> a number of the field, from its 32 byte_data
```

### ed25519-public

```code
(ed25519-public seed) -> str

the public key of a secret seed of 32 bytes, 32 bytes
```

### ed25519-sign

```code
(ed25519-sign seed message) -> str

the signature of a message under a secret seed, 64 bytes
```

### ed25519-verify

```code
(ed25519-verify public message signature) -> :nil | :t

is it the signature of this message, by the holder of the secret
that this is the public key of ?
```

### edge-class

```code
(edge-class edge) -> chars

what a word's edge looks for, a whole word's what is not of one, \b and
\B the characters of a word
```

### elem-erase

```code
(elem-erase array idx) -> array

in Lisp till a release binds class/array/lisp_erase here, with a new
snapshot: the Lock service calls this, and a make, which builds that
native, has to have the Lock service
```

### elem-erase2

```code
(elem-erase2 array idx) -> array

looked up as it is called, so an image from before it still starts
```

### empty-one

```code
an alternative or a group with nothing in it, that takes nothing
```

### empty?

```code
(empty? form) -> :t | :nil
```

### encode-date

```code
(encode-date [td]) -> str
```

### ensure-lock-service

```code
(ensure-lock-service) -> netid | :nil

the service, waited for if it is not yet heard of, as it may not be
in the first moments of a session. For two seconds, it was half of
one, which a slow machine with a lot to do ran past now and then
```

### ensure-net-service

```code
(ensure-net-service) -> netid | :nil

the Net service of this machine. It is waited for, a desktop or a
terminal starts one as it comes up. A node that is neither has none,
so one is started, or a link from there would go round the service,
and round the key of the machine with it
```

### env-props

```code
(env-props) -> ((key val) ...)

the properties of views in the user's *env*, usr/env.inc, the plain
names and their variants, those the screen has. The screen draws
itself by its own :paper and :ink, so a window chooses its own from
:paper_window and :ink_window. Each task's own, *env_props*
```

### env-root

```code
(env-root) -> view

the user's properties on a view of this task's own, the root of each
window it makes till it is shown, (window-attach). The task's own as
usr/env.inc makes *env_root* in each task: gui/lisp.inc is in the
shared root of a GUI's node, and a name is found where it is used
```

### env-theme

```code
(env-theme name) -> ((old new) ...)

the user's *env* has the look of the theme, but for what is their own,
and so has this task's root. The symbol fonts that changed, the font that
was and the one that is: a symbol font not of the theme is the size it was
```

### env?

```code
(env? form) -> :t | :nil
```

### esc-char

```code
(esc-char c) -> char

the character an escape that is no class stands for, itself if no other
```

### esc-class

```code
(esc-class c) -> :nil | (:class chars) | (:not_class chars)

the class of characters an escape stands for, if it does
```

### escape-regexp

```code
(escape-regexp str) -> str
```

### even?

```code
(even? num) -> :t | :nil
```

### exec

```code
(exec form)
```

### exfat-add

```code
a new file or directory, of this data, in the directory it names
```

### exfat-alloc

```code
(exfat-alloc vol want [bitmap]) -> :nil | (clusters no_fat)

clusters for a file. A run of free clusters if there is one long
enough, and the file then needs no chain. If not, the first free
clusters there are, with a chain through them. :nil if there are
too few. The clusters are marked as used. They are free in the marks,
one let go is not given out again till that is written, unless the
bitmap is given to look in
```

### exfat-ascii?

```code
are the first n bytes of 16 bit characters all ASCII, 8 bytes at a time
```

### exfat-begin

```code
(exfat-begin vol) -> vol

the start of some writing. Every (exfat-begin) has its (exfat-end), and
they can be one inside another. The writing in between goes to the
device at the last (exfat-end), so many small files cost little more
than one.
```

### exfat-bit?

```code
is a cluster's bit set in a bitmap of the volume's
```

### exfat-bitmap-write

```code
the clusters of a bitmap, of the bytes of it that have changed, to the

device now, whole sectors, as they are not kept: the blocks of them
that are kept are let go
```

### exfat-block

```code
a block of the device, from those kept if it is there
```

### exfat-busy

```code
the volume says of itself that it is being written, and that goes to

the device at once, before anything else does. If the device is pulled
out, or the power goes, whoever mounts it next can tell.
```

### exfat-chain

```code
(exfat-chain vol start len no_fat) -> (cluster ...)

the clusters of a file or a directory. A len of :nil is all of the chain
```

### exfat-chain-part

```code
(exfat-chain-part vol cluster most) -> (clusters next)

of a chain from this cluster on, as many as most, from the allocation
table, and the cluster after them, :nil if the chain ends. The table a
block of it at a time, the next of each cluster read from the block it
is in, not asked of the cache one by one
```

### exfat-check

```code
(exfat-check vol [mend]) -> (line ...)

what is wrong with the volume, a line each, none if nothing is, all
at once, (exfat-check-step). Of each file and directory, as the
device has it: clusters that are not of the volume, clusters in use
that the bitmap says are free, a chain that ends before its length
does, and a directory as it is kept here, (exfat-dir-read), that is
not as the device has it. Then each cluster that two have, and who
has it, and how many clusters are marked in use that nothing has:
room lost, no harm. It only reads, unless mend is asked for and
nothing is being written: then a cluster in use is marked in use, one
that nothing has is free, a directory is read again, and a last line
says so. A cluster two have, a chain cut short and one not of the
volume are only said
```

### exfat-check-begin

```code
(exfat-check-begin vol [mend])

a check of the volume, a step at a time, (exfat-check-step). Every
cluster marked meanwhile is noted, and nothing is said of it
```

### exfat-check-busy?

```code
(exfat-check-busy? vol) -> :nil | :t
```

### exfat-check-clusters

```code
the next of the clusters of one, 1024 of them, and what is said of it

when they are done, or it is the one at hand, to go on with. A cluster
marked since the check began is passed over. Of a directory, then, how
it is kept is compared with how the device has it, and it is walked
```

### exfat-check-compare

```code
the next 256 entries of a directory as the device has it, against how

it is kept, and what is said when they are all done
```

### exfat-check-end

```code
(exfat-check-end vol) -> :nil | (line ...)

a check is over, what it found
```

### exfat-check-first

```code
(exfat-check-first vol) -> (todo items)

where a walk of the volume starts: the root, the bitmap and the upper
case table, then what is in the root
```

### exfat-check-item

```code
one of the walk begun, and its first clusters, unless it was changed

since its directory was read: its first cluster marked since the
check began
```

### exfat-check-step

```code
(exfat-check-step vol [until]) -> :nil | :t

more of a check, till it is time until, if there is one, one thing at
least. :t if there is more to do. Each file and directory as the
device has it, a directory read 256 entries at a time, a chain 1024
clusters at a time, then who has a cluster that two have, then the
bitmap 4096 bytes at a time. A mend waits till nothing is being
written, or is not done if there is no until
```

### exfat-cluster-offset

```code
where a cluster is on the device, the first is cluster 2
```

### exfat-cluster-shift

```code
(exfat-cluster-shift size) -> num

the sectors of a cluster of a volume of that size, as a power of 2:
4096 byte clusters up to 256MB, 32768 up to 32GB and 131072 over that
```

### exfat-data

```code
(exfat-data vol start len no_fat [keep]) -> str

the bytes of a file or a directory, a run of clusters is one read.
keep is for a directory, its blocks are kept
```

### exfat-delete

```code
(exfat-delete vol path) -> :nil | :t

a file, or a directory that has nothing in it
```

### exfat-dir

```code
(exfat-dir vol entry) -> ((name dir size start no_fat index count) ...)

what is in a directory, a list of its own
```

### exfat-dir-keep

```code
a directory as it was read, had, with its entry at index put right as

new, or gone if new is :nil, not read again: a folder of many files was
read, all of it, for each one removed or written over
```

### exfat-dir-put

```code
entries to a directory, from an index on. They can cross from one

cluster of the directory to the next, so they go an entry at a time
```

### exfat-dir-read

```code
(exfat-dir-read vol entry) -> (entries index)

a directory as it was last read, or read now. Every name looked for
on the way to a file was a read of each directory on the way, and of
every entry in it, a store of blocks has 256 in one
```

### exfat-drop

```code
a block is no longer kept, and is not to be written
```

### exfat-end

```code
(exfat-end vol) -> vol
```

### exfat-entries

```code
(exfat-entries vol start len no_fat) -> ((name dir size start no_fat index count) ...)

the files and directories of a directory, (exfat-entries-part)
```

### exfat-entries-part

```code
(exfat-entries-part data i out [most]) -> i

the files and directories of a directory's data from entry i on, onto
out, as many entries as most if given: where to go on from, the end
of the data at the end mark. A file is a set of entries, one for the
file, one for its data, then as many as its name needs. Each is read
where it is, a folder of a store has thousands
```

### exfat-eset

```code
the entries of what was found, as they are in the directory above it
```

### exfat-fat-set

```code
the cluster that follows a cluster, to the allocation table
```

### exfat-find

```code
(exfat-find vol path) -> :nil | (name dir size start no_fat index count)
```

### exfat-flush

```code
(exfat-flush vol) -> vol

the blocks that were changed, to the device, in the order they are on
it, and those that are next to each other as one write. A volume let
go of part way, its task killed, has at worst room lost, never a
cluster that is had and marked free: first the bitmap with the
clusters given out in use and those let go still in use, the marks,
then what has them or let them go, then the bitmap as it is
```

### exfat-format

```code
(exfat-format path | stream size [label cluster_shift]) -> :nil | :t

a new volume of that many bytes with nothing in it. A path is a new
file of the host, the image of a disk. A stream is written where it
is, and must be that long, a memory stream of zeros say.
cluster_shift is the sectors of a cluster as a power of 2,
(exfat-cluster-shift) if it is not given.
```

### exfat-free

```code
(exfat-free vol) -> bytes

the room there is left, the clusters that are not in use. Counted
the first time it is asked, and kept as clusters are marked: it is
asked with every put to a store, and the count was a look at every
bit of the bitmap
```

### exfat-grow

```code
(exfat-grow vol found) -> :nil | found

a directory is given one more cluster. found is the entries from the
root down to it, and comes back with the directory as it now is.
```

### exfat-hash

```code
the hash of a name, of its upper case, a byte at a time
```

### exfat-keep

```code
a block is kept. When there are too many, those that were changed go

to the device and all are let go
```

### exfat-key

```code
a name as the volume sees it, with no regard to case. Of a volume

whose upper case of ASCII is ASCII's own, a name of ASCII is its own
upper case, and any other is its 16 bit characters after a 0, which
no name of ASCII has in it
```

### exfat-list

```code
(exfat-list vol path) -> :nil | ((name dir size start no_fat index count) ...)
```

### exfat-load

```code
(exfat-load vol path) -> :nil | str
```

### exfat-mkdir

```code
(exfat-mkdir vol path) -> :nil | :t

a new directory, of one cluster with nothing in it
```

### exfat-mount

```code
(exfat-mount path | stream) -> :nil | vol

a path is a file of the host that is the image of a disk, opened
to be read and written. A stream can be a memory stream.
```

### exfat-name

```code
a name is 16 bit characters, low byte first, here made UTF-8. One of

ASCII, as the names of a store's blocks are, is its low bytes, which
are what is left of it when it is split at each 0: none of them is 0
if there are as many as it has characters
```

### exfat-name-units

```code
a name of any characters, a character at a time
```

### exfat-path

```code
(exfat-path vol path) -> :nil | (root ... entry)

the entries from the root down to a path
every file that is found, saved or removed comes by here, and many
of them in one batch touch the device not at all: it gives way here too
```

### exfat-pending-over

```code
(exfat-pending-over vol offset len) -> vol

what waits is written now if any of it is of those bytes: what is read
of them is what was written, and a write of them again is the last
```

### exfat-pending-write

```code
(exfat-pending-write vol) -> vol

the writes of whole blocks that wait, to the device, in the order
they are on it, those that are next to each other as one
```

### exfat-raw-read

```code
whole blocks from the device, :nil if they are not all there. Each

time the device is gone to, the task gives way first: a volume at
work is a great deal of reading and writing, and the node is not its
alone
```

### exfat-raw-write

```code
whole sectors to the device
```

### exfat-read

```code
(exfat-read vol offset len [keep]) -> str

bytes of the device. A block that is kept comes from where it is kept,
it may have been changed. A run of blocks that are not is one read of
the device, and they are kept if the run is short or if keep is asked
for, as it is for a directory, which is read over and over.
```

### exfat-release

```code
the clusters of a file are free again
```

### exfat-rename

```code
(exfat-rename vol from to) -> :nil | :t

a file or a directory is given a new name, a new directory to be in,
or both. Its data is not moved. :nil if there is one of that name
there, or if a directory would end up inside itself.
```

### exfat-replace

```code
a file that is there is given new data. Its entries stay where they

are and are changed. The new data is put beside the old, which is let
go when the new is in place. Only if there is no room for both is the
old let go first.
```

### exfat-root

```code
the root as an entry, its length is not kept, its chain is followed
```

### exfat-same?

```code
are two names the same, as the volume sees it, with no regard to case
```

### exfat-save

```code
(exfat-save vol path data) -> :nil | :t

a file of this data. One of that name is replaced, and is still there
as it was if there is no room for the new data.
```

### exfat-scan

```code
look for a run of free clusters from one cluster up to another, of a

bitmap, +exfat_first_cluster its bit 0, (fs-bit-run). If there is none the first
few free ones are noted, for clusters had with a chain through them
```

### exfat-set

```code
(exfat-set vol name dir size start no_fat) -> str

the entries of a file, one for the file, one for its data, and as
many as its name needs, with the checksum of them all
```

### exfat-slot

```code
(exfat-slot vol found want) -> :nil | (index found)

room for that many entries, one after another, in a directory. A
deleted entry is room, and so is everything from the end mark on.
If there is none the directory is grown, till there is.
```

### exfat-split

```code
(exfat-split path) -> (parent name)
```

### exfat-stamp

```code
the time now, as a directory entry keeps it, MS-DOS's date over its time
```

### exfat-store

```code
data to clusters, a run is one write. What is left of the last block

is made zero. The rest of the last cluster is not written, nobody is
given it to read, and a directory is always whole clusters
```

### exfat-stream-flush

```code
what the stream holds, to the device, if it is a file
```

### exfat-sync

```code
(exfat-sync vol) -> vol

all that was written is on the device. A file stream holds its last
write till it is flushed or closed, and a task that ends with the
stream open would lose it. A memory stream is not flushed, a flush
ends the string where it stands.
```

### exfat-units

```code
(exfat-units name) -> (unit ...)

a UTF-8 name as the 16 bit characters the disk holds
```

### exfat-upcase-load

```code
the table of the volume, the upper case of every character in turn.

0xffff then a count stands for that many that are their own upper case
```

### exfat-upcase-table

```code
(exfat-upcase-table) -> str
```

### exfat-walk

```code
(exfat-walk vol path fnc) -> vol

(fnc path entry)
every file and directory under a path, a directory before what is in it
```

### exfat-write

```code
(exfat-write vol offset data) -> vol

bytes to the device. A run of whole blocks goes straight to it. The
rest, the ends of a long write and all of a short one, change the
blocks that are kept, a block that is only part written is read first.
Between an (exfat-begin) and its (exfat-end) the run waits, as it is:
the files written one after another are next to each other, and go
to the device as one write, not one each, which a flash stick is slow
at. A write of what waits writes that first
```

### exfat-zone

```code
the time zone a stamp is in, quarter hours from UTC, and the bit

that says it is known, or a reader takes the stamp as its own time
```

### export

```code
(export env symbols)
```

### export-classes

```code
(export-classes classes)
```

### export-symbols

```code
(export-symbols symbols)
```

### farm-end

```code
the farm let go of, its work has stopped, and the GPU's if it was set

aside while it got ready
```

### farm-files

```code
(farm-files cmd files size here [took least patience]) -> num

the files of a command done, here if they are no more than a batch,
(here files), and nothing else is asked first: a child of the farm is
told how many it has, and gets to work. Else by a farm of the command
itself, cmd its name and options but for the -j, (farm-parts). What
each batch said is given to (took said), prin if not given, in the
order of the batches. A file of a batch that had no answer is said on
stderr, a command that says nothing when all is well would else say
that of a file it never saw, and how many is the result. patience is
how long a batch is given, in microseconds, if not by how many files it
has. The names here are long, the functions given are called with them
about
```

### farm-parts

```code
(farm-parts files size [least]) -> (files ...)

the files in the batches they are farmed out in, by the -j of a
command: of that many, or with 0 a batch for each node of this machine,
of least files or more, fewer are not worth a task. What a command does
with a file goes by its size, and the sizes are far apart, so those are
dealt out, the biggest first, each to the batch with the least so far:
one of 37 MB has a batch to itself, near enough. How big each is is
asked the once, before the sort
```

### fat32-chain

```code
(fat32-chain vol start) -> (cluster ...)

the clusters of a file or a directory. A chain that goes round on
itself is cut off at the size of the volume
```

### fat32-data

```code
(fat32-data vol start len [keep]) -> str

the bytes of a file or a directory, a run of clusters is one read.
A len of :nil is all of the chain, a directory has no length. keep is
for a directory, its blocks are kept
```

### fat32-dir

```code
(fat32-dir vol entry) -> ((name dir size start no_fat index count) ...)

what is in a directory
```

### fat32-entries

```code
(fat32-entries vol start) -> ((name dir size start no_fat index count) ...)

the files and directories of a directory. The parts of a long name
come before the entry of their file, the last part first, and are
its name if they are all there and their checksum is that of its
8 and 3 name. Then that is its name.
```

### fat32-find

```code
(fat32-find vol path) -> :nil | (name dir size start no_fat index count)
```

### fat32-list

```code
(fat32-list vol path) -> :nil | ((name dir size start no_fat index count) ...)
```

### fat32-load

```code
(fat32-load vol path) -> :nil | str
```

### fat32-mount

```code
(fat32-mount path | stream) -> :nil | vol

a path is a file of the host that is the image of a disk. A stream
can be a memory stream. A volume that is FAT12 or FAT16 is not taken.
```

### fat32-next

```code
the cluster that follows this one, the top 4 bits are not part of it.

Every file has a chain, so it is read from the block as it is kept,
an entry of the table never lies over the end of a block
```

### fat32-path

```code
(fat32-path vol path) -> :nil | (root ... entry)

the entries from the root down to a path
```

### fat32-root

```code
the root as an entry
```

### fat32-shift

```code
the power of 2 that n is, :nil if it is not one
```

### fat32-short

```code
the 8 and 3 name of an entry. It is held in upper case, with a bit

each for a name and an end that are to be shown in lower. A character
past 127 is of a code page that is not known here, it is taken as
Latin 1
```

### fat32-walk

```code
(fat32-walk vol path fnc) -> vol

(fnc path entry)
every file and directory under a path, a directory before what is in it
```

### fcluster

```code
the boot sectors, 12 of them, and the same again as a spare
```

### field-corners

```code
(field-corners field size [vals bufs flat]) -> floats

the mesh of a shape, a field in the cube -1 to 1, at size samples
each way, as (Iso-field size) has them: its corners, x y z 1 and the
normal, as (mesh-corners-smooth) gives those of a (Mesh-iso), or
flat, as (mesh-corners). A sample is an odd number of steps of one
over size from the middle, a grid of two more each way round it for
the slopes
```

### field-grid

```code
(field-grid field x y z stride step side [vals bufs]) -> floats

the field's value at each place of a grid, side of them each way, x
fastest, then y, then z: the first at x y z, whole numbers, each
stride on from the last, a place those times step. vals the field's
inputs, ((name val) ...), bufs its buffers, a floats or a str each,
in the order it has them
on the GPU of the node, or with none on the CPU a row of the grid at
a time, the node's other tasks given a turn between, (shader-run)
```

### field-load

```code
(field-load file) -> field

a field of a file of the shader language, and what it imports, made
the kernel of a grid of it: its native code assembled the first time
this CPU meets it, and kept, and the kernel for the GPU of the node if
it has one and the machine's GPU builds it in a while, else its grids
are run on the CPU, (shader-gpu-kernel-tried). The once a file by a task
```

### field-march

```code
(field-march grid side x y z stride step [flat]) -> floats

the surface through a grid, (field-grid) of the same numbers, where
its field is 0: its triangles, each corner x y z 1 and its normal,
seven floats, as the shaders want them. The cubes marched are those
of the grid but for the one all round, kept for the slopes; flat,
each triangle's own normal at its three corners. In VP
```

### figure-tree-changed

```code
(figure-tree-changed node)
```

### file-copy

```code
(file-copy from to) -> :nil | :t

a file of the host written over with what is in another. :t only if
all of it was read and the file is now as long, so a write the host
did not take, a full disk say, is :nil
```

### file-piece

```code
(file-piece str from to) -> str

of a text what the file handler of Docs shows of it, no more than so much
```

### file-rows

```code
(file-rows str) -> (str ...)

its lines, the empty ones too, which (split) leaves out
```

### file-size

```code
(file-size path) -> bytes

how long a file of the host is, 0 if there is none
```

### files-all

```code
(files-all [root exts cut_start cut_end]) -> paths

all source files from root downwards, none recursive
```

### files-all-depends

```code
(files-all-depends paths [imps end]) -> paths

create list of all dependencies, with implicit options
```

### files-all-source

```code
(files-all-source [exts cut_start cut_end]) -> paths

the source files of what is built, (files-all) of each of the source
roots, +source_roots of class/lisp/root.inc, and of no other folder
```

### files-all-vp-source

```code
(files-all-vp-source) -> ordered_files
```

### files-classes-info

```code
(files-classes-info [forced]) -> class_db

looked at with no lock, so that only one that is to read the source
again keeps the rest waiting. One that waited looks again, what it
waited for may have been that
```

### files-depends

```code
(files-depends path [end]) -> paths

create list of immediate dependencies, what it imports and includes
```

### files-dirs

```code
(files-dirs paths) -> paths

return all the dir paths
```

### files-function-info

```code
(files-function-info [class_db]) -> func_db

class_db is only to say they are had already, and so are up to date
```

### files-scan

```code
(files-scan path [end heads]) -> ((kind line name ...) ...)

what a file imports and includes, and the functions it makes, read as
the highlighter reads it, (tree-read) of these heads: each form at the
top of it that is an (import) (include) (def-func) (def-method)
(gen-host-call) (gen-vtable) (gen-type) or (gen-create), as its kind,
the line it is on and the first two names it is given, (scan-name).
Such a form begins its line, as the source is laid out, check -c scan
says where one does not. One inside another form is made as the code
runs, it is not of the file. Only the first end lines, if given, and
the forms of other heads, if given, ("def-class" "defun") say
```

### files-search

```code
(files-search pattern whole_words regexp ignore_case files [opts]) -> (file ...)

those of files that have a line that matches, sorted: a farm of the grep
command, a batch each, (farm-parts), with any more options of it, "-m " say
```

### find-str

```code
(find-str str strs) -> :nil | :t
```

### finish

```code
the child of a node told to go
```

### fire-heat

```code
(fire-heat lit born life seconds) -> double

how hot a fire is, 0 to 1: as much as it has caught, dying down at the
end of its life
```

### first-set

```code
(first-set meta) -> :nil | (:in class) | (:out class)

the characters a match can begin with: every way out of the start that
takes no character, across splits, alternatives, groups and asserts,
to the tests it reaches. Their classes together, :in, or the one class
a [^...] is not, :out, so the places a match may start are found by
one (bskipn) or (bskip). :nil when a match may begin with any
character, . or a mix with a [^...], or may take none at all
```

### first-string

```code
(first-string nodes) -> :nil | str

the first string in nodes, at any depth, without its quotes. A list of
what is left to look at, last first
```

### fixed?

```code
(fixed? form) -> :t | :nil
```

### fixed??

```code
(fixed?? form) -> :t | :nil
```

### fixeds?

```code
(fixeds? form) -> :t | :nil
```

### fixeds??

```code
(fixeds?? form) -> :t | :nil
```

### flac-bits

```code
(flac-bits reader n) -> num

n bits, 0 to 32, high first
```

### flac-codec

```code
(flac-codec reel [scale]) -> codec

what shows a frame: its samples, the left above the right, on a canvas
of its own; a scale is not taken
```

### flac-crc8

```code
(flac-crc8 str from to) -> num
```

### flac-find

```code
(flac-find reel at) -> :nil | (at frame)

the first header from at on, of 2 bytes of sync and its CRC-8 good
```

### flac-frame

```code
(flac-frame info str) -> :nil | (chans bytes)

the frame at the start of str: its header, a subframe a channel, a
side of one bit more, then the channels made left and right; the
bytes, the frame aligned to a byte and its CRC-16
```

### flac-head

```code
(flac-head info str) -> :nil | head

the header of a frame at the start of str, checked by its CRC-8: its
block size, sample size, channel assignment, its frame or sample
number and which, and the bits of it, by their codes or of STREAMINFO
of no more than 16 bytes, the least frame of silence 15, the reader's
bytes past them 0 and the CRC-8 to say
```

### flac-index

```code
(flac-index reel) -> reel

of a FLAC of blocks of sizes that vary, where each frame is, found the
once from the first, each next the one of its sample and its size on
```

### flac-info

```code
(flac-info stream) -> :nil | info

of a file's start, after an ID3v2 tag if it has one: STREAMINFO's block
sizes, frame sizes, rate, channels, bits a sample and samples, and the
points of a SEEKTABLE, (sample offset) each, the rest stepped over.
:start is where the first frame is
```

### flac-locate

```code
(flac-locate reel n) -> :nil | at

where frame n begins: where one read ended if it was n - 1, else from
where the bytes say it should be, back if a later frame is found there,
then on header by header to it
```

### flac-native

```code
(flac-native key) -> function
```

### flac-next

```code
(flac-next reel at n) -> :nil | (at frame)

the header of frame n from at on: the sync and the CRC-8 of a header
are in a frame's bytes now and then, those of another number passed
```

### flac-number

```code
(flac-number reel head) -> num

the frame a header is of, or of blocks of sizes that vary its sample,
which is what such a frame's header has
```

### flac-packet

```code
(flac-packet reel n) -> :nil | str

frame n, to the header of frame n + 1; the ends of the last four kept
```

### flac-pcm

```code
(flac-pcm info chans) -> (left right)

a frame's channels as doubles at the scale of 16 bits, the first two, the
one of one on both
```

### flac-picture

```code
(flac-picture codec n) -> canvas
```

### flac-reel

```code
(flac-reel stream [few]) -> :nil | reel

a file of FLAC as a reel of its frames, each found as it is wanted, of
STREAMINFO's block size, :rate of them a second. Its :tracks the one of
sound, of codec "flac", its pictures the samples of each frame, as an
MP3's
```

### flac-residual

```code
(flac-residual reader samples order n)

the residual of a subframe of n, from order on: its partitions each
of a Rice parameter, of 4 bits or 5, or the escape and its raw bits
```

### flac-signed

```code
(flac-signed reader n) -> num

n bits of two's complement
```

### flac-subframe

```code
(flac-subframe reader n bps) -> nums

a channel's n samples of bps bits: one number, the samples as they
are, a fixed prediction, or an LPC one, then any bits wasted put back.
One the format forbids, an order past its samples, a precision of 16, a
shift down by less than 0, a reserved type, is heard as nothing, not
thrown
```

### flac-unary

```code
(flac-unary reader) -> num

the 0s before a 1
```

### flashes-left

```code
(flashes-left flashes seconds) -> flashes

those not yet out, of (at born life bright [colour]) each: where, when, how
many seconds it lasts, and how bright it starts
```

### flashes-lights

```code
(flashes-lights flashes eye seconds [colour]) -> lights

each as a light, (light-of), dying away, of its own colour or of one
```

### flatten

```code
(flatten list) -> list
```

### flm-add

```code
(flm-add film canvas) -> film

the next frame of the film, what is on the canvas now. It must be
the size of the first. The pixmap of the canvas is left as argb.
```

### flm-close

```code
(flm-close film) -> frames

no more frames. The feed is flushed and let go, which is the end of
it for the encoder, and when it has written the last of the film it
says how many frames it made, which is the result
```

### flm-codec

```code
(flm-codec reel [scale]) -> codec

what makes frames of the packets of a film, on a canvas of its own
the native of a delta frame is taken as the codec is made, not as this
is read: this is read by every task that loads a picture, and one that
named a function the system had not been built with yet never got as
far as building it, gui/pixmap/flm.vp
a scale only if it is of the whole size: a frame is drawn on the one
before by its runs, as wide as the film
```

### flm-convert

```code
(flm-convert in out [rate]) -> :nil | frames

a film of version 1 or 2 read, and written to out as this version: a
whole first frame and then each frame after it, found by its runs.
Those have no packets, a frame ends where its runs have covered every
pixel. :nil if in is not such a film, or of a format whose pixels are
not whole bytes
```

### flm-decode

```code
(flm-decode codec packet index) -> :nil | canvas

the frame of a packet on the codec's canvas: packet 0 is a whole frame,
each after it is drawn on the frame before it
```

### flm-encode

```code
the encoder task. The feed is the size of a frame, then frame after

frame of pixels, till it ends
```

### flm-encode-frame

```code
the next frame of the film, a packet written to its stream
```

### flm-encoder

```code
the state of a film being written to a stream
```

### flm-frame

```code
(flm-frame codec n) -> :nil | canvas

frame n, each packet after the frame given last, or after the first
if n is before it
```

### flm-head

```code
(flm-head stream) -> :nil | (version flags type width height rate)

what the header of a film says, rate in frames a second
```

### flm-open

```code
(flm-open stream format [rate]) -> film

a film to be written to a stream, format is the bits of a pixel,
1, 8, 12, 15, 16, 24 or 32, and rate the frames a second, 30 if not
said. The encoder is started, and waits for frames
```

### flm-packet

```code
(flm-packet reel index) -> :nil | str

the bytes of a packet of the film
```

### flm-packet-write

```code
a packet, its length and its bytes
```

### flm-reel

```code
(flm-reel stream [few]) -> :nil | reel

a film to be read from a stream that can seek: its header, and where
each packet is and how long, found by their lengths. :nil if it is no
film of this version, :version says which it is
```

### flm-stage

```code
the source of the encoder task, it says where its feed is, makes the

film, and says how many frames there were
```

### float-time

```code
(float-time [smooth]) -> (sec min hour)
```

### float?

```code
(float? form) -> :t | :nil
```

### float??

```code
(float?? form) -> :t | :nil
```

### floats-buffer

```code
(floats-buffer n [val]) -> buffer

of so many floats, each val if said, else each 0
```

### floats-in

```code
floats one after another from at of base, to doubles
```

### floats-of

```code
(floats-of (doubles ...)) -> floats
```

### floats?

```code
(floats? form) -> :t | :nil
```

### floats??

```code
(floats?? form) -> :t | :nil
```

### flood

```code
(flood adds nodes [unit most opens held spends edged]) -> flood

a flood by a table of steps, of so many nodes, unit states to each, 1
if not given. A rest of the last step's uses left, 0 to most less one,
is times opens in it: that step takes one, in what it adds, and is not
gone by with none, and a state come to with no more of them than it was
before is not gone on from. With spends, two numbers, a use of each,
0 to held less one of them, may be wasted; and edged if every step is
to be kept, for (flood-back), and then all states are gone on from
```

### flood-count

```code
(flood-count flood) -> num

how many states have been come to
```

### flood-from

```code
(flood-from flood state) -> flood

a state to go from, if it has not been come to
```

### flood-go

```code
(flood-go flood [row many]) -> num

on from where it was, no more than so many states, 4096 if not given,
and how many have been gone on from: all of them, or the next of them
is one whose steps are to be asked. With a row, +flood_row numbers,
those are what the steps add to the first
```

### flood-lost

```code
(flood-lost flood ends) -> num

of a flood that was edged, how many of the states come to have no way
to any of some, each by how many were come to before it
```

### flood-visit

```code
(flood-visit flood i field) -> num

of the state come to so many after the first, a +flood_visit field
```

### flood-way

```code
(flood-way flood i) -> (step ...)

the steps that came to a state from the one it was all begun from
```

### flow-advance

```code
(flow-advance player)

on to the next row, or where a jump or break says, or the row again for
an IT's row delay, past the orders of no pattern, and, of a song that
has them, its :markers, to its end at an order of 255. A row played
before, not by a loop, means it has gone round: it has ended
```

### flow-key

```code
(flow-key order row) -> key

a row of an order as the rows played are kept, the player's :visited
```

### flow-start

```code
(flow-start player)

the first order of the song that is a pattern
```

### flow-tick-end

```code
(flow-tick-end player)

a tick of a row done: on to the next row after its last, the speed's
ticks times a pattern delay
```

### flush-bits

```code
(flush-bits stream (nums bit_pool bit_pool_size))
```

### folder-mode?

```code
(folder-mode? mode) -> :nil | :t

is a mode, the +fstat_mode of what (pii-fstat) says, a folder's
```

### format-group

```code
(format-group prefix indices) -> (str ...)

runs of indices as the prefix and their ends, "r" (1 2 3 5) -> ("r1-r3" "r5")
```

### format-lisp

```code
(format-lisp data [limit]) -> str

the source laid out afresh, in the house style, from its forms and its
comments alone. limit is the line length that brings pressure to break,
default 120
```

### forward-go

```code
(forward-go rlg n in from) -> buffer

so many rows of in, from that number on, taken through the network
```

### found?

```code
(found? text substr) -> :t | :nil

the text as it is, every character itself; an empty one is never found
```

### frame-back

```code
(frame-back frame) -> frame

what a frame is in, in it
```

### frame-forget

```code
a frame that is out is not waited for, and the farm is kept: what its

children still answer goes to the mailbox it was asked for with, let
go of. But a farm of the CPU that has not yet said it is ready is let
go of, that word would be lost too
```

### frame-in

```code
(frame-in p frame) -> doubles

a place in the frame a frame is in, in it
```

### frame-mark

```code
(frame-mark log part)

a part of the frame ended, (. log :mark), nothing if log is :nil, as it
is in an app that is not being tuned
```

### frame-model

```code
(frame-model frame) -> mat4
```

### frame-on

```code
(frame-on frame on) -> frame

a frame that is on in another, in the one that one is in
```

### frame-out

```code
(frame-out p frame) -> doubles

a place in a frame, in the one it is in
```

### frame-ray

```code
(frame-ray from way frame) -> (from way)

a line in the frame a frame is in, a place and its way, in it: what is
boxes square to a frame of their own is met there, (ray-box)
```

### frame-size

```code
(frame-size) -> (width height)

a frame in pixels, the app's canvas at its scale
```

### fs-walk

```code
(fs-walk vol path fnc lister) -> vol

(fnc path entry) -> :stop | any, (lister vol path) -> :nil | entries
every file and directory under a path, a directory before what is in
it, of any file system whose lister gives what is in a directory, as
exfat-list and fat32-list do. It keeps a list of the directories still
to do, it does not call itself, so the depth of the tree costs no stack.
fnc giving :stop ends the walk there, no more read: not a throw. fnc
is called from inside it, so the
names it uses are not these: vol path fnc lister todo dirs entry child
```

### ft2-channel

```code
(ft2-channel pan) -> channel
```

### ft2-effect

```code
(ft2-effect player chan effect param note row)

what an effect of a row does at once, and sets going for its ticks
```

### ft2-env-step

```code
(ft2-env-step env x release) -> x

an envelope's tick on one, held at its sustain point till let go, and
round its loop
```

### ft2-env-value

```code
(ft2-env-value env x default) -> num

an envelope's value at its tick, between its points
```

### ft2-event

```code
(ft2-event player chan cell row)

a channel's cell read: its note, its instrument, its volume column and
effect, as FastTracker 2 has them
```

### ft2-period

```code
(ft2-period player note finetune) -> period

the period of a note, 0 C-0 and on, at a finetune, -128 to 127: linear,
64 a semitone, or the Amiga's, 1712 at C-4
```

### ft2-play

```code
(ft2-play player chan frame)

a tick of a channel: its volume, pan and pitch as its effects, its
instrument's envelopes and its fade move them
```

### ft2-row

```code
(ft2-row player)

the first tick of a row: each channel's cell, or held back by a note
delay, that plays the last note again if it has none
```

### ft2-sample

```code
(ft2-sample player chan key) -> -1 | sample

which sample of the channel's instrument plays a note, 1 to 96, its
first if no note
```

### ft2-skip-event

```code
(ft2-skip-event player chan cell)

a cell not read, for a song's length only, as far as one that is read
later needs it: the channel's instrument, without which its global
volume slide is not had, as (ft2-event) gives it, and its effects
are of it alone
```

### ft2-step

```code
(ft2-step player period) -> step

a frame's step of a linear period, 64 a semitone: 8363 a second at
4608, C-4, twice that 768 less
```

### ft2-tick

```code
(ft2-tick player)

one tick of an XM: a row read at its first, every channel played,
the row long so many ticks as the speed says, times a pattern delay
```

### ft2-toneporta

```code
(ft2-toneporta player chan note)

a note, if there is one, to slide to, and which way
```

### ft2-volcol

```code
(ft2-volcol player chan vol note row)

what the volume column does, other than set the volume
```

### ft2-wave

```code
(ft2-wave wave pos vibrato) -> num

a wave of FastTracker's at pos, 0 to 63, -255 to 255: sine, a ramp, up
for a vibrato and down for a tremolo, square, or random
```

### func?

```code
(func? form) -> :t | :nil
```

### games-keep

```code
(games-keep file text)

a file of games kept, whole or not at all, as it may be read meanwhile
```

### games-list

```code
(games-list file [name limit]) -> :nil | games

of a file, (games-split), :nil if it is not there
```

### games-name

```code
(games-name player) -> str

a player as said in a line, the last name alone of one written last name first
```

### games-one

```code
(games-one file game) -> :nil | str

the PGN of a game of a file's list, :nil if that is no more as it was
```

### games-played

```code
(games-played (word ...) lambda) -> (moves result wrong)

the moves of a game's words, each given to (games_read word), which gives the move it is and plays it, or
:nil; how it says it ended; and the first word that is no move there, :nil if all are
```

### games-said

```code
(games-said white black date event) -> str

a game in a line
```

### games-split

```code
(games-split text [name limit]) -> ((at extent white black result date event) ...)

the games of a text, or those of them a player of that name is in, no more than so many, but those that
are not by the rules all know: another game with its men, or a start that is not the usual one of it. A
game begins at the first tag after what is not one. A line of what is told may begin with a [ too, a clock's, but
has no name and words in quotes
```

### games-words

```code
(games-words str) -> (tags words)

the first game of a text: what is said of it, a pmap, and its moves as they are written, how it
ended the last of them. What is told between them, {...} and ;..., other ways it might have gone,
(...), and marks, $1, are left out
```

### games-write

```code
(games-write tags (word ...)) -> str

a game as text, of lines no longer than 79, how it ended the last of its words
```

### games-year

```code
(games-year date) -> str

the year of a PGN's date, "" if it is not known
```

### gap-weight

```code
(gap-weight rule j) -> :nil | num

the weight of the gap before argument j of a form, :nil for never
```

### gather

```code
(gather map|set [key] ...) -> (val|key|:nil ...)

gather a list of [key|val|:nil]
```

### gcm-hash

```code
(gcm-hash state h data) -> state

the data taken into the hash, the last block made up with zeros
```

### gcm-key

```code
(gcm-key key) -> (keys h)
```

### gcm-open

```code
(gcm-open gkey nonce aad sealed) -> :nil | str
```

### gcm-seal

```code
(gcm-seal gkey nonce aad data) -> str
```

### gcm-tag

```code
(gcm-tag gkey j0 aad cipher) -> str
```

### gen-norms

```code
(gen-norms verts tris) -> (norms new_tris)
```

### get-cstr

```code
(get-cstr str idx) -> str
```

### globe-verts

```code
(globe-verts segs rings) -> floats

a ball of radius 1 as triangles, three vertices each, a vertex its
place, 3 numbers, and where on the map that is, 2. North is up, and
east goes round to the right as seen from outside, as a map has it.
A triangle goes round counter clockwise as seen from outside
```

### glow-verts

```code
(glow-verts) -> floats

a bolt's glow, a flat strip a unit out either side across, along from
0 to minus 1, both its faces, each corner where it is, 1 and its normal
```

### glsl-decls

```code
the inputs as uniforms, the constants, the globals and the functions

of a program, onto the lines of whoever calls
```

### glsl-head

```code
the lines a program starts with that say which GLSL it is: one with

buffers is of 4.30, any other of whatever is there
```

### glsl-name

```code
its - is _0, as (msl-name)'s
```

### go

```code
(go rlg kernel vals to bufs)

a kernel given to the GPU, after what it was given before
```

### going

```code
a child has said it has gone, :t if msg is that. The job it had is

put back on the queue, not counted as tried, and it is started again,
or let go of if there is no job waiting, (idle)
```

### gpu-batch

```code
(gpu-batch str) -> :nil | ticket

a list of kernels, a (gpu-batched) each, run one after another, each once what was before it is over, and
given to the GPU as one: a chain of a thousand small ones took 18 us each given by themselves, which is
mostly of the giving. Waits for them to be built, :nil if one did not, or the host is too old
```

### gpu-batched

```code
(gpu-batched kernel (buffer ...) uniforms (x y z)) -> str

a kernel to be run, as (gpu-dispatch) has it, as one of a list for (gpu-batch), which is such strs one after
another, (cat ...). Its block is the last of it, so what changes from run to run is written there
```

### gpu-buffer

```code
(gpu-buffer size [draws]) -> :nil | buffer

a buffer of size bytes on the GPU, for kernels, and with draws for a
pixel shader to read too, (gpu-draw), :nil of a host too old for that
```

### gpu-buffer-free

```code
(gpu-buffer-free buffer) -> :nil
```

### gpu-bytes

```code
(gpu-bytes str | nums | buf) -> bytes

how many bytes data has, a str's, a buf's block, or a vector's
elements, a floats 4 each and the other kinds 8
```

### gpu-dispatch

```code
(gpu-dispatch kernel (buffer ...) uniforms (x y z)) -> :nil | ticket

the kernel run over groups of its threads, the buffers it reads then
those it writes, uniforms a str of its block, a vector, or :nil. Waits for the
kernel to be built, :nil if it did not build
```

### gpu-draw

```code
(gpu-draw target frame [gui y y1]) -> 0 | :nil | ticket

a frame of triangles, of (gpu-draw-frame), drawn into a target, cleared
first, what is nearest is what is seen. The target is one of
(gpu-target), and a ticket is given: (gpu-take-pixels) has what was
drawn. With gui the target is the handle of a texture of the GUI, on
the node that has it, the frame is drawn into it where it is, and its
ticket has no pixels: (gpu-wait) says when the GPU is done with it,
(gpu-take) lets it go. With gui :keep the target is one of
(gpu-target) and what is drawn is kept in it, on the GPU, for the draws
after to name as a picture, the target itself: nothing is read back,
(gpu-wait) says when it is over, (gpu-take) lets it go. 0 is nothing drawn, a pair is still
being built, or the GUI's texture is not to be drawn into yet: try
again. :nil is a frame that can not be drawn, a pair that did not
build, a target that is not one, a node with no GPU. A frame of flat
pairs, (shader-gpu-pair), can be drawn the rows y to y1 of it only,
the rest of the target left as it was: a slow GPU is given a long
frame some rows at a time, and the GUI, drawn by the same GPU, has its
turn between
```

### gpu-draw-frame

```code
(gpu-draw-frame draws) -> str

a frame of triangles as (gpu-draw) takes it. draws is a list of (pair
mesh vblock pblock [pictures inst]): a pair, a mesh, the blocks of the
inputs of the pair's two shaders, a list of the pictures its pixel
shader reads from, in the order it has them, as many as it has, then
the buffers it reads, each a (gpu-buffer) that draws, and
for a pair with instance attrs, (definstance), the mesh of the
instances, each drawn as all of the mesh. A list of meshes, and one
as long of their instances, 0 for none, is a draw of each, all else
of them the same. It is not moved, (gpu-frame-jitter)
```

### gpu-farm

```code
(gpu-farm)

the GPU's farm there, a child on this node, made if it is not
```

### gpu-format

```code
(gpu-format) -> +gpu_code_none | +gpu_code_msl | +gpu_code_spirv

the language a kernel is given in, +gpu_code_none if no GPU
```

### gpu-frame-jitter

```code
(gpu-frame-jitter frame jx jy) -> str

the frame moved jx and jy of a pixel, x right and y up, ints of 16.16:
the viewport moved so, and a pixel shader told it, (jitter). The same
frame given again, a sub-frame of it, without making it again: it is that
very frame, written on, as (gpu-draw) keeps nothing of one
```

### gpu-kernel

```code
(gpu-kernel code (reads writes uniforms tx ty tz)) -> :nil | kernel

a kernel of code, MSL text or a SPIR-V module, of the language
(gpu-format) says, its function kernel_main. It reads buffers, reads
and writes buffers, has a block of uniforms if uniforms is 1, and runs
in groups of tx ty tz threads. It is built on a thread of the host,
(gpu-dispatch) waits for that
```

### gpu-kernel-free

```code
(gpu-kernel-free kernel) -> :nil
```

### gpu-mesh

```code
(gpu-mesh verts) -> :nil | mesh

the vertices of a mesh, kept on the GPU as floats. verts is a floats
or its bytes, the attrs of a vertex one after another
```

### gpu-mesh-free

```code
(gpu-mesh-free mesh) -> :nil
```

### gpu-notify

```code
(gpu-notify handle kind mbox) -> :t | :nil

mbox, a mailbox of this node, told when what handle is of is over:
kind +gpu_tell_ticket a ticket, its work, +gpu_tell_kernel a kernel,
built or failed, +gpu_tell_pair the pair that kept the last (gpu-draw)
of this task from drawing, handle 0, asked straight after it. Each is
told by a thread of the host, src/host/events.h, and mailed by the
kernel, a long, so the task
waits on its mail and does not ask again and again. :nil if it can not
be: a host older than 6, or a draw kept by the GUI's texture and not by
a pair, which is asked
```

### gpu-pad8

```code
a block made up to a whole 8 bytes
```

### gpu-pair

```code
(gpu-pair vertex fragment layout) -> :nil | pair

a vertex shader and a pixel shader that draw triangles, MSL text or
SPIR-V modules, of the language (gpu-format) says, their functions
vertex_main and fragment_main. layout is a str, a byte each: how many
attrs a vertex has, the cull, one of +cull, and the bits of +gpu_way
over it, how many floats each attr is, how many pictures
the pixel shader reads from, how many of the attrs are an instance's,
and a bit for each picture it reads filtered, from its copies each
half the size, (gpu-picture), 2 bytes, and how many buffers it reads. It is built on a thread of the
host, a (gpu-draw) with it gives 0 till it is
```

### gpu-pair-free

```code
(gpu-pair-free pair) -> :nil
```

### gpu-park

```code
the GPU's first frame is still out after a while: its child is getting

its shader ready. It is set aside, on mailboxes of its own, and goes on
with that; the frames are the CPU's meanwhile, from the next
```

### gpu-picture

```code
(gpu-picture pixels width height [mips]) -> :nil | picture

a picture a pixel shader reads from, a copy on the GPU of width by
height pixels of 32 bits, as a pixmap has them, the top row first.
pixels is a str of them, or a buf they are the block of. With mips
the GPU makes copies of it each half the size, down to a pixel, for a
pair that reads it filtered, (gpu-pair)
```

### gpu-picture-free

```code
(gpu-picture-free picture) -> :nil
```

### gpu-read

```code
(gpu-read buffer offset len | nums [buf at]) -> :nil | str | nums | buf

the buffer at offset, once what was given before is done: len bytes as
a new str, or into all of a vector of numbers given, as many bytes as
its elements have. Given a buf, len bytes go into its block from at
on, with no copy between: the pixels of a frame straight onto a
pixmap that is shared. They must fit, or it throws
```

### gpu-read-ask

```code
(gpu-read-ask buffer offset len) -> :nil | ticket

len bytes of the buffer at offset asked for, as they are once what was given before is done, and not waited for: the
GPU goes straight on from the work to this, where a (gpu-read) after a (gpu-wait) is a second trip there and back
```

### gpu-read-had

```code
(gpu-read-had ticket len | nums [buf at]) -> str | nums | buf

what was asked for, waited for and put where (gpu-read) puts it
```

### gpu-run

```code
(gpu-run kernel (buffer ...) uniforms (x y z)) -> :t | :nil

(gpu-dispatch) and wait for it to be over
```

### gpu-standby

```code
the frames are to be the CPU's, but its farm is not yet made, nor its

children ready, which can take seconds: the GPU's farm, that draws, is
set aside as (gpu-park) has it, and goes on drawing them till they are,
(standby-end). A frame it has out is still its own
```

### gpu-take

```code
(gpu-take ticket) -> ticket

a ticket let go of, once its work is over, (gpu-wait)
```

### gpu-take-pixels

```code
(gpu-take-pixels ticket len [buf at]) -> str | buf

what a (gpu-draw) into a target of this node drew, once it is over:
len bytes of it, the pixels of 32 bits, the top row first, as a new
str, or into the block of a buf from at on, with no copy between.
The ticket is let go of. They must fit, or it throws
```

### gpu-target

```code
(gpu-target width height) -> :nil | target

a target of this node's GPU to draw triangles into, with its depth
buffer, and what is drawn is read back from it
```

### gpu-target-free

```code
(gpu-target-free target) -> :nil
```

### gpu-wait

```code
(gpu-wait ticket) -> ticket

once the work of the ticket is over, giving way to other tasks till
then: told by the host, (gpu-notify), or else asked
```

### gpu-write

```code
(gpu-write buffer offset str | nums | buf) -> :t | :nil

the bytes of data into the buffer at offset, a str's, a buf's or a
vector's elements, in order after what was given before, not waited for
```

### grain-vals

```code
(grain-vals sun_light pillars_light) -> pvals

puff_lit.shader's values for grains of rock and their dust in the
light of a sun and a glow, Space's and Trench's: lit, each its own
shade, held as they fade
```

### graph

```code
(graph) -> graph

a graph with no places
```

### graph-link

```code
(graph-link g a b [one_way]) -> g

a linked to b, and b to a unless one way
```

### graph-links

```code
(graph-links g node) -> nums
```

### graph-nearest

```code
(graph-nearest g at [ok_fn]) -> :nil | node

the node nearest a place, of those (ok_fn g node) says will do
```

### graph-node

```code
(graph-node g at) -> node

a place added, a vec3, and its node
```

### graph-place

```code
(graph-place g node) -> doubles
```

### graph-places

```code
(graph-places g nodes) -> (doubles ...)

the places of a route
```

### graph-route

```code
(graph-route g from to [cost_fn]) -> :nil | (node ...)

the route of least cost from node from to node to, its nodes, from
first; :nil if there is none. (cost_fn g a b) -> :nil | double, what
the link from a to b costs now, :nil shut; the distance if none given.
The cost on to the end is guessed by the distance, so a cost never
less than the distance finds the least; less, a route still, near it
```

### graph-size

```code
(graph-size g) -> num
```

### graph-unlink

```code
(graph-unlink g a b [one_way]) -> g

a no longer linked to b, nor b to a unless one way
```

### guess-key

```code
what the list of the kernels of a guess is kept by
```

### gui-ask

```code
(gui-ask service type [body view timeout_us]) -> :nil | answer

one thing asked of a GUI, (mail-ask), with what goes after it, of a
view of this node if it is of one. 10 seconds if not said, it answers
between frames
```

### gui-at-rpc

```code
(gui-at-rpc x y) -> :nil | str

the title of the window at x y on the screen, the one in front there,
"" if no window is, :nil if the GUI does not answer
```

### gui-grab-rpc

```code
(gui-grab-rpc [title area]) -> :nil | why | (w h pixels)

what is on the screen now, of the window whose title has title in it,
or of all of it, or of an area of it, (x y w h), or "mouse w h" an area
that big round the mouse, read by the GUI from
its back buffer: its width, its height and its pixels, 32 bits each,
blue green red alpha
```

### gui-input-rpc

```code
(gui-input-rpc events) -> :nil | :t

events, a str of +gui_event structs one after another, given to the GUI
as if from the host's mouse and keyboard, in order, before it answers
```

### gui-locate-rpc

```code
(gui-locate-rpc [title key value front]) -> :nil | why | (x y w h sx sy sw sh)

where on the screen the window whose title has title in it is, or the
first in it whose key is value if a key is given, as (ui-find) finds it,
and the part of it that can be seen, why if none of it can. With front
the window is put in front of the others first
```

### gui-owners-rpc

```code
(gui-owners-rpc) -> :nil | (owner ...)

the mailbox of the task that has each window of the screen, hex, the
front one first. A test can tell from it which apps have a window
```

### gui-pointer-kind

```code
(gui-pointer-kind event) -> :mouse | :pen | :eraser | :touch

the kind of the pointer of a pointer event by name, one of a kind not
known the last
```

### gui-rpc

```code
(gui-rpc view cmd) -> :nil | view
```

### gui-theme-rpc

```code
(gui-theme-rpc name) -> :nil | name

tell the GUI the theme of the desktop is now this one, it tells every
window, lib/gui/theme.inc
```

### gui-tree-rpc

```code
(gui-tree-rpc [title key value depth keys]) -> :nil | why | text

the tree of widgets of the window whose title has title in it, or of
all of the screen, as (ui-save) writes it: of the first in it whose key
is value if a key is given, depth levels of children, :nil for all, and
only the properties keys, a list, :nil for all
```

### gui-wait

```code
(gui-wait ask secs) -> answer

(ask) again each 100ms, for as many seconds, till it is not that there
is no such window, an app just opened has not made it yet
```

### gun-sight

```code
(gun-sight way mesh files lens eye right up forward pixel at) -> draws

a sight on the view where a way from the eye goes, at times the way in
front of it, so a way one long ahead, not of length one, keeps it as
far ahead at the view's edges; pixel how big one is at 1 from the eye;
files lib/gpu/bolts.inc's, and the mesh its box
```

### half-full

```code
a full attention, of all that is kept and these
```

### half-linear

```code
a linear attention
```

### halves-by

```code
(halves-by tokens key first_row rows wide from stride to [gap])

some of the rows of a matrix of halves by the numbers of each token, each answer whole, the tokens so much further apart
```

### handler

```code
(handler state page line) -> state
```

### hash-tree

```code
(hash-tree things) -> tree

the tree of things, each (path hash [meta]). A map, the path of a
folder, "" the top, to (hash kids), the kids in the order of their
names. A tree of nothing has a top, with nothing in it
```

### hash-tree-compare

```code
(hash-tree-compare mine theirs) -> (differ meta gone into only_mine only_theirs)

one folder of mine against the same folder of theirs, both as kids.
The names of: things I have that they have not, or not the same.
Things that are the same but for the meta, each (name meta) with
mine. Things they have and I have not. Folders we both have that are
not the same, to go into. Folders only I have, and folders only they
have. A name that is a thing on one side and a folder on the other is
both a thing and a folder that one has and the other has not
```

### hash-tree-kids

```code
(hash-tree-kids tree folder) -> kids

what is in a folder, nothing if there is no such folder
```

### hash-tree-read

```code
(hash-tree-read text) -> kids

a folder from its text. A name may have spaces in it, it is last
```

### hash-tree-root

```code
(hash-tree-root tree) -> hash

the hash of the top, which is of all of it
```

### hash-tree-text

```code
(hash-tree-text kids) -> str

a folder as text, a line each, in the order of their names. It is
what a folder's hash is the hash of, and what goes in a message
```

### hash-tree-under

```code
(hash-tree-under tree folder) -> paths

the path of every thing in a folder and in the folders below it
```

### head-width

```code
(head-width k) -> num

how wide the form is up to the end of its first argument
```

### header-pass

```code
what a function says of itself in the comments after its first line:

inputs, outputs, each a line for a register, and trashes
```

### heap-pop

```code
(heap-pop heap) -> (f node)

the least, the heap not empty
```

### heap-push

```code
(heap-push heap f node) -> heap
```

### heard

```code
(heard msg) -> :nil | (key seq body)

what a child said, :nil if it is one that is no more, or is going
```

### held-mouse-id

```code
the view the mouse is on. While a button is held that is the view it

went down on, a window being dragged can lag behind the pointer, and
to look under the pointer again would let go of it
```

### hello

```code
a child told whose it is, with no job to do, so it can say it goes
```

### helm-stick

```code
(helm-stick s dead) -> double

the pointer's place across or up the picture, -1 to 1, as a stick's:
none in the middle, as far as dead, then from 0 to 1 at the edge
```

### helm-turn

```code
(helm-turn turn spin asked ease dt) -> (turn spin)

on by dt, the spin come to what is asked of it over ease, seconds
```

### helm-vel

```code
(helm-vel vel asked change ease) -> doubles

how fast it goes each of its own ways, brought to what is asked of it,
by change at most, or eased off, by ease, where nothing is
```

### helm-way

```code
(helm-way turn vel) -> doubles

how fast it goes, in the world
```

### herd-want

```code
how many workers a herd of these nodes is to have
```

### hex-decode-stream

```code
(hex-decode-stream in_stream out_stream [chunk_size flags])
```

### hex-encode-stream

```code
(hex-encode-stream in_stream out_stream [chunk_size flags])
```

### hkdf-expand

```code
(hkdf-expand prk info len) -> str
```

### hkdf-extract

```code
(hkdf-extract salt secret) -> str
```

### hmac-sha256

```code
(hmac-sha256 key data) -> str

the hash of a str with a key, HMAC of RFC 2104, 32 bytes. Only one
who has the key can make it, or check it
```

### hmac-sha256-start

```code
(hmac-sha256-start key) -> (inner outer)

the states of the two hashes of an HMAC, the first block of each, the key
with its pad, gone in. A key longer than a block is hashed first, and one
that is shorter is made up with 0.
```

### hold-again

```code
(hold-again)

an app that is running may have more to make, as what it draws is to be
another thing: till (hold-done), what (hold-say) says is on show in
place of its last frame, if anything is. To be called between frames,
the render not busy, and no canvas waiting to be shown, or before
(hold-on?) is asked between them. Nothing if it is held already
```

### hold-canvas

```code
(hold-canvas) -> canvas

one with a pixmap, to say what is being made on, (hold-say), the size
there is, black
```

### hold-chrome

```code
(hold-chrome name y high edge)

a name on the canvas, its font so high, or less if it is too wide for
it, (hold-fit), its foot at y, in the chrome
of old titles: a sky over sand in it, the horizon a dark band
between, its edge, so wide, light at the top and dark at its foot
```

### hold-culled

```code
(hold-culled cull files ...) -> ((vfile pfile cull) ...)

for (hold-ready), those of what is drawn with a cull that is not the
render's, :none for a puff or a beam, seen from either side, :front for
a sun's map of the faces turned from it: a pair is built for the one
```

### hold-done

```code
(hold-done)

all is made, and the name has been up +hold_name_least, however soon
it was made: the canvas lets go of its pixmap, what it said still on
show, its texture, till the first frame of the render's takes its
place, and it is only ever shown from then on, as (app-canvas)'s.
Nothing if it has none, as nothing was said after (hold-again). That
frame is waited for however long the GPU's driver takes to build its
shaders the first time, the name up all the while: the nodes do not
draw meanwhile, :parks, as a big scene's shaders may be more than can
be made as native code
```

### hold-events

```code
(hold-events)

an app busy making what it draws reads no events, so till its loop runs,
(hold-on?), (hold-done), what is done to its window is done here: it is dragged by its
title, its buttons are pressed, it goes a size up or down, and it is hidden
if it is closed, the app then told as its loop starts. All else that has
come is left, in its order, for the app
```

### hold-fit

```code
(hold-fit path text high most) -> font

a font so high, or as much smaller as a text of it wants to be no
wider than most
```

### hold-fold

```code
(hold-fold font parts most) -> (line ...)

parts of a text as lines, as many on each as are no wider than most,
one that is wider by itself on its own
```

### hold-line

```code
(hold-line font text y argb)

a line of text on the canvas, in the middle across it, its foot at y,
twice the font's size, as the outlines a font gives are
```

### hold-lines

```code
(hold-lines font text most) -> (line ...)

a text as lines no wider than most, broken at its commas if that will
do, a part of it yet too wide between its words
```

### hold-made

```code
(hold-made)

nothing is being made now, the name only up till it has been long enough:
what was being made is taken off, or it is taken for what takes the time
```

### hold-on?

```code
(hold-on? to_make) -> :t | :nil

for an app whose farm makes what it draws, its loop running all the
while, so a (next-frame) asks this in place of (hold-done): is the
name to stay up, and no frame given. (to_make) -> (what left), what is
being made now and how many are left of all the first frame wants, not
what comes and goes as the app runs. It stays till none are, said if
they are not soon here, the last said left up, and till it has been up
long enough; not for
one that has not come in +hold_stuck, the app then as it is without
it. :nil once it is done, and at once, (to_make) not asked, if nothing
is held. To be asked with the render not busy, and no canvas waiting
to be shown. With no GPU to draw it is never done, and says why, (hold-ready).
The clock of what is drawn waits meanwhile, (app-frame-clock), so it begins
with the first frame
```

### hold-open

```code
(hold-open name by sizes at [spot])

the window opened, the view the size of sizes at, the app's name on
it and who it is by, or :nil, before what the app draws is made, so
there is something to see at once: its canvas has a pixmap for
(hold-say), till (hold-done). To be called before the render is made,
of this canvas. With a spot, (hold-spot)'s, it is there, or as near as the
screen has room for all of it, else about the pointer
```

### hold-ready

```code
(hold-ready pairs)

the pairs of shaders the app will draw with, each (vfile pfile [cull])
as (. render :ready) takes them, to be built while its name is up, by
(hold-on?), as what it makes is made: all of them, those of what is
only seen later most of all, a shot, a night, another level's look, as
the first frame with one not built yet halts till it is. That of the
mean of the sub-frames is with them, as the rungs of detail come to it,
and the render's own. To be called once there is a render, whose frames are
from here on the GPU's alone: one it does not give is asked of it again,
and with no GPU there are none, (hold-on?) says so. They are never drawn
by the nodes, too slow to be of use, but for an app with a button for
that, which puts :gpu_only back after this
```

### hold-resize

```code
(hold-resize)

the size wanted is another, (app-size-set), and the app's name is up: a
canvas of that size on show in place of the one it is on, the
render's from then on, what that said drawn on it, up as long as that
has been. Nothing if a frame of the render's is on show, or a canvas
waits to be
```

### hold-say

```code
(hold-say what [doing])

the view, before there is a frame to show, says what is being made,
or what else is being done with it, doing,
and to wait, under the app's name, (hold-show). Said in what
makes a thing, so not at all if that was kept, (cache-made). Nothing
once the canvas has no pixmap, (hold-done), but after (hold-again),
when one that has goes on show in place of it; nor again within a
tenth of a second, as each waits for the GUI. Its window can be moved
meanwhile, as often as this is called, (hold-events), and the others of
its node, the GUI, have their turn: what makes a thing calls this as it
goes and does not give way itself
```

### hold-show

```code
(hold-show what [doing])

the app's name on the view, over stars, who it is by under it, and
what is being made, or doing, "fetching" say, and to wait under that
if what is not :nil, in as many lines as its width wants,
(hold-lines), and the GUI let show it. All of it is drawn each time,
the stars the same ones, the name their seed. What was said is the
window's, for (hold-resize)
```

### hold-spot

```code
(hold-spot) -> (x y)

where the window is, for an app to keep and give to (hold-open) the next time
```

### hold-start

```code
(hold-start again)

the window's own of a hold, what (hold-on?) goes by: when it was first
asked, how many were left and since when, and what the GPU is building
```

### hold-up?

```code
(hold-up?) -> :t | :nil

is the app's name up, or to be if there is more to make, (hold-open),
(hold-again), till (hold-done): no frame is given, so none is counted
```

### hold-wait

```code
(hold-wait)

the GPU is building the shaders (hold-on?) asked for, and a big one it has not met
is many seconds: said, once they are not soon here, and then for how long it has been so far,
as it is seen to go on by that alone. A driver does not say how long there is still to go
```

### host-new?

```code
(host-new? n) -> :t | :nil

is the host program of this node n or newer, a +host_can, as it says
in the fourth word of (pii-host): one older has none of what came
after, and one of before there was a fourth word is older than any
```

### http-body-str

```code
(http-body-str resp) -> str
```

### http-close

```code
(http-close conn)
```

### http-get

```code
(http-get url [headers dest_stream progress]) -> pmap | :nil

progress, if given, is called as the body comes, (http-read-body). An
address that has moved, 301 302 303 307 or 308, is followed to where it
says, +http_hops times at most, and never from https to http. The
headers are for the host asked, another it sends to is given none
```

### http-head

```code
(http-head url [headers]) -> pmap | :nil
```

### http-pool-checkin

```code
(http-pool-checkin host port https conn headers)
```

### http-pool-checkout

```code
(http-pool-checkout host port https) -> (conn is_pooled) | :nil

an idle connection to the host kept from before, else a new one. Of
https, kept, its handshake and the check of who the server is are not
done again, which is most of the time of a new one
```

### http-pool-clear

```code
(http-pool-clear)

Close and flush all idle pooled sockets
```

### http-post

```code
(http-post url body [headers dest_stream]) -> pmap | :nil
```

### http-raw-in

```code
(http-raw-in conn) -> stream

the stream the Net service writes to of a connection, under its TLS
if it is one of https
```

### http-read-body

```code
(http-read-body in [headers dest_stream progress]) -> stream

progress, if given, is called after each block with the bytes had so
far and how many there are to be, :nil if the reply does not say
```

### http-read-headers

```code
(http-read-headers in) -> pmap
```

### http-request

```code
(http-request method url [headers body dest_stream progress]) -> pmap | :nil

one request, and what it was answered. The body goes to dest_stream if
given, but not that of an answer that sends the request on, 3xx, which
is only a page to say so
```

### http-why

```code
(http-why resp) -> :nil | str

why what a get gave is not the file asked for: nothing came, the
connection's reason, (tls-why), or its status if that is not 200. :nil
if it is the file
```

### huff-table

```code
(huff-table codes) -> nums

levels of 256, each by the next 8 bits of a code: a code that ends in
a level fills each entry its bits begin, what it stands for by 256 and
how many of the 8 it is; a longer one's entry is the next level, at
-entry. A list of the levels yet to make, each the entry of the one
before to link to it, its codes and the bits of them taken already
```

### huffman-book

```code
(huffman-book token_bits freqs) -> book

a code of the tokens as often as freqs has them, and of the end. Each
is taken as once more than it was, so a token not seen has a code too
```

### huffman-codes

```code
(huffman-codes lengths) -> codes

the code of each symbol, its bits the other way round, to be written
with (write-bits) of its length
```

### huffman-compress

```code
(huffman-compress in_stream out_stream [token_bits block])

the tokens a block of them at a time, default 65536, each with a code
of its own. Each block a bit of 1, its code's lengths, its tokens and
the end of it, and the stream a bit of 0 after the last
```

### huffman-compress-static

```code
(huffman-compress-static in_stream out_stream book) -> :t | :nil

:nil if a token has no code in the book, the stream is coded up to it
```

### huffman-decompress

```code
(huffman-decompress in_stream out_stream) -> :t | :nil

:nil if the stream stops before its end, or is not one, what was got
by then is written
```

### huffman-decompress-static

```code
(huffman-decompress-static in_stream out_stream book) -> :t | :nil
```

### huffman-freqs

```code
(huffman-freqs in_stream [token_bits freqs]) -> freqs

how often each token is in the stream, added to freqs if given, a
nums of 2^token_bits
```

### huffman-lengths

```code
(huffman-lengths freqs limit) -> lengths

freqs a nums of how often each symbol is, lengths a nums of the same
length, none more than limit, which must be enough for the symbols
```

### huffman-limit

```code
the longest a code may be, enough for every symbol, and no less than 15
```

### huffman-read-book

```code
(huffman-read-book in_stream) -> :nil | book
```

### huffman-read-lengths

```code
-> :nil | lengths
```

### huffman-table

```code
(huffman-table lengths) -> (counts symbols)

to read a code: how many there are of each length, and the symbols in
the order of their codes
```

### huffman-write-book

```code
(huffman-write-book out_stream book)
```

### hull-bake

```code
(hull-bake solids [deep]) -> (shape shapes planes)

what a hull is worked out to be of its solids, most of what it takes to
make one, lists and arrays alone, so it can be kept, and a (Hull) made
of it: the bound of them all, and the bound of each and its planes. The
other tasks of the node given a turn between its solids
```

### hull-behind

```code
(hull-behind solid plane) -> doubles

the triangles of a solid cut off at a plane, those behind it
```

### hull-boxes

```code
(hull-boxes ((mid half [turn]) ...)) -> (shape shapes planes)

what a hull is, as (hull-bake) gives it, of boxes, each its middle,
half its size and its turn, square to the axes if none: nothing to work
out, so a thing that is only boxes, a building, is a (Hull) of them
```

### hull-faces

```code
(hull-faces solid cuts) -> (planes deep)

the planes, (x y z d), a normal out and how far along it the plane is,
of a solid's faces, (mesh-solids), each way the once, after those it
was cut by: each as far out as the solid goes that way, so all of it
is behind, a face in a hollow's moved out; and how far the most moved
was, how deep a hollow so filled. A normal is taken as out from the
solid's middle, whichever way round its triangles are
```

### hull-pieces

```code
(hull-pieces solid deep) -> ((shape planes) ...)

a solid, (mesh-solids), as pieces with no hollow deeper than deep,
itself if it has none, or +hull_halves cuts have been made: each its
bound, (bound-bake), and the planes all of it is behind, in columns,
(xs ys zs ds). Cut across whichever of its three ways leaves the
halves the least hollow, each half going a hair past the cut, so
nothing passes between them
```

### idle

```code
every child that is up and has no job is given one, and of those let

go of as many started as there are jobs for, but for those coming up
```

### iframe-array-kind

```code
(iframe-array-kind array) -> +iframe_array

which kind of array, the most made of first: a floats is a doubles,
and a doubles and a path are fixeds, as their types have it
```

### iframe-as-made?

```code
(iframe-as-made? new k v) -> :t | :nil

is what a figure has for a key what a new one has: nothing, the same
number or symbol, or a list with nothing in it, the new one's own
```

### iframe-class

```code
(iframe-class kind) -> class

the class of an object, by its kind, :Physics, as the task has it
```

### iframe-functions

```code
(iframe-functions) -> (map table)

every function of Lisp a scene of this task can hold, and its number:
those with a name in the task's env, in the order of their names,
each followed by those written inside it, in the order they are come
to. One named in another's code is that one, and is not gone into.
map is from a function, (weak-ref), to its number, table is them by
number. Made once
```

### iframe-in

```code
(iframe-in stream array) -> array

an array (iframe-out) wrote, onto the end of the one given
```

### iframe-int

```code
(iframe-int) -> num
```

### iframe-join

```code
(iframe-join parts empty) -> array

arrays of one kind made one
```

### iframe-kept

```code
(iframe-kept env) -> ((key val) ...)

what of a figure or a component is written: not what is made again or
found by the reader, and not what a new figure has as it is made
```

### iframe-kind

```code
(iframe-kind x) -> +iframe_kind

what a thing a scene holds is made as
```

### iframe-lambda?

```code
(iframe-lambda? form) -> :t | :nil

a function of Lisp, a list that begins lambda
```

### iframe-look

```code
(iframe-look outline) -> num

a number that two outlines of the same lines have the same, from how
many lines and points it has and where it begins and ends
```

### iframe-morphs?

```code
(iframe-morphs? env) -> :t | :nil

a component that takes an outline to another: its 'to and 'from are
outlines
```

### iframe-news

```code
(iframe-news) -> (rostrum figure)

one of each as it is made, to know what of a scene's is as it was
made and need not be written: a reader makes them so
```

### iframe-out

```code
an array, how many elements then the elements
```

### iframe-outlines

```code
(iframe-outlines stream outlines) -> outlines

the outlines new with the I-frame the stream is at, each put in the
list at its number. The stream is left at its scene, (iframe-read)
```

### iframe-put

```code
a value: nothing, a number, a symbol, a str, a function, or one of the

things of the scene by its number, an array of numbers one of them.
A float is a double and a double a fixed, as their types have it
```

### iframe-put-env

```code
a figure's, a component's or an object's keys and what each is, an

object's class first, by its kind. An outline by its number, a
component's weak link to a figure by the figure's
```

### iframe-put-outline

```code
an outline, (closed path) each line: all of it the first time it is

met, in any I-frame of this writer, its number after. One made again
of the same lines, the same words said twice, is the one written
```

### iframe-put-sym

```code
a symbol, its name the first time, its number after
```

### iframe-read

```code
(iframe-read stream outlines) -> rostrum

the scene of the I-frame the stream is at, its outlines read already,
(iframe-outlines), and those of every I-frame before it
```

### iframe-same?

```code
(iframe-same? outline outline) -> :t | :nil

the same lines, each closed or not as the other and of the same points
```

### iframe-sent

```code
(iframe-sent) -> sent

what a writer has written of a scene's outlines, none yet: each by
which it is, (weak-ref), those written, by number, those of a like
look, to find one of the same lines made again, and all that have been
met, held so that none is let go of and its place taken by another
```

### iframe-take

```code
(iframe-take) -> value

the next value, as (iframe-put) wrote it
```

### iframe-write

```code
(iframe-write stream rostrum sent) -> stream

the scene as it is now, on the stream, with the outlines no I-frame of
this writer has had, sent, before it
```

### import

```code
(import path [env])
```

### import-from

```code
(import-from module [symbols classes])
```

### in-get-state

```code
(in-get-state in) -> num
```

### in-lines

```code
(in-lines graph) -> graph

the graph with no test that takes a line feed, and its ^ the start of any
line. A line has no line feed in it, so it is matched as it was, and in
a text of many no match goes from one line on to the next
```

### in-mbox

```code
(in-mbox in) -> mbox
```

### in-set-state

```code
(in-set-state in num) -> in
```

### inflate-decompress

```code
(inflate-decompress in_stream out_stream [zlib]) -> :nil | :t

the bytes a DEFLATE stream is, raw, or with zlib's head and sum round
it. :nil if it is not one, or stops before its end, what was got by
then is written. A block of codes is read by native code, and what it
makes kept in a ring of the last 32KB, at is how many bytes have been
```

### inflate-dynamic

```code
(inflate-dynamic in bits) -> :nil | (literals distances)

the codes a block of its own codes says, at its head
```

### inflate-fixed

```code
(inflate-fixed) -> (literals distances)

the codes of a block of fixed codes
```

### inflate-gzip

```code
(inflate-gzip in_stream out_stream) -> :nil | :t

the bytes of a gzip member, RFC 1952, what a .gz file is: its head read
past, a name, a comment and more if it has them, and the DEFLATE stream
after it inflated. :nil if it is not one, or stops before its end. The
sum and length at its end are not read, what was written is not to hand
```

### int-to-hex-str

```code
(int-to-hex-str num) -> str
```

### ints-str

```code
(ints-str (num ...)) -> str

whole numbers as the ints of a buffer or a message, +int_size each
```

### ints?

```code
(ints? form) -> :t | :nil
```

### iso-len3

```code
(iso-len3 a b c) -> double
```

### iso-picks

```code
(iso-picks seed n) -> (number ...)

n numbers from 0 to 1 of a seed, (rnd-picks)
```

### iso-segment

```code
(iso-segment x y z ax ay az bx by bz) -> double

how far a place is from the line from a to b
```

### iso-smooth-min

```code
(iso-smooth-min a b k) -> double

the least of two distances, a and b, blended over k where they meet
```

### iso-surface

```code
(iso-surface grid isolevel) -> tris

determine the index into the edge table which
tells us which vertices are inside the surface
```

### iso-way

```code
(iso-way a b [r]) -> (x y z)

a way out of two numbers from 0 to 1, of length 1, or r
```

### it-bend

```code
(it-bend chan way param fnum unisld)

a slide of the pitch, way 1 down and -1 up: xx each tick but a row's
first, and of the effect column Fx fine and Ex extra fine at its first
```

### it-channel

```code
(it-channel pan vol mute index) -> channel
```

### it-dct

```code
(it-dct player chan ins smp key nna dct dca)

a new note's duplicate check, libxmp's check_dct: each voice of the
channel's, its own and its past notes', of the instrument, given the
new note's action, and one of the same note, sample or instrument as
the check is of, the duplicate's action, or cut
```

### it-env-end

```code
(it-env-end envl x) -> :t | :nil

an envelope with no loop at its last point
```

### it-env-fade

```code
(it-env-fade envl x) -> -1 | 0 | 1

past an envelope's end: -1 at 0, the note ended, 1 not, it fades
```

### it-env-reset

```code
(it-env-reset song chan how)

the envelopes of the channel's instrument from their start: :all,
:volume, or :carry, those that do not carry on from the last note
```

### it-env-step

```code
(it-env-step envl x release key_off) -> x

an envelope's tick on one: round its sustain loop till let go, once
more if let go at its end, and round its loop
```

### it-env-x

```code
(it-env-x envl i) -> tick

the tick of an envelope's point, 0 past its last
```

### it-envelope

```code
(it-envelope data at) -> envelope

an envelope of 25 points, a tick of two bytes and a value of one each,
on if it says so and has some, its loop and its sustain loop
```

### it-envelope-off

```code
(it-envelope-off) -> envelope
```

### it-event

```code
(it-event player chan cell)

a channel's cell read, its note, instrument, volume column and effect,
as Impulse Tracker has them, after libxmp's read_event_it
```

### it-extended

```code
(it-extended player chan x y)

the S effects, by their high half
```

### it-filter

```code
(it-filter player chan cutoff res)

the coefficients of the channel's filter, libxmp's libxmp_filter_setup:
of two poles, cutoff 0 to 255 110 Hz to 7040 Hz, resonance 0 to 255 up
to 24 dB. None, a0 0, at 254 and more with no resonance. Kept by the
player, each pair once
```

### it-fx

```code
(it-fx player chan fx param fnum note ins)

what an effect does at once, and sets going for its ticks: of the
effect column by its letter, fnum 0, or of the volume column, fnum 1
```

### it-ins

```code
(it-ins song ins) -> :nil | instrument

an instrument that has a sample to play
```

### it-instrument

```code
(it-instrument data at new) -> instrument

an instrument of the format of IT 2, new, or of IT 1, each 554 bytes:
one the file has not all of is of nothing
```

### it-instrument-none

```code
(it-instrument-none name) -> instrument

an instrument of nothing: no map, no envelopes, what a new note does
to the one before the least
```

### it-keys

```code
(it-keys data at) -> ((sample transpose) ...)

each of the 120 notes' sample, -1 none, and the note it plays as
```

### it-lfo

```code
(it-lfo lfo) -> num

an lfo now, Scream Tracker's waves times its depth, 0 if it does not move
```

### it-lfo-set

```code
(it-lfo-set lfo depth rate)

an lfo's depth and rate, each if not 0
```

### it-lfo-step

```code
(it-lfo-step lfo)
```

### it-loop

```code
(it-loop player chan)

the loop the voice plays: its sample's sustain loop till let go, then
its loop, none if it has no sustain loop
```

### it-macro

```code
(it-macro player chan text param)

a MIDI macro run, libxmp's execute_midi_macro: of its messages only IT's
own, F0 F0 or F0 F1 and what and how much, 0 the cutoff, 1 the
resonance; FA, FC and FF put both back
```

### it-macro-tick

```code
(it-macro-tick player chan frame)

a Zxx at a row's first tick, or a smooth one each tick on to its
target, libxmp's update_midi_macro: with no macros of the song's own
Z00 to Z7F the cutoff, Z80 to Z8F the resonance
```

### it-macros

```code
(it-macros data flags special at) -> :nil | (params fixed)

the MIDI macros of the song's own, if it has them, after its offsets
and its edit history: those of SFx, 16, and of Z80 to ZFF, 128, a
text each to its first nul, of 31 at most
```

### it-mapped

```code
(it-mapped song ins key) -> -1 | sample

the sample an instrument's map has for a key, as it is
```

### it-measure-tick

```code
(it-measure-tick player)

one tick of an IT for its length only: a row's cells read at its first
tick, and of the channels only those with a tempo slide, which moves
the song on by its ticks, a note delayed to a later tick, whose cell,
its jump say, is read then, or a global volume slide, the volume an
order starts with. No past notes, no voices
```

### it-midi-byte

```code
(it-midi-byte player chan text param at buffer) -> (byte at buffer)

two half bytes of a macro, -1 if not two, the half a letter's byte
leaves over kept for the next
```

### it-midi-nibble

```code
(it-midi-nibble player chan text param at) -> (nibble at low)

the next half byte of a MIDI macro's text, -1 none, libxmp's
midi_nibble: hex, and its letters for what the channel has, a byte
whose low half is had next, low, -1 if none
```

### it-modplug?

```code
(it-modplug? data cwt cmwt at insnum smpnum patnum) -> :t | :nil

made by ModPlug Tracker, 1.16 or before, or OpenMPT 1.17, as libxmp
tells them: a 1.16 says it is IT 2.17 of format 2.00, one before it
IT 2.02 of 2.00 with its patterns before its samples
```

### it-nna

```code
(it-nna player chan)

the voice of a note a new one does not cut, a past note's: a copy of
the channel that plays on, its voice and action its own, and none of
its effects, libxmp's virtual channel
```

### it-past-act

```code
(it-past-act player chan act)

the channel's past notes cut, let go or faded, S70 to S72
```

### it-past-drop

```code
(it-past-drop player past)

a past note let go of, its voice stopped and its slot free
```

### it-patch

```code
(it-patch player chan s)

a sample put on the channel's voice from its start, or no voice
```

### it-pattern

```code
(it-pattern data at events) -> rows

a pattern's cells unpacked into events, (row channel cell) each: a
byte of which channel and if a mask follows, the mask of what follows
and of what is as the channel's last
```

### it-period

```code
(it-period player note fin) -> period

the period of a note, 0 C-0 and on, and so many 128ths more, 64 times
libxmp's: linear, 1024 a semitone, or the Amiga's
```

### it-pitch

```code
(it-pitch player period) -> pitch

the pitch of a period, in 12800ths of a semitone over C-0
```

### it-play

```code
(it-play player chan frame [act])

a tick of a channel: its volume, pitch and pan as its effects, its
instrument's envelopes and its fade move them. A past note's act,
let go or faded, is as its note's own
```

### it-play-tick

```code
(it-play-tick player)

one tick of an IT played
```

### it-read

```code
(it-read data [bare]) -> :nil | song

the song of an IT's bytes, :nil if they are not one; bare, its
samples' bytes not had
```

### it-read-event

```code
(it-read-event player chan cell)
```

### it-row

```code
(it-row player)

the first tick of a row: each channel's cell, or held back by a note
delay to a later tick of it, and not again for a row delay
```

### it-same

```code
(it-same song chan ins key) -> :t | :nil

the same sample for a key of an instrument as the channel's now
```

### it-sample

```code
(it-sample data at bare) -> sample

a sample's header and its bytes: 8 or 16 bits, signed or not, packed
or not; bare, not its bytes
```

### it-skip-event

```code
(it-skip-event chan note ins)

a cell not read, for a song's length only, as far as one that is read
later needs it: whether its note has a sample, and so its effect is
had, is of the instrument last given and the one Impulse Tracker
holds over from a note delay, and its effects are of it alone
```

### it-step

```code
(it-step player pitch) -> step

a frame's step of a pitch, 16.16: 8363 a second at C-5, by 2^(n/768)
between its 64ths of a semitone. 0, no sound, when out of the mixer's
reach
```

### it-sub

```code
(it-sub song ins key) -> -1 | sample

the sample an instrument plays for a key, its first if no key
```

### it-sus-check

```code
(it-sus-check envl x) -> :t | :nil

a volume envelope held at its sustain point, with no loop
```

### it-tick

```code
(it-tick player)

one tick of an IT, as libxmp plays one: a row's cells read at its first
tick, every channel played, and on to the next row at the end of its
last
```

### it-toneporta

```code
(it-toneporta player chan note)

a note, if there is one, to slide to, and which way
```

### it-tvslide

```code
(it-tvslide chan param)

a slide of the channel's own volume, as a volume slide
```

### it-voice-cut

```code
(it-voice-cut player chan)

a voice stopped, a channel's own or a past note's
```

### it-voice-room

```code
(it-voice-room player)

room for one more voice of the mixer's: the quietest past note let go
if all are playing
```

### it-voicepos

```code
(it-voicepos chan pos)

the channel's voice played again from a place, if it has one
```

### it-volfx

```code
(it-volfx vol) -> (volume effect param)

the volume column as libxmp has it: a volume and 1, 0 none, or an
effect of its own
```

### it-volumes

```code
(it-volumes player chan first_frame)

the slides of the channel's volumes and the global volume: each tick
but a row's first, and fine at its first
```

### it-xpo

```code
(it-xpo song ins key) -> num

the semitones an instrument's map moves a key
```

### item-start?

```code
(item-start? line lines) -> :nil | :t

a line that begins an item of a list, in a block of lines already
begun: it ends that block and begins its own, so a list with no blank
line between its items, or none after the text before it, is drawn as
a list all the same. A * or a - always; a number or a letter only after
another item, or as a list's first, 0. or 1., so a line of wrapped text
that happens to begin 5. is let be
```

### job-child

```code
(job-child timeout fn_work)

the loop of a child of a farm. Each job that comes is given to
fn_work, (fn_work msg mbox), with the mailbox it came to, till the
child is told to go, an empty message, or has had nothing for
timeout. Going of its own accord, a child tells its farm, which it
knows by the last job it had, or by its hello, +job_hello, so a job
sent to it as it went is not lost
```

### job-tree

```code
(job-tree tree) -> job
```

### job-tree-answer

```code
(job-tree-answer job tree)

a child's answer to a job, sent
```

### job-tree-heard

```code
(job-tree-heard msg) -> :nil | tree

what came to the reply mailbox, :nil for a child that says only that it is going
```

### job-tree-of

```code
(job-tree-of job) -> tree

what a child was given
```

### jobs-end

```code
(jobs-end jobs select task_idx reply_idx) -> :nil

a farm let go of, as its work stops: every child is told to go, and
the two of select, the mailboxes an app reads, that the farm had are
new ones, so nothing late of it comes in. A farm lasts while its work
goes on. It is not kept over a pause, a child with nothing to do goes
of its own accord and there is no telling which have: the next work
makes a new farm, on the new mailboxes. :nil, for the name the farm
was kept in, and nothing is done if that had none
```

### jobs-farm

```code
(jobs-farm path units size retry_timeout on_reply [on_tries told away]) -> tries

a farm run to its end by a task with nothing else to do: (Jobs path
task_mbox reply_mbox size away), or (Monitored) with told, given the units.
Each answer is (on_reply msg jobs) -> :nil | num, what (:answered) or
(:failed) says, and at 0 the farm is done. Each second told hears
(told :tick), the jobs it gives back are heard from, :stop the farm
done at once, nothing more waited for, then a job not
answered in retry_timeout is given out again, (:refresh), and if that
was more than before (on_tries tries). Three times and the farm stops,
and so does a read that gives nothing, the task told to go
```

### join

```code
(join seqs seq [mode]) -> seq
```

### joint-add

```code
(joint-add world a b at axis ref low high ball) -> id

two parts held together at a place, as they are now
```

### joint-aim

```code
(joint-aim joint) -> doubles

what the kernel is told of a joint's motor, no strength for none
```

### joint-angle

```code
(joint-angle joint) -> angle

how far its second part is turned from its first, or a ball joint leans
```

### jointed-kernel

```code
(jointed-kernel) -> (program native)

made for this CPU the first time it is met, and kept
```

### jpg-code

```code
(jpg-code table) -> (maxcode valptr mincode values)

the canonical code of a table, as the standard's F.2.2.3 has it
```

### jpg-decode

```code
(jpg-decode in out info)

a baseline scan, from where the stream is, a row of MCUs at a time,
each row of pixels written blue green red alpha. A row is one native
call, every block of every component of it, or one a run of it
between restarts
```

### jpg-geometry

```code
(jpg-geometry width height comps) -> (hmax vmax mcus_x mcus_y)
```

### jpg-head

```code
(jpg-head stream) -> :nil | emap

what comes before the first scan: :width :height, :comps ((id h v
table) ...), :progressive, :quant (64 nums) by table, :dc :ac (counts
values) by table, :restart, :scan and :spectral. The stream is left at
the start of the packed data
```

### jpg-next-marker

```code
(jpg-next-marker reader in) -> :nil | marker

the marker after a scan, which the scan may have come to
```

### jpg-progressive

```code
(jpg-progressive in out info)

the scans, from where the stream is, then the pixels a row of MCUs at
a time, each row of pixels written blue green red alpha
```

### jpg-restart

```code
a restart: to the next byte, past the marker, which may not have been

come to yet
```

### jpg-rows

```code
(jpg-rows out samplings planes my width height hmax vmax mcus_x)

the rows of pixels of a row of MCUs, those inside the picture, from
the plane of each component, (h v) its sampling, of mcus_x h 8 by v 8,
each row native
```

### jpg-run

```code
(jpg-run reader in restart done vals left) -> count

how many of the MCUs left of a row go in one run: all of them, or
with restarts as many as there are to the next. At a restart the bits
start again, and vals, the last dcs or the blocks to pass over, are 0
```

### jpg-scan

```code
(jpg-scan reader in head grids width height hmax vmax mcus_x mcus_y)

a scan of a progressive JPEG, its numbers into the grids, a row of it
one native call, or one a run of it between restarts
```

### jpg-scan-has?

```code
(jpg-scan-has? head) -> :t | :nil

is all there that the scan of a head asks for: each of its components
one of the frame's, the codes it takes given, and a band within a block.
A baseline scan is of every component
```

### jpg-segment

```code
(jpg-segment out kind data) -> :t | :nil

a marker's segment read into out, :nil if it ends the head: a scan, or
a kind of frame not read. A scan's components are (id dc ac), and how
it is cut, :spectral, (start end high low): the numbers of a block it
has, from start to end in zig zag order, and of their bits, high the
last bit sent before, low the one now. One too short for what it says
it has ends the head too, and a frame or a scan of what no picture has
leaves no :comps, so all the natives are given is there
```

### jpg-segments

```code
(jpg-segments stream out) -> :nil | out

the markers and their segments, from where the stream is, till a scan,
the stream left at the start of its packed data. :nil if it ends, or
the file does, before
```

### json-escape-str

```code
(json-escape-str str) -> str

in its quotes. The odd ones are put in after the rest is escaped
```

### json-frame

```code
(json-frame obj kind prefix) -> frame

a container to be written, (enums +json_item)
```

### json-from-tre

```code
(json-from-tre tree [comma colon]) -> str

a tree as JSON: a map of any kind an object, a set, a list or an array of
numbers an array, and :nil null. What is between two things, and between a name and what it is, is "," and ":"
if it is not said
```

### json-get

```code
(json-get url [headers]) -> :nil | value

an object, a pmap, or an array, a list. :nil if nothing came, or a
status that is not 200, or it is neither. What comes is from outside:
one that does not parse is one that did not answer
```

### json-items

```code
(json-items obj kind) -> list

what a container holds, of an object each its key and its value
```

### json-kind

```code
(json-kind obj) -> :object | :array | :nil

what a thing is in JSON, :nil if a scalar: a map of any kind an
object, a set, a list or an array of numbers an array
```

### json-map?

```code
(json-map? obj) -> :t | :nil

is it a map or a set of lib/collections, a class, not a pmap
```

### json-quote-str

```code
(json-quote-str str) -> str
```

### json-read-number

```code
(json-read-number stream first_c) -> (val next_c)
```

### json-read-string

```code
(json-read-string stream) -> str
```

### json-serialize-scalar

```code
(json-serialize-scalar obj) -> str
```

### json-skip-ws

```code
(json-skip-ws stream [lookahead]) -> str | :nil
```

### json-to-tre

```code
(json-to-tre str_or_stream) -> tree

what JSON says, as a tree, lib/collections/tree.inc, to be used as it is
or saved by (tree-save): an object a pmap, its keys keywords, an array a
list, and false and null both :nil
```

### json-whole

```code
(json-whole str) -> str

text that is UTF-8 throughout, as JSON must be: itself, or with each byte that is part of no character made one
that says so. Code printed as text has such bytes, and so has text cut off inside a character
```

### keep-form?

```code
(keep-form? n) -> :t | :nil

is the node a form the includes command looks for at the start of a
line, one of +line_ops with what it names after it. It looks past a '
```

### keep-head?

```code
(keep-head? n) -> :t | :nil

would the includes command, reading a line that starts with the node,
a list, take it for a form it looks for. A word alone names nothing
```

### keeper-child

```code
(keeper-child timeout fn_work)

the loop of a child: each asking is given to (fn_work body) -> str, till it is
told to go, an empty message, or has been asked nothing for timeout us
```

### kept-code-note

```code
(kept-code-note) -> str

a line for a terminal as it starts, "" if there is nothing to say: the
code kept beside this node's boot image is not of the translator the
image holds, sys/natives_trans not sys/trans_id, so the loader trusts
none of it and makes each function again from its VP as it is bound,
sys/load/class.vp. A make of the system and the apps puts it right
```

### kid-done

```code
(kid-done f k)

after k is laid out in the form of frame f: was it over more than one
line, and the VP blocks open after it
```

### kid-indent

```code
(kid-indent f k) -> num

the indent of a line that starts with k, in the form of frame f, by the
VP blocks open in it. A tab less for each switch not yet at a case, but
for the switch that k is a case or the end of
```

### kinds-order

```code
(kinds-order machine letter) -> (kind ...)

the order the kinds are best numbered in: those that leave a search
where it is, no match begun, then by the state each goes to, and the 0
last, so where most of a text is passed over one compare tells
```

### label-measure

```code
(label-measure label)

its words are others than were measured. In a forced (:constrain) they
are laid out by that as they were measured, so they are measured again,
else the label's own :layout does
```

### label-place

```code
(label-place label x y w h)

where in it its words go, and they laid out there, unless a forced
(:constrain) it is in is about to
```

### lambda-func?

```code
(lambda-func? form) -> :t | :nil
```

### lambda?

```code
(lambda? form) -> :t | :nil
```

### lamps-row

```code
(lamps-row lamps at) -> doubles

the same as numbers of an instance, for a shader that hands them on to
its pixels, so what is lit by other lamps is still of the one draw: x
y z reach of each of the four, then their colours
```

### lamps-vals

```code
(lamps-vals lamps at) -> ((name val) ...)

the four of the lamps nearest a place, as the inputs of lamps.shader,
none for as many as there are short
```

### land-crop

```code
(land-crop a w m v) -> doubles

the v by v grid of the w by w grid a, m places in each way
```

### land-edge

```code
(land-edge edges across) -> :nil | height

the height of what stands along a face across from its middle, edges
((across height) ...) each side, to the left first, :nil if nothing
does there, (land-mesh)
```

### land-mesh

```code
(land-mesh fine rim coarse x0 z0 cell cells extras floors faces face_near side_reach eps skirt flat) -> (verts lo hi)

the mesh of a chunk of cells by cells, cell apart, its first place at
x0 z0: fine its heights and normals with a place more all round,
(land-normals), rim the heights of the grid fine is of, a place more
all round, coarse those of the level up, a cell twice as big,
or :nil for the top level, its own; extras the doubles of what else a
vertex has at each place of fine's grid, floors how high a skirt may
hang down to; faces each (x z wx wz near edges) a face it is cut along
within near of its middle across it, face_near the most of them, eps
behind it, edges :nil or the heights of what stands along it each side,
((across height) ...) out from its middle, to the left of its way and to
the right, the land behind it meeting them, a wall of the land closing
its step but
within side_reach of the face along it, its mouth, open, the heights
where it crosses a cell's side its corners' on each side, along the
cut between them;
skirt how far a skirt hangs; flat how far from its height, and the
level coarser's, a place may be left by the cells not cut being made of
fewer triangles, (mesh-reduce), 0 for none.
Its
vertices, and the least and most of its heights, fine and coarse
```

### land-normals

```code
(land-normals hs v cell) -> doubles

of a grid with a place more all round, each inner place's height and
its normal of the slope across it, a +land_up each, row by row
```

### land-slabs

```code
(land-slabs x0 z0 cell v line_xs line_zs line_txs line_tzs line_ks line_step line_spread line_inside reach_at start visit)

each sample of a closed line, line_xs line_zs, its ways line_txs
line_tzs and sharpness line_ks, line_step apart, whose slab, (reach_at
i) across, may reach a grid of v by v
places, the first at x0 z0, cell apart: (start i) -> ctx of it, then
(visit ctx i q a d ad dx dz) for each place q of the grid in its slab,
a along and d across to the left of it, ad how far across, dx dz how
far from it. A slab is so
long along as spread steps and as many more a metre across as it bends,
fanned
by how sharp it bends, the smoothed sharpness or the turn from the way
before to the way after, whichever is sharper, so the slabs of a tight
bend meet on its outside, and on its inside reaches no further past
its middle than inside, so none crosses the bend's own middle
```

### land-spread

```code
(land-spread vals w cell slope up)

a grid of w by w values, cell apart, those set its seeds and the rest
none, +land_no_hi, or with up +land_no_lo: each place given the lowest
of every seed's value and slope a metre the way from it, or with up the
highest less it, so nowhere is it steeper than slope, and the land of
two lines meets with no step. Each pass carries the seed that is best
for each place on to its neighbours, the way from it the true distance,
corners and all; down and back, twice, in VP. In place
```

### language-taken

```code
(language-taken) -> :nil | :t

has another process of this machine a model on the GPU: there is not the memory for two, and the whole machine would
stand still for want of it. Who has one is noted
```

### lay-all

```code
(lay-all nodes)

lay out the tree. A stack of the forms being laid out, it does not call
itself
```

### layer-tensors

```code
(layer-tensors num) -> ((key name ...) ...)

what a layer is made of, those that take the same numbers as the one matrix
```

### lead-at

```code
(lead-at at vel from speed [far]) -> doubles

where to send a shot from a place at what is somewhere, going so fast:
where it will be as the shot gets there, twice worked out, the second
from the first; as long in the air as (arc-to), straight or lobbed
```

### leapyear?

```code
(leapyear? year) -> :t | :nil
```

### lerp

```code
vertex kd is where the edge from vertex ka, in front of the near

plane, to vertex kb, behind it, crosses the plane. Few are cut,
so by a loop, sr_lerp, not each number in turn
```

### light-of

```code
(light-of eye at bright colour) -> light
```

### lighting

```code
(lighting col at)

very basic attenuation and diffuse
```

### lights-near

```code
(lights-near lights n) -> lights

the nearest n of them, none as many as short
```

### lights-vals

```code
(lights-vals lights) -> ((name val) ...)

eight lights as the inputs of lights.shader
```

### likely-all

```code
how likely each of so many words is, the first there are, after each of a few tokens
```

### limb-reach

```code
(limb-reach from to a b way) -> (joint end)

where the joint and the end of a limb from from are, its two bones a
and b long, as it reaches for to, bent toward way: the end at to, or as
near as they go
```

### limb-turn

```code
(limb-turn from to ahead) -> doubles

the turn of a limb's bone, its minus y from from to to, and its minus z
as near ahead as that lets it be
```

### line-fields

```code
(line-fields line n) -> :nil | (field ... rest)

the first n fields of a line, a space after each, and all that is after
them as it is, a file's name with any spaces it has. (split) lets go of
an empty part, so a name with two together came back with one. :nil if
there are not so many
```

### line-run

```code
(line-run line str lambda usec [num]) -> (str [why])

what a command line prints, given input to read and then its end: to its
end, and why not if it is left off: (line_wait) gave :stop, or it took too
long, or it has said more than most_out. :t of a pipe's (:read) is the tick
come, and is asked for first, as a symbol is a str
input of over some 30 KB is for a command that reads it all before it prints: nothing is read here till all is
written, and each stream waits for its reader every 32 blocks
```

### lines-matching

```code
(lines-matching text meta) -> (start end ...)

where each line of a text is that a pattern made for lines matches, a
(query) given lines. The text is searched as one, for what every match
holds if that is known, and only a line with that in it is looked at
```

### link-text

```code
(link-text line) -> line

each link of the line, [text](target) or ![text](target), is made
the words " <l:target> text </l> ", for (format-words) to make the
text a Link. One with no text, no target, or a space in its target
is left as it is written. A word is drawn with a space after it, so
where there is none in the text, before a link or after, it is said
```

### lisp-nodes

```code
(lisp-nodes [system]) -> nodes

the nodes known. With a system id, only those on that machine, and
with :t, only those on the same machine as this node, so those that
share its file system.
```

### lisp-systems

```code
(lisp-systems) -> systems

the system ids of the machines known, this one first. A node not yet
heard from has no system id, all zero.
```

### list?

```code
(list? form) -> :t | :nil
```

### list??

```code
(list?? form) -> :t | :nil
```

### lit-eye

```code
(lit-eye eye forward right up lens w h [parallel]) -> ((name val) ...)

what a frame is told of the eye: where it is and its ways, and how high what it sees is at a distance of
1, or, if its rays are all side by side, as it is
```

### lit-render

```code
(lit-render canvas) -> render

what draws them, its mesh the one square
```

### load-stream

```code
(load-stream path) -> :nil | stream
```

### lock-claim-rpc

```code
(lock-claim-rpc key [mode timeout_us]) -> :t | :nil
```

### lock-history-rpc

```code
(lock-history-rpc [timeout_us]) -> list | :nil
```

### lock-release-rpc

```code
(lock-release-rpc key [timeout_us]) -> :t | :nil
```

### lock-service

```code
(lock-service) -> netid | :nil
```

### log2

```code
(log2 num) -> num
```

### lognot

```code
(lognot num) -> num
```

### long-to-hex-str

```code
(long-to-hex-str num) -> str
```

### loops

```code
(loops obj [kids]) -> ((holder key) ...)

each place under obj that holds obj or something between it and
obj: the holder, an environment or a list, and the key or the index
it is at. What is under a thing is its properties, if it is an
environment, its elements, if it is a list, and what kids gives of it,
(kids thing) -> things, the children of a view say. A function is not
looked in, nor what was looked in already by another way down
```

### lz4-compress

```code
(lz4-compress in_stream out_stream [window_size])

window_size is the most of a block, it is made one of the four a
frame can say, the least that holds it
```

### lz4-decompress

```code
(lz4-decompress in_stream out_stream [window_size]) -> :t | :nil

:nil if it is not a frame of version 01, or a block is more than the
frame said a block could be, what was got by then is written. The
sum of a block and of the content, the content's size and a
dictionary's id are passed over, not looked at, so what comes after
the frame is next in in_stream
```

### machine

```code
(machine ways start keeps asks on) -> :nil | (edge starts states)

starts and each state's rows are of a (target hit) for each kind
every state from a start element on. ways finds the tests from one, on
is how far past a test that passes is, keeps and asks what an assert
asks of the character passed and the next. A state is what is so at the
edge of the text, :t a hit, then its rows; edge and starts the state to
begin in, at an edge or by the character passed
```

### machine-joined

```code
(machine-joined machine order) -> machine
```

### machine-rows

```code
(machine-rows machine) -> num
```

### macro-func?

```code
(macro-func? form) -> :t | :nil
```

### macro?

```code
(macro? form) -> :t | :nil
```

### mail-ask

```code
(mail-ask service request [timeout_us]) -> :nil | answer

a request of a service, and what it answers, :nil if service is :nil or
it says nothing in the time, a second if not said. Every service's
request starts with the mailbox its answer goes to, (netid reply_id),
and that is put in here, a new one each time: an answer that comes late
is to a mailbox nobody reads. One that has more than one wait to make,
or something to call back if none comes, sends its own
```

### mail-await

```code
(mail-await lookup [path mode wait]) -> :nil | net_id

(lookup) -> :nil | net_id
a service, as lookup finds it, waited for: it may not have said its name
yet, in the first moments of a session or just started. With a path,
one is started on this node, (open-child) in that mode, if lookup has
none at first. For wait us at most, as long as it takes if not given
```

### mail-entries

```code
(mail-entries name) -> ((mbox system info) ...)

all that are said as name, (mail-declare), wherever they are: the
mailbox, the id of its machine in hex, "" for one said to this node
alone, and what it says of itself, as it was said, commas and all
```

### mail-first

```code
(mail-first name) -> :nil | net_id

the mailbox of the first said as name, (mail-declare), wherever it is
```

### mail-here

```code
(mail-here name) -> :nil | net_id

one said as name, (mail-declare), on this node, whose task is still
there: one said by another node, or a task gone that had not let go
of its entry, is not had. Each desktop is a node, so this is the one of this desktop,
the guard of a service or an app there is to be one of
```

### mail-lowest

```code
(mail-lowest name) -> :nil | net_id

the lowest mailbox said as name. A service that is to be one may be
started twice at once, by two that each found none: every task that
sees both picks the same this way, the one that stays, (mail-single)
```

### mail-read-timeout

```code
(mail-read-timeout mbox [timeout_us]) -> msg | :nil
```

### mail-service

```code
(mail-service name) -> :nil | net_id

the service said as name to use: the one on this node, the desktop's,
if it is still there, else one on another node. A task on a node with
no desktop has any one on the machine. One on this node that is not
here is dead; one on another can not be asked, (mail-validate) knows
only the mailboxes of the node it is asked on
```

### mail-single

```code
(mail-single name mbox) -> :nil | net_id

:nil if the service said as name with this mailbox is the one, else
the one it is to give way to, the lowest. The names come to each node
by its pings, so a service checks each time it wakes; one that has to
give way stops saying its name, sends on what still comes to it, and
goes. Only for a service a task may use any one of: two networks on
one machine each have a Net service of their own
```

### mail-waiting?

```code
(mail-waiting? mbox) -> :t | :nil

mail is waiting in a mailbox now. A task that is sent more than it
need do, each seek of a drag, each search as it is typed, does only the
last: what it is asked is kept, and done once none is waiting
```

### mainland-root

```code
(mainland-root up i) -> num

the island place i is of, the place its links up end at, each link it
passes made to skip the next on the way, so the next look is shorter
```

### map-back

```code
(map-back canvas size)

a dark back, its edge feathered into the frame behind it, not cut:
+map_feather rounded squares, each a pixel inside the one before, and as
faint, so it darkens from none at its edge to all of it inside the margin
```

### map-canvas

```code
(map-canvas px) -> canvas

a canvas to go over the picture, px each way, clear, its edges smooth
```

### mark-alone

```code
(mark-alone kids)

the definitions among the kids that stand alone: neither the form before
nor the one after is a definition too, with no blank line between. The
comments between them are looked past
```

### mat3x2

```code
(mat3x2 [a b tx c d ty]) -> matrix
```

### mat3x2-box

```code
(mat3x2-box box m) -> (x y x1 y1)

the box round a box that a matrix has moved. Each side is the least
or the most of what each of its two parts can come to
```

### mat3x2-invert

```code
(mat3x2-invert m) -> matrix

the matrix that undoes it. One that flattens everything to a line
has none, and that of no change is given
```

### mat3x2-point

```code
(mat3x2-point m x y) -> (x y)
```

### mat3x2-rot

```code
(mat3x2-rot angle [cx cy]) -> matrix

by an angle in radians, the way from the x axis to the y axis, about
a point, default the origin
```

### mat3x2-scale

```code
(mat3x2-scale sx [sy cx cy]) -> matrix

about a point, default the origin
```

### mat3x2-skew

```code
(mat3x2-skew ax [ay]) -> matrix

by angles in radians, x leaning along y by ax and y along x by ay,
default 0, as svg's skewX and skewY: x' = x + tan(ax)*y
```

### mat3x2-translate

```code
(mat3x2-translate tx ty) -> matrix
```

### mat3x4-place

```code
(mat3x4-place x y z rx ry rz sx sy px py) -> matrix

where a flat thing is: scaled and turned about its pivot, px py, about
x then y then z in radians, and its pivot put at x y z
```

### mat4x4-axes

```code
(mat4x4-axes x y z at) -> matrix

the matrix of a thing whose own x, y and z are these ways of the world,
each as long as the thing is big that way, at a place: its columns
```

### match?

```code
(match? text regexp) -> :t | :nil
```

### matches

```code
(matches text regexp) -> matches
```

### matches-lines

```code
(matches-lines lines regexp) -> (matches ...)

the matches of each line, as matches gives them, every line in one call
```

### material-names

```code
(material-names) -> (name ...)
```

### material-row

```code
(material-row name) -> (name kind one two grain mirrors rough within slow)
```

### matrix-at

```code
(matrix-at key [str]) -> ((param num) ...)

where a matrix is, by the names a kernel has for it
```

### max-length

```code
(max-length list) -> max
```

### maze-dug

```code
(maze-dug adds been rnd) -> (opened rnd)

a maze of the cells not been in, been a 0 for each, or a 1, and all are
after: dug from the first of them on, straight on as likely as not if it
can be, till there is no way on, then from the last cell that has one,
and from the next cell not come to so. A 1 for each way out of a cell
that is open, both ways, and the next number of the seed
```

### maze-grown

```code
(maze-grown adds been live branch rnd) -> (opened rnd)

a maze grown round some cells, that are been in by this: from any of
them a branch no longer than so many cells, straight on as likely as not
if it can be, and then from any of those there are. As (maze-dug) gives
it, but what is between the first cells is not said
```

### md-anchor

```code
(md-anchor text) -> name

the name a heading is found by, as the place of a link, file.md#name.
The text of the heading in lower case, each space a -, and all but
letters, digits, - and _ left out, with where a link in it goes to.
"A heading with [a link](x.md) in it!" is a-heading-with-a-link-in-it
```

### md-fonts

```code
the fonts of an Md, this, made on to a view, itself or a Flow in it, at a

size by its zoom, and its symbols at one of their own
```

### md-link-file

```code
(md-link-file file target) -> path

the file a link of a document is to. It is from the folder the
document is in, unless it starts at the root with a /. Each .. is a
folder up, each . is no move, and what is after a # is a place in
the file, not part of its name
```

### md-scale

```code
(md-scale size zoom) -> size
```

### mdct-i0

```code
(mdct-i0 x) -> double

the Bessel function I0, its series, the terms till they are nothing
```

### mdct-imdct

```code
(mdct-imdct dct4 tables lines n) -> doubles

the 2n samples of the IMDCT of n lines: their DCT-IV y, by 2/N, 1/n,
as y from n/2, then -y backwards, then -y to n/2
```

### mdct-kbd

```code
(mdct-kbd n alpha) -> doubles

the rising half, n, of the Kaiser-Bessel derived window of 2n
```

### mdct-pi

```code
(mdct-pi) -> double
```

### mdct-sine

```code
(mdct-sine n) -> doubles

the rising half, n, of the sine window of 2n
```

### mdct-tables

```code
(mdct-tables n) -> (tw rev)

what media_dct4 takes for a DCT-IV of n: the twiddles before,
e^(-i pi (4j+1)/4n), after, e^(-i pi k/n), of the FFT of m, n/2,
e^(-2 pi i k/m), each cos and sin, and the bit reversal of m
```

### med-arp-at

```code
(med-arp-at inst i) -> num

the waveform table's at i, the end of an arpeggio past it
```

### med-cells

```code
(med-cells data at tracks rows chans mmd mmdc transpose) -> nums

the cells of a block, of so many tracks, as the song's channels, the
tracks it has not empty
```

### med-channel

```code
(med-channel pan vol index) -> channel
```

### med-event

```code
(med-event player chan cell)

a channel's cell read, its note, instrument and command, as libxmp's
read_event_med
```

### med-extras

```code
(med-extras player chan inst)

a tick of a note's hold and decay, and of a synth sound
```

### med-frames

```code
(med-frames player) -> frames

how long a tick is, as libxmp works it out in doubles: the rate, times
the song's time factor and 250, over the bpm and 1000
```

### med-fx

```code
(med-fx player chan fx param note ins)

what an effect does at once, and sets going for its ticks
```

### med-hold-decay

```code
(med-hold-decay chan hold decay)
```

### med-instrument

```code
(med-instrument data at hdr exp ver samples bare) -> instrument

the instrument at, of the song's sample header hdr, (rep replen svol
strans), and of its expansion's, (hold decay finetune pitch flags
long_rep long_replen) or :nil each, its samples pushed on samples
```

### med-lfo

```code
(med-lfo lfo) -> num

an lfo now, as libxmp's: FastTracker's waves
of a tremolo, (ft2-wave), times its depth, 0 if it does not move
```

### med-loop

```code
(med-loop player chan param)

a pattern's loop: 0 where it starts, else so many times back to it
```

### med-map

```code
(med-map xpo_of) -> map

the 121 keys each of the first sub, moved (xpo_of key)
```

### med-next-cell

```code
(med-next-cell player chan_at) -> :nil | (note ins vol cmd param)

the channel's cell of the next row of the pattern, if it has one
```

### med-period

```code
(med-period note fin adj) -> period

the Amiga's period of a note, as an instrument of octaves has it twice
```

### med-play

```code
(med-play player chan)

a tick of a channel, libxmp's play_channel: a delayed note, the hold,
a retrig, the slides, and its volume, pitch and pan heard
```

### med-read

```code
(med-read data [bare]) -> :nil | song

the song of a MED module's bytes, :nil if they are not one; bare, its
samples' bytes not had, for what only shows it
```

### med-row

```code
(med-row player)

the first tick of a row: each channel's cell, or held back by a note
delay to a later tick of it. For a length only, the cells of the
commands that move the song on
```

### med-sample

```code
(med-sample data at n loop_start loop_len looped pingpong bare kind) -> sample

a sample of so many frames, its loop as libxmp makes it good: past
the end cut back, none if it starts past where it ends
```

### med-sub

```code
(med-sub song ins key) -> :nil | (sample transpose volume finetune)

the sub an instrument plays for a key, its first if no key
```

### med-synth

```code
(med-synth player chan inst)

a tick of a synth sound's tables, its volume's and its waveform's:
each a list of commands and values played at its speed, after
libxmp's med_extras
```

### med-synth-arp

```code
(med-synth-arp chan inst) -> semitones

the note a synth sound's arpeggio moves it this tick
```

### med-table-next

```code
(med-table-next chan key table) -> num

the next of a synth sound's table, its volumes' or its waveforms', where
the channel is in it under key, its end past it
```

### med-tempo

```code
(med-tempo tempo bpm_on med_8ch) -> bpm

a tempo as libxmp has it: of an 8 channel song 1 to 10 by a table,
and 1 to 10 when not in BPM mode the Soundtracker's speeds
```

### med-tick

```code
(med-tick player)

one tick of a MED song, as libxmp plays one: a row's cells read at its
first tick, every channel played, and on to the next row at the end
of its last. For a length only, no channel is played
```

### med-toneporta

```code
(med-toneporta player chan note)

a note, if there is one, to slide to, and which way
```

### med-valid

```code
(med-valid song ins) -> :nil | instrument

an instrument that has something to play
```

### med-version

```code
(med-version mmd mmdc med_8ch exp_size song_name) -> version

the tracker a song is likely of, as libxmp guesses it, exp_size -1 if
it has no expansion data
```

### med-vslide

```code
(med-vslide chan param)

a volume slide, its last if 0: up if it has one, else down
```

### med-vt

```code
(med-vt chan vtbl) -> num
```

### med-wt

```code
(med-wt chan wtbl) -> num
```

### med-xlat

```code
(med-xlat note cmd param song) -> (fx param)

a MED command as libxmp has it, mmd_xlat_fx
```

### media-cmul

```code
the complex a times w: its re to re, its im to ar, ai and work trashed
```

### media-fft

```code
the FFT, in place, of the n complexes at x, tw its twiddles, e^(-2 pi

i k/n) as cos and sin, n/2 of them: stages of 2, 4 ... n, a twiddle
every so many of the table, len the length of a stage, half half of it
in bytes, step the step through the table in bytes. Trashes :r1 :r2
:r6 :r10-:r14, :d0-:d9
```

### member-box

```code
(member-box s from to wide deep up kind attrs)

a box section from to to, so wide across and deep up, its ends capped,
into the solid s
```

### member-round

```code
(member-round pts kind) -> ((d drop kind from to) ...)

a section of points (d drop), counter clockwise across and up, each
its kind and how far round it its edge goes from and to
```

### member-spine

```code
(member-spine from to up) -> spine

the path of a member, its two ends, way along from to to, up made
square to it, across along across up
```

### member-tube

```code
(member-tube s from to radius sides up kind attrs)

a tube from to to, of a section of so many sides round, its ends
capped, into the solid s
```

### mesh-ball

```code
(mesh-ball mesh) -> (centre radius)

a ball that the mesh is inside, the middle of its box and how far
the furthest vertex is from there
```

### mesh-corners

```code
(mesh-corners mesh) -> floats

a mesh as the shaders want it. A face is lit flat, so a vertex that
faces share is a vertex of its own for each of them, where it is and
then the normal of that face, 7 numbers. The triangles are then just
the vertices in the order they come. A floats, as every mesh tool
takes it; its bytes for a message are (shader-verts-str) of it, made
where it is sent.
```

### mesh-corners-smooth

```code
(mesh-corners-smooth mesh) -> floats

a mesh as the shaders want it, lit smooth. The normal at a vertex is
that of all the faces that share it, taken together, so a face shades
from corner to corner and a ball of faces is round
```

### mesh-edges

```code
(mesh-edges verts stride) -> (open doubled)

how many of a mesh's edges have no triangle the other way, open, and
how many have more than one the same way, doubled: a closed solid none
of either. A triangle of no area is not counted
```

### mesh-fights

```code
(mesh-fights verts stride kind) -> num

how many pairs of triangles of two kinds, the double at kind of a
vertex, face one way in one plane, to +mesh_fight, the middle of one
on the other: which of them is seen is by the rounding of their
depths, so the two flicker through each other
```

### mesh-flat?

```code
(mesh-flat? verts t stride) -> :t | :nil

is triangle t of no area, to +mesh_flat
```

### mesh-folds

```code
(mesh-folds verts stride turn) -> ((t u) ...)

the pairs of triangles of a surface meeting on an edge over a crest,
each going down from it, their ways out more than turn apart, the cos
of the angle: a knife edge a grid's places miss the top of, a saw's
tooth seen against the sky. Not a wall, +mesh_wall steep or more
```

### mesh-grid

```code
(mesh-grid corners) -> (starts order place dims)

the triangles of a mesh's corners in a grid of cells, each in the cell
its middle is in: a cell twice as big as the furthest a triangle
reaches from its middle, or as big as it must be for no more than
+morph_cells each way. order the triangles cell by cell, starts each
cell's first of them and one more, place the grid's corner, a cell's
size and that reach, dims how many cells each way, x first
```

### mesh-hairs

```code
(mesh-hairs verts stride near) -> (pairs slivers)

how many pairs of a mesh's vertices are within near and not the same
place, to +mesh_near, each pair once, and how many triangles are of
less than near squared in area, none too: no tool may make either
```

### mesh-hand-back

```code
(mesh-hand-back [port]) -> :t

said by a desktop as it goes: the session that gave it the port is to
take it back. Nothing is waiting if none gave it, and nothing is said
to the others, the port is not this one's to give if it has it not.
port is where it is said, +mesh_take_port if not given
```

### mesh-islands

```code
(mesh-islands corners [stride]) -> (floats ...)

a mesh's corners, (field-corners), as its islands, each the triangles
that share corners: one that touches the rest at no corner is an
island of its own. A corner is the one place by its bits, as the march
makes one two triangles share; stride the floats of a corner, its
place the first three, 7 if not said. The corners as they were, the
one island, if they are all the one
```

### mesh-mainland

```code
(mesh-mainland corners [stride]) -> floats

a mesh's corners with only its biggest island kept, (mesh-islands),
sorted by size: every other is dropped, whatever its size
```

### mesh-misturned

```code
(mesh-misturned verts stride) -> num

how many triangles go round against the normal of their first corner,
more than +mesh_lean past a right angle, seen from the side it points
to: one drawn culled would be seen only from behind. A triangle of no
area is not counted
```

### mesh-morph

```code
(mesh-morph fine coarse [stride normal_at]) -> floats

a mesh's corners, seven floats each, x y z w and the normal, each
followed by the nearest place to it of the surface of coarse's, a
coarser mesh of the same thing, and the normal there, thirteen; coarse
:nil, the coarsest, each its own place and normal again. Corners of
an app's own layout, stride floats each, its place the first three
and its normal the three at normal_at, are followed so too, six more
each, whatever else a corner carries left as it is: a car's, x y z,
its normal and its part, is 7 and 3
```

### mesh-of

```code
(mesh-of id) -> :nil | (verts tris packed)

a mesh by its number: its vertices, a floats,
the triangles of them taken three at a time, how many vertices there
are till they are wanted, (mesh-tris), and its bytes if they have
been made. One the app has not told of is asked of its :mesh_fn
```

### mesh-open-inside

```code
(mesh-open-inside verts stride x0 z0 x1 z1 [hole]) -> num

how many of a surface's edges have no triangle the other way and an end
inside its border, x0 to x1 and z0 to z1 more than +mesh_near in: a
surface's own edges, a chunk of land's say, all on its border, and the
rest closed; but an edge (hole a b), a and b its ends' places, is of a
hole the surface has
```

### mesh-overshoot

```code
(mesh-overshoot verts stride x0 z0 cell tol) -> ((p by) ...)

the vertices of a surface made of a grid, its places cell apart from x0
z0, that are not on a place of it and stand above the highest corner of
their cell, or below the lowest, by more than tol: a point of a cut or a
fan between the grid's places is of the land between them, never a horn
out of it, each place once. The corners those of the mesh, its highest
at each place, so a skirt under it is not one
```

### mesh-place

```code
(mesh-place verts i stride) -> str

the place of vertex i, known to +mesh_near
```

### mesh-reduce

```code
(mesh-reduce verts tris locked tol plan held) -> tris

a surface's triangles fewer, a surface of one value at each place of a
plane, a height field: verts its vertices, each a doubles; tris each
(a b c) of them, going round the one way seen from over the plane; plan
the two of a vertex's doubles that are its place in the plane, (0 2) a
land's x and z; held the others that must stay within tol, its height
and any other; locked each vertex's :t if it is to stay. A vertex not
locked is taken out where the hole it leaves, filled by its ears seen
from over the plane, is within tol of each held value of every place
taken out under it, as first made, so no taking out adds to another's
error. Two sweeps, each vertex in turn
```

### mesh-singles

```code
(mesh-singles v) -> floats

what a mesh holds, its vertices and normals, singles, as the shaders
take them: worked out as doubles, made floats the once as it is made
```

### mesh-slope

```code
(mesh-slope verts t stride) -> double | :nil

how steep triangle t is, its rise over its run, :nil if of no area
```

### mesh-solids

```code
(mesh-solids verts stride) -> (doubles ...)

the closed solids of a mesh, triangles of stride numbers a corner, its
x y z first: each the corners of its triangles, 3 numbers each.
Triangles that have a corner in one place are of one solid
```

### mesh-steep

```code
(mesh-steep verts stride slope) -> (t ...)

the triangles of a surface steeper than slope but not a wall, not
+mesh_wall steep or more: a land's spike or horn, where nothing of it
may be steeper than its slopes, its walls and skirts upright
```

### mesh-tris

```code
(mesh-tris m) -> nums

the triangles of a mesh, its vertices three at a time, made when first
wanted: only a frame drawn in this task wants them, a child has its own
```

### mesh-turn

```code
(mesh-turn verts t stride) -> doubles

the cross of two edges of triangle t, its way out and twice its area
```

### min-length

```code
(min-length list) -> min
```

### missile-verts

```code
(missile-verts [sides]) -> floats

a missile, six sided or as many as asked, a unit round, its nose's
point at 0, the body from +missile_body to +missile_tail and the tail
narrowed to +missile_end at minus 1, closed; each face flat, a corner
where it is, 1 and its normal, three to a triangle, counter clockwise
from outside
```

### mixed

```code
the streams of each token made one, put at to, a token's so far apart
```

### mkv-any-codec

```code
(mkv-any-codec reel [scale]) -> :nil | codec

of a reel read as it is played, (mkv-reel), the codec that finds each
frame's Cluster as it is wanted, else this file's
```

### mkv-any-frame

```code
(mkv-any-frame codec n) -> :nil | canvas
```

### mkv-asc

```code
(mkv-asc name rate channels) -> str

an AudioSpecificConfig of AAC-LC of a rate and channels, or if the
name ends /SBR, of +aac_type_sbr, on a core of half the rate
```

### mkv-before?

```code
(mkv-before? a b) -> :nil | :t

is one place of a reel read as it is played before another, each
(cluster index), a Cluster by where it is in the file
```

### mkv-block

```code
(mkv-block str at end start tracks key)

a block: its track, its time from the cluster's start, its keys, and
its frames into its track's tables, each frame of a laced block where
it is in the file, str of the block from start
```

### mkv-children

```code
(mkv-children str at end) -> ((id body end) ...)

the elements from at to end of a str
```

### mkv-cluster

```code
(mkv-cluster stream at end tracks) -> at

a Cluster's time and its blocks, read a window of a MB at a time, an
element longer than that read whole: a Cluster of no size, of a
recording, ends where the next element of the top is, and that may be
the file's end. Its end
```

### mkv-cluster-at

```code
(mkv-cluster-at reel at) -> :nil | (end tracks)

the frames of the Cluster at at, each track's as a reel's tracks have
them, and where it ends: read the once and kept, the last few, as a
film is played through them. :nil if there is no Cluster there
```

### mkv-codec

```code
(mkv-codec reel [scale]) -> :nil | codec

the host's decoder of the pictures of a reel read as it is played, on
a canvas of its own, as an mp4's is, lib/media/mp4.inc: :fed is the
place of the packet it is to be given next, (cluster index)
```

### mkv-cues

```code
(mkv-cues str at end number seg) -> ((time at) ...)

the Cues of a track: each key's time, and where in the file the Cluster
it is in begins, seg the start of the Segment's data, in time order
```

### mkv-element

```code
(mkv-element str body stop start tracks id)

an element of a Cluster, of a str from start: its time, or a block
```

### mkv-feed

```code
packets given the host till the picture shown nth is out: from the key

before it, or on from where it was given to if that is no further back
than the key and the film goes on. Each is had by its Cluster, read as
it is come to, (mkv-cluster-at)
```

### mkv-frame

```code
(mkv-frame codec n) -> :nil | canvas

the picture shown nth on the canvas, as it is if it is there already
```

### mkv-frame-time

```code
(mkv-frame-time reel n) -> seconds

when frame n is shown, of a reel read as it is played, by its number:
its ms made a fixed, a film of more than 2^31 us is 36 minutes
```

### mkv-head

```code
(mkv-head stream at) -> :nil | (id size data_at)

the element at at of a stream: its id, its size, -1 not known, and
where what it holds begins
```

### mkv-laced

```code
(mkv-laced str at end lacing) -> ((at size) ...)

the frames of a block from at, its lacing: none, Xiph's, fixed, or
EBML's, each where it begins and how long
```

### mkv-locate

```code
(mkv-locate reel which n) -> :nil | (chain index place)

frame n of track which, as it is shown: the Clusters from the one of
the key before it to the one it is in, (at end tracks) each, which of
them it is in, and where it is in that one's frames. From the Cues: its
time is its number by the length of a frame
```

### mkv-number

```code
(mkv-number track shown) -> n

the frame of a track shown at a time, of a film of frames of one length
```

### mkv-reel

```code
(mkv-reel stream [few]) -> :nil | reel

the reel of the first video track of a Matroska file, every track in
:tracks: its EBML header, then its Segment's Info, Tracks and
Clusters, the rest stepped over. With few, of one that is not read
as it is played, the first Cluster and no more, enough to show its
start, the reel :partial.

Every Cluster read is the whole of a big film, and so a film whose
Cues say where its keys are, and whose frames are each of one length,
those of its sound too, its Duration said, is read as it is played: the first Cluster now, the
reel :lazy, and a frame's Cluster found by its time when it is wanted,
(mkv-locate). Of any other every Cluster is read now
```

### mkv-seeks

```code
(mkv-seeks str at end) -> ((id at) ...)

the SeekHead: of each element of the top it names, where it is from the
start of the Segment's data
```

### mkv-track

```code
(mkv-track str at end) -> track

a TrackEntry: its number, kind as an mp4's, its codec named as an mp4
names it, its setup, size or sound
```

### mkv-track-packet

```code
(mkv-track-packet reel track n) -> :nil | str

packet n of a track of a reel read as it is played, by its time, as a
sound is had: :nil if there is none
```

### mkv-vint

```code
(mkv-vint str at) -> (value bytes marked)

a number of 1 to 8 bytes at at, its first byte's leading 0s one less
than its bytes: its value without the length bit, how long it is, and
its value with it, as an id is. All ones is a size not known, -1
```

### mod-bytes

```code
(mod-bytes data at n) -> str

so many bytes of a file, fewer or none past its end
```

### mod-cells

```code
(mod-cells rows channels [volume]) -> nums

the cells of a pattern of nothing: no note, sample or effect, and a
volume of none, +no_volume, or the one a tracker has for none
```

### mod-channels

```code
(mod-channels tag) -> :nil | num

how many channels the tag at 1080 says, :nil if it is not one
```

### mod-cstr

```code
(mod-cstr data at n) -> str

the bytes of a text of n at most, to its first byte of 0, or the
file's end
```

### mod-frames

```code
(mod-frames data at n unit) -> num

how many of a sample's n frames, of unit bytes each, the file has from
at: one cut short by the file's end is as long as what is there
```

### mod-nearest

```code
(mod-nearest period) -> num

the note nearest a period, 0 to 35, of finetune 0
```

### mod-note

```code
(mod-note period) -> num

the note of a period, 13 C-1 to 48 B-3, the nearest, 0 none
```

### mod-pans

```code
(mod-pans channels left right) -> (pan ...)

the Amiga's places of its channels: left right right left, and round
```

### mod-pattern

```code
(mod-pattern data at channels) -> nums

the cells of a pattern, a row of channels after another
```

### mod-read

```code
(mod-read data [bare]) -> :nil | song

the song of a module's bytes, :nil if they are not one; bare, its
samples' bytes not had, for what only shows it
```

### mod-sample

```code
(mod-sample data at) -> sample

the 30 bytes of a sample's header: its name, how long, its finetune,
-8 to 7, its volume, 0 to 64, and its loop, in samples, a loop of 2 or
less none
```

### mod-speed

```code
(mod-speed n) -> speed

a song's first speed as its header has it, 6 if it has none
```

### mod-tagged

```code
(mod-tagged data) -> :nil | channels

how many channels the tag of a module's bytes says, :nil if they have
none, as a Soundtracker's of 15 samples has not
```

### mod-tempo

```code
(mod-tempo n) -> tempo

a song's first tempo as its header has it, 125 if it has none that is one
```

### mod-text

```code
(mod-text data at n) -> str

a name, to its first byte of 0, what is not to be shown a space
```

### mod-widen

```code
(mod-widen data at n kind bare) -> str

so many frames of a sample's bytes at at made the mixer's, of that kind,
(media-widen), which reads as many as it is told: none of them if bare
```

### mod-widen-kind

```code
(mod-widen-kind wide signed) -> kind

the kind of a sample's bytes, (media-widen): 8 or 16 bits, signed or not
```

### model-ask

```code
(model-ask request) -> :nil | answer

a request, the service started if there is none
```

### model-drop

```code
(model-drop id) -> :nil | why

a session gone for good
```

### model-folder

```code
(model-folder url) -> :nil | :t

is it no address of a server but a folder with a model in it, that this machine runs itself
```

### model-home

```code
(model-home) -> path

the home of the user of this system, as usr/env.inc has it, with no desktop nor its *env*
```

### model-host

```code
(model-host url) -> str
```

### model-key-goes?

```code
(model-key-goes? url) -> :nil | :t

may a key be sent there: on this machine, or where nobody on the way can read it
```

### model-local?

```code
(model-local? url) -> :nil | :t

is a server on this machine, so that nothing of a talk leaves it
```

### model-named

```code
(model-named path) -> str

what a model in a folder is called: the last of its path that says so, where models fetched from the web are kept
by a name of their own, models--who--name/snapshots/hash
```

### model-secrets

```code
(model-secrets) -> (str ...)

the keys there are, of a server and of the mesh, each as a line of a file has it
```

### model-service

```code
(model-service) -> :nil | net_id
```

### model-sessions

```code
(model-sessions) -> ((id title when) ...)
```

### model-settings

```code
(model-settings) -> (url model key drafter)

the model "" is the first the server has, the key "" none, and the drafter "" the one beside the model if there is one
```

### model-settings-keep

```code
(model-settings-keep url model key drafter)

for the eyes of its owner alone, as the keys of the mesh are
```

### model-talk

```code
(model-talk id) -> :nil | (message ...)

all that was said in a session, as lib/agent/chat.inc has a talk, :nil if there is none
```

### model-tell

```code
(model-tell request)

a request that has no answer, if there is a service
```

### model-turn

```code
(model-turn request lambda) -> answer

an "ask" or an "outputs", and all that is said to it, told as it comes, (model_told kind text), as (chat-ask) has
it, :stop to leave off. The answer is a pmap: :id of the session, :calls ((id name given) ...), :timings, and :why
if it did not end of its own accord
```

### model-wrong

```code
(model-wrong str) -> :nil | str

why a model can not be run by these, from the text of its config.json
```

### module-cell-text

```code
(module-cell-text song cell) -> str

a cell of a song's pattern, (note sample volume effect number), as its
tracker shows it: an S3M's volume and its effects by letter, A 1; an
XM's volume column, a volume or an effect of a sign and a digit, and
its effects by number then letter, G 16; an IT's volume column, a
volume or an effect of a letter and a digit, and its effects by
letter; a MOD's and an AHX's effects by number, and a MED's by two
```

### module-cell-width

```code
(module-cell-width song) -> num

how many letters a cell of a song is shown in, (module-cell-text), and
the space after it
```

### module-hex-digit

```code
(module-hex-digit n) -> str

the low 4 bits of a number, as a tracker shows them
```

### module-note-text

```code
(module-note-text note) -> str

a cell's note as a tracker shows it, three letters
```

### module-read

```code
(module-read data [bare]) -> :nil | song

bare, its samples' bytes not had, for what only shows it
```

### module-tagged?

```code
(module-tagged? data) -> :t | :nil

bytes that begin as a module of a tracker that tags its own: an S3M,
an XM, an IT, a MED, an AHX or a HivelyTracker's
```

### month-of-the-year

```code
(month-of-the-year month) -> str
```

### morph-align

```code
(morph-align a b) -> path

b, a closed line of as many points as a, turned to start where it lies
closest to a, looked for by a few of its points at a few starts. b
twice over has each turn of it as a slice, and how far a turn is from
a is a sum over arrays
```

### morph-area

```code
(morph-area p) -> fixed

the area inside a closed line, by the way it goes round, one way
round less than 0, the other more. Each point's x a sixteenth, times
the next's y, less the next's x a sixteenth times its y, summed
```

### morph-at

```code
(morph-at morph u) -> outline

the outline at that part of the way, 0.0 the one, 1.0 the other. It
can go past either, for an ease that does
```

### morph-centre

```code
(morph-centre p) -> (x y)

the mean of its points, near enough the middle of a line: each point
over how many there are, summed
```

### morph-length

```code
(morph-length p closed) -> fixed

how long a line is, with the way back to its start if it is closed
```

### morph-marks

```code
(morph-marks outline) -> ((closed path x y sign) ...)

each line, its centre as far across and down the box of all of them,
and which way round it goes, so a hole looks for a hole
```

### morph-mask

```code
(morph-mask n stride) -> path

for a line of n points, 1.0 at each stride'th point's x and y, 0.0 at
the rest. Made once for each n
```

### morph-pair

```code
(morph-pair from to) -> ((mark_a | :nil mark_b | :nil) ...)

the lines of the two paired, the nearest first as a line of the one
takes its pick of the lines of the other. Those left over have none
```

### morph-point

```code
(morph-point mark marks) -> (x y)

where a line with no partner grows from: the centre of the nearest of
the lines on the other side, or if there are none its own
```

### morph-point-path

```code
(morph-point-path (x y) count) -> path

a line of count points, all the one point
```

### morph-resample

```code
(morph-resample p closed count) -> path

count points, evenly along the line. A closed line's come back round
to one step short of the first, an open line's end on its last
```

### morph-reverse

```code
(morph-reverse p) -> path

the line going the other way round
```

### morph-steps

```code
(morph-steps p closed) -> fixeds

how long each part of a line is, from each point to the next, with the
way back to its start if it is closed: x y of p, the lengths at x. The
differences, their squares and the squares' sums over all of it at
once, then a root for each part
```

### morph-trim

```code
(morph-trim p closed u) -> path

the first part of a line, as far along it as u says, as an open line.
A closed line goes on round to its start
```

### motion-mix

```code
(motion-mix a b u) -> colour

a part of the way from one 32 bit colour to another, each of its
channels. A colour of none is that colour but seen through, so the
fade to or from it does not go by black
```

### motion-set

```code
(motion-set figure key val) -> figure

an attribute set, and what is kept of what it was made from let go. A
colour has no part in the shape but for being there or not
```

### mouse-place

```code
the place in the text the mouse is at. The text that is shown is that of

the last layout. If the text was set since, (:set_text), to one that is
shorter, a place past its end is its end
```

### mouse-send

```code
the mouse, where it is, to the view it is for
```

### move-add-to

```code
(move-add-to v dv k)

v made more by k of dv, in place
```

### mp3-alias

```code
the butterflies between each two subbands of long blocks, of a mixed

one the first two alone, of short none, native, lib/media/lisp.vp
media_mp3_alias
```

### mp3-band

```code
a band's lines requantised, |x|^4/3 by 2^(e/4), signed, native,

lib/media/lisp.vp media_dequant
```

### mp3-before

```code
(mp3-before size) -> frames

how many frames of a size are decoded first, before one, for the
reservoir to hold the 511 bytes a frame may begin back
```

### mp3-codec

```code
(mp3-codec reel [scale]) -> codec

what shows a frame: its samples, the left above the right, on a
canvas of its own, by a decoder of its own; a scale is not taken
```

### mp3-decoder

```code
(mp3-decoder) -> decoder

what goes from frame to frame: the reservoir of main data, of each
channel its scale factors, the halves of its IMDCT, and its v and the
head of that ring, and the books made native tables, made the once by
(mp3-tables)
```

### mp3-frame

```code
(mp3-frame decoder frame) -> (left right)

a frame's samples, its main data from the reservoir and itself, each
granule's channels read, the pair's middle and side made left and
right, each to samples; nothing heard of a frame whose main data
begins before what the reservoir has
```

### mp3-frames

```code
(mp3-frames str) -> ((at size) ...)

the frames of the bytes of a file, after an ID3v2 tag if it has one,
each found where the one before ends, or the next header after
```

### mp3-granule

```code
(mp3-granule reader lsf sri) -> granule

of a channel of a granule, its side information: the bits of its scale
factors and lines, the big values, the gain, the scale factors' code,
the block type, mixed or not, the tables of its regions and the pairs
of each, the gains of short windows, and the flags after
big values of no more than the 288 pairs of the 576 lines: a frame that
says more is wrong, and the native would write past them
```

### mp3-guess

```code
where frame n should begin: by the table of a first frame of Xing,

between two of its hundredths, else of a varying bit rate by the
bytes a frame of them all, else by the bit rate of the first
```

### mp3-header

```code
(mp3-header str at) -> :nil | header

the 4 bytes at at, if they are a header of layer III: MPEG-1, 2 or 2.5,
the rate and its index of the band tables, the mode and its extension,
the channels, granules and samples, and the bytes of the frame
```

### mp3-id3

```code
(mp3-id3 str) -> byte_count

the bytes of an ID3v2 tag at the start, and its footer, 0 if none
```

### mp3-imdct

```code
(mp3-imdct lines granule overlap) -> (doubles ...)

each subband's 18 samples: the IMDCT of 36 of its 18 lines, or of a
short block three of 12 of its 6 a window, by the window of its block
type, the two lowest of a mixed block of any type the plain window's;
the first half on what the last left, the second half left for the
next; of an odd subband the odd samples the other sign, by its windows
```

### mp3-intensity

```code
(mp3-intensity left right granule sf header)

of a pair of intensity stereo, from the top band down, each band the
right has nothing in shares the left's by the right's scale factor, its
position, those below it of middle and side if the frame says; a short
block each window its own way, the last band by the scale factor of
the band before
```

### mp3-lines

```code
(mp3-lines decoder reader granule end) -> nums

the 576 lines of a channel's granule, quantised and signed, by the
native reader, lib/media/lisp.vp media_mp3_lines: the big values by
pairs, each region by its book, 15 the more bits of its table and then
the sign; then quads of 1 and 0 till the end of the part
```

### mp3-packet

```code
(mp3-packet reel n) -> :nil | str

frame n: where one read ends if it was n - 1, else the first found
from a little before where it should be. The ends of the last four
read are kept, the sound and the picture each read one after another
```

### mp3-pi

```code
(mp3-pi) -> double

pi, by Newton from 3, sin(x) to 0
```

### mp3-picture

```code
(mp3-picture codec n) -> canvas

frame n's samples drawn: after the one before, else with those before
it decoded first, for the reservoir and the overlap
```

### mp3-positions

```code
(mp3-positions lsf sfc) -> ((kl kr) ...)

the shares of left and right of each position of intensity stereo: of
MPEG-1 tan(pos pi/12) to 1, of MPEG-2 by 2^-1/4 or 2^-1/2 a step, the
scalefac_compress's last bit, to the left at an odd position, the right
at an even
```

### mp3-reel

```code
(mp3-reel stream [few]) -> :nil | reel

a file of MP3 as a reel of its frames, each found as it is wanted, not
all now: a book of 40 hours is 2GB. They are counted by a first frame
of Xing or Info if it has one, else by the bit rate, :frames, and a
frame a packet, :rate of them a second. Its :tracks the one of sound,
of codec "mp3", and its pictures those of lib/media/mp3.inc's codec,
:width by :height, the samples of each frame
```

### mp3-reorder

```code
a short block's lines from band, window, line to band, line, window
```

### mp3-requant

```code
(mp3-requant granule lines sf sri) -> doubles

each line by the gain of its band: the global gain, less its scale
factor and the pretab by the scale, of a short window its gain too
```

### mp3-rows

```code
(mp3-rows rows cols f) -> doubles

a matrix of (f row col), its rows one after another, as the native
media_matvec takes it
```

### mp3-samples

```code
frame n's samples, :nil of one not there or not read
```

### mp3-scales

```code
(mp3-scales reader granule gr scfsi prev) -> (sf ...)

the scale factors of MPEG-1: of short blocks 3 a band, of a mixed one
the 8 long first, of long the 4 groups of bands, any the first granule
gives the second by the scfsi; each so many bits by its slen
```

### mp3-scales-lsf

```code
(mp3-scales-lsf reader granule header ch) -> (sf ...)

the scale factors of MPEG-2 and 2.5: the 9 bits of the scalefac_compress
split to the lengths of 4 parts, of the right of intensity stereo its
own way, as many in each part as the table has, 40 in all; of 500 or
more the pretab used
```

### mp3-side

```code
(mp3-side reader header) -> (main_data_begin scfsi granules)

the side information: where the main data begins, back in the
reservoir, the scale factors each channel shares between its two
granules, and each granule's channels
```

### mp3-split

```code
(mp3-split sf n1 n2 n3) -> (slen ...)

the 4 lengths of MPEG-2's scale factors in one number, the last by n3,
then n2 and n1, each of 0 a length of 0
```

### mp3-sync

```code
(mp3-sync str at) -> :nil | (at header)

the first frame from at on: a header, and one of the same rate where
it ends, if that is in the str, a header alone may be of a frame's
bytes
```

### mp3-synth

```code
(mp3-synth subbands v head pcm at) -> head

the polyphase filterbank: for each of the 18 times, the 32 subbands'
samples into the 64 of the matrix, put in front of the 1024 of v, a
ring from head, and of the window D over 16 of them 32 samples, into
pcm from at
```

### mp3-tables

```code
(mp3-tables) -> tables

made the once, as the first decoder is: the starts of the long bands
by the rate, |x|^4/3 to 8206, the butterflies, the cosines of the IMDCT
of 36 and of 12, the windows of the 4 block types and of the short, the
matrix of the filterbank and its window of 512
```

### mp3-unit

```code
the bytes of a frame of a constant bit rate, by the rate
```

### mp3-xing

```code
(mp3-xing str at header) -> :nil | (frames byte_count toc vbr)

what a first frame of Xing or Info, of nothing heard, says of those
after it: how many, their bytes, and where each hundredth of them
begins, by 1/256 of the bytes, :nil of each it does not say, and if
their bit rate varies, Xing's. A table is taken only if it rises,
some coders leave it all 0, and not that of Info, of a constant bit
rate, the rate is nearer
```

### mp4-boxes

```code
(mp4-boxes str at end) -> ((name body end) ...)

the boxes from at to end of a str: each name, where what is in it
starts, and where it ends
```

### mp4-close

```code
(mp4-close codec) -> :nil
```

### mp4-codec

```code
(mp4-codec reel [scale]) -> :nil | codec

the host's decoder of the video track's codec, on a canvas of its own,
:nil if it has none. Its native is taken as the codec is made, not as
this is read, as flm-codec does
```

### mp4-config

```code
(mp4-config str at end) -> ((name str) ...)
```

### mp4-edits

```code
(mp4-edits str trak track) -> track

where the track begins, by its edit list, edts elst: :start the time,
of its own, that is shown first, and :delay how long, of its own time,
nothing of it is shown before that, an edit of no media first. What a
sample is shown at, of the film's time, is its shown less start, and
delay more. Each edit is its length, in the film's time, mvhd's, the
time of the track it starts at, -1 for none, and a rate. Only the
first edit with media is taken, as a player of a film from start to
end has it
```

### mp4-feed

```code
the packets fed to the host till the picture shown nth is out on the

canvas. One before the last given, or after the next key, the host
starts again from the key before its packet; one after it, before the
next key, is fed on to, which is no more work
```

### mp4-frame

```code
(mp4-frame codec n) -> :nil | canvas

the picture shown nth on the canvas, as it is if it is there already
```

### mp4-in

```code
(mp4-in str box path) -> :nil | box

the first box down a path of names, in a box
```

### mp4-moov

```code
(mp4-moov stream) -> :nil | str

the moov box of a file, what is in it, its other boxes stepped over
```

### mp4-order

```code
(mp4-order reel) -> (packet ...)

the packet shown nth, worked out once and kept in the reel, a codec
made again at another scale has it: the sort of the frames of a film
of two hours is half a second. With no ctts they are shown as decoded
```

### mp4-packet

```code
(mp4-packet reel index) -> :nil | str

the bytes of a sample of the video track, or as the reel's :packet_fn
gives them, the frames of a reel of another kind re-framed for the host
```

### mp4-reel

```code
(mp4-reel stream [few]) -> :nil | reel

the reel of the first video track of a file, every track in :tracks
```

### mp4-rescale

```code
(mp4-rescale codec scale) -> codec

the scale is only the canvas's: the host's decoder is kept as it is,
and a canvas of the scale given the picture the old one had. A codec
made again would decode from the key before the frame, seconds of it
```

### mp4-table

```code
(mp4-table str box head width) -> ((n ...) ...)

the entries of a table box: after its version and flags, a count, and
the entries, each so many 4 byte numbers, head more bytes before them
```

### mp4-tables

```code
(mp4-tables track) -> track

the tables of a track's samples, if they have not been read yet: where
each sample is in the file, how long, when it is decoded and shown,
and which are keys
```

### mp4-tables-read

```code
the samples: their sizes
```

### mp4-track

```code
(mp4-track str trak [film_scale]) -> track

what a track is, its kind, codec, size or sound and setup, how many
samples it has and where it begins
```

### msafe?

```code
(msafe? o) -> :t | :nil
```

### msl-buffer-params

```code
the buffers of a kernel or a pixel shader as they come to its

function, from that number on, -> text to go after the other parameters
```

### msl-four

```code
(msl-four nodes args) -> :nil | str

four floats of a buffer that are next to one another, as shaders write a vec4 of them, had by the one read: the
compiler of Metal makes four of them, and where a buffer is read for most of the time that is a twentieth or more
```

### msl-inputs

```code
the inputs block, packed types and pad words give the std140 offsets.

A matrix is on a 16 byte boundary as it is, and is its columns
```

### msl-lanes-kernel

```code
(msl-lanes-kernel) -> str

which two numbers of a matrix each thread has is not in Apple's book, only so on every one of its GPUs so far: each
thread puts in its two what they are to be, and the matrix is written out, 0 to 63 in order if that is right
```

### msl-name

```code
a name is given a trailing _ so it can not be a word of MSL, half say.

Its - is _0, not _, and its ? is _1, so a function shadow-at and a local shadow_at
are two names there as well
```

### msl-product-threads

```code
how many threads a block of a product is
```

### msl-set-buffers

```code
the members that are buffers, from the parameters
```

### msl-set-inputs

```code
the members that are inputs, from the block, and the jitter, none

but where the target says, (jitter)
```

### msl-set-textures

```code
the members that are textures, from the parameters
```

### msl-struct

```code
the shader as a struct. The inputs, the globals, the attrs and the

varyings are members, the constants are members with a value, and the
functions are methods
```

### msl-texture-params

```code
the textures of a pixel shader as they come to its fragment function,

each a texture and a sampler at the same number, -> text to go after
the other parameters
```

### mtl-read

```code
(mtl-read stream) -> fmap

each material by its name, an emap: :colour (r g b), :seen 0 to 1,
and :map, the file of its picture, if it has one
```

### multiplied

```code
(multiplied tokens key rows wide from stride to) -> num

a matrix by the numbers of each token, and how many parts each answer is in, that are to be added up by who wants it
```

### name-folder?

```code
(name-folder? name) -> :nil | :t

a folder of the host, or of the store, one there is an object in
```

### name-in-store

```code
(name-in-store name) -> :nil | path

the path in the store of a name of it, "" for its top
```

### name-list

```code
(name-list folder) -> ((name ...) (type ...))

what is in a folder, as (pii-dirlist) says it, unzipped: each name, and
its type, "d" a folder, "f" a file
```

### name-load

```code
(name-load name) -> :nil | str

all the bytes of the thing named, a file's as (load) has them, or an
object's of a store
```

### name-service

```code
(name-service name) -> :nil | netid

the Storage service a name of a store is had of, this machine's or a
member of the other store, (storage-service-of)
```

### name-size

```code
(name-size name) -> :nil | bytes

how long the thing named is, :nil if there is none, or it is a folder
```

### name-store-top

```code
(name-store-top name) -> :nil | top

the top of the store a name is of, store: or store://who/
```

### name-stream

```code
(name-stream name [mode]) -> :nil | stream

the thing named as a stream, mode as (file-stream) has it
```

### name-whole-stream

```code
(name-whole-stream name) -> :nil | stream

the thing named as a stream any task of this node can read: a file's
own, or all of an object, read now, as a string stream
```

### nav-aim-follow

```code
(nav-aim-follow nav dt) -> :nil | place

along its path, from where it is on it, or will be in :predict times
the time its turn takes, the nearest of the next :look places and how
far past it, a place as far on as it goes in :lead
seconds, no nearer than :lead_least, sliding on as it goes, never
jumping a place at a time; with no path yet, its goal; with none, on
as it is
```

### nav-aim-pointer

```code
(nav-aim-pointer nav dt) -> place

a player's: ahead, and across and up by its :stick, (x y) -1 to 1, as
far as :stick_reach, past its :stick_dead middle and bent by
:stick_bend, nav-stick; :nil the stick let go
```

### nav-aim-seek

```code
(nav-aim-seek nav dt) -> :nil | place

straight at its goal, no path
```

### nav-avoid-cone

```code
(nav-avoid-cone nav aim) -> place

the way to the aim, or of ways round it, as far as :cone radians, in
:cone_rings rings of :cone_count, the one that (:clear_fn nav way) says
clears what is in the way by :clear, turning the least from the aim
and the most to the side it went round last time, :cone_keep of that,
so it keeps to one side, not sliding round nor flipping from side to
side; with none that do, the one that clears it the most, less as
much again for its side
```

### nav-avoid-field

```code
(nav-avoid-field nav aim) -> place

on the way to the aim, the first of a few places along it not :clear of
what is in the way, :field_fn of a place how clear it is, moved clear,
the aim, so it steers round or over it
```

### nav-field-clear

```code
(nav-field-clear field p clear e) -> (p moved)

a place moved up the slope of a field, (field p) how clear of what is in
the way it is, till it is clear, a few steps; and was it moved
```

### nav-field-slope

```code
(nav-field-slope field p e) -> doubles

the way a field grows at a place, of length 1
```

### nav-move-field

```code
(nav-move-field nav to dt) -> place

kept out of what is in the way, :field_fn, by its :body
```

### nav-next-tour

```code
(nav-next-tour nav) -> place

the next of the places of its :tour, round and round
```

### nav-next-wander

```code
(nav-next-wander nav) -> :nil | place

somewhere within :wander of its :home, level with it, one that
(:wander_ok nav place) says will do, of a few tried
```

### nav-on-link

```code
(nav-on-link at a b near) -> :t | :nil

is a place on the link from a to b: past a, no further on than b, and
within near of the line of it
```

### nav-path-ahead

```code
(nav-path-ahead pts cursor far) -> doubles

the place so far on along a path from its place cursor, the last if it
is not that long
```

### nav-path-length

```code
(nav-path-length pts) -> double
```

### nav-path-on

```code
(nav-path-on pts at cursor look) -> cursor

how far along a path a thing at a place is: of the places from the
cursor on, no more than look of them, the nearest, or the one before
it if it is not there yet, so the place it is past; the cursor never
goes back
```

### nav-path-past

```code
(nav-path-past pts cursor at) -> double

how far past its place cursor, along the way to the next, a place is,
0 to that length: with nav-path-ahead an aim that slides on as the place
does, not one that jumps as the cursor does
```

### nav-path-resample

```code
(nav-path-resample pts step) -> (doubles ...)

places along the path through pts, no further apart than step, its
first and its last kept
```

### nav-path-smooth

```code
(nav-path-smooth pts [times_of]) -> (doubles ...)

each place the mean of itself twice and its neighbours, the ends kept,
so many times, once if not said
```

### nav-path-way-at

```code
(nav-path-way-at pts i) -> doubles

the way along a path at its place i, of length 1
```

### nav-route-graph

```code
(nav-route-graph nav from to via) -> path

by the links of the Nav's :graph, the route of least cost, :cost_fn as
graph-route has it, from the node nearest here to the one nearest
there through those nearest the places by the way, of the nodes its
:ok_fn says will do, as graph-nearest has it, all if it has none, one
that can not climb only those of the floor; its places :step
apart and smoothed :smooth times; just here, if there is none, or no
node that will do, so it is there at once and goes on, :next_fn. A
route's first node is left out if here is on the link from it to the
second, within :near, the nearest node behind it: back to it and out
again is a path that comes back along itself, where a follower,
nav-aim-follow, has its aim, so far on along it, no way off, and
stands. Its last likewise, there on the link to it
```

### nav-route-line

```code
(nav-route-line nav from to via) -> path

straight, through the places by the way, its places :step apart
```

### nav-settle

```code
(nav-settle nav) -> double

the seconds it looks ahead to where it will be, :predict times how long
its turn takes to catch up, 1/:k of a spring, 1/:rate of a lerp
```

### nav-side

```code
(nav-side want way) -> way

which side of want a way is, across it, of length 1
```

### nav-speed-cruise

```code
(nav-speed-cruise nav dt) -> double

its :cruise; with :stop and nothing next, slower as it nears its goal
within :slow_from, and stopped there
```

### nav-stick

```code
(nav-stick v dead bend) -> double

how hard a stick, -1 to 1, pushes: nothing in its dead middle, and past
it to the power bend, its sign kept, 1 straight, 2 gentle near the
middle and full at the edge
```

### nav-turn-pointer

```code
(nav-turn-pointer nav dt)

a player's turn, toward its pointer's aim, nav-aim-pointer: a share of
the way there a step, :point_rate a second, no faster than :point_most,
so it stops as the stick is let go and never swings past; its up level
and leant into the turn, nav-up-lean. Its spring's spin let go, so the
auto pilot's turn starts from rest
```

### nav-turn-to

```code
(nav-turn-to nav want dt)

the Nav's turn, its way and up, turned toward the turn want, as its
:steer says: :spring, how fast it turns sprung toward the turn still to
go, stiffness :k, damping :zeta; :lerp, a share of the way there each
step, the more the longer, :rate a second. No faster than :turn_most
```

### nav-up-free

```code
(nav-up-free nav way dt) -> way

its own up, kept, no roll of its own: in space
```

### nav-up-lean

```code
(nav-up-lean nav way dt) -> way

level, nav-up-level, and leant into a turn, as a plane, a bird or a
ship does: by :lean times how far across it is turning, no more than
:lean_most
```

### nav-up-level

```code
(nav-up-level nav way dt) -> way

the world's up, :world_up, its up; but going near straight up or down,
where that gives no roll, its own up kept, the more the nearer: from
:upright_from across, of 1 level, fully over :upright_over more
```

### neg?

```code
(neg? num) -> :t | :nil
```

### nempty?

```code
(nempty? form) -> :t | :nil
```

### nest-block

```code
(nest-block stuff (x y z) [round]) -> doubles

a box whose edges are rounded, that is so big with that, not over it: what
is stacked is not in what it is stacked on
```

### nest-cut

```code
(nest-cut boxes) -> (ids firsts)

the things of so many boxes, +nest_box numbers each, in an order that has near ones next
to each other, and how many of each box of others are in the first of its two, both a
nums, for (nest-rows): cut where the two have the least side, each by how many are in
it, so that a ray looks in the fewest: a big thing is by itself and not in with small ones
```

### nest-gear-boxes

```code
(nest-gear-boxes radius half teeth inner) -> ((half turn at) ...)

a gear laid flat as boxes, half of each, how it is turned and its middle: one
to a tooth, and its rim, or all of it in to the middle if inner is 0, one to
two teeth, or one more if there is one over
```

### nest-leaf

```code
(nest-leaf rows row) -> num

the thing a row is of, -1 for a box of others
```

### nest-length

```code
(nest-length rows) -> num

how many rows it has
```

### nest-links

```code
(nest-links rows) -> floats

the links of each row, +nest_link_size of them, by where the boxes are now, and the
rows of others told which way their two are. As they move it is as right, and may be slower
```

### nest-of

```code
(nest-of doubles) -> rows

a nest of boxes, +nest_box of each, (nest-cut)
```

### nest-part

```code
(nest-part kind stuff (x y z) [(x y z) join soft turn round]) -> doubles

a part, a +nest_kind so big, by as many numbers as that kind has, of a
stuff, a number of the app's: its
middle, a +nest_join and how soft that is, its turn, and how far it is
rounded, that is over its size
```

### nest-part-half

```code
(nest-part-half part) -> doubles

half the box round a part each way, as it is before it is turned
```

### nest-planes

```code
(nest-planes stuff (x y z) (x y z) round ((way far) ...)) -> doubles

a part that is what some planes leave, each a way of length 1 and how far along that from the middle of the shape:
in a box of that middle and half, the edges between them so round. It has them after it, (nest-shape) puts them
after all its parts
```

### nest-ray

```code
(nest-ray rows from way far) -> ((along id) ...)

the things whose boxes a line from a place meets, how far along a way,
0 if it starts in it, no further than that, the nearest first
```

### nest-row

```code
(nest-row rows row) -> (lo hi num)

the box of a row, and the thing it is of, -1 for a box of others
```

### nest-rows

```code
(nest-rows ids firsts) -> floats

the rows of a nest of those things, in that order, and with so many of each box of others
in the first of its two, (nest-cut), their boxes yet to be fitted. Of none it is one row
that is never met
```

### nest-run

```code
(nest-run num rows links things) -> (head floats)

the head of a run that is put at so many floats on, and all of it: its
rows, its links and its things, (nest-thing) of each, one after another
```

### nest-scaled

```code
(nest-scaled shape big [(lambda (stuff)) -> stuff]) -> floats

a shape made so many times as big, and each of its parts of what is said for what it was of. Not as
one that is put so big, (. scenery :put), is: it is as thick as it is, so glass is as deep
```

### nest-sent

```code
(nest-sent ((rows links things) ...) [(x y z)]) -> floats

all a shader goes through some nests by, ./nest.shader, a +nest_in each: their
heads, those not said of nothing, then each, (nest-run). A world may go round, so
far each way, about 0: all of the first two runs is in one round of it, and what is
over its side is there twice, once by each
```

### nest-shape

```code
(nest-shape part ...) -> floats

a shape of so many, no more than +nest_parts_most. The box round it is
of those put to it, and as much more as they run into each other; what is
cut leaves that as it was
```

### nest-shape-box

```code
(nest-shape-box shape) -> (mid half)

the box round a shape, doubles
```

### nest-singles

```code
(nest-singles doubles) -> floats

boxes as singles, +nest_box of each, each side as far out as it was or
a hair more, so what met it does still
```

### nest-solid

```code
(nest-solid (shape ...) [(shape ...) soft cut_soft]) -> floats

shapes linked as one, all in the one place: those put together, running into each
other so softly if said, with what is cut out of all of them, its edges so soft if
said. Any number of either, as only those by a place are looked at
```

### nest-solids

```code
(nest-solids shape step) -> ((region mid turn) ...)

what the physics may meet a shape by, each a (:box hx hy hz) or a (:sphere r), its
middle and its turn, where it is not boxes and balls as it is within step or so
```

### nest-spans?

```code
(nest-spans? (part ...) [join]) -> :t | :nil

does a line go into each part and out of it the once, all of them put to the
first the one way, only put together if not said, and none of them softly
```

### nest-thing

```code
(nest-thing (x y z) turn num num num [num num]) -> doubles

a thing as it is sent: where it is and how it is turned, its shape by
where that begins among the shapes sent, how big it is made, two
numbers of the app's, and what it is of, if not what its shape says
```

### nest-turned

```code
(nest-turned stuff out ((:kind ...) ...)) -> floats

a shape that is turned, of a stuff where its strokes do not say another, stood on y,
its foot at 0 and so far out there
```

### nest-turned-bands

```code
(nest-turned-bands stuff out ((:kind ...) ...)) -> (doubles ...)

the bands of a side, from 0 up
```

### nest-turned-half

```code
(nest-turned-half turn half) -> doubles

half the box square to the axes round one that is turned
```

### nest-whole?

```code
(nest-whole? (part ...)) -> :t | :nil

are they all that is in the box round them, one box that is not turned, or one ball
```

### nest-within

```code
(nest-within rows low high) -> (id ...)

the things whose boxes a box touches
```

### net-accept-rpc

```code
(net-accept-rpc offer_msg) -> (client_in client_out) | :nil
```

### net-beacon-rpc

```code
(net-beacon-rpc port) -> status | :nil
```

### net-close-rpc

```code
(net-close-rpc (client_in client_out))
```

### net-discover-rpc

```code
(net-discover-rpc [mesh_only]) -> status | :nil

the service makes a mesh with the others it can reach, and listens
for their beacons. With mesh_only :t it does not listen, it has only
what the other services tell it
```

### net-joined

```code
the two streams of a connection the service says is made, or client_in

let go of
```

### net-lines

```code
what the service of this machine says to a thing asked of it that is

a line each, its parts, those that have count of them; :nil if there is
none or it does not answer
```

### net-link-rpc

```code
(net-link-rpc target) -> status | :nil
```

### net-listen-rpc

```code
(net-listen-rpc port accept_mbox) -> listener_handle | :nil
```

### net-open-rpc

```code
(net-open-rpc host port) -> (client_in client_out) | :nil
```

### net-peers-rpc

```code
(net-peers-rpc) -> :nil | ((system_id ip port linked build link) ...)

what the Net service of this machine knows of the others, from their
beacons and from each other. linked is "linked" or "unlinked", build
is "same", "differs" or "unknown", the boot image they run as against
this one's, and link "same", "unknown", or the version of the link
they speak if it is another. :nil if the service does not answer
```

### net-quiet

```code
(net-quiet [delay_us] [stable_count] [last_cnt]) -> (node_id ...)

wait till the number of nodes known has stayed the same for a while.
A network that never settles must not hang the caller, so it gives
up, with what it has, after 20 times as long as a settled one takes.
```

### net-refused

```code
(net-refused where head)

a door tells the Net service of this machine it closed on another
machine for its link: where, host:port, or "dialled in", and the first
bytes of its hello
```

### net-refused-rpc

```code
(net-refused-rpc) -> :nil | ((where head seconds) ...)

the machines a door closed on lately, for speaking another link: where,
the first bytes of the hello it sent, and how long ago. The last 8, of
the last 10 minutes
```

### net-service

```code
(net-service) -> netid | :nil
```

### net-status

```code
what an answer of the Net service says, :nil if there was none
```

### net-what-is

```code
(net-what-is system) -> str

what a machine of the mesh says it is, arm64/Darwin, asked of one of
its nodes. ? if none of its nodes is seen
```

### new-bit

```code
a bit's mask, name_field, and its position, name_field_bit
```

### new-bit-sym

```code
a name of the set, refused if the set has made it already, or a set

of its name before gave it another value
```

### new-enum-end

```code
one end of a group, its first or last, as an enum's field
```

### new-enum-lines

```code
the lines of an (enums), each (enum field ...), (erange field count),

count of them, its field the first, or (group name line ...), its
lines' fields a run; a range and a group their first and last named
name_field_first and name_field_last, so (within) asks of them: a
list the stack, each group's end under its lines
```

### new-enum-sym

```code
a name of the set, refused if the set has made it already, or a set

of its name before gave it another value
```

### new-frame

```code
(new-frame n kids rule cont mode) -> frame
```

### new-line

```code
(new-line i [gap])

a new line indented i, after a blank line if gap
```

### next-per

```code
(next-per f)

the count of cells to a row of the next part of the table, if the part
before had any
```

### nil?

```code
(nil? o) -> :t | :nil
```

### nlo

```code
(nlo num) -> num
```

### nlz

```code
(nlz num) -> num
```

### nn-act-of

```code
(nn-act-of act layer) -> act

a layer's activation, :none if it gives none, one of those there are
```

### nn-activate

```code
(nn-activate act a) -> a

an activation of a layer's scores, in place, native but for softmax
```

### nn-back

```code
(nn-back model net grads x scratch)

the error at the last layer's scores, in its deltas, taken back a
layer at a time, through each one's weights and the activation of the
one before, each layer's gradients added to grads
```

### nn-backward

```code
(nn-backward model net grads x scratch target) -> loss

the gradient of the loss of a sample, after its (nn-forward), added to
grads, the target its label for :cross_entropy, its numbers for :mse:
the cross entropy of softmax outputs, so the error at them is the
outputs less the label's one; or half the squares of how far they
are, so the error is how far each is, taken back through the last
layer's activation; and back a layer at a time, (nn-back)
```

### nn-backward-error

```code
(nn-backward-error model net grads x scratch e) -> grads

the gradient of any loss of a sample, after its (nn-forward), added to
grads, of e, how the loss grows with each output, taken back through
the last layer's activation, not softmax, and a layer at a time,
(nn-back)
```

### nn-batch-back

```code
(nn-batch-back net xs many acts errors) -> gradients

of them all together, of errors, how the loss of each grows with what came out, as that is laid, written over
```

### nn-batch-forward

```code
(nn-batch-forward net xs many) -> (acts ...)

what each layer gives of them
```

### nn-batch-net

```code
(nn-batch-net model params) -> net
```

### nn-bytes-of

```code
(nn-bytes-of model count) -> bytes

of so many of its numbers, 4 bytes a float, 8 a double
```

### nn-clear

```code
(nn-clear net) -> net

each number of a net 0, gradients made ready again; a pool layer's
vectors are empty, which the nums natives refuse, so they are passed by
```

### nn-deepen

```code
(nn-deepen layers l) -> layers

a hidden layer added after hidden layer l, as wide, relu, each unit
passing on one of l's and nothing else, so the network is as it was
```

### nn-dense-layers

```code
(nn-dense-layers model params) -> ((act rows biases) ...)

each layer of a model of dense layers, its numbers of params: its
activation, a row of weights each unit, doubles, and its biases
```

### nn-dense-net

```code
(nn-dense-net ins layers loss) -> (description params)

a network of so many inputs and layers, (nn-dense-layers), and its
loss: its description and its params
```

### nn-description

```code
(nn-description model) -> description

what the model was made of
```

### nn-fan-in

```code
(nn-fan-in layer) -> count

how many numbers feed one of its units
```

### nn-flat

```code
(nn-flat net) -> params

a net as one vector, as the params are kept
```

### nn-forward

```code
(nn-forward model net x scratch) -> outputs

a sample through the layers, each one's outputs kept in the scratch
A net is run by a child of a farm, or by an app for the one sample it
shows, on the node the GUI is on or one the machine has no other
than: the node's other tasks are let in at each layer, and every few
rows of a dense one
```

### nn-gpu

```code
(nn-gpu model capacity) -> :nil | gpu

the kernels and buffers to train the model on a batch of up to so
many, :nil if there is no GPU, a kernel will not build on it, or the
model is past what the kernels sum, (nn-gpu-fits?)
```

### nn-gpu-act

```code
(nn-gpu-act act) -> num

an activation as the kernels know it, a +nn_act
```

### nn-gpu-answers

```code
(nn-gpu-answers gpu n tickets) -> (loss guesses labels)

what the chain worked out, the wait for it, and its tickets let go of
```

### nn-gpu-data

```code
(nn-gpu-data gpu str) -> gpu

a data set's bytes onto the GPU, once
```

### nn-gpu-fits?

```code
(nn-gpu-fits? model capacity programs) -> :t | :nil

is every layer, and a batch of capacity, within what the kernels sum.
A shader's loop goes to a constant, so each kernel has a most it sums
of each thing, a constant of its file, and past it would stop short
and say nothing. The loss its kernels sum is the cross entropy, so a
model of another loss is not
```

### nn-gpu-forward

```code
(nn-gpu-forward gpu idx inputs labels) -> (loss guesses labels)

samples by their index in the data set taken through the network, the
loss summed, what each is taken for and what each was, no training.
inputs and labels are where they start in the data, in bytes
```

### nn-gpu-forward-chain

```code
(nn-gpu-forward-chain gpu idx inputs labels) -> (ticket ...)

the batch picked out and taken through the layers to its loss
```

### nn-gpu-free

```code
(nn-gpu-free gpu) -> :nil
```

### nn-gpu-go

```code
(nn-gpu-go gpu kernel vals from to bufs) -> ticket

a kernel, a +nn_kernel, given to the GPU, not waited for
```

### nn-gpu-params

```code
(nn-gpu-params gpu params) -> gpu

the params, a vector of any kind, onto the GPU as floats, the step's
```

### nn-gpu-programs

```code
(nn-gpu-programs) -> (program ...)

the kernels' programs, a +nn_kernel each
```

### nn-gpu-read

```code
(nn-gpu-read gpu) -> params

the params as they are on the GPU, back as the model's kind
```

### nn-gpu-shape

```code
(nn-gpu-shape shape [key val] ...) -> vals

a conv or pool layer's shape as the inputs of its kernels
```

### nn-gpu-step

```code
(nn-gpu-step gpu idx inputs labels rate) -> (loss guesses labels)

a step of training on a batch, as (nn-gpu-forward), then the error
back through the layers and their numbers moved down their gradients
by rate over the batch, into the other of each, which is the next
step's
```

### nn-guess

```code
(nn-guess outputs) -> index

the output that is biggest
```

### nn-init

```code
(nn-init model) -> params

weights at random, each layer's spread by how many feed a unit, He's
uniform for a ReLU, LeCun's for the rest, the biases 0
```

### nn-ins

```code
(nn-ins model) -> count
```

### nn-kind

```code
(nn-kind model) -> :doubles | :floats
```

### nn-layer-sizes

```code
(nn-layer-sizes layer) -> (rows row biases)

its weights, so many rows of so many, and its biases: a dense layer a
row for each unit, a conv layer one row of all its filters
```

### nn-layers

```code
(nn-layers model) -> ((kind ins outs act name weights biases shape) ...)
```

### nn-load

```code
(nn-load stream) -> :nil | (model params)

a model and its params as (nn-save) kept them, made again, anything kept
after them passed over, :nil if the stream holds none
```

### nn-loss

```code
(nn-loss outputs label) -> double

the cross entropy of softmax outputs for the label, a double whatever
the kind, to be summed
```

### nn-loss-kind

```code
(nn-loss-kind model) -> :cross_entropy | :mse
```

### nn-loss-mse

```code
(nn-loss-mse outputs target) -> double

half the sum of the squares of how far each output is from its
target's, a double whatever the kind, to be summed
```

### nn-model

```code
(nn-model description [kind]) -> model

a +nn_model, each layer a +nn_layer, the kind of its numbers :doubles,
or :floats, its loss :cross_entropy or :mse
```

### nn-more-ins

```code
(nn-more-ins layers more) -> layers

so many inputs more, after those it has, that it takes no notice of
till it learns to, so whatever they are the network is as it was
```

### nn-narrow

```code
(nn-narrow layers l fewer) -> layers

hidden layer l narrowed by fewer units, those the layer after takes
least from taken out, their weights, biases and what it took from them
```

### nn-net

```code
(nn-net model params) -> ((rows biases) ...)

the params as rows, each its own vector, a layer at a time
```

### nn-num

```code
(nn-num model num) -> double | float

a number made the model's kind
```

### nn-option

```code
(nn-option options key default) -> val

the value after a key of a list of keys and values, else the default
```

### nn-outs

```code
(nn-outs model) -> count
```

### nn-params

```code
(nn-params model) -> count

how many numbers the model has
```

### nn-reshape

```code
(nn-reshape model params seed limits) -> (description params)

a network of dense layers changed in shape a step, of a seed, within
limits, (least_depth most_depth step least_width most_width): a hidden
layer added or taken out, or one widened or narrowed by step units,
whichever can be, what it has learnt kept as far as it can be; as it
was if none can
```

### nn-save

```code
(nn-save model params stream) -> stream

a model and its params, kept, (nn-load): its description, the kind of
its numbers and the numbers, every one to the bit, lib/collections/tree.inc
```

### nn-scratch

```code
(nn-scratch model) -> (acts deltas works)

what a sample's sums are worked in, made once: each layer's outputs and
its error, and of a conv layer its patches, their error, and ones to
sum its biases' gradient by
```

### nn-shallow

```code
(nn-shallow layers l) -> layers

hidden layer l taken out, the layer after it made to take what l took,
its weights through l's and its biases with l's, as near as l were a
straight line
```

### nn-slope

```code
(nn-slope act a d) -> d

an error d at a layer's outputs a taken back through its activation,
in place, the slope of it written by the outputs
```

### nn-vector

```code
(nn-vector model) -> doubles | floats

an empty vector of the model's kind
```

### nn-view

```code
(nn-view model width height [opts]) -> view

opts keys and values: :columns :t each dense layer a column, its links
all drawn, (nn-view-links); :out_names the outputs' names
```

### nn-view-column

```code
(nn-view-column stage x n top bottom [most]) -> (figure ...)

n units in a column at x, as much room each as there is, most at most,
+nn_view_cell_most if not given, in the middle between top and bottom,
each no bigger than +nn_view_unit_most, its half size kept, :nn_half
```

### nn-view-draw

```code
(nn-view-draw view canvas dt pixels) -> :t | :nil

the scene gone on by dt seconds and drawn, and the input picture on it,
pixels a str of a byte each, if the input is a square. Only if there
is something new to see: a sample shown or the weights placed since it
was last drawn, or a figure still easing, which is drawn where it
ends too. :t if it drew, and the canvas is to be swapped. All of dt
is one step, whatever its length: an ease is by its time, and on a
slow machine a frame that is seconds after the last shows where each
has come to, most likely its end, for the one step's work
```

### nn-view-figure

```code
(nn-view-figure stage outline fill x y) -> figure
```

### nn-view-links

```code
(nn-view-links view net) -> view

of a view made with :columns: into each unit of each layer, its
strongest weights from the layer before, +nn_view_into of them, lines
from those units to it, blue if they add, red if they take away, as
bright as they are strong of the strongest of the layer
```

### nn-view-rect

```code
(nn-view-rect w h) -> outline
```

### nn-view-show

```code
(nn-view-show view acts label) -> view

the units eased to how strongly each fired for a sample, acts each
layer's outputs as (nn-forward) left them, and the bars to the chance
of each, the taken one green if it is the label, red if not
```

### nn-view-unit

```code
(nn-view-unit figure) -> (x y)

the middle of a unit's figure
```

### nn-view-weights

```code
(nn-view-weights view net) -> view

each output's strongest weights from the layer before, lines from
those units to its bar, brighter the stronger
```

### nn-view-width

```code
(nn-view-width text size) -> pixels

how wide (nn-view-words) draws some words, the bounds of the font of
twice the size it makes its outlines of
```

### nn-view-words

```code
(nn-view-words stage text x y size [colour]) -> figure

words with their left at x and their foot at y
```

### nn-widen

```code
(nn-widen layers l picks) -> layers

hidden layer l widened by a unit each of picks, 0 to 1, a copy of the
unit it picks, its weights and bias; the layer after taking from each
copy and its first an equal share of what it took from the first, so
the network is as it was
```

### nn-zeros

```code
(nn-zeros model) -> ((rows biases) ...)

a net of 0s, the shape of the model's, for gradients
```

### node-auto

```code
(node-auto [per_cpu]) -> (pid ...)

size the network to this machine. Start nodes till there are per_cpu
for each processor, default 1, and no more than 32, then wait for
them to be seen, so what is started next can spread over them. One
for each is where a full build is quickest, more only share them out.
```

### node-child

```code
(node-child size node_fn)

the loop of a child that (Global) has on every node. What it is sent is
where to answer, and the answer is what (node_fn reply) gives: reply is
a str of that size with the node in it, a +node_told, for it to fill
```

### node-leave

```code
(node-leave) -> :nil | num

as this node goes, the nodes it started, and those they started, the
tree of their notes, stopped, and their notes and links cleared away,
unless a front among them, a desktop or a terminal, is still up: the
session lives on in that. A desktop the member started that started
nodes of its own, nodes -a in a terminal on it, takes them with it. :nil
if nothing went, else how many were told to. Each node of this machine
is sent the processes that are to go, and goes if it is one; what is
still up half a second on is ended by the host
```

### node-link

```code
(node-link name) -> net_id

start a shared memory link on this node. The node at the other end
starts one of the same name.
```

### node-name

```code
(node-name node file) -> :nil | str

the name a node gives: a symbol, with no ' before it, a string, with
no quotes, or a (path-to-absolute "./name"), from where the file is
```

### node-net

```code
(node-net shape [cnt fronts kind script id sid]) -> (pid ...)

make this node node 0 of a network of a shape, (node-shape) has them
and what cnt is, and wait for the nodes to be seen. It is how a
session starts, from one node, and how a network is added to one
that is running, hung from this node. The first fronts of them,
default none, are of kind and run script, as (node-start) has it,
the other desktops of a session. With an id, a name for these nodes,
they are noted under it, to be stopped as one, (node-stop). With a
sid, a system id, they are a system of their own: this node is not
one of the shape, the whole of it is new nodes with that id, and
one link from here to the first of them is the way in.
```

### node-nets

```code
(node-nets) -> ((id shape total (pid ...) (link ...) file sid) ...)

the networks added to this machine's sessions by name, (node-net)
with an id, each with the processes of its nodes, the names of its
links, the note it is in, and its system id, :nil if it has this
machine's. Whichever node of the machine started them
```

### node-note

```code
(node-note pid) -> file

where a node, by its process, leaves the pids of the nodes it started and
the names of their links
```

### node-note-lines

```code
(node-note-lines file) -> ((kind value ...) ...)

what a note says, a line each: a pid, a front, a link, or a net whose
lines follow. None if there is no such file
```

### node-regs

```code
(node-regs node) -> "none" | str

the registers a (dec-method) says, a list of them, or :nil for none
```

### node-shape

```code
(node-shape shape [cnt]) -> (total pairs)

the links of a network of a shape, each a list of two node numbers.
:full, every node to every other, :ring, :star, node 0 in the middle,
:tree, two below each, :mesh, a square that wraps round, and :cube. cnt
is the number of nodes, the width for a :mesh or a :cube. Not given, or
0, it is sized to this machine, the most that is no more than one for
each processor. No more than 64 nodes, 32 for :full.
```

### node-spawn

```code
(node-spawn [num kind script]) -> (pid ...)

start num more nodes on this machine, default 1, each linked to this
node and to each other. kind and script are as (node-start) has them,
so a GUI node can be added to a TUI network, and a TUI node to a GUI
one.
```

### node-start

```code
(node-start total pairs [fronts kind script net sid]) -> (pid ...)

this node is node 0 of total, start the others, 1 on, linked as pairs
has them, each a list of two node numbers. A pid of -1 is a node the
host could not start. The first fronts of them, all if not given, are
of kind, :gui, :gui_hidden or :tui, and run script. Every node is the
one host program, which has a GUI if its machine has. A node with a
script is a front of its session, a way in to it, a desktop is
service/gui/app.lisp. net is a line to head
the note of them with, so they can be found and stopped as one,
(node-nets) and (node-stop). sid is a system id for them, in place
of this machine's, 16 characters, the kernel's -sid option.
```

### node-stop

```code
(node-stop id) -> :nil | num

stop the nodes of a network that was added by name, all of them, and
clear away its links and the note of it. :nil if there is none of
that name, else how many nodes are to go. Each node of this machine
is sent a task that exits it if it is one of them, not at once: the one
that asks may itself be a node of the network, and is given the time
to say what it did
```

### node-wait

```code
(node-wait want)

wait till that many nodes are seen, so what is started next can
spread over them, and not for ever
```

### nodes-to-ask

```code
(nodes-to-ask refused) -> nodes

the nodes there are, less those that could not start the task. If
that is every one of them, the nodes of this machine: a task that no
node can start is asked for there, as it was, and not of nobody
```

### nto

```code
(nto num) -> num
```

### ntz

```code
(ntz num) -> num
```

### num-to-utf8

```code
(num-to-utf8 num) -> str
```

### num?

```code
(num? form) -> :t | :nil
```

### num??

```code
(num?? form) -> :t | :nil
```

### nums-bytes

```code
(nums-bytes array) -> str

an array's elements as they are in memory
```

### nums-width

```code
(nums-width array) -> bytes

how many bytes an element of an array of numbers is
```

### nums?

```code
(nums? form) -> :t | :nil
```

### nums??

```code
(nums?? form) -> :t | :nil
```

### obj-args

```code
(obj-args field [offset]) -> args

convert to obj-get/obj-set common args
```

### obj-corner

```code
(obj-corner text counts) -> (position place normal)

a corner of a face, a, a/b, a//c or a/b/c. split would lose the empty
part of a//c, so the slashes are found
```

### obj-fit

```code
(obj-fit obj [fours]) -> mat4x4

the matrix that puts the whole of it in a ball of radius 1 about 0;
fours its positions each x y z 1, (obj-fours), if they are made already
```

### obj-flat

```code
(obj-flat obj corners [matrix]) -> doubles

the triangles of a group as a shader is given them, a corner eight
numbers: where it is, three, after matrix if one is given, the place
on the picture, two, across and down, and its normal, three. A place
of an .obj goes up from the bottom, a picture's down from the top, so
down is 1 less it. A corner with no place is at 0 0, and a triangle
whose corners have no normal is given the one of its face
```

### obj-fours

```code
(obj-fours obj) -> doubles

its positions each x y z 1, as a matrix takes them
```

### obj-index

```code
(obj-index text count) -> index

a number of a corner as an index from 0, -1 if there is none
```

### obj-normal

```code
(obj-normal p0 p1 p2) -> doubles

the normal of a triangle, the way it faces when its corners go round
counter clockwise
one with no area faces up
```

### obj-read

```code
(obj-read stream) -> emap

:positions doubles, three a position, :places doubles, two a place,
:normals doubles, three a normal, :groups ((material nums) ...), the
nums three a corner and nine a triangle, in the order the materials
were first used, and :libraries (name ...), the .mtl files
```

### obj-set-args

```code
(obj-set-args (field value [offset])) -> args

convert to obj-set args
```

### odd?

```code
(odd? num) -> :t | :nil
```

### off-desktops

```code
(off-desktops nodes) -> nodes

the nodes but those that show a desktop, all of them if every one does
```

### open-child

```code
(open-child task mode) -> net_id
```

### open-pipe

```code
(open-pipe tasks [modes]) -> ([net_id | 0] ...)
```

### open-remote

```code
(open-remote task node mode) -> net_id
```

### open-task

```code
(open-task task node mode key_num reply)
```

### opt-flag

```code
(opt-flag 'opt_var) -> args
```

### opt-mesh

```code
(opt-mesh verts norms tris) -> (new_verts new_norms new_tris)
```

### opt-num

```code
(opt-num 'opt_var) -> args
```

### opt-nums

```code
(opt-nums cnt 'opt_var) -> args
```

### opt-pair

```code
(opt-pair 'opt_var sep) -> args

the arg split at the first sep, (key value), so the value may hold
one, text== is ("text" "="). With no sep in it, (key)
```

### opt-str

```code
(opt-str 'opt_var) -> args
```

### opt-toggle

```code
(opt-toggle 'opt_var) -> args
```

### opt-vector

```code
(opt-vector vector part) -> (new_vector new_indices)

of the class of vector, a vector rounded as a doubles, quant is of them
```

### options

```code
(options stdio optlist) -> :nil | args

scan the stdio args and process according to the optlist
```

### options-files

```code
(options-files args [exts]) -> files

the files a command is to do: those named after it, or if none is, a
line each of stdin. With exts only those that end in one of them
```

### options-find

```code
(options-find optlist arg) -> :nil | opt_entry
```

### options-input

```code
(options-input args fn) -> :nil | (fn stream)

fn of the file named after the command, read under a lock, or of
stdin if none is named. The file is let go before the lock is. The
names here are long, fn is called with them about it
```

### options-print

```code
(options-print &rest _)
```

### options-split

```code
(options-split args) -> (a0 [a1] ...)
```

### os

```code
(os) -> sym
```

### out-set-state

```code
(out-set-state out num) -> out
```

### outline-box

```code
(outline-box outline) -> :nil | (x y x1 y1)

the box round all of its lines: all their points as one path, folded
to its least and its most
```

### outline-centred

```code
(outline-centred outline) -> outline

a new one, the middle of its box at 0 0
```

### outline-dashes

```code
(outline-dashes p closed on off phase) -> (path ...)

the dashes of a line, on long and off apart, the first of them begun
phase along the pattern. A phase that grows marches them along it.
With no gap it is the one line, a stroke with no dash
```

### outline-flat

```code
(outline-flat outline fill stroke radius join cap1 cap2 [trim dash]) -> (fills strokes box)

the polygons an outline is drawn with, and the box they are all in,
:nil if there are none. Its closed lines are filled if fill is not 0,
and all of them stroked radius either side if stroke is not 0, a line
whose points are all the one point as a dot. trim, under 1.0, is how
much of each line is stroked, from its start. A stroke too short to
have a width, the first hair of a line being drawn, is left out. dash,
(on off phase), strokes each line as dashes, (outline-dashes)
```

### outline-fold

```code
(outline-fold p fnc) -> (x y)

the least or the most x and y of a path's points, fnc (nums-min) or
(nums-max): one half of its points against the other, over and over,
each a call of native code, till one point is left
```

### outline-mono

```code
(outline-mono text font_name size) -> outline

the letters in cells of the one width, as a vdu has them: 9/16 of the
height of the font, each in the middle of its cell, the left of the
first cell at 0 and the line they sit on at their foot. A font keeps
its glyphs by their ink, so code in a monospaced one lines up in
columns only so. A space is a cell with nothing in it
```

### outline-svg

```code
(outline-svg d) -> outline

an outline from the d of an SVG path
```

### outline-text

```code
(outline-text text font_name size) -> outline

the letters of some words, the left of them at 0 and the line they sit
on at their foot. The outlines a font gives are twice its size
```

### over-draw

```code
(over-draw mesh n (files pvals pictures draws)) -> draw

the mean by the app's own shader, told of each but the first if it is
counted, and its own pictures after the four
```

### own-pixels?

```code
(own-pixels?) -> :nil | :t

the render's own pixels, not the app's canvas's: a canvas made with
+canvas_flag_free, only ever shown, has no pixmap. Any other canvas
has its own, and the app may read them or draw on them
```

### pad

```code
(pad form width [str]) -> str
```

### page-scale

```code
(page-scale size) -> size

a size by the zoom of the app's *window*
```

### pal-icon

```code
(pal-icon what val) -> shapes

what is drawn on a cell, about 0 0, in a box of 20 or so
```

### pal-ink-cell

```code
(pal-ink-cell x0 y0 x1 y1 ink) -> shapes
```

### pal-line

```code
(pal-line d [key val] ...) -> shape

a line of an icon, round at its ends and its corners unless it is said
```

### pal-tip

```code
(pal-tip what val) -> :nil | str

the name of a cell, as the toolbars' tips say it. A colour or a pen has
none, as an ink of the bar has none
```

### palette-enable

```code
(palette-enable board [colors widths]) -> board

from now a hand that taps where there is nothing, with nothing
selected, opens a palette there, its own. With the colours and the
widths given, or its own twelve and four
```

### palette-float

```code
(palette-float board x y) -> palette

a floating menu about a point, as many as are wanted, from a button of
a toolbar. It stays till its cross is tapped, and a tap on it binds the
device that tapped, see (. palette :pick) and (. board :pick)
```

### palette-open

```code
(palette-open board x y [kind id]) -> palette

a menu on the board, about a point, for the pointer of that kind and
id, default the mouse. One that pointer had open shuts. It is about the
point, wherever that is: under the hand that asked for it
```

### palettes

```code
(palettes board) -> palettes

those that are open on a board
```

### parked-mail

```code
(parked-mail idx msg drawn) -> :nil | :t

mail of the GPU's farm that was set aside, drawn the offset of the uint
of its answer that says how, a +drawn. When its
frame is answered the GPU is ready: the CPU's farm is let go of, the
GPU's is the farm again, and the next frame is its. :t then, the app
may give it. A GPU that has none after all leaves the frames the CPU's
```

### parse-text

```code
links, if the links of the text are to be made Links. They are not for

an Md that was given no :link_event, nothing would follow one, and it
is shown as it is written, with where it goes to be read
```

### part-ease

```code
(part-ease i v) -> vec3

how much a part is turned by a twist v, its inertia turned as it is
```

### particle-disc-mesh

```code
(particle-disc-mesh) -> floats

a disc of exhaust, a shard's triangle, one face, square to the
piece's axis, its size the circle the triangle holds; it glows, so is
the same from either side, drawn with no cull, :none to (:draws)
```

### particle-mesh

```code
(particle-mesh verts form) -> floats

a mesh of corners each a +solid_vert, as the vertex shader has it, each
corner a +particle_vert
```

### particle-piece

```code
(particle-piece from vel axis spin size born) -> doubles

a piece as the vertex shader has it: where from, its velocity, its
spin's unit axis, how fast it spins, radians a second, how big, and
when it was born, seconds
```

### particle-puff-mesh

```code
(particle-puff-mesh) -> floats

a puff of dust, smoke or fire, a shard's triangle, one face, facing
the eye, its size the circle the triangle holds, drawn with no cull,
:none to (:draws), puff_lit.shader
```

### particle-shard-mesh

```code
(particle-shard-mesh) -> floats

a shard, a thin triangle a unit from its middle to each corner, both
its faces, as it tumbles, lit
```

### particle-speck-mesh

```code
(particle-speck-mesh) -> floats

a speck, a square from -1 to 1 across and up, facing the eye
```

### particle-streak-mesh

```code
(particle-streak-mesh) -> floats

a streak, a box from -1 to 1 across and up, along from 0 back to -1,
lib/mesh/member.inc's
```

### particle-trail

```code
(particle-trail out from to gone seconds dt apart most size [drift spread least]) -> gone

the puffs a thing leaves behind it in a step of dt, gone from a place
to another, put in out: one each time it has gone apart since the
last, gone how far it had gone since the last as the step began, so
they lie apart all along its way at any frame rate, no more than most
a step; each born as it was there, so big, its axis the way it went,
so a disc, (particle-disc-mesh), lies square to it; each thrown its
own way as fast as drift at most, and its size from 1 less half of
spread to 1 more of it, as given. How far it has gone since the last,
for the next step: what a thing keeps of its trail, 0 when new. None,
and gone as it was, if it went no further than least a second, or no
time has gone, a game held. A missile's trail, an engine's, a spark's
embers.
```

### particle-triangle-mesh

```code
(particle-triangle-mesh form [one]) -> floats

a triangle a unit from its middle to each corner, both its faces, or
one face if one, drawn with no cull, of a form
```

### path-along

```code
(path-along spine i t) -> double

how far along the path sample i is, and t of the way on to the next,
each lap of a loop round it further
```

### path-angle

```code
(path-angle x y) -> angle

the angle of a vector, from the x axis round towards the y axis, in
radians, more than -pi and no more than pi. 0.0 for no vector at all.
A first guess good to a part in 300, then stepped twice toward where
the vector turned back by it lies along the x axis
```

### path-at

```code
(path-at spine i d drop) -> (p up)

the place at sample i, d across, drop under it, on its bank as far as
half across and level past that, and its up
```

### path-dash

```code
(path-dash src dash gap [closed]) -> (path ...)

a line as dashes, each dash long with a gap after it, from its start
```

### path-dash-to

```code
(path-dash-to cur x y) -> cur

a point on the end of a dash, unless it is the one already there
```

### path-dashes

```code
(path-dashes src pattern offset [closed]) -> (path ...)

a line as dashes of a pattern, (dash gap dash gap ...), each dash its
own path to stroke. A dash that ends on a corner ends there, and none is
of no length. offset is how far into the pattern the line starts, as
SVG's stroke-dashoffset, less than 0 from the end of it. Closed, the
line goes round back to its start too. A pattern of no length is the
line as it is
```

### path-dir

```code
(path-dir path) -> str

the folders of a path, apps/x/y.wav -> apps/x, "" if it has none
```

### path-ext

```code
(path-ext path) -> str

the extension of a file's name, with its dot, y.wav -> .wav, "" if it
has none. A dot it starts with is not one, .gitignore has none
```

### path-frames

```code
(path-frames origins acrosses unders ways ups banks half alongs [loop]) -> spine

a path of the frames given, each a list of doubles of three, one a
sample: its origin, its way across and under, of length 1, its way
along and its up, of length 1; banks a doubles, the rise of a metre
across up to half across; alongs a doubles, how far along each is; loop
how far round it is if it is a loop, so a sample past its end is that
much further along, else none
```

### path-gen-earc

```code
(path-gen-earc x1 y1 rx ry phi large sweep x2 y2 dst) -> dst

the arc of an ellipse from one point to another, as the A of an SVG
path has it: the two radii, the turn of the ellipse in radians, the
larger of the two arcs if large is not 0, drawn the way the angle
grows if sweep is not 0. The first point is taken to be in dst, the
rest are added, the last is the end point exactly. Radii too small
to reach are made as big as is needed, and with no radius, or no
distance to go, it is a line
```

### path-gen-ellipse

```code
(path-gen-ellipse cx cy rx ry dst) -> dst
```

### path-gen-paths

```code
(path-gen-paths svg_d) -> ((:nil|:t path) ...)

:t closed, :nil open
drawn up to its first error, as SVG has it: (path-svg) gives the whole
sets of each command's numbers up to it; a path not begun by a move is
nothing
```

### path-gen-rect

```code
(path-gen-rect x y x1 y1 rx ry dst) -> dst
```

### path-glow

```code
(path-glow paths radii join) -> (paths ...)

the halos round a shape, its closed paths stroked round each radius
with that join, +join_round for a soft one, one set of polygons for
each. A halo laps over
itself wherever the shape is thinner than it is wide, and where two
parts are close, so it is filled by the none zero rule: odd even would
leave holes there. Drawn the widest first, each in a colour that is
seen through, they glow
```

### path-index

```code
(path-index spine i) -> num

sample i of the path, round its loop
```

### path-level

```code
(path-level spine i d rise) -> (p up)

the place at sample i, d across, rise over its origin against its way
under, not banked, and its up
```

### path-lift

```code
(path-lift spine i d) -> double

how far the bank at sample i lifts a place d across, as far as half
across and level past that, (path-at)
```

### path-make

```code
(path-make xs zs hs txs tzs banks step half) -> spine

a road's path of n samples step apart round a loop, its middle xs zs,
its heights hs, its ways along txs tzs, of length 1, level, its banks,
the rise of a metre across to the left, up to half across: across
level to the left, under straight down, lit by the up of its bank and
grade
```

### path-n

```code
(path-n spine) -> num
```

### path-name

```code
(path-name path) -> str

the name of a file, the path less its folders, apps/x/y.wav -> y.wav
```

### path-out

```code
(path-out spine i side) -> doubles

the way across at sample i, side 1, or back, -1, of length 1
```

### path-smooth

```code
(path-smooth src) -> dst
```

### path-stem

```code
(path-stem path) -> str

the name of a file less its extension, apps/x/y.wav -> y
```

### path-stroke-polygons

```code
(path-stroke-polygons dst radius join src) -> dst
```

### path-stroke-polylines

```code
(path-stroke-polylines dst radius join cap1 cap2 src) -> dst
```

### path-to-absolute

```code
(path-to-absolute target [current]) -> path

transform a relative filename to an absolute one
```

### path-to-file

```code
(path-to-file) -> path

the path to this file
```

### path-to-relative

```code
(path-to-relative target [current]) -> path

transform an absolute filename to a relative one
```

### path-way

```code
(path-way spine i) -> doubles

the way along at sample i, of length 1
```

### path-whole

```code
(path-whole path file) -> :nil | path

the whole of a path that is from where the file is. A string that is
only like a path, "../../../x" of a file not so deep, is an error to
(path-to-absolute), and :nil here
```

### pbkdf2-bytes

```code
(pbkdf2-bytes state) -> str

the 8 numbers of a state as the 32 bytes of the hash, each number the
top byte first
```

### pbkdf2-sha256

```code
(pbkdf2-sha256 password salt count size) -> str
```

### period-end

```code
the frames since the last IDR, each its place by its count
```

### physics-body

```code
(physics-body physics thing) -> id

a thing's body in the Collide made, of its shape, so big, as it is
turned, its number kept and what kind it is
```

### physics-body-kind

```code
(physics-body-kind physics body k thing [mover_body])

what kind a body of the Collide is of, by its number, a thing's, a
sense's or a fixed thing's, and the thing it is of, a fixed thing its
own body's number; and its body of the Mover, the thing if not said,
a fixed thing's the ground
```

### physics-ground

```code
(physics-ground physics) -> id

the body of the mover that stands for every fixed thing, kinematic,
so what meets one is bounced and shoved off it all of the way; made
the first time it is wanted
```

### physics-kind

```code
(physics-kind physics kind) -> num

a kind's number, the next if it is new, the table of the handlers
made again for one more kind: a pair's handler is then one look up,
by the numbers of what its two bodies are
```

### physics-still

```code
(physics-still physics thing still)

a thing's bodies and parts still, or not, (. collide :still), its
senses as they were, a sense sensing on round a thing asleep
```

### physics-table

```code
(physics-table physics)

the handlers by the numbers of their two kinds, each way round, (fnc
swap), swap if its kinds are the other way about
```

### physics-things

```code
(physics-things physics met) -> ((thing depth way) ...)

what the Collide met, by the things it is of, a fixed thing its own
number, (:fix), as a handler, (:view) and (:keep) say it
```

### pieces-told

```code
the pieces of text round each token, which are in the words' place already
```

### pii-ahead

```code
(pii-ahead path nums) -> :t | :nil

parts of a file that are to be read soon, where each is and how long,
one after another in the nums: the system has the disk bring them side
by side, where each read waits for its own. Of many small ones all over
a big file on an SSD, 28 times as quick. They are read after it as they
ever are. A file stream asked for less than its buffer, 4096, reads
all of a buffer, so say that many of such a one. :nil if the path is not there or the host is an older one,
and nothing is different. Its native is looked up as it is called, as
(pii-rename)'s is
```

### pii-fsync

```code
(pii-fsync path) -> :t | :nil

what is written to the file made to reach the disk before it returns,
so a file a commit wrote is there after a power cut too. :t if it was,
:nil if not, a path not there or an older host, which says so in
the fourth word of (pii-host). Its native is looked up as it is called,
as (pii-rename)'s is
```

### pii-kill

```code
(pii-kill pid) -> :t | :nil

end a process that can not be asked to go, a node that does not
answer. :t if it was told to end or was not there. The host has to be
one that can, it says how new it is in the fourth word of (pii-host),
and with one that is older nothing is done. The native function is
looked up here, when it is called, and not in class/lisp/root.inc: a
boot image of before it was written still starts
```

### pii-post

```code
(pii-post mbox value) -> :t | :nil

value mailed to mbox, a mailbox of this node, by the kernel the next
round of its loop: what the host's own threads do to say a job is
done, src/host/events.h, here from a task. :t if posted, :nil if too
many wait, mbox is not of this node, or the host is an older one. The
mail is a long, the value
```

### pii-rename

```code
(pii-rename path new_path) -> :t | :nil

path given the name new_path, a file there replaced, in one step on
the one file system: a reader of new_path finds the one or the other,
never neither, so a file is written whole under a name of its own and
then put in place so. :t if it was, :nil if not, a path not there,
another file system or an older host, which says so in the
fourth word of (pii-host). The native function is looked up here, when
it is called, and not in class/lisp/root.inc: a boot image of before it
was written still starts
```

### pipe-farm

```code
(pipe-farm jobs [retry_timeout told]) -> ((job result) ...)

run pipe farm and collect output. A job that is not answered within
retry_timeout, in microseconds, a minute if not given, is given to a
new worker, and so is one whose node has gone; given again, it is given
twice as long. A job that has been
given out three times with no answer stops the farm, and it and any
that are still out have no result. With told the farm says how it
goes as it goes, (told :start job) and (told :done job result), see
(Monitored), and (told :tick) each second, so it can say what is late:
what that gives back, a list of the jobs heard from since, has its
time start again, so a job is given again when its worker has said
nothing for retry_timeout, not when it is slow
```

### pipe-run

```code
(pipe-run cmdline [outfun])

what the commands say is had, nothing is given them: their stdin
ends at once, so one that reads it, lisp after its files, goes on
to its end rather than waiting for ever on what will never come
```

### pipe-split

```code
(pipe-split cmdline) -> ((mode cmd) ...)
```

### pipe-task

```code
(pipe-task file) -> form

a command is started as a form that loads its file, not as the file,
so that a load that throws can be caught there and the pipe told,
(import-cmd) in class/lisp/root.inc
```

### pixels

```code
(pixels) -> canvas

the canvas a frame not drawn straight into a texture by the GPU is
drawn on: the app's own, or for a canvas that is only shown,
(own-pixels?), the render's, made when such a frame is drawn and let
go of when the GPU has the frames, its pixels shared for the nodes to
draw on, so the app's canvas keeps no pixmap of its own, (whole)
```

### pixmap-attach

```code
(pixmap-attach held width height key) -> :nil | pixmap

the pixmap of the shared pixels of a key, (pixmap-shared), kept in
held, a list of the caller's, empty at first, and found again only
when the key or the size is not the one it was found by. :nil if the
key is 0 or the pixels can not be reached, from another machine say
```

### pixmap-buf

```code
(pixmap-buf pixmap) -> :nil | buf

the buf its pixels are the block of, :nil if they are its own
```

### pixmap-clear

```code
(pixmap-clear pixmap argb x y w h) -> pixmap

a box of it, as much as is on it, made the color: set, not laid over
what is there, so 0 makes it clear, to be drawn in again. The function
is looked for when this is called, so a boot image from before it was
written can still load this, and build it
```

### pixmap-key

```code
(pixmap-key pixmap) -> 0 | key

the key of the buf its pixels are the block of, 0 if they are its own
```

### place-angle

```code
(place-angle place a cx cy) -> place

turned about a point of what holds it till its angle is a
```

### place-broken

```code
(place-broken f k) -> whole

a list over more than one line, by its rule. A gap of the lowest weight
of a rule that does not fill always breaks, another only where what
comes next does not fit. One that fills takes what fits, a name with its
value, a keyword with its value. A form that will be over more than one
line starts a line of its own, but in a form that is only being filled,
where it has half the line
```

### place-by-mat

```code
(place-by-mat place m) -> place

moved by a matrix: by as much, if it only moves, or else to where the
matrix and the place's together put it, what of that a place can say
```

### place-move

```code
(place-move place dx dy) -> place
```

### place-pair

```code
(place-pair place a0 b0 a1 b1) -> place

moved, turned and sized the same both ways, as two points (x y) at a0
and b0 are taken to a1 and b1, as two fingers on a thing take it
```

### place-scale

```code
(place-scale place fx fy ax ay) -> place

sized along its own sides by fx and fy, about a point of its own space,
which stays where it is
```

### place-table

```code
(place-table f k i)
```

### place-top

```code
(place-top f k i)

the top level forms and comments, each on its own line, a comment at the
margin there still, a note right under a top level form a tab in, and
the lines of VP function bodies by their blocks
```

### place-turn

```code
(place-turn place da cx cy) -> place

turned by da about a point of what holds it. Where it goes is worked
out in doubles: a fixed cos and sin are a turn that is a little too
small, and that, a thousand times, is a thing that creeps
```

### plain-literal

```code
(plain-literal tokens) -> :nil | str

the text of a pattern that is nothing but characters, as tokenize gives
it inside the group of the whole: its brackets, then characters joined
by concatenations, at least one
```

### plain-words

```code
(plain-words tokens) -> (str ...)

the texts of a pattern that is one plain literal or another, in their
order, none if it is not
```

### plan-cap

```code
(plan-cap name) -> num
```

### plan-dot

```code
(plan-dot canvas fit x y argb rim [size])

a car on a plan, metres, a dot of its colour ringed in rim, size
times as big
```

### plan-draw

```code
(plan-draw canvas plan fit)

each layer of a plan on a canvas as it is fitted, (plan-fit)
```

### plan-fit

```code
(plan-fit plan width height margin) -> (scale x y)

a plan fitted into a canvas width by height, margin pixels round it,
its shape kept and in the middle: its scale, pixels a metre, below 0 for one
that is turned half round, and where its corner is, fixeds
```

### plan-join

```code
(plan-join name) -> num
```

### plan-place

```code
(plan-place fit x y) -> (x y)

the place on the plan, metres, doubles, that is at one on the canvas,
(plan-point) the other way
```

### plan-point

```code
(plan-point fit x y) -> (x y)

a place on the plan, metres, on the canvas, fixeds
```

### planes-meet

```code
(planes-meet planes from way) -> :nil | t

how far of its way, 0 to 1, a line from a place first is behind all of
the planes, 0 if it starts so
```

### planes-off

```code
(planes-off planes p) -> doubles

how far a place is out from each plane, less than 0 behind it
```

### planet-bake

```code
(planet-bake w h ((name val) ...)) -> str

a planet's map, w by h pixels, 4 bytes each, of its inputs: the bake
made a kernel and run over the map, on the GPU if this machine has one
and builds it in a while, else on the CPU
the CPU's made only if it is to be run
```

### planet-look-vals

```code
(planet-look-vals planet maps) -> ((name val) ...)

the inputs of shaders/planet.shader that are the planet's own: its
storms, its air's colours and its maps' sizes. The rest are the app's:
its pole, its meridian, the time of its clouds, and the sun
```

### planet-looks

```code
(planet-looks name planet) -> (vals storms facing)

what a name's planet is baked by, the bake's inputs: where in the
noise, its sea from 50 to 55 hundredths of it, how red its deserts, and
its three great storms, each 10 to 30 degrees north or south, a third
of the way round from the last, give or take, so none is in another;
the storms, a way out and a radius each; and the longitude of a giant's
greatest, or of the canyon of one of rock, which does not turn, so an
app can have it on the side that is seen. By 15 picks of the name, the
first four an app's own, for where it is seen from
```

### planet-map

```code
(planet-map key layer ((name val) ...) (w h) [say]) -> canvas

a planet's map of its key and its inputs, a layer of it, its
colours, what it is or its clouds, made the once and kept, (say) called
first if it is to be made; a picture for its texture, its pixels
in shared memory if the host has it, so the GPU's task and the nodes
that draw a strip each can read them
```

### planet-maps

```code
(planet-maps name planet [say (w h)]) -> maps

the maps of a name's planet, +planet_maps, kept, and by who asks for it
first, (say) called before each that is to be made; so big, twice as
wide as high, for one seen small or many of them, +planet_map_size if not said
```

### planet-named

```code
(planet-named name) -> :nil | kind

the kind of planet a name says it is, *planet_named*
```

### planet-of

```code
(planet-of name) -> planet

the planet of a name, +globe, the same for anyone given it, but those
named for what they are, *planet_named*
```

### planet-picks

```code
(planet-picks name) -> (pick ...)

the eight picks of a name its planet is by, two of them, the second
and the fourth, for an app to say by what else there is at it
```

### planet-ring-vals

```code
(planet-ring-vals planet) -> ((name val) ...)

the inputs of shaders/planet_rings.shader that are the planet's own,
of one with no rings as well
```

### planet-rings

```code
(planet-rings (from to look)) -> (ring light dark)

a planet's rings, by three picks, as the shader has them: from and to,
in its radii, where in the noise, and how thick, and their colours
```

### planet-row

```code
(planet-row kind [picks]) -> planet

a planet of a kind, by four picks, its colours and the rings of one
that has them; with none, as the first of its kind there was
```

### pmap?

```code
(pmap? form) -> :t | :nil
```

### png-channels

```code
(png-channels colour) -> num
```

### png-chunk

```code
(png-chunk stream) -> :nil | (type data)

the next chunk, its sum read and not looked at
```

### png-chunk-head

```code
(png-chunk-head stream) -> :nil | (type len)

the head of the next chunk, its data not read
```

### png-chunk-write

```code
(png-chunk-write stream kind data)

a chunk, its length, its kind, the data and the CRC-32 of the two
```

### png-chunks

```code
(png-chunks in out)

a stage, the zlib of the rows as IDAT chunks, then the IEND
```

### png-head

```code
(png-head stream) -> :nil | (width height depth colour interlace)
```

### png-idat

```code
(png-idat in out len)

the data of the IDAT chunks, one after the other, the first of them
begun, len of it to come. It stops at a chunk that is not one
```

### png-rows

```code
(png-rows in out width height)

a stage, the rows of 32 bit pixels, blue green red alpha, as rows of a
PNG of colour +png_rgba, each its filter, none, and red green blue
alpha: the swap png-pixels does of 8 bits is its own way back
```

### png-unfilter

```code
(png-unfilter in out width height depth colour palette clear)

the rows inflated, each its filter undone and its pixels written as
32 bits, blue green red alpha, as a pixmap reads them
```

### points-line

```code
(points-line from to) -> path

a line's points as it is now, as many as it is going to have: one with
fewer grown from its last point, one with more cut to them, none the
line it is going to be
```

### poly-area

```code
(poly-area paths) -> fixed

the area of a list of paths, one that goes round the other way taken
off, so what (poly-op) gives has the area that is filled. Not less
than 0. Each path is summed about its first point, and the sum kept
in two parts, so nothing is lost and nothing runs out of room
```

### poly-fixed

```code
(poly-fixed ((x y ...) ...)) -> paths
```

### poly-hit?

```code
(poly-hit? a b [mode_a mode_b]) -> :t | :nil

do two sets of polygons touch, as (poly-hit-ref?) above tells it, in
native code. Not a hull is made for it: an edge of the one that has
no part in the box of the other is passed over, and that is enough
```

### poly-hull

```code
(poly-hull paths) -> path

the least path with no dent in it that has every point of the paths
in it or on it. Its points go round the one way, whatever the paths
do. Points that are all in one line give the two ends of it
```

### poly-num

```code
(poly-num raw) -> fixed

the fixed number that is held as this whole number, its whole part
and its fraction made apart, so a big one has the room
```

### poly-op

```code
(poly-op op a b [mode_a mode_b]) -> paths

op is :union, :intersect, :difference, a and not b, or :xor.
a and b are lists of paths, either may be empty. A mode is the
winding rule a set is filled by, as (:fpoly) has them, 0 odd even,
the default, or 1 non zero
```

### poly-raw

```code
(poly-raw paths) -> ((x y ...) ...)

the paths with each number as the whole number it is held as
```

### poly-segs

```code
(poly-segs op a b [mode_a mode_b]) -> segs

the lines of what (poly-op) gives, 5 numbers each, not yet joined
into rings: where one starts and ends, and the edge it is of
op is :union, :intersect, :difference, a and not b, or :xor.
a and b are lists of paths, either may be empty. A mode is the
winding rule a set is filled by, as (:fpoly) has them, 0 odd even,
the default, or 1 non zero
```

### poly-sweep

```code
(poly-sweep shape points) -> paths

what a shape covers as it is moved along a line. shape is a path
about 0 0 with no dent in it, points the line it goes along, x y
x y. At each point is the shape, each two that follow one another
are joined by the hull of them both, and all of the hulls are made
one
```

### poly1305

```code
(poly1305 key data) -> str

the tag of a str, 16 bytes
```

### poly1305-add

```code
(poly1305-add ctx data) -> ctx

more of what the tag is of
```

### poly1305-end

```code
(poly1305-end ctx) -> str

the tag of all that was added, 16 bytes. The ctx is done with.
```

### poly1305-start

```code
(poly1305-start key) -> ctx

a tag with nothing in it yet. The state the native code keeps, the
bytes that do not yet make a block, and the half of the key that
is added at the end
```

### pos?

```code
(pos? num) -> :t | :nil
```

### profile-box

```code
(profile-box hs w) -> doubles

each the mean of those w either way of it, round the loop, by a sum
that runs along it
```

### profile-bumped

```code
(profile-bumped hs step slope grade share crosses clears) -> doubles

the heights hs, a doubles, with the bumps of its crossings, each (i j)
of crosses clearing the other by its clear of clears: the higher of
the two over, a bump up of it and one down of the part under, or the
other way where the waves have them too far apart, all as wide as the
share of grade they may take lets the most any must move, each slope
steep of its height over its width. A bump reaches
along to the crossings near, so how high each is found together, of
their heights at the crossings alone: what each moves each gap, and
what each gap is off, solved the once, (profile-solve), then all of
them laid along it
```

### profile-make

```code
(profile-make n step high grade crosses clears picks shape) -> doubles

the heights of a closed curve of n samples step apart: waves along it,
each a whole number of times round so it closes, the longer the
higher, as the square of how much longer, so the long climbs are what
is high and the short ones do not use up its grade, rising and falling
high, less if that is too steep for what of grade the crossings' bumps
leave, or a crest or dip sharper than its radius; then the bumps that
make the part over clear the part under at each crossing by just its
clear, (profile-bumped), whatever the waves had there. Two picks from 0
to 1 a wave, its height and its phase. shape is (waves shortest radius
crest less tries room share slope): how many waves at most and the
shortest; the gentlest a crest or dip of the waves may be, its least
radius, and the sharpest with the bumps; how much less high the waves
are made a time the bumps make it steeper than grade, by room at most,
or sharper than crest, and how many times at most; the share of the
grade the bumps may take, and how steep a bump is of its height over
its width
```

### profile-sharpest

```code
(profile-sharpest hs step) -> 1 over radius

the sharpest crest or dip of a profile
```

### profile-solve

```code
(profile-solve rows wants) -> doubles

x with rows times x wants, a few of them, by elimination, the largest
of a column the pivot; 0 for one that moves nothing
```

### profile-steepest

```code
(profile-steepest hs step) -> grade

the steepest grade of a profile
```

### program

```code
(program graph) -> (prog classes)

the graph as the native runs it, four longs an element, its kind and
what it takes, a class as its place in the list of classes
```

### ps-analysis

```code
(ps-analysis ps slots is34) -> ((re im) ...)

the 71 or 91 hybrid bands of the 38 slots of a channel: the lowest 3 or
5 bands split by the hybrid filters, each with 6 slots before, the rest
as they are
```

### ps-apply

```code
(ps-apply ps slots top) -> (left right)

the 32 QMF slots of each side, of the 38 of the one, top the band above
the last SBR made, the delays above it let go
```

### ps-bad?

```code
(ps-bad? ps e) -> :nil | :t

an intensity or a coherence of an envelope out of its range
```

### ps-decorrelate

```code
(ps-decorrelate ps bands is34) -> ((re im) ...)

the second channel's bands, each unlike the first's: by its parameter
band's transients a gain, then the lowest by all-pass filters of 3
links of their delays, those above by a delay of 14 slots, the top by 1
```

### ps-filter

```code
(ps-filter re im filter n) -> ((re im) ...)

n sub-subbands of a band of 44 slots, 6 before, by a complex filter
of 13 taps, symmetric, the 7 of each in the table
```

### ps-filter2

```code
(ps-filter2 re im g reverse) -> ((re im) (re im))

a band of 44 slots two, by a real filter of 13 taps of which only the
centre and the odd are not 0
```

### ps-huff

```code
(ps-huff ps reader book) -> value
```

### ps-map

```code
(ps-map to from spec) -> to

each band of the spec the mean of its bands of from, of numbers as C
divides them, to 0, of doubles by the count
```

### ps-new

```code
(ps-new) -> ps
```

### ps-par

```code
(ps-par ps reader par num book e dt mask)

the parameters of an envelope, from those of the one before in time,
or each from the band below in frequency, kept to 3 bits if masked
```

### ps-read

```code
(ps-read ps reader bits) -> bits

the PS of an extension of bits, read by a reader of its own: its header
if it has one, its envelopes' borders, the intensities and coherences
of each, and of its extension the phases. How many bits it took, all
of them if it is wrong, and that wrong frame's parameters left none
```

### ps-remap

```code
(ps-remap par num is34 full) -> nums

an envelope's parameters of num bands as those of 34 or 20
```

### ps-series

```code
(ps-series slots q n) -> (re im)

band q's first n slots, of slots of 64 bands each
```

### ps-stereo

```code
(ps-stereo ps left right is34)

each band's two of the one and the unlike, mixed by its parameter
band's matrix of each envelope, interpolated over the envelope's
slots from the one before, its phases too if they were sent
```

### ps-synthesis

```code
(ps-synthesis bands is34) -> ((re im) ...)

the 32 slots of 64 QMF bands of the hybrid bands, those split summed
```

### ps-tables

```code
(ps-tables)

the books made native tables and the rest doubles, made the once
```

### pset?

```code
(pset? form) -> :t | :nil
```

### pt-advance

```code
(pt-advance player)

on to the next row, or where a jump or break says. At the song's end it
goes round from where it says, and a row played before, not by a loop,
means it has gone round: it has ended
```

### pt-cell

```code
(pt-cell player chan cell)

the first tick of a row for a channel: its note, its sample, and what
its effect does at once
```

### pt-channel

```code
(pt-channel pan) -> channel
```

### pt-effect

```code
(pt-effect player chan tick)

a tick after a row's first: what the channel's effect does over time
```

### pt-period

```code
(pt-period player chan note) -> period

the period of a note, 0 to 35, at the channel's finetune
```

### pt-row

```code
(pt-row player)

the first tick of a row: each channel's cell
```

### pt-slide

```code
(pt-slide chan param)

the volume up by its high half, or down by its low
```

### pt-tables

```code
(pt-tables) -> ((period ...) ...)

the periods of the 36 notes for each finetune, -8 to 7, by it and 8:
each a 96th of a semitone less
```

### pt-tick

```code
(pt-tick player)

one tick of a MOD
```

### pt-trigger

```code
(pt-trigger chan)

the note of a channel played from its start, or from an offset
```

### pt-wave

```code
(pt-wave wave pos) -> num

a vibrato's or tremolo's wave at pos, 0 to 63, 0 to 255, its sign by
which half: sine, a ramp down, or square
```

### ptr-at

```code
(ptr-at what key) -> :nil | index

where the value of key is in what a rule binds, keys and values in
turn. A key is looked for only where keys are: a value can be a
keyword that is a key's name too, (:tool :pen :pen 3)
```

### ptr-contact

```code
(ptr-contact id) -> num

which contact of its device a pointer is
```

### ptr-device

```code
(ptr-device id) -> device

the device of a pointer's id, the id of its contact 0
```

### ptr-event

```code
(ptr-event id kind buttons x y [pressure time]) -> event

kind is :mouse :pen :eraser or :touch. buttons is those held, 0 for a
pointer that is only over the board, or has just come up. pressure is
0.0 to 1.0, default 1.0 if a button is held. time in microseconds
```

### ptr-main

```code
(ptr-main event) -> event

the event as its main role, which is what a device's pen and width
are read by
```

### ptr-part

```code
(ptr-part event) -> :stroke | :fill | :both | :ink

what of a thing a pen given by this press colours: the main button the
outline, the second the fill, Chris: "left button bound pen to outline
and the right button bound pen to fill"; both, both; a finger, one pen,
what the thing shows
```

### ptr-roles

```code
(ptr-roles kind buttons) -> (buttons ...)

the buttons of the rules of a device a press is, :nil for a finger
```

### puff-light

```code
(puff-light sun daylight above) -> doubles

the day's light on smoke, the sun's where it is up and the sky's, the same
all over a frame, puff_lit.shader's light
```

### push-attributes

```code
a copy of the parent's, its attributes over it, its style's among

them, (svg-styled). A key that is there already keeps its place: the
defaults block that is in order, (SVG-load), stays so
```

### put

```code
(put s)
```

### put-cmt

```code
(put-cmt n)

the comment after the node on its line, and so the line ends
```

### put-text

```code
(put-text s)

text that may run over lines, as a string can, its lines as they are
```

### put-text

```code
typed or pasted, in place of what is selected
```

### quasi-quote?

```code
(quasi-quote? form) -> :t | :nil
```

### quat-angle

```code
(quat-angle a b) -> double

how far apart two turns are, radians, the shortest way
```

### quat-axes

```code
(quat-axes q) -> (x y z)

the three axes of the turn, the turned x, y and z, each a vec3
```

### quat-axes-turn

```code
(quat-axes-turn x y z) -> doubles

the turn that takes the axes to x y and z, three vec3s square to one
another and of length 1, the columns of its matrix: of the largest of
the matrix's trace and its diagonal, so there is no way it is near
nothing and no point where it jumps, Shepperd's way
```

### quat-axis-angle

```code
(quat-axis-angle axis angle) -> doubles

a turn of angle radians about an axis, a vec3 of length 1, made of
length 1 itself, as sin and cos are near, not exact
```

### quat-between

```code
(quat-between a b) -> doubles

the shortest turn that takes the way a to the way b, each a vec3 of
length 1; of ways opposite, a half turn about any axis across them
```

### quat-conj

```code
(quat-conj q) -> doubles

the turn back, of a quaternion of length 1
```

### quat-frame

```code
(quat-frame forward up) -> doubles

the turn whose -z is forward and whose y is up, near enough, as a
view is held: up made square to forward, and any way across it if up
is along forward; the turn of the three axes, back, up and right
```

### quat-mat4x4

```code
(quat-mat4x4 q) -> doubles

the matrix of the turn, as lib/math/matrix.inc has them, rows, the
columns the turned axes
```

### quat-model

```code
(quat-model q size x y z) -> doubles

the model matrix of a thing turned as q, so big, at x y z: what
(mat4x4-mul (mat4x4-translate x y z) (mat4x4-mul (quat-mat4x4 q)
(mat4x4-scale size size size))) is, made in one
```

### quat-place-all

```code
the instances from insts to end, singles, one at least, stride bytes

apart, each turned by the doubles at q, w x y z, about the origin, then
moved by the three at p: its place and its turn as +placed has them.
Trashes insts iter two and every double
the matrix of the turn, its nine, as (quat-mat4x4) makes them
```

### quat-slerp

```code
(quat-slerp a b t) -> doubles

the turn t of the way from a to b, 0 to 1, along the shortest arc, at
an even rate; of turns nearly one, straight and made of length 1
```

### quat-toward

```code
(quat-toward q b most) -> doubles

q turned toward b by no more than most radians, all the way if it is
nearer; for a step a frame of a turn held to a rate
```

### quat-unit

```code
(quat-unit q) -> doubles

q made of length 1 again, as sums drift
```

### quat-unity

```code
(quat-unity) -> doubles

the turn that is none
```

### query

```code
(query pattern whole_words regexp ignore_case [lines]) -> (meta pattern)

the pattern made ready for match?, matches and matches-lines: a regexp
compiled, whole words a plain pattern escaped and compiled with its
word edges, plain text as it is by :literal. An empty pattern stays
empty, as a regexp it matches as it would without, as plain text nothing.
Given lines, it is for (lines-matching), no match over a line's end
```

### quote?

```code
(quote? form) -> :t | :nil
```

### rack-fresh

```code
(rack-fresh phases [user gui asker emu node_count]) -> str

on this machine, a new session for each phase, a list of command
lines, one after another, and what they said. A session is started by
the host, so it is on the boot image as it is on disk now, which a
phase before it may have made. With a user the session is theirs, and
not whoever last signed on to the machine, as run.sh -u has it. With
gui the session is a desktop, its GUI up before the
command lines are run, as run.sh -f has it. With asker, a mailbox,
what a session says is mailed to it as it comes, "LINE text", and
if its node has gone the session is let go, and stops. With emu the
session is run by the emulator, on the VP64 boot image, as run.sh -e
has it: a fast machine as slow as a small one, to see what a slow
one shows. With node_count the session has that many, not one a processor:
emu and 4 nodes is about a Raspberry Pi 4
the form has no space or tab in it, a node's args are split at those
```

### rack-run

```code
(rack-run cmdline [make_first leave_out gone user tree gui all skip only said emu node_count]) -> (line ...)

make every machine that takes a sync the same as this one, then run
the command line on each, and on this one. With make_first, make,
make all boot and make apps are run first, in a session before. leave_out is the
machines not to run on, as (sync-services) names them, they are still
made the same. gone is paths to remove on the others. tree is the one
that is sent, default the system's own, the test of this sends a small
one. With gui the session is a desktop, see rack-fresh. cmdline may be
several, with a ; between, run one after another. With all every line a
session said comes back, not only those of how it went. skip is the
machines not to touch at all, not made the same and not run on: one
that is not ours, in the mesh as a guest. only, if given, is the
machines to touch, the start of a system id each, and no other: our
own rig, with guests in the mesh of any kind. said, a function, is
given what each session says as it says it, so a run that hangs shows
where. The lines are SYNC and GONE
for each other machine, SKIP for each skipped, RAN for each machine,
and DONE
```

### rack-said

```code
(rack-said machine text) -> str

what a session said, as lines for the one that asked, each with the
machine it is of, an empty line left out: "" if they all are
```

### rack-session-clear

```code
(rack-session-clear)

the nodes a session started stopped, and its note, and the note of
every node it names, and of those they name: a node of the session
that started nodes of its own left one, a test that starts a node which
starts six more, and nothing else clears it away. The files of the
links they name go with them. A list of those still to look at, this
does not call itself
```

### ray-span

```code
(ray-span from way lo hi) -> :nil | (in out)

how far along a way a line from a place goes into the box lo to hi and
comes out, 0 if it starts in it; :nil if it never meets it ahead
```

### read-attribute

```code
(read-attribute entry key val) -> :inherit | val

:inherit for one that is to be its parent's: inherit, or a value not known
```

### read-class

```code
(read-class line i) -> (type chars end)

the class in brackets whose first character is at i, its characters in
order, and where its ] is. A ] is of it if it is the first, a - if it
is the first or the last or beside a class, and an escape is as it is
outside, but \b, a backspace
```

### read-col

```code
#rgb or #rrggbb, of hex digits only
```

### read-color

```code
(read-color entry str) -> :inherit | argb | (:url id fall)

a color, (read-plain-color), or a paint server, a gradient, by its id,
with the color after it if there is one, to fall back on, (svg-paint)
```

### read-form

```code
(read-form str) -> :nil | form

the first form of a text, :nil if it is not one, a bracket short say
```

### read-length

```code
(read-length str) -> :nil | :percent | fixed

a length in pixels, of its unit; :percent for a %, :nil for a unit not
known
```

### read-lines

```code
(read-lines stream size) -> :nil | text

the next lines of a stream, whole, some size bytes of them, the line
feed of the last left out, :nil at its end
```

### read-num

```code
(read-num str) -> num

a number as it is written, one with an exponent, which (str-to-num)
stops at, by (str-to-double)
```

### read-nums

```code
(read-nums stream byte_count nums) -> :nil | nums

so many bytes read onto the end of an array of numbers or a raw
array, as its elements, the array says of what kind. :nil at the
stream's end
```

### read-opacity

```code
(read-opacity str) -> :inherit | fixed

0 to 1, or a %; with anything else after it, not known
```

### read-plain-color

```code
(read-plain-color entry str) -> :inherit | argb

a color as SVG and CSS write it, 0 for none, :inherit for one not known
names and functions of no case, as CSS has them
```

### read-rgb

```code
rgb() and rgba(), each of 0 to 255 or a %, the alpha 0 to 1
```

### read-source

```code
(read-source lines) -> (node ...)

the tree of the source: the forms, each with the comment after it on
its line, the comments on lines of their own, and where a blank line was
```

### reel-close

```code
(reel-close codec) -> :nil

let go of what the codec holds that is not in Lisp, a host decoder
```

### reel-codec

```code
(reel-codec reel [scale]) -> :nil | codec

:nil if there is none here for what the reel holds. With a scale, 2
3 or 4, the frames are shown that much smaller, the codec's canvas is
made with that scale and its :swap makes them so. :scale of the codec
is the one it took, a kind may take only some
```

### reel-frame

```code
(reel-frame codec n) -> :nil | canvas

frame n, in the order they are shown, on the codec's canvas
```

### reel-kind

```code
(reel-kind ext open packet codec frame [close])

files whose names end ext are reels: (open stream [few]) -> :nil | reel,
(packet reel n), (codec reel scale), (frame codec n), (close codec). The
kinds are of the shared root of a GUI's node, gui/canvas/lisp.inc
imports them, and one of a name already there is replaced: a kind
added by a task would hold that task's functions, and so the task,
after it had gone
```

### reel-open

```code
(reel-open file [stream few]) -> :nil | reel

the reel of a file, its kind by its name, read from the stream if
given, as for an object of a store, lib/files/names.inc. With few,
only as much as shows its start, if its kind can: a preview, or a
look at what it is. Such a reel is :partial, its :frames those read
```

### reel-packet

```code
(reel-packet reel n) -> :nil | str
```

### reel-pcm

```code
(reel-pcm chans [scale]) -> (left right)

the native taken as it is used: a system not yet built with it can
still import this, the kinds are of a desktop's shared root
```

### reel-rescale

```code
(reel-rescale codec scale) -> :nil | codec

the codec shown at another scale, if its kind can: its decoder as it
is, nothing decoded again, on a canvas of the scale with the picture it
had. :nil if it can not, and a codec of the scale is to be made
```

### reel-wave

```code
(reel-wave canvas w h pcm) -> canvas

the picture of a reel of sound, a frame's samples, pcm the left and the
right as doubles at the scale of 16 bits, or :nil for none: the left above
the right, a column of two pixels a sample, joined to the one before
```

### reel-whole

```code
(reel-whole str at byte_count) -> num
```

### reflow

```code
(reflow words line_width [indent tab_width]) -> lines
```

### regexp-lower

```code
(regexp-lower pattern) -> pattern

a regexp for a text in lower case. An escape stays the one it was, \S
is not \s, but \u, a letter of no case is \l
```

### regexp-native

```code
(regexp-native meta) -> meta

a compiled pattern given native code of its own, of its states, kept
for all who have it by the name of its program and of what writes it:
made the first time a machine meets it, and found after. One of too
many states is left as it is
```

### regexp-states

```code
(regexp-states prog classes) -> :nil | (kinds forward back)

the machines of a program, :nil if there are too many states
```

### replace-compile

```code
(replace-compile rep_str) -> (p_nums z_nums c_map rep_str)

memoize the compilation. atomic due to cooperative scheduling.
```

### replace-edits

```code
(replace-edits text matches compiled|rep_str) -> ((start end rep_str) ...)

returns a list of edit operations compatible with Editor buffers
```

### replace-matches

```code
(replace-matches text matches compiled|rep_str) -> text

with nothing matched the text is given back as it is, which also
covers an empty text, that has no parts to splice
```

### replace-regex

```code
(replace-regex text pattern compiled|rep_str) -> text
```

### replace-str

```code
(replace-str text pattern compiled|rep_str) -> text

substr returns a list of matches, each match is a list containing just ((start end))
this works perfectly with $0 in replace-matches
```

### replace-str-edits

```code
(replace-str-edits text pattern compiled|rep_str) -> ((start end rep_str) ...)
```

### required-literal

```code
(required-literal tokens) -> str

the longest run of characters every match of the pattern holds, "" if
none: characters joined at the top of the pattern, inside the group of
the whole, each taken at least once, a run ended by one repeated, a
class, any, an assert or a group, and none at all if the top is an
alternative
```

### rest-at

```code
(rest-at str str num) -> num

where the first of it from there on ends
```

### restart

```code
restart a child
```

### restore-quotes

```code
what was quoted back in its places, taken off the end of quoted, the last

first
```

### retrig-volume

```code
(retrig-volume volume kind) -> volume

a volume as a retrig of that kind changes it, +st3_retrig
```

### rgb-argb

```code
(rgb-argb (r g b) [a]) -> argb

a colour of three doubles, 0 to 1, a part past either end held there, and
how solid it is, all of it if not said
```

### rig-aim

```code
(rig-aim at) -> (turn lift)

how far a bone turns about its up, to the left more, and then lifts
about its right, up more, to look at a place at in its frame, minus z
ahead
```

### rig-slew

```code
(rig-slew from to most) -> double

an angle from from toward to, the short way round, no further than most
```

### rl-act

```code
(rl-act agent obs) -> (action logp value)

what the agent does seeing obs, doubles: each head's act drawn as its
chances have it, a :gauss head's numbers as doubles, a :choice head's
pick, the log of the chance of all of it, and its value. A bell's noise
is its last kept, keep of it, and fresh noise to make it up to a
spread of 1, so a bell is drawn as its chances have it every act, but
a try lasts
```

### rl-advantages

```code
(rl-advantages told) -> ((obs action logp advantage return) ...)

each act told and how much more it earned than its value expected,
GAE, and what it earned, the return, its value's target: from the last
back, each run from its end, a run not ended as one ended for good
```

### rl-agent

```code
(rl-agent model params heads seed [spreads keep rate]) -> agent

an agent of a model of doubles and its params, its heads, ((:gauss n)
| (:choice n) ...), its numbers at random of the seed, the logs of its
spreads, else each +rl_spread, how much of a bell's noise is kept from
one act to the next, 0 to below 1, else none, so a try lasts a while,
its spread from act to act still its own, and its rate of learning,
else +rl_rate; the model's outputs the heads' and one, the value
```

### rl-best

```code
(rl-best agent obs) -> action

the agent's likeliest act seeing obs: each :gauss head's means, each
:choice head's likeliest
```

### rl-chances

```code
(rl-chances out at n) -> doubles

the softmax of n outputs from at, the chance of each choice
```

### rl-end

```code
(rl-end agent value) -> agent

told a run of acts has ended, value what it would have earned on from
there: 0 if the run ended for good, its value there if it was cut short
```

### rl-gpu

```code
(rl-gpu model params actors run batch [spreads]) -> :nil | rlg

a learner of a model of dense layers and its params, so many actors, run
steps of them learnt from at a time, batch acts at once; the logs of its
spreads, each +rl_spread if not said. :nil with no GPU
```

### rl-gpu-act

```code
(rl-gpu-act rlg step seed [best]) -> (ticket ...)

what each actor does seeing what it does at a step of the run, into
:told: drawn by its chances, of a seed no other step has, or its
likeliest if best. Not waited for: (rl-gpu-wait) of its tickets
```

### rl-gpu-buf

```code
(rl-gpu-buf rlg which) -> buffer

a +rl_buf of it, for the app's own kernels
```

### rl-gpu-done

```code
(rl-gpu-done rlg step) -> index

which number of :told the first actor's act of a step starts at, a row
of (rl-gpu-row) an actor from there
```

### rl-gpu-free

```code
(rl-gpu-free rlg) -> :nil
```

### rl-gpu-learn

```code
(rl-gpu-learn rlg seed rate [passes gamma lambda entropy]) -> (loss moved earned value)

a run learnt from, all of what each actor saw, did and earned: so many
passes over it, each act in one batch of each, a step of Adam a batch;
what an act a step later counts for, GAE's lambda, and how much it is to
go on trying things, ./rl.inc's if not said. Its mean loss; how far its
acts' chances moved, by which its rate may be set; and what an act
earned and was thought worth, of the run
```

### rl-gpu-paid

```code
(rl-gpu-paid rlg step) -> index

which number of :earned what the first actor earned at a step is, an
+rl_earned an actor from there
```

### rl-gpu-params

```code
(rl-gpu-params rlg params [spreads]) -> rlg

its network, and the logs of its spreads, put there, of any kind
```

### rl-gpu-read

```code
(rl-gpu-read rlg) -> (params spreads)

its network and spreads as they are, the params of the model's kind,
the spreads doubles
```

### rl-gpu-row

```code
(rl-gpu-row rlg) -> count
```

### rl-gpu-seen

```code
(rl-gpu-seen rlg step) -> index

which number of :obs what the first actor sees at a step starts at, a
row an actor from there
```

### rl-gpu-wait

```code
(rl-gpu-wait tickets)

what was given to the GPU waited for, and let go of
```

### rl-heads-size

```code
(rl-heads-size heads) -> count

how many outputs the heads take, the value not among them
```

### rl-keep

```code
(rl-keep agent obs acted earned) -> agent

told what an act earned, acted as (rl-act) gave it, obs what it saw,
kept to learn from
```

### rl-learn

```code
(rl-learn agent) -> (loss acts)

what the agent was told learnt from, PPO, and forgotten: the acts'
advantages, (rl-advantages), each pass over them in an order of its
seed, a batch at a time, the batch's mean gradient a step of Adam; its
mean loss over all and how many acts, (0 0) if it was told of none
```

### rl-noise-fresh

```code
(rl-noise-fresh agent) -> agent

each bell's noise drawn afresh, as a run starts
```

### rl-normal

```code
(rl-normal agent) -> double

a number spread as a bell is, mean 0 and spread 1, Box and Muller's
```

### rl-sample-error

```code
(rl-sample-error agent out action logp_was advantage return) -> (loss e spreads_e)

the loss of one act, the outputs out of what it saw, and how it grows
with each output, e, and with each spread's log, spreads_e: the act's
clipped part, less its chance's change if that is past +rl_clip the
way its advantage pushes; its value's error; less its entropy
```

### rl-spreads-size

```code
(rl-spreads-size heads) -> count

how many numbers its :gauss heads draw, a spread each
```

### rl-uniform

```code
(rl-uniform agent) -> double

a number from 0 to 1 of the agent's seed, its state moved on
```

### rle-compress

```code
(rle-compress in_stream out_stream [token_bits run_bits])
```

### rle-decompress

```code
(rle-decompress in_stream out_stream [token_bits run_bits max_tokens])
```

### rnd-between

```code
(rnd-between lo hi) -> double

a number from lo to hi, (rnd-unit)
```

### rnd-hash

```code
(rnd-hash a b c) -> num

a hash of three whole numbers, a cell of a grid, 0 to 0x7fffffff
```

### rnd-hash-next

```code
(rnd-hash-next h) -> num

the next hash of a hash, 0 to 0x7fffffff: what a place of a world
that is made as it is wanted is made of, the same every time and on
every node
```

### rnd-hash-unit

```code
(rnd-hash-unit h) -> double

a hash as a number from 0 to 1
```

### rnd-name-key

```code
(rnd-name-key name) -> str

a name as its seed is made of: in lower case, one space between words,
so a name typed with other spaces or capitals is the same
```

### rnd-name-seed

```code
(rnd-name-seed name) -> num

the seed of a name, the CRC-32 of its key: a world made of a name, a
Drive circuit or a Trench, is the same for anyone given the name
```

### rnd-next

```code
(rnd-next state) -> (number state)

a number from 0 to 1 of a state, and the next state
```

### rnd-normals

```code
(rnd-normals seed n) -> doubles

n numbers of a seed spread as a bell is, the normal of mean 0 and
spread 1, two of each two from 0 to 1 by Box and Muller's way
```

### rnd-picks

```code
(rnd-picks seed n) -> (number ...)

n numbers from 0 to 1 of a seed, (rnd-next)
```

### rnd-unit

```code
(rnd-unit) -> double

a number from 0 to 1 of (random), the system's, of no seed
```

### rnd-way

```code
(rnd-way) -> doubles

a way at random, of length 1, as likely any way
```

### rock-corners

```code
(rock-corners size seed squash cuts bites [mid chips]) -> floats

the mesh of a rock, (rock-form), at size samples each way: its
corners, x y z 1 and the normal, as the shaders want them, the one
piece, (mesh-mainland), no speck of a part of it finer than the grid
```

### rock-form

```code
(rock-form seed squash cuts bites [mid chips]) -> (vals bufs)

a rock as its field has it, rock.shader, lib/mesh/field.inc, its
inputs and its buffers: seed where in the noise its lumps are, a
doubles, squash its three axes, (x y z), cuts a list of (x y z d) of
the planes it is broken by, each a way out and how far, (iso-way), no
more than 8, bites a list of (x y z r) of the balls taken out of it,
no more than 8, mid how far out its lumps are, 0.55 if not said, and
chips a list of (x y z r nx ny nz d) of the chunks cracked out of it,
each a ball, where and how big, and a plane, a way out and how far,
what is past the plane and in the ball taken away, no more than 16,
none if not said
```

### room

```code
(room w at) -> :t | :nil

does w more fit on the line, now at col at. A line far in still has
half the limit past its indent
```

### room-fresh

```code
(room-fresh w i) -> :t | :nil

does w fit on a fresh line indented i
```

### ror-sum

```code
(ror-sum data bits [skip]) -> num

the checksum of the FAT file systems: the sum turned right a bit and
each byte added, bits wide, the bytes at the indices of skip left out.
exFAT's entries and its boot sectors, FAT32's long names
```

### rostrum-faded

```code
(rostrum-faded col alpha) -> col

a colour with its alpha times that
```

### rostrum-figure

```code
(rostrum-figure canvas node m alpha cx cy focus view glow)

one figure drawn by a matrix to space and an alpha: its halo if glow,
the widest first, its fill, then its stroke. A colour with no alpha is
there to be met, not seen
```

### rostrum-fill

```code
(rostrum-fill canvas col col2 rule polys)

polygons of the picture filled in a colour, or if there is a second
going from the one at the top to the other at the bottom, in bands of
rows that the canvas is clipped to in turn
```

### rostrum-fire

```code
(rostrum-fire this other what)

what a figure is to do, if it looks out for the other and is not going
```

### rostrum-kind

```code
(rostrum-kind x) -> :env | :fmap | :list | :array | :nil

what a copy of a scene makes anew: figures, components and the like,
maps, lists that are not code, and arrays of numbers, which a world
changes in place. The rest it shares
```

### rostrum-mover

```code
(rostrum-mover rostrum mover) -> paths

the polygons of one the sweep has come to, worked out the first time
```

### rostrum-pair

```code
(rostrum-pair a b) -> num

the one number of two figures, which ever way round, by the order the
rostrum first came to them in, the same each time a scene is run
```

### rostrum-paths

```code
(rostrum-paths m cx cy focus paths) -> paths
```

### rostrum-picture

```code
(rostrum-picture m cx cy focus p) -> path

a new path of the points of a path of a figure in the picture, by its
matrix to space and the camera
```

### rostrum-place-one

```code
(rostrum-place-one node world alpha) -> world

by the world and alpha of its parent. Its alpha each time, its world only
if it or what it is placed by has changed
```

### rostrum-sure

```code
(rostrum-sure node) -> world

where a figure is now, by where each above it is, the top first: any
of them may have moved since it was last asked. The top is a rostrum,
which is where it is, or a figure that is under none, placed by nothing
```

### rostrum-sure-under

```code
(rostrum-sure-under figure) -> figure

where a figure is now, and every one under it, a parent before its
children
```

### rostrum-turn

```code
(rostrum-turn rostrum node)

a figure's number in this rostrum, by when it was first come to
```

### rostrum-view

```code
(rostrum-view view paths) -> paths

the paths moved by the view, which are new ones and can be moved in place
```

### rostrum-walk

```code
(rostrum-walk rostrum) -> figures

every figure under it, in the order a tick comes to them, a parent
before its children and they in order. Kept, with how far down the
tree each is, till the tree is changed: (figure-tree-changed). One
made anew may have figures no tick has come to, :ros_fresh, and one
told to go that this rostrum was not told of
```

### rows-canvas

```code
(rows-canvas width height) -> canvas

one whose pixels the nodes can draw on, if this host has shared memory
```

### rows-child

```code
(rows-child width height draw_fn)

the loop of a child that draws rows of a canvas of that size, by
(draw_fn canvas frame y y1) -> num. No rows at all is the app asking if
it is up, with all it needs for that frame made
```

### rows-here

```code
a frame drawn here, all of it
```

### rows-jobs

```code
the jobs of a frame for the nodes, a slice for each of them. More slices than

that was slower when it was timed, a shape near the edge of a slice is worked
on by both sides of it. Or, to ask if they are ready, each of no rows
```

### rows-joined

```code
(rows-joined rows order) -> ((last target hit) ...)

a row for each kind of character, by its number of the order, those side
by side that are alike one, by the last of them; the last kind, the 0,
by itself
```

### rows-said

```code
an answer of a frame
```

### rows-whole

```code
a frame is whole and shown: every so often how long one takes is said
```

### rpad

```code
(rpad form width [str]) -> str
```

### rsa-hash

```code
(rsa-hash hash_name data) -> :nil | str
```

### rsa-mgf1

```code
(rsa-mgf1 hash_name seed len) -> str

the hash of the seed and a count, again and again, len bytes of it
```

### rsa-open

```code
(rsa-open n e signature) -> :nil | (bits em)

the signature to the power e mod n, as bytes as long as n, and how
many bits n has. :nil if the signature is not less than n
```

### rsa-prefix

```code
(rsa-prefix hash_name) -> :nil | str

the DER of the name of a hash, the DigestInfo the digest goes after
```

### rsa-verify-pkcs1

```code
(rsa-verify-pkcs1 n e hash_name digest signature) -> :t | :nil
```

### rsa-verify-pss

```code
(rsa-verify-pss n e hash_name digest signature) -> :t | :nil
```

### rule

```code
a rule is kept as (weights low one fill pairs clauses flat all own), all

worked out here, the once, so that applying a rule is only a matter of
looking. own is how many twelfths of the limit the form may be wide and
still be one line
```

### runs-out

```code
(runs-out draws) -> draws

each of a run a draw of its own, for the nodes
```

### rx-walk

```code
the function of a program's states. A machine is (edge starts states),

the state to begin in at the text's edge, or by the character passed,
and each state (at_edge rows), a row (last target hit)
```

### s-arc

```code
(s-arc cx cy r a0 a1 [steps]) -> items

part of a circle, a stroke, from one angle to another in degrees,
anticlockwise as they grow
```

### s-arc-arrow

```code
(s-arc-arrow cx cy r a0 a1 [h]) -> items

an arc with a head on its end
```

### s-arrow

```code
(s-arrow x y x1 y1 [h]) -> items

a line with a head on its far end
```

### s-box

```code
(s-box x y x1 y1) -> items

a rectangle, filled, its corners as round as a stroke's
```

### s-corners

```code
(s-corners [a b l]) -> items

the four corners of a frame
```

### s-deg

```code
an angle in degrees as the system has angles
```

### s-disc

```code
(s-disc cx cy r) -> items

a circle, filled
```

### s-fill

```code
(s-fill x y x y ...) -> items

a shape, filled, its corners a little round
```

### s-flip

```code
(s-flip items) -> items

top for bottom
```

### s-head

```code
(s-head x y dx dy [h]) -> items

the head of an arrow, at x y, for a line that comes in along dx dy
```

### s-line

```code
(s-line x y x y ...) -> items

a stroke from point to point
```

### s-loop

```code
(s-loop x y x y ...) -> items

a stroke that comes back to where it began
```

### s-map

```code
(s-map items fx fy [fr]) -> items

every point of a thing moved, x by fx and y by fy, and a radius by fr
```

### s-mirror

```code
(s-mirror items) -> items

left for right
```

### s-ring

```code
(s-ring cx cy r) -> items

a circle, its line
```

### s-rrect

```code
(s-rrect x y x1 y1 [r]) -> items

a rectangle with round corners, its line
```

### s-small

```code
(s-small items [s]) -> items

a thing made smaller, kept to the top left, its strokes as thick as
ever. It leaves room for a badge
```

### s-turn

```code
(s-turn items) -> items

across for down, a thing that lies along is made to stand
```

### s3m-pattern

```code
(s3m-pattern data at channels) -> nums

the cells of a pattern unpacked, a row of channels after another: a
byte of which channel and what follows of it, 0 the row's end
```

### s3m-read

```code
(s3m-read data [bare]) -> :nil | song

the song of an S3M's bytes, :nil if they are not one; bare, its
samples' bytes not had
```

### s3m-sample

```code
(s3m-sample data at signed bare) -> sample

an instrument's header and its sample's bytes, signed or not: one not
of a sample, an Adlib's, is of none, and one past the file's end has
no name either
```

### same-size?

```code
(same-size? a b) -> :nil | :t

two sizes, (width height), the same: lists of them, as a canvas's
:constraint is, are not (eql) one another
```

### sbr-analysis

```code
(sbr-analysis data samples) -> ((re im) ...)

the 32 slots of 32 bands of 1024 samples: the newest 320 by the
window, its 5 parts of 64 summed, u, and band k 2 the sum of u n e^(i
pi (k + 1/2)(2n - 1/2)/64). Of n and 63 - n together that is 2 e^(-i 3
pi (k + 1/2)/128) by the DCT-IV of 32 of u n - u 63-n, re, and the
DST-IV of u n + u 63-n, im, a DCT-IV of it backwards by -1 to the k
```

### sbr-apply

```code
(sbr-apply sbr kind chans [alone]) -> (doubles ...)

the 2048 samples of each of an element's channels of 1024, its kind
0 a channel or 1 a pair: each to the QMF bank's bands, its high band
made by the data read, and to samples at twice the rate; with PS, of
a channel alone in its block, the two of it
```

### sbr-assemble

```code
(sbr-assemble sbr data high gains)

the high band of each slot, its gains smoothed over the slots before
unless at a transient, its noise, or its sinusoid, in the slots of
this frame's Y: each slot's bands written into its rows by
(sbr-slot), nothing made
```

### sbr-bands

```code
(sbr-bands start stop n) -> nums

the widths of n bands from start to stop, each the same ratio wider
```

### sbr-channel

```code
(sbr-channel) -> data

what a channel keeps: of the frame before its grid and the last of its
envelope and noise, its filters and the states of its QMF banks
```

### sbr-chirp

```code
(sbr-chirp sbr data)

each noise band's chirp, of how hard it is to be filtered, now and in
the frame before, smoothed
```

### sbr-data

```code
(sbr-data sbr reader kind) -> :nil | :t

a frame's data of a channel or a pair, coupled or not, and its
extensions stepped over
```

### sbr-dequant

```code
(sbr-dequant sbr)

the envelopes and noise floors as levels: of a coupled pair the first
the level and the second the balance, made each side's
```

### sbr-derived

```code
(sbr-derived sbr) -> :nil | :t

the high and low tables, the noise floor's and the limiter's, and the
patches, of the master table and where the high band begins
```

### sbr-dtdf

```code
(sbr-dtdf reader data)

each envelope and noise floor coded in time or in frequency
```

### sbr-envelope

```code
(sbr-envelope sbr reader data channel) -> :nil | :t

each envelope's scale factors, the first of a channel coded in
frequency from a start, else each from the one before it, in time
from the last envelope, its table of the other resolution mapped
```

### sbr-estimate

```code
(sbr-estimate sbr data high) -> (doubles ...)

of each envelope the energy of the high band made, each band's, or
over each band of its table, by the slots of the envelope. Each band's
energy over the slots native, lib/media/lisp.vp media_sbr_energy
```

### sbr-gains

```code
(sbr-gains sbr data maps energies) -> ((gain noise sine) ...)

of each envelope each band's gain, noise and sinusoid, each limiter
band's gains kept to its limit and its energy made what was sent,
native, lib/media/lisp.vp media_sbr_gains
```

### sbr-grid

```code
(sbr-grid sbr reader data) -> :nil | :t

the envelopes in time of a frame of 16 slots, the borders of each and
of the noise floors, and which is the one a transient starts
```

### sbr-grid-copy

```code
(sbr-grid-copy to from)

the second channel of a coupled pair has the first's grid, its own of
the frame before kept
```

### sbr-harmonics

```code
(sbr-harmonics sbr reader data)

which high bands have a sinusoid added
```

### sbr-header

```code
(sbr-header sbr reader)

a header: the spectrum, a reset if that is not as it was, and the
limiter, its bands made again if they are another number
```

### sbr-high

```code
(sbr-high sbr data low alphas) -> ((re im) ...) | :nil

the high band, the bands above kx each a band of a patch filtered by
its prediction and its noise band's chirp, over the slots of the
envelopes
```

### sbr-huff

```code
(sbr-huff sbr reader book) -> value

a code of one of the 10 books, what it stands for
```

### sbr-inverse

```code
(sbr-inverse sbr low) -> (alpha0 alpha1)

of each band below k0 the two terms of its prediction, by its
autocorrelation, each (re im), none of a band too tonal to predict
```

### sbr-invf

```code
(sbr-invf sbr reader data)

how hard each noise band is filtered, the last kept
```

### sbr-limiter

```code
(sbr-limiter sbr)

the bands of the limiter: of the low table and the borders of the
patches, those closer than its bands an octave merged, a patch's
border kept over another
```

### sbr-log2

```code
(sbr-log2 double) -> double

of 1 or more, by halving the step to it, pow being there and log not
```

### sbr-low

```code
(sbr-low sbr data) -> ((re im) ...)

the low band, each of 32 bands its 40 slots: 8 of the frame before and
the 32 of this one, below kx and kx before
```

### sbr-mapping

```code
(sbr-mapping sbr data) -> :nil | ((orig noise sines) ...)

of each envelope, each band of the high band its level, its noise
floor's, and if a sinusoid is in its band, of those added; which are
added, of the frame before too, kept
```

### sbr-master

```code
(sbr-master sbr) -> :nil | :t

the master table, the borders of the bands of the high band, k0 to k2
```

### sbr-new

```code
(sbr-new rate [ps]) -> sbr

of an element of a core of a rate, the SBR at twice it, till its first
header only the banks; with ps, parametric stereo makes two of its one
```

### sbr-noise

```code
(sbr-noise sbr reader data channel) -> :nil | :t

each noise floor's levels, as the envelopes are
```

### sbr-off

```code
(sbr-off sbr)

back to the banks alone, as when a frame's data is wrong
```

### sbr-patches

```code
(sbr-patches sbr) -> :nil | :t

the patches, each the bands below it that a run of bands above is
copied from, to the top of the high band
```

### sbr-read

```code
(sbr-read sbr reader crc byte_count kind) -> bits

the SBR of a fill element of bytes, the reader past its 4 bits of
type, of the element of a kind before it, 0 a channel, 1 a pair: its
header if it has one, the tables made again if that says, and its
data. How many bits it took, a wrong frame turns SBR off
```

### sbr-round

```code
(sbr-round double) -> num
```

### sbr-runs

```code
(sbr-runs table count values kx) -> doubles

48 doubles from kx: of each of count bands of the table, its value over
its run, 0 below its first and above its last
```

### sbr-sums

```code
(sbr-sums start widths) -> nums

the borders of bands of widths from start
```

### sbr-synthesis

```code
(sbr-synthesis data slots) -> doubles

the 2048 samples of the 32 slots of 64 bands: each slot's 128 of its
bands newest in v, its 10 parts by the window, summed. Of the sum of
the re by cos and the im by sin of pi (k + 1/2)(2n - 255)/128, over
64, a and b, v n is a - b, v 127 - n is -a - b. The 255 is 2 pi (k +
1/2) less than (n + 1/2)(k + 1/2), so a is the DCT-IV of 64 of the re
over -64, b the DST-IV of the im, a DCT-IV of it backwards by -1 to
the n, over -64. The window's sum native, lib/media/lisp.vp
media_window, as MP3's: v a ring of 2048, its newest 1280 used, the
128 of a slot put in front of them, nothing moved
```

### sbr-tables

```code
(sbr-tables)

the books made native tables, the window, the noise and what the
banks take, made the once. The banks are DCT-IVs, of 32 and of 64,
(sbr-analysis) and (sbr-synthesis) say how, and the analysis's
twiddle after, 2 e^(-i 3 pi (k + 1/2)/128), its cos and its sin
```

### sbr-x

```code
(sbr-x sbr data low) -> ((re im) ...)

the 38 slots of 64 bands, 32 to the synthesis and the 6 after to the
hybrid filters of PS: the low band, and the high band made, of the
frame before for the slots its last envelope runs into this one
```

### scan-kids

```code
(scan-kids node) -> nodes

what is in a form, its comments and empty lines left out
```

### scan-line

```code
(scan-line body instr) -> (tokens instr)

the tokens of a line as (kind start end), as the Lisp reader would see
them. instr is the class of the closing char if in a string.
```

### scan-make

```code
(scan-make) -> str

which make of this file and of what it stands on, worked out once a node
```

### scan-name

```code
(scan-name node path) -> str

a name a form is given: a string without its quotes, a quoted symbol
without its quote, the path of a (path-to-absolute "name")
```

### scatter

```code
(scatter map|set [key]|[key val] ...) -> map|set

scatter a list of [key]|[key val]
```

### scatter-place

```code
(scatter-place place [index val] ...) -> place

a new place, as that one with those parts set
```

### scene-pipeline

```code
the two shaders a scene is drawn with, assembled the first time. Or

those of an object that has two of its own, their files
```

### scenery-images

```code
(scenery-images round lo hi) -> (doubles ...)

how far on a box is to be put as well as where it is, itself first: a round for
each side of the world it is over
```

### scenery-run

```code
(scenery-run (lo hi ...) (thing ...)) -> (rows links things)
```

### screen-children

```code
(screen-children) -> (view ...)

the views of the screen, the windows, the mouse, the wallpaper. Not one
that stands where a view was hidden, (. view :hide), in gui/view: a
plain View, hidden, there till the frame is drawn so what was under the
view is drawn again, and freed with the frame. It is no window and has
no owner of its own, to be closed, told of a theme or a new size
```

### script-forms

```code
(script-forms str) -> (form ...)

as edit reads one
```

### script-own

```code
(script-own forms) -> (sym ...)

the variables a script makes, by (defq), a (bind) and the arguments of a (lambda)
```

### script-refuses

```code
(script-refuses str) -> :nil | str

why a script of edit is not run, :nil if it may be
```

### secrets-hide

```code
(secrets-hide text) -> text
```

### seq?

```code
(seq? form) -> :t | :nil
```

### session-answer

```code
(session-answer session text ((id name given) ...)) -> session

what it said, and the tools it called
```

### session-drop

```code
(session-drop home id)

gone for good
```

### session-file

```code
(session-file home id) -> path
```

### session-ids

```code
(session-ids home) -> (id ...)

those kept there
```

### session-load

```code
(session-load home id) -> session
```

### session-messages

```code
(session-messages session about) -> (message ...)

all of it as a server is to have it, what it is told of itself first
```

### session-new

```code
(session-new id) -> session
```

### session-outputs

```code
(session-outputs session ((id text) ...)) -> session

what came of the tools it called, one that is not among them never run
```

### session-save

```code
(session-save home session) -> session
```

### session-trim

```code
(session-trim session) -> session

what commands printed is let go of once there is too much, all of it at once, as what a server has read of a talk
it need not read again till some of it is changed, but never that of what was asked last
```

### session-waits

```code
(session-waits session) -> (id ...)

the tools it called that have no answer yet: each is to have one before anything else is said
```

### session-words

```code
(session-words session words) -> session

something said to it
```

### set-focus-id

```code
the view the keys are for: the text field clicked last, till a click

out of it or it is gone from the screen, else the one the mouse is on
```

### setoffset

```code
adjust text offset, so the cursor is in the room there is for text
```

### sfx-ask

```code
(sfx-ask op voice sound opts)

what is asked of a voice, with all that was said of it
```

### sfx-change

```code
(sfx-change voice [:volume v :pan p :pitch n]) -> :nil | voice

a voice that is playing, over its envelope, or a stream by its handle,
its volume and pan: come to over a moment, not a step. Nothing if it
has ended
```

### sfx-fade

```code
(sfx-fade off right near fade) -> (heard side)

how loud a sound is, 1 as near as near, and less as it is further, by as
much each step, till it is gone fade further off; and which side it is
on, (sfx-side)
```

### sfx-free

```code
(sfx-free sound)

a sound let go of, stopped if it is playing and was the last hold of
it, nothing if :nil
```

### sfx-heard

```code
(sfx-heard off right half) -> (heard side)

how loud a sound is, half as loud so far off as half, its :volume, 1
where it is made, and which side it is on, (sfx-side)
```

### sfx-hold

```code
(sfx-hold voice sound [as (sfx-play)]) -> :nil | voice

a sound kept going, round and round, till it is let go, (sfx-release):
voice :nil a new one, else the one this gave, started if it is not
playing and made as said if it is. Said again each frame, or now and
then, as it changes: what is not heard of for a second is let go, its
app has gone or stands still. One with a volume of 0 takes no place
among the voices
```

### sfx-load

```code
(sfx-load file) -> :nil | sound

a recording, a .wav, loaded by the host to be played, the one of it
however many load it, let go of by (sfx-free); :nil if it can not be,
or there is no service
```

### sfx-play

```code
(sfx-play sound [:offset s :duration s :delay s :adsr (a d s r) :volume v :pan p :pitch n]) -> :nil | voice

a sound played and forgotten: the whole of it, as it is, or from
offset, seconds into it, round from its end if past that; for duration
seconds, run round from its end to its start as often as that takes;
begun delay seconds from now; its envelope within its duration, attack,
decay, sustain, 0 to 1, and release, dying away as a sound does; as
loud as volume, 1 as it was made; from pan, -1 the left to 1 the right; at pitch, 1 as it was made,
2 an octave up. The voice, to change it as it plays; :nil, no sound or
no service
```

### sfx-release

```code
(sfx-release voice [seconds]) -> :nil | voice

a voice let go to die away over its release, or so many seconds
```

### sfx-side

```code
(sfx-side off right) -> (side far)

which side a sound is on, -1 left to 1 right, its :pan, off the way
to it from who hears it and right the way to their right, a length of
1, both doubles; and how far off it is. One nearer than 1 is brought to
the middle the nearer it is, not flung from side to side as it passes
```

### sfx-stop

```code
(sfx-stop voice) -> :nil | voice

a voice stopped at once, eased over so little it does not click
```

### sfx-voice

```code
(sfx-voice) -> voice

a number for a voice, no other task's. Who plays it names it, so it is
known at once, with no answer to wait for
```

### sh-block

```code
statements in a scope of their own. A block can have blocks in it, and

they are done here one at a time, with a list as the stack of those
that are part done, as (flatten) does it. A frame is a block: its
forms, how far through them it is, its statements so far, how long
syms was when it began, and what is to be made of it when it is done
```

### sh-buffer-order

```code
a program's buffers as a GPU binds them, those it reads then those it

writes, each in the order the program has them
```

### sh-cond

```code
(sh-cond forms) -> forms

each cond in the forms, at any depth, made the ifs it is, so a back
end sees only ifs. A walk, a place at a time, each form it goes into a
copy, as the source may be a constant
```

### sh-cond-if

```code
a cond as ifs: the first test's forms a progn, else an if of the next,

and so on, a :t clause, which must be the last, the else of them all
```

### sh-const-int

```code
a loop bound, an int literal or an int constant
```

### sh-decimal

```code
a number with a point, 0.5, is a 16.16 fixed to the Lisp reader, good to

4 decimal places, so that is what it is rounded to. One that needs more
is a float, 3.1415927f, its own digits, or if it is to have more than a
float has, for the CPU, a str, taken as it stands
```

### sh-double-to-float

```code
(sh-double-to-float num) -> num

the bits of the nearest float, as a number, for a constant of the code
```

### sh-enums

```code
(sh-enums form)

the names of an (enums) or a (bits), as Lisp has them, each its number
wherever it is met: so a file of them is imported by a shader and by the
Lisp that fills its buffers, and neither writes a number. The macro itself
makes them, under a name no one has, so those of an app that calls this
are not in its way
```

### sh-expr

```code
an expression, checked and typed. One can have others in it to any

depth, and no function here calls itself: what is still to be done is
a list, the next thing last, an expression or the making of one whose
args are done, and what has been made so far is another
```

### sh-float

```code
(sh-float num) -> float

the nearest float, of a double, a float, a fixed rounded as a float
literal of the language is, or an int
```

### sh-float-to-double

```code
(sh-float-to-double num) -> double

a double from the bits of a float
```

### sh-fold

```code
(sh-fold node fnc) -> value

what a back end makes of an expression, from the bottom up. fnc is
(lambda (node args) ...) -> value, called for each node with what was
made of those under it, in order. A back end's own function for an
expression then calls nothing that calls it, the walk is here, with a
list as the stack of what is still to do, as (flatten) does it
```

### sh-gather

```code
the text of each file a file imports, and of what they import, before

its own, onto out, each file once, or once a name it is imported as,
(import path name), each @ of it that name, so one reader of a map is
as many as there are maps. A file of a library, lib, has only
functions, consts and globals and no main. todo is the files that are
on their way, each importing the next
```

### sh-gather-open

```code
(sh-gather-open file lib [as]) -> a file on its way, +sh_gather

as the name it is imported under, each @ of it that name
```

### sh-group-size

```code
how many threads of a kernel are a group, on this node's GPU
```

### sh-lanes?

```code
has each thread of this node's GPU the two numbers of a matrix that (shader-msl-product) goes by, tried the once
```

### sh-lift

```code
(sh-lift form out) -> :nil | (form ...)

an if or a progn in an expr of a statement gives its value there, as
in Lisp, a cond too, made ifs. The statement is made statements that
do the same: that form first, its value put in a local, then the
statement with the local where the form was. The local is new, a name
no source can have, given its type by the first value put in it,
(sh-stmt), and its defq is onto out now, before them. A (return form)
or a (setq name form) is the form, each of its values returned or set
as it comes, no local. A defq or a setq of more than one pair is made
one of each first, as a later pair can use an earlier. Each expr is
looked through, the first such form in the order they are worked out
taken: the others are taken as the statements are done in turn.
:nil if there is none
```

### sh-literal

```code
default, min or max of an input
```

### sh-matrices?

```code
is this a product, or runs of numbers, that this node's GPU has matrices and sums over 32 threads for: Apple's own have, those of other makers in a Mac have not
```

### sh-name

```code
a new name must be a plain symbol, and must not hide anything
```

### sh-op-type

```code
result type of a built in op, or :nil if the types are wrong
```

### sh-pack-input

```code
an input given into a block, by its name, if the program has it; a

vector given as no sequence is none, not its default
```

### sh-pack-plan

```code
(sh-pack-plan program) -> (defaults fields)

what packs the inputs of a program, made the first time and kept in
it: a block with the default of each input in it, and where each is
and of what type, by its name
```

### sh-pack-val

```code
a value into a block, where its input is. A vector of doubles or of

floats goes in whole, made floats by the one call, (nums-convert), and
written by one; of any other kind a number at a time, a fixed rounded
as a literal of the language is. A matrix is a row at a time, the block
has it a column at a time
```

### sh-params

```code
(sh-params params form) -> ((name type) ...)

a function's params, each type then the names of that type,
(:vec3 p n :float by)
```

### sh-pixel-only

```code
for a back end that has not got the vertex stage yet. It has only

pixel shaders with no varyings and no matrix in them
```

### sh-product-block

```code
(sh-product-block form) -> (lines rows)

how big a block of a (defproduct) is
```

### sh-product-bytes-main

```code
the main of that one
```

### sh-product-bytes?

```code
is that a (defproduct) by a matrix of bytes
```

### sh-product-main

```code
the main of a product that puts its sums in that buffer, of all its blocks or of those wanted, its names ones that a

source is not likely to have
```

### sh-range-at

```code
the offset of a kernel's range in the inputs block
```

### sh-returns?

```code
does every path through the block end at a return ? The arms of an

if that is last are blocks to ask it of in turn, on a list
```

### sh-shared

```code
(sh-shared form)

the names of a (defq) outside any function, as Lisp has them, for a file
that is imported by both: each a number, whole an int and with a point a
float, that may be worked out of the names before it
```

### sh-shares

```code
(sh-shares) -> ((name ...) (num ...))

the names shared with Lisp so far, and what each is there
```

### sh-stmt

```code
a statement, checked and typed, onto out. One that has blocks in it

does not do them, a function that calls itself has no stack to spare.
It leaves each on frames for (sh-block) to do next, with what is to
be made of it when it is done
```

### sh-swizzle

```code
component indices of a swizzle like :xyz or :rgb
```

### sh-tail

```code
the last form of a function is its value, as in Lisp, so if it is not

a statement it is returned. The back ends still see a return, they are
statement languages
```

### sh-tails

```code
(sh-tails form head [strict]) -> form

the last form of what gives a value is that value, as in Lisp, and so
for the last form of each arm of an if that is last, and of a progn
that is last: each such form made the statement (head ... form), a
(return form) or a (setq name form). An arm can be an if again. Each
form that is to be looked at is a place, a list and where in it, on a
list of those still to do. strict, every way through must give a
value or leave: an if with no else, an empty progn, a when, a for or
a statement that sets something, last, is refused
```

### sh-text-block

```code
(sh-text-block block indent type name expr)

the lines of a block, for a back end of C like text, onto the lines
of whoever calls. type, name and expr are the back end's own, of a
type, a name and an expression. An if and a for have blocks in them:
what is still to come is a list, the next thing last, a statement and
how far in it is, or a line that closes what was opened before it
```

### sh-turns-main

```code
the main of that one, of those of its functions that there are, (has name)
```

### sh-turns-team

```code
how many runs go together there: short ones fill a thread's registers by a few
```

### sh-turns?

```code
is what (shader-product) says of a kernel that is runs of numbers
```

### sh-zero

```code
a value of a type to start a local at, a vector of one 0.0
```

### sha256

```code
(sha256 data) -> str

the hash of a str, 32 bytes. One of no more than +sha256_slice blocks
is padded and given to the native code the once: a store hashes names
and lines by the hundred thousand, and the ctx of each was most of it
```

### sha256-add

```code
(sha256-add ctx data) -> ctx

more of what is being hashed
```

### sha256-end

```code
(sha256-end ctx) -> str

the hash of all that was added, 32 bytes. The ctx is done with.
```

### sha256-start

```code
(sha256-start) -> ctx

a hash with nothing in it yet. The state, the first 32 bits of the
fractions of the square roots of the first 8 primes, the bytes that
do not yet make a block, and how many bytes there have been.
```

### sha384

```code
(sha384 data) -> str

the hash of a str, 48 bytes
```

### sha384-end

```code
(sha384-end ctx) -> str

the hash, the first 48 bytes of what SHA-512 ends with
```

### sha384-start

```code
(sha384-start) -> ctx

SHA-384 is SHA-512 from another state, the first 64 bits of the
fractions of the square roots of the 9th to the 16th primes, added
to as SHA-512 is, (sha512-add)
```

### sha512

```code
(sha512 data) -> str

the hash of a str, 64 bytes
```

### sha512-add

```code
(sha512-add ctx data) -> ctx

more of what is being hashed
```

### sha512-end

```code
(sha512-end ctx) -> str

the hash of all that was added, 64 bytes. The ctx is done with.
```

### sha512-start

```code
(sha512-start) -> ctx

a hash with nothing in it yet. The state, the first 64 bits of the
fractions of the square roots of the first 8 primes, the bytes that
do not yet make a block, and how many bytes there have been.
```

### shader-attrs

```code
(shader-attrs program) -> ((name type) ...)

what a vertex shader reads of each vertex, and then of each instance,
(definstance)
```

### shader-buffers

```code
(shader-buffers program) -> ((name type access) ...)

the buffers of a kernel or a pixel shader, in the order it has them. A
GPU binds those it reads and then those it writes, (sh-buffer-order)
```

### shader-compile

```code
(shader-compile forms [head_only]) -> program

with head_only only what a caller of a ready made function needs is
taken, the inputs, the attrs and varyings, the kind, and what each
function gives and takes. No body is read or checked, and the consts
and globals are :lazy. (shader-full) reads the rest when it is wanted.
```

### shader-const

```code
(shader-const program name) -> :nil | num | str

what a constant of a program is, if it is a number written there: an
int a num, a float the str of its decimal
```

### shader-dim

```code
(shader-dim type) -> :nil | 2 | 3 | 4
```

### shader-double

```code
(shader-double num) -> double

a fixed is rounded as a float literal of the language is
```

### shader-exact

```code
(shader-exact program) -> :t | :nil

is a pixel shader's colour a number, (defexact), how far off a thing
is packed in a map of the shade say: the GPU draws it a sample a
pixel, hidden by what is nearer as ever, and puts it there as it is,
never the mean of four, which of a near thing and a far one is
neither. All of a frame or a pass is so, or none of it
```

### shader-from-text

```code
(shader-from-text str) -> program

as (shader-load), from the text of a file that imports nothing, one
read from wherever it is, by @Source say
```

### shader-full

```code
(shader-full program) -> program

a program with all of it there. One that was loaded with only its
head has the rest read and checked now, into the same program
```

### shader-func

```code
(shader-func program name) -> (name type ((name type) ...))

a function of a program that Lisp can call
```

### shader-funcs

```code
(shader-funcs program) -> ((name type ((name type) ...)) ...)

the functions of a program, what each gives and takes
```

### shader-glsl

```code
(shader-glsl program) -> str
```

### shader-glsl-pair

```code
(shader-glsl-pair vertex pixel) -> (vertex_text fragment_text)

a vertex shader and a pixel shader that go together, to draw
triangles with, as a vertex shader and a fragment shader of GLSL.

The vertex shader has each attr of a vertex as an attribute, and each
of its varyings as a varying, of the same names, and its inputs as
uniforms. A varying it does not set is 0. Where it puts a vertex is
gl_Position as it is, z of -1 to 1 in view is what GL has.

The fragment shader has the varyings the pixel shader reads, by name,
and its inputs as uniforms. The frag coord is GL's own, y up. A pixel
whose alpha is under 1 in 255 is not drawn. The color leaves with its
alpha multiplied in, for a target that is blended that way.

An input the two both have, of the one name, is the one uniform, as
GL links them, and both are given the same precision so that it can.
```

### shader-gpu-batched

```code
(shader-gpu-batched program kernel block from to (buffer ...)) -> str

the kernel over a range as one of a list for (gpu-batch), all as (shader-gpu-run) has it
```

### shader-gpu-buffers

```code
(shader-gpu-buffers program (buffer ...)) -> (buffer ...)

those a program is given, in the order its kernel has them, what it reads and then what it writes
```

### shader-gpu-code

```code
(shader-gpu-code program) -> :nil | (code layout)

the kernel's code for this node's GPU, MSL or SPIR-V, and its layout
as (gpu-kernel) takes it, :nil if it has none
```

### shader-gpu-dispatch

```code
(shader-gpu-dispatch program kernel block from to (buffer ...)) -> :nil | ticket

the kernel given to the GPU for each index from to to, not waited for:
what is given after it goes after it on the GPU's one queue, so a chain
of kernels needs a wait only at its end, (gpu-wait), or a read of what
they wrote. Each ticket is let go of by (gpu-take) once it is done. :nil
for no indices, or a kernel that did not build. block, bufs as
(shader-gpu-run) has them
```

### shader-gpu-groups

```code
(shader-gpu-groups program from to) -> (x y z)

the groups of threads that are all of a range
```

### shader-gpu-kernel

```code
(shader-gpu-kernel program) -> :nil | kernel

the kernel for this node's GPU, :nil if it has none. It is built on
a thread of the host, (shader-gpu-run) waits for that
```

### shader-gpu-kernel-tried

```code
(shader-gpu-kernel-tried program) -> :nil | kernel

the kernel for this node's GPU, if this machine's GPU builds it in a
while, (shader-gpu-try), else :nil, and it is run on the CPU,
(shader-run). An app with many of them may have them tried side by side
first, a (shader-gpu-try) each in tasks of their own
```

### shader-gpu-pair

```code
(shader-gpu-pair vertex pixel [cull flat]) -> :nil | pair

a vertex shader and a pixel shader that this node's GPU can draw
triangles with, (gpu-draw). :nil if it has none. With cull a triangle
that faces away is left out, :front those that face us, and a cull of
:flat is none and flat. A flat pair
has no depth buffer and puts what it draws where it goes, not over
what is there: for a frame that is all a pixel shader, which can then
be drawn some rows at a time, and it is a sample a pixel: a long shader of
a pair that is not flat may be run for each of its four, on an M4 four times
as slow. A pixel shader seen through, (defseen),
is hidden by what is nearer but hides nothing, (shader-seen). A vertex
shader whose depth is reversed, (defreversed), has nearer greater,
(shader-reversed). A pixel shader whose colour is a number, (defexact),
is a sample a pixel, (shader-exact). A pixel shader that reads buffers, (defbuffer), is
for a host that can, :nil on one too old. The host builds it on a thread of its own. It is let go of with
(gpu-pair-free)
```

### shader-gpu-run

```code
(shader-gpu-run program kernel block from to (buffer ...)) -> :t | :nil

the kernel run for each index from to to, and waited for, the other
tasks of the node have their turns meanwhile. block is the inputs, as
(shader-pack) makes them, and bufs a GPU buffer for each buffer, in
the order the program has them. Nothing is bounds checked, so each
must be long enough, 4 bytes to an element
```

### shader-gpu-run-paced

```code
(shader-gpu-run-paced program kernel block from to (buffer ...) pace) -> :t | :nil

as (shader-gpu-run), the indices given to the GPU a piece at a time,
each waited for, so the GUI has its turn between. pace is a list of
the one number, how many indices a piece is, which the caller keeps
from run to run: each piece is timed, and the next sized to what the
GPU does in about a tick of the GUI. A fast GPU is soon given all of
them as the one piece
```

### shader-gpu-try

```code
(shader-gpu-try program) -> :nil | (text layout)

what this node's GPU builds the kernel of, (shader-gpu-code), if this
machine's GPU builds it in a while, else :nil. A GPU's
driver may take minutes and all the memory there is to build a big
kernel, the Pi 4's the reef's field, and the build of it in a node can
not be stopped. So the first time a machine meets a kernel it is built
in a process of its own, lib/gpu/kernel_trial.lisp, one node of the
machine at a time, under a lock, and that process is killed if it is
not done in +sh_trial_budget: what was found is kept, of the kernel's
code and the kind of GPU, cache/gpu_ways/, and every node of the
machine goes by it, so a kernel is run the one way on a machine. One
that was built is in the driver's own cache, and quick to build again
```

### shader-instance-expand

```code
(shader-instance-expand vertex verts inst) -> floats

a mesh of a vertex shader with instance attrs, (definstance), and the
mesh of its instances, as one mesh, every vertex of it for each
instance in turn with that instance's after it: what the nodes draw,
the native code reading a vertex's attrs and an instance's as one,
where a GPU draws the mesh once for each instance
```

### shader-instances

```code
(shader-instances program) -> ((name type) ...)

what a vertex shader reads of each instance it is drawn as, the last
of its attrs, (definstance): a draw of it is of a mesh and a mesh of
its instances, each drawn as all of the mesh, (gpu-draw-frame)
```

### shader-key

```code
(shader-key text) -> str

what a source is known by, a hash of it. The native code made from a
source is kept under its key, so a source that has been met before
is found again without a line of it being read
```

### shader-layout

```code
(shader-layout program) -> (size (name type offset) ...)
```

### shader-load

```code
(shader-load file) -> program

a program from a file, and what it imports, (shader-text). Only its
head is read, and a hash of it taken, which is what its native code
is kept under. The rest is read and checked when a back end has to
make something from it, (shader-full), so a file whose native code is
there already costs a hash and a few lines
```

### shader-make

```code
(shader-make files) -> str

which make of a back end this is, a hash of the files it is written
in, 8 hex digits. It is part of the name of all that a back end
keeps, so that a change to the back end is a change of name, and
what the old one made is not found. Worked out once by a task.
```

### shader-mesh-send

```code
(shader-mesh-send msg verts)

answer a child that asked for a mesh, msg is what came to the ask
mailbox, verts the vertices of the mesh as a str, (shader-verts-str)
```

### shader-msl

```code
(shader-msl program) -> str

the entry point is fragment_main
```

### shader-msl-kernel

```code
(shader-msl-kernel program) -> str

the entry point is kernel_main, a thread for each index of the range
of the block, from the first, those past its end do nothing
```

### shader-msl-pair

```code
(shader-msl-pair vertex pixel [flat]) -> (vertex_text fragment_text)

a vertex shader and a pixel shader that go together, to draw
triangles with. The entry points are vertex_main and fragment_main.
A pixel that is clear is thrown away, so it is not in the depth
buffer; of a flat pair, which has none, it is drawn, clear.

The vertex function takes the attrs of a vertex as [[attribute(n)]],
in the order the shader has them, and its inputs at [[buffer(0)]].
What it hands on is each of its varyings, [[user(locn n)]]. Where it
puts a vertex has z of -1 to 1 in view, a GPU of this kind has 0 to
1, so z is moved as it leaves.

The fragment function takes the varyings the pixel shader reads, by
the place each has in the vertex shader's list, its inputs at
[[buffer(0)]], and the size of the target at [[buffer(1)]], from
which, and where the pixel is, comes the frag coord, y up, and after
it the jitter of the frame, (jitter). A pixel
whose alpha is under 1 in 255 is not drawn. The color leaves with its
alpha multiplied in, for a target that is blended that way.
```

### shader-msl-product

```code
(shader-msl-product program) -> str

a kernel that is a product, (defproduct), as Apple's GPUs are quickest at it. The entry point is kernel_main, a group of
(msl-product-threads) for each block
```

### shader-msl-turns

```code
(shader-msl-turns program) -> str

a kernel that is runs of numbers, (defturns), with sums over threads. The entry point is kernel_main, a group of
+turns_lanes for each few runs
```

### shader-msl-vertex

```code
(shader-msl-vertex) -> str

the vertex shader that goes with every fragment shader, one triangle
that covers the target. Its uniform is the size of the target, and it
gives each pixel its frag coord, with y up. The entry point is vertex_main.
```

### shader-pack

```code
(shader-pack program [((name val) ...)]) -> block

a value not given is the default of the input. A float can be a
double, a fixed or an int, a vector is a sequence of them: a doubles
or a floats is the quickest. A name given twice is its first, so
they are gone through from the last; one the program has not is
passed over
```

### shader-pair

```code
(shader-pair vertex pixel) -> (vertex pixel)

a vertex shader and a pixel shader that go together. Every varying
the pixel shader reads must be one the vertex shader has, of the same
type. The vertex shader may have more, they are not used.
```

### shader-pair-text

```code
(shader-pair-text vertex pixel by ext make [kind]) -> (vertex_stage fragment_stage)

the two stages of a pair, kept, both made if either is not there.
The fragment stage is written last, so if it is there both are. What
is kept of another make goes, the first time. kind is a word for a
pair made another way of the same two shaders, kept beside it
```

### shader-picture

```code
(shader-picture file [side]) -> canvas

a picture file for a shader to read, its pixels in shared memory if the
host has it, so the nodes that draw a strip each all read the one copy,
(shader-strip-picture); rescaled to a square of side pixels if that is
given, as a GPU likes a picture best
```

### shader-pixel-kernel

```code
(shader-pixel-kernel file) -> :nil | program

the kernel of a pixel shader's file, :nil if it has no main of a pixel
shader to make one of. Its inputs are the shader's own, then tile_x
and tile_y, the top left of the tile in the frame, y down as a canvas
has it, tile_w its width, and tile_top the height of the frame. Its
one buffer is the tile's pixels, an int each. It is run over as many
indices as the tile has pixels
```

### shader-product

```code
(shader-product program) -> :nil | (num name num num [name name])

of a kernel that is a product, (defproduct), how many numbers each sum is of, the buffer they go in, and the lines and
the rows of a block. Of one by a matrix of bytes the buffers of its lines and its bytes too. Of one that is runs of numbers,
(defturns), how long one is, its buffer, how many go together, 1, :turns and the buffer of what is told or :nil
```

### shader-range

```code
(shader-range program block from to) -> block

the range of a kernel's run, its first index and the one past its last
```

### shader-read

```code
(shader-read stream) -> forms
```

### shader-repack

```code
(shader-repack program block had vals) -> block

vals packed as (shader-pack) packs them, from the block had was packed
to: of the same names in the same order, only those whose value is not
the very same object packed, over a copy of the block, the block itself
if there are none, else packed whole. Draws one after another, as many rocks, most of whose inputs
are the very same, the view, the eye, are packed the quicker. An
input whose name is given again before it packed, the one before is
packed again, so the first still wins
```

### shader-reversed

```code
(shader-reversed program) -> :t | :nil

is a vertex shader's depth reversed, (defreversed): what it gives as
z over w is 1 at the near plane and 0 at the far, (view-lens) with
:reversed, and is handed on as it is, so a float depth buffer keeps
near the same share of a distance near and far, where the other way
round, -1 near to 1 far, leaves far off with steps of centimetres.
Nearer is greater, the depth buffer starts at 0, and every pair of a
frame that is drawn by depth is the one way or every the other
```

### shader-run

```code
(shader-run program native kernel ((name val) ...) from to (vector ...) [slice]) -> :t

the kernel run for each index from to to, on the GPU of the node if
kernel, (shader-gpu-kernel), a piece at a time, each sized to about a
tick of the GUI, which shares the GPU, (shader-gpu-run-paced), the pace
of each kernel kept from run to run; else native on the CPU,
(shader-vp-kernel), slice indices at a time, the node's other tasks
given a turn between.
bufs a Lisp vector each, a floats or the like, in the order the program
has its buffers: those it reads given it, those it writes written by it.
A machine runs its kernels on its GPU, or on its CPU if it has none,
never some of each: the two are not the same in the last places of a
float, but each gives the one numbers every time
```

### shader-seen

```code
(shader-seen program) -> :t | :nil

is a pixel shader seen through, (defseen): on the GPU what it draws is
hidden by what is nearer, drawn before, but hides nothing drawn after
it, so specks seen through, a trail, blend whichever order they are
drawn in, back to front or front to back
```

### shader-size

```code
(shader-size type) -> 1 | 2 | 3 | 4 | 16

how many numbers a value of the type is
```

### shader-spirv

```code
(shader-spirv program) -> str

the entry point is fragment_main
```

### shader-spirv-kernel

```code
(shader-spirv-kernel program) -> str

the entry point is kernel_main, a thread for each index of the range
of the block, from the first, those past its end do nothing. The
block is set 2 binding 0
```

### shader-spirv-pair

```code
(shader-spirv-pair vertex pixel [flat]) -> (vertex_module fragment_module)

a vertex shader and a pixel shader that go together, to draw
triangles with. The entry points are vertex_main and fragment_main.
A pixel that is clear is thrown away, so it is not in the depth
buffer; of a flat pair, which has none, it is drawn, clear.

The vertex module takes the attrs of a vertex at locations, in the
order the shader has them, and its inputs as a block, set 1 binding
0. It hands on each of its varyings, at a location. Where it puts a
vertex has z of -1 to 1 in view, a GPU of this kind has 0 to 1, so z
is moved as it leaves.

The fragment module takes the varyings the pixel shader reads, at
the place each has in the vertex shader's list, its inputs as a
block, set 3 binding 0, and the size of the target, set 3 binding 1,
from which, and where the pixel is, comes the frag coord, y up, and
after it the jitter of the frame, (jitter). A
pixel whose alpha is under 1 in 255 is not drawn. The color leaves
with its alpha multiplied in, for a target that is blended that way.
```

### shader-spirv-vertex

```code
(shader-spirv-vertex) -> str

the vertex shader that goes with every fragment shader, one triangle
that covers the target. Its uniform, set 1 binding 0, is the size of
the target, and it gives each pixel its frag coord, with y up. The
entry point is vertex_main.
```

### shader-stage

```code
(shader-stage program) -> :pixel | :vertex | :func | :kernel
```

### shader-stage-of

```code
(shader-stage-of program field) -> val

a field of what a program is, +stage
```

### shader-strip

```code
(shader-strip vfile pfile ask shared width height y y1 cull draws [target fill_argb passes]) -> job

the job for rows y to y1 of a frame of that width and height. ask
is the mailbox a child asks for a mesh at, shared the key of the
pixels, (canvas-key). draws is a list of (mesh vblock pblock [y y1
tfiles sfiles]), the number of a mesh, or (mesh inst), that and the
number of the mesh of its instances, (definstance), the blocks of (shader-pack) for
the two shaders, the rows of the frame the mesh may be on, if the app
knows, all of them if not, a list of the textures of the pixel
shader, if it has any, in the order it has them, each of
(shader-strip-texture), then its buffers, each of
(shader-strip-buffer), and the files of a vertex and a pixel shader
of its own, a list of the two, for a thing that is not drawn with
vfile and pfile: they have the inputs those have. A draw's instances
may be carried by the draw itself, (mesh floats), each frame, a thing
that moves, in place of the number of a mesh of them. target is of (canvas-target), for the GPU's
child: it draws there if it is on the node the ask mailbox is of.
fill_argb is the color a child of the CPU fills the rows with first, the
color the frame is cleared to: a translucent thing drawn twice over a
strip not filled first is laid over itself. passes, for the GPU's
child, is a list of (name width height cull draws [jitter]), each
drawn before the frame into a target the child keeps by name, its
draws as draws are, each with files of its own; a draw of the frame
names it as a picture "p " and the name. draws :same is those of the
pass before, not sent again, and jitter, (dx dy) doubles, moves all
of the pass a part of a pixel, (jitter), a sub-frame
```

### shader-strip-buffer

```code
(shader-strip-buffer buf gen) -> str

a buffer of a pixel shader as a strip names it, for a :buf, a block of
shared memory. gen is one more each time what is in it changes, and
the GPU's child copies it to the GPU afresh. It is not to be changed
while a frame that names it is still to be drawn
```

### shader-strip-picture

```code
(shader-strip-picture canvas) -> canvas

a picture the children of a farm can read, a canvas of the same
pixels in shared memory, in place of one whose pixels are its own,
before its (:swap). The canvas given if they are shared already, or
the host has no shared memory
```

### shader-strip-texture

```code
(shader-strip-texture canvas) -> :nil | str

a picture as a strip names it, for a canvas whose pixels are in
shared memory, (canvas-shared). :nil if they are not, the children
of a farm can not reach them. A picture drawn again, Armour's
damage.inc, has the generation of it, its :picture_gen, after,
one more each time, and the GPU's child copies it to the GPU afresh
```

### shader-sweep

```code
(shader-sweep letters makes) -> :t

what a back end keeps in lib/gpu/jit/ is named a letter of its own,
its make, 8 hex digits, and then the program. Kept by another make
it is never found again, so it goes: every file of these letters
whose make is not one of these is removed. Once for a task for each
set of makes, the first time it is asked
```

### shader-text

```code
(shader-text file) -> str

the source of a shader as it is read: the files it imports, (import
path), and those they import, each once, before its own. A path is
from the root, or with ./ from the folder of the file. Its hash is
its key, so a change to a file it imports is a change of key
```

### shader-texture

```code
(shader-texture pixmap) -> (width height pixels)

a picture as the Lisp back end reads one, its pixels a str, row by
row, the top row first, each a 32 bit argb as the pixmap has them
```

### shader-texture-mips

```code
(shader-texture-mips program) -> mask

a bit for each picture a pixel shader reads filtered, by where it is
in its textures, (deftexture name :mip): the GPU reads it blended
from its pixels round a place and from the copies of it each half
the size before, as many as it is far off, so it is as fine far off
as near and never shimmers; the nodes with no GPU blend its four
pixels round a place. The rest are read the one pixel a place is in
```

### shader-textures

```code
(shader-textures program) -> ((name) ...)

the pictures a pixel shader reads from, in the order it has them
```

### shader-tile

```code
(shader-tile file inputs x y x1 y1 width height shared [target]) -> job

the job for a tile of a frame of that width and height, inputs is the
block from (shader-pack), shared the key of the pixels, (canvas-key).
target is of (canvas-target), for the GPU's child: it draws there, all
of the frame, if it is on the node the answer goes to
```

### shader-tile-show

```code
(shader-tile-show canvas msg) -> canvas

the answer to a tile. If the child could not reach the pixels of the
canvas they came with the answer, and are put there
```

### shader-unpack

```code
(shader-unpack program block) -> ((name val) ...)

a float comes back as a double, a vector as a doubles
```

### shader-varyings

```code
(shader-varyings program) -> ((name type) ...)

what a vertex shader sets for the pixel shader, or a pixel shader reads
```

### shader-vertex-attrs

```code
(shader-vertex-attrs program) -> ((name type) ...)

what a vertex shader reads of each vertex, its attrs that are not its
instances', (definstance)
```

### shader-verts

```code
(shader-verts verts) -> floats

the vertices of a mesh as the shaders take them, singles: a floats as
it is, the bytes of one as a message has them pushed into one
```

### shader-verts-str

```code
(shader-verts-str floats) -> str

the bytes of a floats of vertices, to send in a message; none, an
empty str, an (obj-set) of 0 bytes is of an object, not of bytes
```

### shader-vp

```code
(shader-vp program) -> (shade frame_size)

the native function for a pixel shader. It is assembled if this is
the first time this CPU has been given this program.
```

### shader-vp-argb

```code
(shader-vp-argb native frame x y x1 y1 [height]) -> str

the pixels of a tile, row by row, each a 32 bit argb. If the height
of the frame is given then row 0 is the top row, as a canvas has it.
```

### shader-vp-buffers?

```code
(shader-vp-buffers? program ((name val) ...)) -> :nil | :t

are all the buffers it reads there, each named with something. A frame
can not be made without one, (shader-vp-frame)
```

### shader-vp-depth

```code
(shader-vp-depth width height) -> depth

a depth buffer for a pixmap of this size, with nothing in it, all of
it as far away as can be. A new one is made for each frame, and it is
a copy of one that is kept, the one copy of the bytes. What is kept is
all but the last 4 bytes, so that joining them on is always a new
str, the one that is kept is never the one that is handed out
```

### shader-vp-draw

```code
(shader-vp-draw native frame pixmap x y x1 y1 [height alpha]) -> :nil | pixmap

a tile drawn straight onto a 32 bit pixmap, where it belongs on it,
with no copy of the pixels in between. :nil if the tile is not all
inside the pixmap. The pixels are full on, so they are right for a
pixmap that is premultiplied as well as one that is not. With alpha
the alpha of a pixel is the one main gave, for a shader that is to be
seen through. A pixmap is premultiplied, so such a shader gives its
color times its alpha.
```

### shader-vp-draw-rows

```code
(shader-vp-draw-rows native frame pixmap x y x1 y1 [height alpha]) -> :nil | pixmap

as (shader-vp-draw), a row at a time, and the other tasks of the node
let in between. Native code can not be left part way, and a tile of a
heavy shader is long on a slow machine: 100ms on the emulator for 8
rows of the Surface shader. Shaded by a task on the node the GUI is
on, an app's own, or a child on a machine of the one node, that is
the mouse held as long
```

### shader-vp-draw-tris

```code
(shader-vp-draw-tris pipeline verts tris pixmap depth [vvals pvals cull tri_size x y x1 y1 depth_y]) -> pixmap

draw triangles on a 32 bit pixmap. verts is a floats, the attrs of a
vertex one after another, vertex after vertex. tris is a nums, three
numbers of vertices for each triangle, the first three of every
tri_size, 3 if not given. vvals and pvals are the inputs of the two
shaders. Where a vertex shader puts a vertex, x and y of -1 to 1 are
the edges of the pixmap, y up, and z of -1 to 1 is in view, nearest
first. With cull a triangle whose vertices go round clockwise as seen
is left out, it faces away. A cull of :front leaves out those that go
round the other way, for a mesh made the other way round, or a view
that is turned over, and one of :flat none. Only the pixels of x y x1 y1 are drawn,
all of the pixmap if they are not given, so that a frame can be drawn
a part at a time, or by several tasks. A task that draws rows y to y1
only can have a depth buffer of just those rows, and says so with a
depth_y of y, the row its depth buffer starts at. A pixel whose alpha
is 0 is not drawn, and leaves the depth buffer alone. One that is
full on is written. One between goes over what is there, which is
taken to have had its alpha multiplied in, and its depth is kept as
any other, so what is see through is to be drawn after what is not,
the furthest first.
A triangle that the near plane goes through, where z is -w, is cut by
it, and what is in front is drawn.
```

### shader-vp-fill

```code
(shader-vp-fill program) -> (fill frame_size params vary_slots)

the native function for a pixel shader that fills triangles with it
```

### shader-vp-frame

```code
(shader-vp-frame program native [((name val) ...)]) -> frame

the frame the native function works in, with the inputs set
```

### shader-vp-func

```code
(shader-vp-func program name) -> func

a function of a file of functions, as a native function Lisp calls,
(func arg ...) -> value. A :float is a double, an :int a num, a vector
a doubles of its size, a :mat4 a doubles of 16, a row at a time, and
what comes back is one of those, made new. It is assembled the first
time this CPU meets it, and kept.
```

### shader-vp-kernel

```code
(shader-vp-kernel program) -> (kernel frame_size)

the native function for a kernel, (shader-vp-run) runs it. It is
assembled the first time this CPU meets it, and kept.
```

### shader-vp-order

```code
(shader-vp-order count) -> nums

the triangles of a mesh that is its vertices three at a time, as
(shader-vp-draw-tris) takes them: 0 to count less 1, in order. Kept
by how many, for every mesh of as many, each a piece of the longest
made yet, so only what is longer than any before is counted out. Not
to be changed
```

### shader-vp-pipeline

```code
(shader-vp-pipeline vertex pixel) -> pipeline

a vertex shader and a pixel shader as native code, to draw triangles
with. Each is a function of its own, so a vertex shader is assembled
once however many pixel shaders it is used with, and a pixel shader
once however many vertex shaders. What ties the two is where in a
placed vertex each varying of the pixel shader is.
```

### shader-vp-pixels

```code
(shader-vp-pixels native frame x y x1 y1) -> (vec4 ...)

the pixels of a tile, row by row, each a doubles of 4
```

### shader-vp-place

```code
(shader-vp-place native frame verts) -> doubles

place the vertices of a floats, the attrs of one after another, vertex
after vertex. The result is a doubles, for each vertex where it is, 4
numbers, then its varyings. Vertices as the bytes of a message are
pushed into a floats first, (shader-verts).
```

### shader-vp-run

```code
(shader-vp-run program native frame from to (str | nums ...)) -> :nil

run a kernel for each index from to to, in a frame (shader-vp-frame)
made. The bufs are a str or a vector, a floats for a :float buffer,
for each buffer, in the order the program has them, 4 bytes to an
element, a 32 bit float or int. Nothing is bounds checked, as on a
GPU, so each must be long enough
```

### shader-vp-run-slices

```code
(shader-vp-run-slices program native frame from to bufs slice) -> :nil

as (shader-vp-run), the range run slice indexes at a time and the
other tasks of the node given a turn between, (task-slice): a kernel
over a grid, a plane of it at a time, the plane its natural piece. Its
native code looks at the clock only every so many indexes, and a
kernel whose index is heavy, the light at a place, would hold a node
that may be a desktop's for tens of ms. The same numbers to the bit,
each index run once
```

### shader-vp-vertex

```code
(shader-vp-vertex program) -> (place frame_size attr_slots out_slots)

the native function for a vertex shader, it places vertices. A vertex
is attr_slots numbers, its attrs one after another, and what comes
out for it is out_slots numbers, where it is, 4, then its varyings.
```

### shadow-across

```code
(shadow-across way along) -> way

across a map, square to the light, as near along as can be
```

### shadow-along

```code
(shadow-along lens by) -> mat4

the view a map was drawn with, gone by so far with what is on it
```

### shadow-cut

```code
(shadow-cut places eye side) -> places

the part of a flat shape, its corners in turn, on the seen side of a
side of the view
```

### shadow-floor

```code
(shadow-floor centre way size deep pixel) -> mat4

as (shadow-square), with the map laid on the floor of the world, y 0,
and not across the light: whatever way the light is, a place of the
floor is at the same part of the same pixel. It is turned a little to
the world's x and z, as a long edge along the pixels has steps that run
down it. For a light well up, way y no less than a half or so: the lower
it is the more a wall is drawn out on the map
```

### shadow-lens

```code
(shadow-lens way across a0 a1 u0 u1 f0 f1) -> mat4

the light's view, all one way, way the way to it: -1 to 1 across from
a0 to a1 along across, a way square to the light's, and up from u0 to
u1 along (shadow-up), and 0 to 1 from f0 to f1 along the light
```

### shadow-map

```code
(shadow-map name wide [:key val ...]) -> shadow_map

a map of the world wide across, its middle where the eye is, named as
its pass is to be. And, if they are not as here:
	:texels 4096	how many pixels across it is
	:deep			how deep along the light, 3 times as it is wide
	:ahead 0d		how far ahead of the eye its middle is, the way it looks, of its
					width
	:every 1		drawn each frame; or one frame in so many, the maps
					taking turns; or :due, as the eye has gone a way over
					it, or (. shadows :stale)
	:soft +shadow_soft_dither	how the edge of a shade is read
	:casts 1		which of the app's casters it holds, a mask: the maps
					of the same are read the sharpest first, and those of
					others over them
	:floor :t		laid on the floor, y 0, and not across the light,
					(shadow-floor), so the shade on it of what is still
					is still as the light goes round
```

### shadow-names

```code
the names of the inputs of each, (lens vals how)
```

### shadow-over

```code
(shadow-over lens) -> mat4

a light's view for (shadow-box?) of a map that what is nearer the light
than it is flattened onto, its near face: its depth made a millionth of
itself, less a millionth from 1, so a box nearer the light is in it, and
still not one all further than its far face
```

### shadow-sight

```code
(shadow-sight mid halves eye sides) -> :nil | :t | places

what of a box is in sight, its middle and half ways: none of it, :nil,
all, :t, or some, the corners of that part
```

### shadow-size

```code
(shadow-size half) -> num

no less than half, the next of sizes an eighth of an octave apart
```

### shadow-span

```code
(shadow-span need half had pixels) -> (from to step)

where along one way an own map is, from its object's middle, for need,
(least most), of its box's half to be on it: a step of the whole, its
middle a whole number of its pixels from the object's
```

### shadow-square

```code
(shadow-square centre way size deep [pixel]) -> mat4

the light's view of a square of the world, so wide and deep, centre in
its middle, or that moved to a whole number of pixels from the world's
```

### shadow-step

```code
(shadow-step need had) -> num

which step of its size an own map is to be for need of all of it to be
in it, one smaller than it had only if that is well in it
```

### shadow-up

```code
(shadow-up way across) -> way

up a map, square to the light and to across
```

### shape-span

```code
(shape-span at :nil | turn shape) -> (lo hi)

the box square to the axes round a shape, (bound-bake), put at a place
and turned
```

### share-acked

```code
(share-acked board key) -> board

that one has what it was last sent, the next can go
```

### share-add

```code
(share-add board key) -> board

a board to send to, that has nothing yet: the first it is sent is all
```

### share-apply

```code
(share-apply board text from) -> :t | :nil

make the document what a delta from that one says: the items it puts,
in the place of those of their ids or on top, those it says are gone
taken out, and those it knows in its order, in the places they are
in. What this board has that it does not know stays where it is. What
that one was drawing is drawn here. What changed is noted for the
rest, but for that one: it has it. Was it a delta
```

### share-delta

```code
(share-delta board key) -> :nil | text

what that one is to be sent now, if it is not waiting on the last, and
there is anything to send. It is then waiting, (share-acked)
```

### share-drop

```code
(share-drop board key) -> board

one no longer sent to, and what it was drawing goes
```

### share-held-for

```code
(share-held-for board key) -> ((id who) ...)

what is held by any but that one: what it is to be told is taken, and
the number of the board that has it, as a pointer has, for its color
```

### share-id-base

```code
(share-id-base board base) -> board

a board that has joined gives new things ids from base on, so no two
boards give the same id to two things
```

### share-ids

```code
(share-ids doc) -> ids

the ids of the document's items, the back one first
```

### share-note

```code
(share-note board) -> board

what has changed since this was last asked is told to each it sends to
```

### share-pointers

```code
(share-pointers board key) -> ((name x y kind down who) ...)

where this board's pointers are, those that have moved of late, and
those of the boards that send here but the one it is to go to, which
has its own. Names are this board's own ids, and as they came to it.
who is the number of the board a pointer is of, the host 0 and each
that joined the next, by where its users begin, for its color
```

### share-self-holds

```code
(share-self-holds board) -> board

what this board's hands hold now, and what its users have selected, is
its own, if no one else has it: a thing selected here is not to be
taken there, "own only", as it is not by another user here
```

### share-start

```code
(share-start board [host]) -> board

from now what changes in the document is noted for those it is shared
with. The host's, the teacher's, says who has hold of what
```

### share-stop

```code
(share-stop board) -> board
```

### share-temps

```code
(share-temps board key) -> ((name shape) ...)

what is being drawn here, and on the boards that send here, but for
the one it is to go to: it has its own
```

### share-tops

```code
(share-tops doc ids) -> ids

the items of the document, not those in a group, that are or have
in them one of these
```

### sheet-bake

```code
(sheet-bake file wide high pixel vals [pictures]) -> canvas

all of a sheet wide by high pixels by a pixel shader, given its
inputs, ((name val) ...), and the pictures it reads, saved to a file
```

### short-to-hex-str

```code
(short-to-hex-str num) -> str
```

### shorts?

```code
(shorts? form) -> :t | :nil
```

### shot-vel

```code
(shot-vel from to own speed) -> doubles

the velocity of a shot from a gun at from, its host going at own, that
leaves it at speed and passes through to: its host's speed is in it, so
what of that is across the way is aimed off, as far as speed can
```

### show-pixels

```code
the pixels drawn shown: on the app's own canvas, or the render's given

to it, the two exchanging their textures as a frame of the GPU's is
```

### shuffle

```code
(shuffle list [start end]) -> list
```

### sign-extend

```code
(sign-extend v bits) -> num

v, the low bits of a number of two's complement, as that number
```

### size-said

```code
(size-said bytes) -> str

so many bytes as a person says them, to a tenth
```

### sized

```code
the streams of each token brought to the one size
```

### skin-corner?

```code
(skin-corner? location side side1) -> :t | :nil

a corner is round if both of its sides are on the outside of the group
```

### skin-drop

```code
(skin-drop kind col mark down) -> canvas

a window's own button, a drop of coloured glass, mark if its sign is on it
```

### skin-grey

```code
(skin-grey n) -> argb
```

### skin-inset

```code
(skin-inset location gap) -> (left top right bottom)

the room round a group, on the sides of it that are its outside
```

### skin-kept

```code
(skin-kept key make) -> obj

what (make) gave for this key the first time. It is held from then on,
as a texture is there only as long as its canvas
```

### skin-lit

```code
(skin-lit greys col plain) -> greys

the greys of a sheet for a colour. A blit only ever darkens, so a colour
with more in it than the face is had from a lighter one, all its greys as
much more, in few steps so that few are kept. What would be brighter than
white, an edge, is darker by half as much, and so is still seen. plain is
a face all of the colour asked for, with no light on it
```

### skin-made

```code
(skin-made greys border radius location shadow dark alpha) -> (canvas corner)

the sheet and how big a corner of it is. shadow is how wide its shadow is
all round and dark how dark, alpha how solid its face, of 255. What is
seen through has none of its shadow nor its edge behind it, they are
drawn round it
```

### skin-mix

```code
(skin-mix col to f) -> argb
```

### skin-over

```code
(skin-over col wash) -> argb

a colour with a wash that is see-through over it
```

### skin-ready

```code
(skin-ready greys border radius location shadow dark col plain) -> (greys key texture tint corner)

all a box of a colour is drawn with: the sheet's texture, what it is
blitted in and how big its corners are. Drawn again it is the same, so it
is kept, and no more than so many are, as an app may have any colours.
The greys are a theme's, known by being the very same list
```

### skin-shape

```code
(skin-shape x y x1 y1 r location) -> path
```

### skin-tint

```code
(skin-tint greys col) -> argb

what a sheet is blitted in for its face to be of a colour
```

### sky-verts

```code
(sky-verts) -> floats

two triangles over all of the frame, by its corners
```

### sky-way

```code
(sky-way x y z) -> doubles

a way, of numbers given, made of length 1
```

### slices

```code
(slices list) -> ((s0 e0) (s1 e1) ...)
```

### slid

```code
(slid timeout n) -> us

a timeout doubled n times, and no end to the doubling short of a time
no child takes, so a timeout too short for any machine still comes to
enough, and a child is never started again for ever
```

### slips-in

```code
(slips-in word size over) -> (str ...)

each letter put in a word at each of its places, over the one there, or before it
```

### slips-sound

```code
(slips-sound word) -> (str ...)

a word with one of its sounds written the other way
```

### snap

```code
the nearest of a grid of s, the one below it for what is under 0 too
```

### solid-box

```code
(solid-box s) -> (lo hi)

as it is now: what is put in after grows the solid's own
```

### solid-face

```code
(solid-face s a b c d n0 n1 attrs_a attrs_b attrs_c attrs_d [out])

a face of four places in turn round it, its normal n0 at a and b and
n1 at c and d, each its attrs: two triangles, a b c and a c d, turned
to go round counter clockwise seen from out, n0 if none is given
```

### solid-hull

```code
(solid-hull s put ((along low_wide high_wide low high cut [side]) ...) attrs [edge])

a hull, (solid-loft) of rings of eight, each how far along it is, how
wide either way at its low side and at its high, from low to high, its
corners cut off by so much, and how far to a side. Which way it lies is
(put x h along)'s, that gives the place of a corner. Its bevels are drawn
with edge, if given
```

### solid-loft

```code
(solid-loft s rings attrs [edge])

a solid skinned over rings, each a list of as many places in turn round
it, all one way, the first and last filled: a hull, a limb, a cowl, flat
faced, every vertex drawn with attrs, a doubles. Which way is out is
by the way the rings go round, the once for all of it, so no face
however it is twisted is turned in. With edge, of rings of an even number
of places, every other face round it from the second, and all those of
its first length and its last, are drawn with that: its bevels
```

### solid-make

```code
(solid-make [bare]) -> solid

a solid with nothing in it: its vertices, its box's least and most, and
what comes after the place of a vertex, a 1, or nothing if it is bare
```

### solid-outward?

```code
(solid-outward? a b c d out) -> :t | :nil

do places a b c d go round counter clockwise seen from where out
points, by the cross of their diagonals, so a face with a corner of
its own twice, a triangle, is known as well
```

### solid-oval

```code
(solid-oval many put along wide low high top bottom [side]) -> (place ...)

a ring for (solid-skin) or (solid-loft), so many places round a cross
section from its top, so far along, so wide either way, from low to
high, and so far to a side. Its upper half is as square as the power top
and its lower as bottom, 2 an ellipse, more squarer. (put x h along)
gives the place of a corner, as of (solid-hull), in the caller's scope
```

### solid-prism

```code
(solid-prism s corners lo hi attrs)

a solid upright prism, a column, its footprint the convex polygon of
corners, each (x z), from height lo to hi: its sides, its top and its
bottom, each face turned out of its middle, every vertex drawn with
attrs, a doubles
```

### solid-put

```code
(solid-put s p n attrs)

a vertex: its place p, its normal n and attrs, a doubles, and the box
grown to hold it
```

### solid-skin

```code
(solid-skin s rings attrs_of front back)

(solid-loft)'s, but smooth, for what is all curves: at each place the
normal is of the rings either side of it and its neighbours round it.
Each face of four is drawn with (attrs_of normal place), the middle of
the normals of two of its corners and the first of its places, and its
ends, flat, with front and back. attrs_of runs in the caller's scope,
never this one's, so no name here hides one of its own, (callback)
```

### solid-stand

```code
(solid-stand solid) -> (low high at half turn)

a solid, and the box square to the world that it is in
```

### solid-turned

```code
(solid-turned s sides axis at profile attrs [soft])

a solid turned on a lathe, a drum, a bearing, a tank, a dome: round an
axis, 0 x, 1 y or 2 z, through a place, of so many sides, smooth round
it. The profile is a list of (radius along [attrs]), along going up or
the same, radius 0 at the first and the last for it to be closed, each with
what is drawn of the faces from it to the next, attrs if not said; its
rings are sharp edges, or smooth too with soft, the way out at one that
of the straight from the ring before it to the ring after. Going down
instead it is seen from inside, a bore, and with along the same out
to the axis or from it, a disc
```

### solid-verts

```code
(solid-verts s) -> doubles
```

### solids-boxes

```code
(solids-boxes floats num num) -> ((ya yb (xa xb za zb)) ...)

and a rect the same as one of the layer under it one with that
```

### solids-cone

```code
(solids-cone foot top half mid turn) -> :nil | ((region mid turn) ...)

a cone, so what is on it slides or rolls down its side: a blade leans on that all round
it, its wide end is a disc, and its other, or a ball if that is as good as a point. :nil
for one too flat for it
```

### solids-cut

```code
(solids-cut shape step) -> ((region mid turn) ...)

one cut up, no cell bigger than step any way
```

### solids-disc

```code
(solids-disc radius half mid turn) -> ((region mid turn) ...)
```

### solids-kernel

```code
(solids-kernel) -> (program native)
```

### solids-part

```code
(solids-part part) -> :nil | ((region mid turn) ...)

a part that is as it is, :nil for one that is not
```

### solids-rects

```code
(solids-rects floats num) -> ((xa xb za zb) ...)

what of a layer is in, a run the same as that of the row before one with it
```

### solids-runs

```code
(solids-runs floats) -> ((from to) ...)
```

### sound-add

```code
(sound-add datas) -> data

pieces added, sample by sample, as long as the first, kept in range: a
mix. One shorter than the first is quiet after its end
```

### sound-from-file

```code
(sound-from-file in out path [ctl])

the samples of a sound file, by its format, or till ctl is sent anything
```

### sound-gain

```code
(sound-gain in out percent)

louder or quieter, 100 as it is
```

### sound-info

```code
(sound-info file) -> :nil | (rate channels bits byte_count)

what a sound file is, and how many bytes of samples it has
```

### sound-level

```code
(sound-level in out who)

each piece passed on, and how loud it was sent to who, a number
```

### sound-loader

```code
(sound-loader ext info head tail)

files whose names end ext are read and written by these
```

### sound-loader-of

```code
(sound-loader-of file) -> :nil | (ext info head tail)
```

### sound-lowpass

```code
(sound-lowpass in out hz)

what is above hz let through less, a pole of its own
```

### sound-map

```code
(sound-map data fn) -> data

each sample of the piece made new, (fn sample) -> sample, kept in range
```

### sound-mic

```code
(sound-mic in out ctl)

what the microphone hears, in the order it was heard, till ctl is sent
anything. A piece that is not there when two after it are is lost
```

### sound-order

```code
(sound-order seq) -> order

the place in what comes: the number of the piece to be had next, and
what has come before it is wanted
```

### sound-peak

```code
(sound-peak data) -> num

the loudest of a piece, every other sample looked at
```

### sound-pieces

```code
(sound-pieces in fn)

each piece of the in stream, to its end, given to fn
```

### sound-sample

```code
(sound-sample data index) -> num

the 16 bit sample at index of samples, signed
```

### sound-seconds

```code
(sound-seconds file) -> num

how long a sound file is, in whole seconds
```

### sound-speaker

```code
(sound-speaker in out)

played on the Audio service, at the pace it is heard, 100ms ahead
```

### sound-stage

```code
(sound-stage fn [arg ...]) -> stage

a stage of this module
```

### sound-stopped?

```code
(sound-stopped? ctl) -> :t | :nil

has a source been told to stop, ctl sent anything, if it has a ctl
```

### sound-take

```code
(sound-take order seq data) -> datas

a piece come, and what can be had now, in order: one that is not there
when more than two after it are is lost, and one that comes after
that is let go
```

### sound-to-file

```code
(sound-to-file in out path)

the samples to a sound file by its format, written as they come, its
length put in at the end
```

### sound-tone

```code
(sound-tone in out hz ms [level ctl])

a tone of hz a second for ms, at level of 32767, or till ctl is sent
anything
```

### sound-write

```code
(sound-write out data)

a piece passed on now: a stream holds what is written till it has some
6KB, nearly ten pieces, 190ms of a voice before any of it went on
```

### source-ask

```code
(source-ask svc path [wait]) -> :nil | text

a file's text from a @Source, :nil if it has none it will give, or it
says nothing in the time, +source_wait seconds or wait, :t as long as
it takes. A @Source can go: two started at once, one gives way to the
other and goes when nothing comes to it. So one of this system that
says nothing for +source_wait is looked for again, (source-service),
and if that is another, it is asked, to the same mailbox: one that is
still there is busy, and is not asked again. Another system's is
asked once. A new mailbox each ask: an answer that comes late is to a
mailbox nobody reads
```

### source-caching?

```code
(source-caching?) -> :t | :nil

may translations be kept on this system's disk: not if the system says
not, *env_source_cache* :nil, for its security or as it has no disk of
its own, and then every one is made each time it is wanted
```

### source-ffi-form

```code
(source-ffi-form path more) -> form

what (ffi path ...) is in a task sent from another system: the native
made ready first, then bound as ever
```

### source-find

```code
(source-find sid) -> :nil | netid

the @Source a system has now, (source-seek) and its answer waited for
```

### source-given?

```code
(source-given? path) -> :t | :nil

a file that can be imported, Lisp, or a shader that a task reads to run,
by a path from the root of the tree: none above it, none in a user's own
folder, usr/env.inc is the system's. Nothing else of the tree is given,
its keys are in it
```

### source-here

```code
(source-here) -> netid

this system's @Source, started if it has none, as a node that only
runs what it is sent may not
```

### source-mode

```code
(source-mode) -> str

the build of this node, which VP it wants: normal, a validate node is
not told apart, and takes the VP of a normal one
```

### source-native

```code
(source-native path)

a native function of the system that sent this task, and all it calls
that this node has not the same of, made ready by this system's own
@Source, which keeps a translator for this CPU, and placed in the
task's function server: in memory, none of it kept in a file of the
task's. What the node has the same VP of is server zero's, nothing is
placed for it, nor for a system at the same waypoint as this one
```

### source-pack

```code
(source-pack entries) -> str

files, (path tag text) each, one after another: its path, its tag and
the length of its text on lines of their own, then the text
```

### source-seek

```code
(source-seek sid reply) -> :nil | :t

which @Source a system has now, by its id in hex, asked of a kernel of
it: a task pinned to one of its nodes mails reply ?sid and a line,
that @Source in hex, empty if it has none. What a task was sent with
is the one of then, one started again since has another mailbox. :nil
if no node of it is known
```

### source-service

```code
(source-service) -> :nil | netid

the @Source of this system
```

### source-split

```code
(source-split text) -> (native ...)

native functions one after another, each as long as its header says
```

### source-stream

```code
(source-stream sid svc path) -> :nil | stream

a file of a system as a stream, by the system id in hex and its
@Source: a file stream on that system. On another the @Source of this
one is asked, once, for the file and all it imports, all the way down:
it has them of that system, asked once for all the tasks here. Each is
L, the copy here is the same, as what the two systems have in common
is, T and the text, or n. What this task is given it keeps, and its
imports after are read from that
```

### source-task

```code
(source-task path) -> task

what to open, with (open-task) and the rest, for a Lisp file of this
system to run on any node of the mesh: it and what it imports are read
from this system, and need not be where it runs. A task that was sent
from another system sends its tasks as of that one, which has its
files, and the waypoint it is of if it is at one. The path itself if
there is no @Source, read where it runs as any task is
```

### source-unpack

```code
(source-unpack str) -> ((path tag text) ...)
```

### source-waypoint

```code
(source-waypoint) -> :nil | commit

the waypoint this system's server zero is of: the commit make install
built at, obj/installed, if no make has built since, which takes the
note away, and the tree is noted at that waypoint still, the first line
of the file waypoint. Of two systems at the same, each has what the
other has, nothing is asked or sent, lib/files/sync.inc
```

### sparks-throw

```code
(sparks-throw sparks at seconds shards streaks [scale away small]) -> sparks

so many shards and streaks thrown out from a place, each its own way
and speed, a shard its own spin and size, so many times as fast and
big; off a face if away, the way off it, else every way; small, so
many times as big again and no slower, the streaks as wide
```

### spectrum-bands

```code
(spectrum-bands spectrum pcm from) -> (decibels ...)

the power of each band of n frames of pcm from frame from, in decibels,
the loudest a full scale sine wave about 90, nothing 0
```

### spectrum-make

```code
(spectrum-make n rate bands [low]) -> spectrum

what the FFT of n frames needs, made once: the twiddles, the bit
reversal and a Hann window, and the bins of each of so many bands from
low Hz, 40 if not said, to half the rate
```

### split-cells

```code
the cells of a row. One with nothing in it is a cell, it keeps what

comes after it in its own column. The row is trimmed of any white
space, a table indented by a tab, in a list item, being a table too
```

### split-is?

```code
(split-is? elem a [b]) -> :t | :nil

the element a split of these ways on, one or two
```

### spring-step

```code
(spring-step x v to dt k [zeta]) -> (x v)

x moved toward to by a spring of stiffness k, damped by zeta: 1, if not
given, just enough never to go past it, more slower to it, less swinging
past; v how fast it moves. A step of no more than a tenth of a second
```

### spv-block

```code
the statements of a block, up to the one that leaves it. An if and a

for have blocks in them, and no function here calls itself: what is
still to be done is a list, the next thing last, a statement, or what
comes after a block that was put there before it. A statement that
leaves, a break or a return, has the rest of its own block taken off
```

### spv-block-var

```code
a uniform block of these members, -> (var_id ptr_type_id ...) the

pointer types are those of the members. A matrix is a column at a
time, each 16 bytes on from the last
```

### spv-buffers

```code
the buffers of a kernel, each a variable of a block of a run time

array, as SDL's GPU interface wants them, those it reads at set 0 and
those it writes at set 1, each at the binding that is its number there;
or of a pixel shader, that it reads, in the set of its pictures, at the
bindings after theirs
```

### spv-const

```code
a float is given as the bits of it
```

### spv-emit

```code
an instruction that gives a value of this type, to the block
```

### spv-expr

```code
(spv-expr node) -> id
```

### spv-ext

```code
an instruction of the GLSL.std.450 set
```

### spv-fold

```code
an op of two, over more than two
```

### spv-function

```code
a function, fnc is given the ids of its parameters and makes its body
```

### spv-global

```code
a variable of the module
```

### spv-local

```code
a variable of the function, they all go at its start
```

### spv-memo

```code
the id of a type or a constant, made the first time it is asked for
```

### spv-mod

```code
the mod of two ints, of the sign of what it is by. By sums, as Vulkan says nothing of what

OpSMod gives for a negative: what is left of it, and that and b over again
```

### spv-module

```code
the bytes of the module, model one of +spv_model
```

### spv-op

```code
an instruction, its first word has its length and its opcode
```

### spv-port

```code
a variable that comes in to the module, class +spv_class_input, or

goes out, +spv_class_output, at a location, decor +spv_decor_location,
or as a built in, +spv_decor_built_in. A shader's name for it, if it
has one, reads and sets it as it is
```

### spv-program

```code
(spv-program program) -> block

the inputs block of a program, a variable for each of its inputs,
constants and globals, and its functions
```

### spv-ptr

```code
a pointer type, class one of +spv_class
```

### spv-splat

```code
a float that goes with a vector is made a vector
```

### spv-start

```code
at the start of the entry point the inputs are copied from the block,

and the constants and the globals are set
```

### spv-str

```code
the words of a string, it ends with a zero byte
```

### spv-tex-type

```code
the id of the type of a picture that is read with a place, a 2D image

of floats and how it is read, as the one thing. The image is no depth
buffer, no array, has a sample a pixel, and is read with a sampler
```

### spv-texture

```code
a picture of a pixel shader, a variable of the module, at set 2, at

the binding that is its number, as SDL's GPU interface wants it
```

### spv-type

```code
the id of a type, made the first time it is asked for. A vector is of

floats, and a matrix of vectors, its columns, and those are made here
if they are not there, this does not call itself for them. The ids
are given out in the order they always were, the float, then this
type, then the vector a matrix is of
```

### spv-var

```code
(spv-var name) -> (id type)
```

### sql-accept

```code
(sql-accept cursor word ...) -> :t | :nil

the words next, taken if they all are
```

### sql-affinity

```code
(sql-affinity declared_type) -> :integer | :text | :blob | :real | :numeric

as SQLite gives a column its affinity from the words of its type
```

### sql-affinity-of

```code
(sql-affinity-of table_info step) -> :nil | affinity
```

### sql-aggregate

```code
(sql-aggregate name steps ((rowid row) ...) params) -> value
```

### sql-args

```code
(sql-args stack n) -> (value ...)

the top n of the stack, first pushed first, taken off it
```

### sql-begin

```code
(sql-begin db) -> db

a transaction begun, as (sql-tx) begins one, ended by (sql-commit) or
(sql-rollback)
```

### sql-close

```code
(sql-close db) -> :t
```

### sql-column

```code
(sql-column cursor) -> column

a column of a CREATE TABLE: its name, declared type and constraints
```

### sql-column-step

```code
(sql-column-step cursor table_info) -> (:col idx)

a column named, maybe of its table, t.col
```

### sql-columns

```code
(sql-columns db table) -> (col ...)
```

### sql-commit

```code
(sql-commit db) -> db

a transaction ended, the changes written when it is the outermost
```

### sql-conflict

```code
(sql-conflict cursor)

an ON CONFLICT clause taken and let be
```

### sql-create-index

```code
(sql-create-index db table (col ...) [:unique :t :name str]) -> :t

an index of the columns, a col "name DESC" descending
```

### sql-create-table

```code
(sql-create-table db table (def ...)) -> :t

a table of the column definitions, each the text of one as SQL has it,
"id INTEGER PRIMARY KEY", "name TEXT NOT NULL"
```

### sql-cursor

```code
(sql-cursor str) -> cursor
```

### sql-delete

```code
(sql-delete db table [:where fn :rowids fset]) -> n
```

### sql-delete-stmt

```code
(sql-delete-stmt db cursor params) -> n
```

### sql-done?

```code
(sql-done? cursor) -> :t | :nil
```

### sql-drop-index

```code
(sql-drop-index db name) -> :t
```

### sql-drop-table

```code
(sql-drop-table db table) -> :t
```

### sql-emit

```code
(sql-emit out op table_info)

an operator put out, a comparison of a column and a value given the
column's affinity, as SQLite compares them
```

### sql-eval

```code
(sql-eval steps rowid row params) -> value
```

### sql-exec

```code
(sql-exec db text [params]) -> result

the statements of the text run in turn, ? the params in order, what the
last gave: a SELECT its rows, an INSERT the last rowid, an UPDATE or a
DELETE how many rows, the rest :t
```

### sql-expect

```code
(sql-expect cursor word ...) -> :t
```

### sql-expr

```code
(sql-expr cursor table_info) -> steps

an expression read, to the first word that can not go on with it, as the
steps that work it out, postfix
```

### sql-fn

```code
(sql-fn stack name n)

the function applied to the top n of the stack, its value pushed
```

### sql-from

```code
(sql-from cursor) -> :nil | table

the table the SELECT is of, found ahead, the cursor left where it was
```

### sql-id-char?

```code
(sql-id-char? char) -> :t | :nil
```

### sql-indexes

```code
(sql-indexes db table) -> (name ...)
```

### sql-insert

```code
(sql-insert db table row) -> rowid

a row of values in column order, or of (col value) pairs
```

### sql-insert-stmt

```code
(sql-insert-stmt db cursor params) -> rowid
```

### sql-integrity

```code
(sql-integrity db) -> :t | str

the file as read: its trees walked, each table's rows read, each index's
entries as many as its table's rows and in order
```

### sql-like

```code
(sql-like str pattern) -> :t | :nil

the pattern matches all of the text, % any run, _ any one, letters of
any case: one pass, going back to just after the last % on a miss
```

### sql-literal

```code
(sql-literal cursor) -> value

a literal value: a number, signed or not, a string, a blob, NULL, TRUE,
FALSE
```

### sql-name

```code
(sql-name cursor) -> str

a name, bare, quoted, or a string where SQLite takes one
```

### sql-name-list

```code
(sql-name-list cursor) -> ((name desc collate) ...)

a bracketed list of indexed columns, an expression's name :nil
```

### sql-near

```code
(sql-near cursor) -> str

the text of the tokens from here, to say where a fault is
```

### sql-number

```code
(sql-number value) -> num | double

a value as a number, as the sums take it, text not one 0
```

### sql-op

```code
(sql-op stack name n)

the operator applied to the top n of the stack, its value pushed
```

### sql-op-name

```code
(sql-op-name cursor) -> :nil | name

the operator next, taken, its name as the steps have it
```

### sql-open

```code
(sql-open path) -> db

a database, the file read if there is one, else a new one made by the
first change, of 4096 byte pages
```

### sql-parse-index

```code
(sql-parse-index cursor unique) -> index

a CREATE INDEX, the cursor past its INDEX
```

### sql-parse-table

```code
(sql-parse-table cursor) -> table

a CREATE TABLE, the cursor past its TABLE
```

### sql-peek

```code
(sql-peek cursor [ahead]) -> :nil | token
```

### sql-pop-ops

```code
(sql-pop-ops out ops table_info prec)

the operators of the stack of this precedence or more put out, as far as
a bracket or a BETWEEN waiting for its AND
```

### sql-query

```code
(sql-query db text [params]) -> (row ...)

the rows of a SELECT
```

### sql-rollback

```code
(sql-rollback db) -> db

every transaction ended, none of their changes kept
```

### sql-rowid

```code
(sql-rowid db table rowid) -> :nil | row

the row of the rowid, found by halves
```

### sql-rowid-set

```code
(sql-rowid-set db table steps params) -> :nil | fset

the rowids of the rows the where is true of, :nil with no where
```

### sql-schema

```code
(sql-schema db table) -> ((col type) ...)
```

### sql-schema-sql

```code
(sql-schema-sql str) -> (:table table) | (:index index) | (:other :nil)

what a CREATE of the schema makes
```

### sql-select

```code
(sql-select db table [:columns (col ...) :where fn :order col :desc :t :limit n :offset n]) -> (row ...)

the rows of a table the where function, given a row of all the columns,
gives other than :nil for, in rowid order or by the column, the columns
asked for, rowid among them if no column is so named
```

### sql-select-items

```code
(sql-select-items cursor table_info) -> ((kind aggregate steps name) ...)

the columns of a SELECT, each a +sql_item: (:star), (:expr :nil steps
name), (:agg aggregate steps name)
```

### sql-select-stmt

```code
(sql-select-stmt db cursor params) -> (row ...)
```

### sql-skip-group

```code
(sql-skip-group cursor) -> (token ...)

the tokens of a bracketed group from the ( here to its ), taken
```

### sql-statement

```code
(sql-statement db cursor params) -> result

one statement run, the cursor past it
```

### sql-statement-text

```code
(sql-statement-text cursor) -> str

the text of the statement from here to its ; or the end, taken
```

### sql-sum

```code
(sql-sum name value value) -> value
```

### sql-table-info

```code
(sql-table-info db name) -> table_info
```

### sql-tables

```code
(sql-tables db) -> (name ...)

the tables of the database, not SQLite's own
```

### sql-take

```code
(sql-take cursor) -> :nil | token
```

### sql-text

```code
(sql-text value) -> str

a value as text, as || and LIKE take it
```

### sql-tokens

```code
(sql-tokens str) -> ((kind value start end) ...)
```

### sql-truth

```code
(sql-truth value) -> 1 | 0 | :nil
```

### sql-tx

```code
(sql-tx db thunk) -> what the thunk gives

the changes the thunk makes committed together when it returns, none of
them if it throws, the error then going on up. A tx in a tx is part of it
```

### sql-update

```code
(sql-update db table ((col value) ...) [:where fn :rowids fset]) -> n

each row the where function gives other than :nil for set so, a value
that is a function given the row as it was, how many rows. All or none.
With rowids only the rows of those
```

### sql-update-stmt

```code
(sql-update-stmt db cursor params) -> n
```

### sql-utf8-length

```code
(sql-utf8-length str) -> characters
```

### sql-word?

```code
(sql-word? token word) -> :t | :nil

the token is the bare word, any case, or the operator
```

### sqlite-add-schema

```code
(sqlite-add-schema db kind name table sql)
```

### sqlite-affinity

```code
(sqlite-affinity affinity value) -> value

the value as a column of the affinity stores it
```

### sqlite-build

```code
(sqlite-build db) -> (schema file)

the whole file as it is to be: each tree of the schema rebuilt in turn,
the schema's own last, on page 1
```

### sqlite-build-index

```code
(sqlite-build-index pages page_size usable (payload ...) one) -> root

an index b-tree of the payloads, in key order, its pages pushed
```

### sqlite-build-table

```code
(sqlite-build-table pages page_size usable ((rowid payload) ...) one) -> root

a table b-tree of the entries, in rowid order, its pages pushed
```

### sqlite-bytes-str

```code
(sqlite-bytes-str bytes) -> str
```

### sqlite-cell-chains

```code
(sqlite-cell-chains data page_size usable page out) -> out

the overflow pages of each cell of a page, in the order of its cells,
pushed on out
```

### sqlite-cell-size

```code
(sqlite-cell-size usable payload table) -> bytes

the room a payload of p bytes takes in its cell: its length varint, what
stays, and the first overflow page's number if it goes on
```

### sqlite-chain

```code
(sqlite-chain data page_size usable idx payload table pages) -> pages

the overflow pages of a cell whose payload of p bytes is from idx,
pushed on pages, none if it all stays in the cell
```

### sqlite-changed

```code
(sqlite-changed db entry)
```

### sqlite-check-row

```code
(sqlite-check-row db entry rowid values old_rowid) -> values

NOT NULL and the unique keys checked for a row about to be stored, the
row it replaces, if any, of old_rowid
```

### sqlite-col-index

```code
(sqlite-col-index table_info name) -> :nil | -1 | idx

a column's place, -1 the rowid if no column has its name
```

### sqlite-col-of

```code
(sqlite-col-of table_info name) -> idx
```

### sqlite-commit

```code
(sqlite-commit db)

the changes written, in place with a journal, (sqlite-commit-pages); a new
file, or on a host with no rename, under the write lock, whole beside the
file and renamed over it, or by the copy and its mark
```

### sqlite-commit-pages

```code
(sqlite-commit-pages db)

the changes written in place, under the write lock: only the trees that
changed made again, into the pages they let go of and the freelist's,
then past the end; only the pages whose bytes differ written, each first
kept as it was in <path>-journal, SQLite's own rollback journal, so a
commit cut short is rolled back by sqlite3 or by (sql-open)
```

### sqlite-compare

```code
(sqlite-compare value value) -> - | 0 | +

two values as SQLite orders them, text and blobs by their bytes
```

### sqlite-compare-list

```code
(sqlite-compare-list values values [descs]) -> - | 0 | +

two lists of values column by column, a column of descs not :nil the
other way about, a shorter list first where they agree
```

### sqlite-double-text

```code
(sqlite-double-text double) -> str

a REAL as text, a whole one with its .0
```

### sqlite-exec-create-index

```code
(sqlite-exec-create-index db sql) -> :t
```

### sqlite-exec-create-table

```code
(sqlite-exec-create-table db sql) -> :t
```

### sqlite-forget

```code
(sqlite-forget db)

all not committed let go of, the schema read again from the file
```

### sqlite-free-pages

```code
(sqlite-free-pages data page_size) -> (page ...)

the pages of the file's freelist, its trunk pages and the leaves each
lists, from the trunk the header names
```

### sqlite-freelist

```code
(sqlite-freelist free usable page_size) -> (trunk count ((page str) ...))

the free pages as a freelist: trunk pages taken of them, each naming the
next and up to u/4 - 8 leaves, as SQLite keeps it for older readers
```

### sqlite-full-row

```code
(sqlite-full-row table_info row) -> values

a row given as values in column order, or as (col value) pairs, the
columns not named their defaults
```

### sqlite-groups

```code
(sqlite-groups sizes cap) -> (end ...)

the sizes cut into runs that each fit cap, the end of each run
```

### sqlite-head-of

```code
(sqlite-head-of path) -> :nil | str

the file's header, its first +sqlite_header_size bytes, as it is now
```

### sqlite-header

```code
(sqlite-header data) -> (page_size reserved pages counter cookie format encoding vacuum)

the fields of the file's header a reader needs, refusing what this
library does not read
```

### sqlite-header-str

```code
(sqlite-header-str old page_size reserved pages counter cookie [trunk free]) -> str

a header for a file of rollback journal mode, the fields this library
does not change kept from old, the header it was read from, if any; its
freelist the trunk page and how many pages are free, none if not given
```

### sqlite-index-entries

```code
(sqlite-index-entries entry positions descs) -> (payload ...)

an index's entries made from its table's rows, in its order: each a key
whose bytes sort as it does, its place after it, sorted by (cmp)
```

### sqlite-index-infos

```code
(sqlite-index-infos db table) -> ((name cols desc unique writable) ...)

the indexes of a table, each's columns as places, :nil if it is not one
this library can keep
```

### sqlite-index-runs

```code
(sqlite-index-runs pages page_size usable items sizes cap children [cells]) -> (pages seps)

one level of an index: the items cut into pages, each page's next item
going up as the entry between it and the next. With no children they are
leaves, of cells if they are made; else a page's cells are each a child
and the item after it, its right-most child the one after its last
```

### sqlite-journal-pages

```code
(sqlite-journal-pages journal) -> :nil | (old_pages page_size ((page str) ...))

the pages a rollback journal holds, :nil if it has no magic, as one a
commit has not yet synced; each header of it and the records after it,
up to the first whose checksum is wrong, a record cut short
```

### sqlite-journal-str

```code
(sqlite-journal-str old_pages page_size ((page str) ...)) -> str

a rollback journal as SQLite writes one: its header in a sector,
the magic, how many records, a nonce, the file's pages before, the
sector and the page size; then each page as it was, its number before
and after it a checksum, the nonce and each +sqlite_sum_step th byte back
from the end
```

### sqlite-key-str

```code
(sqlite-key-str values) -> :nil | str

the values as the key of a unique set, numbers that are equal the same,
:nil if one is NULL, as NULLs are never equal
```

### sqlite-key-values

```code
(sqlite-key-values positions rowid values) -> values
```

### sqlite-keys-in

```code
(sqlite-keys-in db entry rowid values)
```

### sqlite-keys-out

```code
(sqlite-keys-out db entry rowid values)
```

### sqlite-local

```code
(sqlite-local usable payload table) -> bytes on the page

how much of a payload of p bytes stays in its cell, the rest going to
overflow pages: a table leaf keeps up to u - +sqlite_table_less, an index cell less
```

### sqlite-locked

```code
(sqlite-locked path mode)
```

### sqlite-moved

```code
(sqlite-moved db entry rows rowid values row) -> (rowid values)

a row changed to the new, checked, its keys moved
```

### sqlite-name=

```code
(sqlite-name= str str) -> :t | :nil
```

### sqlite-near

```code
(sqlite-near int double) -> double

an integer to compare with a double: its double, but where that is the
double's and the double is whole, a hair either way as the integer is
more or less, so integers past 53 bits compare exactly
```

### sqlite-opt

```code
(sqlite-opt opts key [default]) -> value
```

### sqlite-overflow

```code
(sqlite-overflow pages page_size usable payload local) -> page

the payload past l bytes pushed as a chain of overflow pages, the number
of the first given back. Of a pager, the numbers of the chain are taken
first, as each page names the next
```

### sqlite-page-faults

```code
(sqlite-page-faults data page_size usable) -> :nil | str

every page of the file in one tree of its schema, page 1's own among
them, or in its freelist: none in two, none in none
```

### sqlite-page-number

```code
(sqlite-page-number pager) -> page

the next page a pager gives out
```

### sqlite-page-str

```code
(sqlite-page-str page_size usable type cells right one) -> str

a b-tree page of the cells, in key order, the first at the end of the
usable room; right the right-most child of an interior page, one page 1
```

### sqlite-pager

```code
(sqlite-pager free next) -> pager

pages given out of free, lowest first, then next and on
```

### sqlite-pager-own

```code
(sqlite-pager-own pager pages)

the pages a tree had given out first, in the order given, its builder's
(sqlite-tree-order), so a tree made again of much the same lands on the
pages it had, their bytes the same
```

### sqlite-parsed

```code
(sqlite-parsed db sql) -> (kind info)

a CREATE of the schema parsed once, kept by its text, which it is of
alone, so never wrong to keep
```

### sqlite-payload

```code
(sqlite-payload data page_size usable idx payload table) -> str

the payload of p bytes whose cell has it from idx, its overflow chain
followed
```

### sqlite-payload-str

```code
(sqlite-payload-str pages page_size usable payload table [mid]) -> str

a payload as a cell has it: its length, mid, a table leaf's rowid, what
stays, and the first page of its overflow, which is pushed
```

### sqlite-push-page

```code
(sqlite-push-page pages page one) -> page number
```

### sqlite-put-row

```code
(sqlite-put-row rows rowid values) -> rows
```

### sqlite-rank

```code
(sqlite-rank value) -> 0..3

the order of the kinds: NULL, numbers, text, blobs
```

### sqlite-recover

```code
(sqlite-recover path)

a commit cut short put right: a hot journal played back, a file not yet
renamed over it gone, a whole copy back, a part of one gone
```

### sqlite-rollback

```code
(sqlite-rollback path)

a hot journal played back: the pages it holds put back as they were,
the file cut to the pages it had, written whole beside and renamed over,
then the journal removed; one with no magic refused, a commit of
sqlite3's not yet synced, perhaps still going on
```

### sqlite-row-at

```code
(sqlite-row-at rows rowid) -> idx

where a rowid is or goes, by halves
```

### sqlite-schema-row

```code
(sqlite-schema-row db name) -> :nil | row
```

### sqlite-shape

```code
(sqlite-shape table_info ((rowid row) ...) opts) -> (row ...)

the rows selected put in order, cut to the limit, and the columns picked
```

### sqlite-size

```code
(sqlite-size path) -> :nil | bytes
```

### sqlite-stored

```code
(sqlite-stored table_info values) -> (rowid values)

the values as stored, each column's affinity applied, the INTEGER
PRIMARY KEY taken out as the rowid, :nil if none given
```

### sqlite-table-entry

```code
(sqlite-table-entry db name) -> entry
```

### sqlite-table-level

```code
(sqlite-table-level pages page_size usable ((page key) ...) one) -> root | level

the interior pages over children, each child but a page's last a cell of
it and the largest rowid under it, the last its right-most: the root if
they fit one page, else the level of them
```

### sqlite-text-number

```code
(sqlite-text-number str) -> :nil | num | double

the number text is, spaces about it let be, as SQLite reads one: digits,
a point and an exponent, a sign before
```

### sqlite-tree

```code
(sqlite-tree data page_size usable root) -> ((rowid payload) ...) | (payload ...)

the entries of the b-tree from page root, in order: of a table its
rowids and payloads, of an index its payloads
```

### sqlite-tree-order

```code
(sqlite-tree-order data page_size usable root) -> (page ...)

the pages of a b-tree in the order its builder takes them: of a table
every overflow page of its leaves' cells, then its leaves, then each
level above, the root last; of an index each level from its leaves up,
each page after the overflow pages of its cells. A tree made again of
much the same, given its pages in this order, has them as it had
```

### sqlite-tree-pages

```code
(sqlite-tree-pages data page_size usable root) -> (page ...)

every page of the b-tree from page root: its interior pages and leaves,
and each overflow page of its cells, in no order
```

### sqlite-uniques

```code
(sqlite-uniques db entry) -> ((positions fmap) ...)

the key sets of the table's unique indexes, made the first time asked,
kept in the entry till a change of its indexes lets them go
```

### sqlite-user-row

```code
(sqlite-user-row table_info rowid values) -> row

a row as a caller has it: the rowid in its INTEGER PRIMARY KEY, a REAL
column's whole number a double, as SQLite stored it to save room
```

### sqlite-varint

```code
(sqlite-varint str idx) -> (num idx)

the varint at idx of the str, and the index just past it
```

### sqlite-varint-size

```code
(sqlite-varint-size num) -> 1..9
```

### sqlite-varint-str

```code
(sqlite-varint-str num) -> str

the varint of a number, a negative one 9 bytes
```

### sqlite-whole

```code
(sqlite-whole double) -> :nil | num

the integer a double is, if it is one SQLite keeps as an integer
```

### sqlite-why

```code
(sqlite-why table_info) -> :nil | str

why this library can not write a table, from its CREATE alone
```

### sqlite-writable

```code
(sqlite-writable db entry) -> entry

the entry if this library can write it, else why not, thrown
```

### src-actions?

```code
(src-actions? op forms) -> :t | :nil

is the list a map made of keys and the functions they are for, an event
map: a (scatter) into a map it makes, each value a name, the keys not
keywords alone
```

### src-call?

```code
(src-call? n) -> :t | :nil

is the first form of the list a name it may be a call of
```

### src-def?

```code
(src-def? n) -> :t | :nil

is the node a definition of a function, a macro or a method
```

### src-forms

```code
(src-forms n) -> (node ...)

the forms of a list, not its comments
```

### src-key?

```code
(src-key? n) -> :t | :nil

is the node a keyword, but :t or :nil
```

### src-must

```code
(src-must n rule forms) -> :t | :nil

must the list be over more than one line, a gap that always breaks,
more than the one of its last arguments for a rule with :one, or a
definition with a body that stands alone. A definition among others is
a line if it fits, whatever is in it
```

### src-node

```code
(src-node kind pre text) -> node
```

### src-op

```code
(src-op n) -> :nil | str

the operator of a list, its first form if that is a word
```

### src-repl?

```code
(src-repl? n) -> :t | :nil

is :repl_error anywhere in the form
```

### src-rule

```code
(src-rule n prule argi op forms) -> rule

the rule for a list, given the rule of the form it is in and which of
its arguments it is. A quoted list with a word first is code, made to
be run, and is laid out as code is
```

### src-table?

```code
(src-table? n op forms) -> :t | :nil

a table: a quoted list of atoms alone, or of lists, one of +rows_ops,
or a form of eight or more atoms alone, after what heads its names and
values if it is bindings, (scatter (Fmap) ...)
```

### src-text

```code
(src-text lines from to) -> str

the text of the source from (line col) to (line col)
```

### src-word?

```code
(src-word? n) -> :t | :nil

is the node a name, of a function say: no constant, keyword, number or
string, and nothing quoted
```

### st3-channel

```code
(st3-channel pan) -> channel
```

### st3-effect

```code
(st3-effect player chan effect param note row)

what an effect of a row does at once, and sets going for its ticks
```

### st3-event

```code
(st3-event player chan cell row)

a channel's cell read: its note, its sample, its volume and effect
```

### st3-period

```code
(st3-period note c2spd) -> period

the period of a note, 1 C-0 and on, of a sample of so many frames a
second at C-4, as Scream Tracker has it, its table 32 times as fine
before it is moved down an octave a time, as OpenMPT has it: else the
bits lost are 15 cents
```

### st3-play

```code
(st3-play player chan tick0)

a tick of a channel: its volume and pitch as its effects move them
```

### st3-row

```code
(st3-row player)

the first tick of a row: each channel's cell, or held back by a note
delay to a later tick of it
```

### st3-tick

```code
(st3-tick player)

one tick of an S3M: a row read at its first, every channel played,
the row long so many ticks as the speed says, times a pattern delay
```

### st3-toneporta

```code
(st3-toneporta player chan note)

a note, if there is one, to slide to, and which way
```

### st3-wave

```code
(st3-wave wave pos) -> num

a vibrato's or tremolo's wave at pos, 0 to 63, -255 to 255: sine, a
ramp down, a square of 255 and 0, or random
```

### stage

```code
(stage imports fn [arg ...]) -> stage

imports a path or a list of them
```

### stage-form

```code
the source of a stage's task. in and out are each a form, done the

mailbox told it has finished, if any. No function of this module is
called in a backquote: it is looked for as the form is made, when the
module's names are gone
```

### stage-in

```code
an in stream whose mailbox the stage gives the one before it
```

### stage-mbox

```code
a mailbox as a form
```

### stages-load

```code
(stages-load stream pixmap type stages) -> :t | :nil
```

### stages-run

```code
(stages-run stages [done]) -> stages

a pipeline whose ends are stages too: the first a source, made with no
in stream, :nil, the last a sink, with no out stream, :nil. Sound is
so, a microphone at one end, a speaker or a file at the other. It runs
by itself, done, if given, is sent :t when the sink has finished
```

### stages-save

```code
(stages-save pixmap type stream stages) -> :t
```

### stages-write

```code
(stages-write stream stages) -> :nil | (out done)

the stages from the last to the first, the last writing the stream
and saying when it is done, and the stream to the first the caller's;
:nil if one does not say where it is in +stages_patience
```

### standby-end

```code
the CPU's children are ready: the GPU that stood in for them is let go

of, and a frame it had out is not waited for
```

### stands-floats

```code
(stands-floats (stand ...)) -> floats

as the kernel has them
```

### star-at

```code
(star-at pu pv bright_band) -> (x y stretch way lon lat)

a way at random, as many to an area of sky anywhere, more of them in
the galaxy's band if bright_band; where it is on the map, pu and pv its
pixels to a radian, and how much the map stretches the sky across there
```

### star-bright

```code
(star-bright canvas x y stretch k warm long spikes)

a core, rings of glow, and spikes so long that thin to nothing, each
its way across and down, (dx dy), a pixel of sky long
```

### star-dot

```code
(star-dot canvas x y stretch r argb)

a round dot of the sky, r pixels, stretched across
```

### star-draw

```code
(star-draw fn x reach)

fn draws a star at x across the map, and again a map's width over if it
reaches past an edge
```

### star-faint

```code
(star-faint canvas x y stretch k warm)

a pixel or so, k 0 to 1 how bright, warm 0 to 1 how warm
```

### star-middling

```code
(star-middling canvas x y stretch k warm)

a little bigger, and a glow round it
```

### star-shape

```code
(star-shape cx cy rx ry) -> path

an ellipse of eight sides, enough for a dot a pixel or two across
```

### star-spike

```code
(star-spike k part) -> pixels

how long a bright one's spikes are, of many lengths, part 0 to 1
```

### stars-draw

```code
(stars-draw) -> canvas
```

### stars-view

```code
(stars-view canvas w h seed)

a flat view of stars over a canvas w by h, as many to an area as the
sky's map has, the same of the same seed, so a view drawn again has
them where they were
```

### start

```code
start a child, where the farm says
```

### state-of

```code
(state-of froms beside) -> index

the state of these elements and what is beside the place, a new one if
it is not known, none of no element
```

### stdio-get-args

```code
(stdio-get-args stdio) -> cmd_line
```

### stop

```code
stop a child
```

### storage-ask

```code
(storage-ask svc type [body wait]) -> :nil | answer

one thing asked of a service, and what it says. :nil if it says
nothing in the time, seconds, or with :t, as long as it takes while
the service is there: a sweep or a check of a big store is minutes.
A new mailbox each time: an answer that comes late is to a mailbox
nobody reads
```

### storage-block

```code
(storage-block name [svc]) -> :nil | data

a block by its name, from the service if it has it, and if not from
another member that has. The asker goes to the other member, a
service never asks another and waits: two that did, each of the
other, would wait for ever
```

### storage-block-at

```code
(storage-block-at name svc) -> :nil | data

a block by its name, if that service has it. It is checked against
its name here too, what came may not be what was sent
```

### storage-block-retry

```code
(storage-block-retry name svc secs) -> :nil | data

a block by its name, of any member that has it, asked again each
second till there is one, or for secs seconds
```

### storage-check

```code
(storage-check [mend svc]) -> :nil | (name ...)

the blocks that are not what their names say, in hex. With mend they
are let go of. Waited for while the service is there, it reads every
block it keeps
```

### storage-claim

```code
(storage-claim image) -> :nil | :t

is the store in that file this process's to serve. It is if no
process that is still there has said it is its own. It says so, in
a file beside the image, waits a moment, and looks again: of two
that say so at once the last to write is what both read, so one of
them goes on and the other does not. Not if the note can not be
written, the volume of the image not there, a stick taken out
```

### storage-claimed

```code
(storage-claimed note) -> str

the process that has the store whose note that is, image.member, its
id as the note's one line has it, empty if there is none
```

### storage-commit

```code
(storage-commit svc path from byte_count names) -> (:ok entry) | (:stale entry) | (:missing names) | (:full :nil) | (:lost :nil)

a path set to the object of these blocks, all put already. The blocks
of its manifest are put as blocks, (store-manifest-make), and only the
name of its top is sent: no message is the whole of a big object. A
block that was not answered is :lost, one there was no room for :full
```

### storage-copies

```code
(storage-copies path [copies svc]) -> :nil | num | (:ok entry) | (:none :nil) | (:lost :nil)

how many members are to keep the blocks of the object a path is, the
dial: more for what must not be lost, or is read a great deal, fewer
for what can be had again. 0 is as many as the store says. It is a
write of the path, and the members come to it as they hear. Without
copies, how many it is now, :nil if there is no such object
```

### storage-copy-dial

```code
what a copy did, with the dial of how many keep it, if it was said,

set at the new path as it was at the old
```

### storage-copy-object

```code
(storage-copy-object from to src dst [was tick]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:lost :nil) | (:none :nil) | (:stopped :nil)

(tick byte_count) -> :nil | :t
the object the path from is in the store of the service src, set at
the path to in the store of dst, provided to is now was, as
(storage-put-stream) has it, with its dial of how many keep it. The
stores need not be of one mesh, and it passes through no file: only
the blocks dst has not got are had of src and put, a few at once, so
an object much of which dst has already is little sent, and a copy
that was stopped goes on from where it was. Stores of blocks of other
sizes have it read as a stream and put. tick as for
(storage-put-stream). :none if there is no object at from
```

### storage-copy-tick

```code
a copy read as a stream goes on while no block of it is lost
```

### storage-cut

```code
(storage-cut members [svc]) -> :nil | :t

for a test: the member is as if it could not reach those members,
its tender does not look at them. None, and it can reach all again
```

### storage-delete

```code
(storage-delete path [from svc]) -> (:ok entry) | (:stale entry) | (:none :nil) | (:lost :nil)

there is no object of that name from now, provided it is from
```

### storage-from

```code
what a path is said to be now, as it is sent: ? not said, - none
```

### storage-get

```code
(storage-get path [svc]) -> :nil | data

all of an object. :nil if there is none, or a block of it can not be
had. Its blocks are asked for so many at once, (storage-gets), and
written into it as they come, its length known from its manifest:
between machines it is the going and coming that takes the time, and
a block at a time was a quarter of what the link could carry
```

### storage-get-file

```code
(storage-get-file path file [svc tick]) -> (:ok byte_count) | (:none :nil) | (:lost :nil) | (:host :nil) | (:stopped :nil)

(tick byte_count) -> :nil | :t
what a path is, to a file of the host, read as a stream, so of any
length. :none if there is no such object, :host if the host will not
make the file, :lost if a block of it could not be had. tick as for
(storage-put-stream). A file not written whole is taken away. A file
there already is only written over once all of it has been had, into
a file of its own next to it, so it is as it was if it is not. That
file is only taken away once it is copied over whole: if the copy
fails, :host, it is kept, the one whole copy there is
```

### storage-gets

```code
(storage-gets svc hashes) -> (:nil | data ...)

blocks by their names, asked of a service all at once, each checked
against its name. One it has not got, or that is not what its name
says, is had of another member that has it, (storage-block), or :nil.
Once one has said nothing in the time, the rest are only looked at,
and those not there are :nil: there is no service to say who else has
```

### storage-has

```code
(storage-has svc names) -> str

which of these blocks the service has, "1" or "0" for each, asked a
manifest block's worth at a time, so no one ask is big. "0" for those
it did not answer
```

### storage-heard

```code
what a mailbox has been told: waited for, or if the service has been

quiet already, only what is there now
```

### storage-info

```code
(storage-info [svc]) -> :nil | emap

what the store is: :id :member :members :block_size :copies :objects
:blocks :free, and :pins, the prefixes this member holds all of
```

### storage-info-read

```code
(storage-info-read answer) -> :nil | emap

what a service said of its store, as (storage-info) gives it: for
what asked with (storage-send), of several at once
```

### storage-join

```code
(storage-join [image size id copies force wait stop]) -> :nil | netid

the store of this machine is started, in this session: the one in
that file, storage/store.img if it is not said, made if there is
none, of so many MB. Its id is what is said, or the mesh's own,
(storage-key-id), or store. :nil if another process has it, or it
could not be started, and then it is not claimed. wait and stop are
as (storage-start) has them
```

### storage-key-id

```code
(storage-key-id [file]) -> :nil | id

the id of the store of the mesh this machine is of: made from its
key, so machines given the same key are of the same store with
nothing said, and not the key, nor anything the key can be had from.
:nil if the machine has no key
```

### storage-list

```code
(storage-list [prefix svc]) -> :nil | (entry ...)

the paths that begin so, in order
```

### storage-manifest

```code
the blocks of the object a path is, (bytes names tree), :nil if there

is none. Its manifest is had a block at a time, a big one's is a tree
of them, (store-manifest-walk)
```

### storage-member

```code
(storage-member [file]) -> :nil | emap

what this machine was told when it was made a member: :image, :size
in MB, :id and :copies if they were said, and :travels, :t if it is
a machine that is taken away from the others, a laptop. :nil if it
never was a member
```

### storage-member-forget

```code
(storage-member-forget [file])

this machine is not started as a member by itself any more. Its
store is left as it is
```

### storage-member-save

```code
(storage-member-save image size [id copies file travels])

this machine is a member, of the store in that file, from now on
```

### storage-member-travels

```code
(storage-member-travels travels [file]) -> :nil | :t

this machine is one that is taken away from the others, or is not
now. :nil if it is no member
```

### storage-members

```code
(storage-members [change svc]) -> :nil | (member ...)

who the members of the store are meant to be. With a change, "+id"
a machine is joined to it, "-id" one is retired: it is told to this
member, and the others hear of it as they meet
```

### storage-pace

```code
(storage-pace tick grace [svc]) -> :nil | :t

how often the member's tender looks, 0 for only when told, and how
long a member is not heard from before what it kept is kept by
others, from now on
```

### storage-pages

```code
(storage-pages hash block_size svc) -> :nil | pages

the manifest of that name, its top had now, :nil if it can not be
```

### storage-pages-ask

```code
(storage-pages-ask svc names) -> (:asked mbox)

which of a chunk's blocks the service has, asked and not waited for:
a chunk is a manifest block's worth of names, so one ask
```

### storage-pages-chunk

```code
(storage-pages-chunk pages chunk) -> :nil | (chunk names has)

the names of the blocks of a chunk, +store_manifest_names of them from
chunk times that, and which the service has, asked and not waited
for, (storage-pages-has?). A child of a block of the manifest of
height h is over the names of 1000^(h - 1) chunks
```

### storage-pages-has?

```code
(storage-pages-has? pages at) -> :t | :nil

the service has block at, as far as is known: till it has said which
of the chunk it has, it is taken to, and a block it has not got is had
from another member when it does not come, (storage-block-retry). A
seek does not wait for the answer before its first block is asked for
```

### storage-pages-keep

```code
(storage-pages-keep pages chunk) -> chunk

the last two kept: the blocks asked for ahead may be of the next
```

### storage-pages-name

```code
(storage-pages-name pages at) -> :nil | hash

the name of block at of the object, :nil if its part of the manifest
can not be had, (elem-get pages +storage_pages_lost)
```

### storage-pages-node

```code
(storage-pages-node pages hash height) -> :nil | names

the names of a block of the manifest below the top, kept a while
```

### storage-pin

```code
(storage-pin prefix [off svc]) -> :nil | (prefix ...)

this system holds all of every object whose path begins so, or with
off no longer does. What is pinned now
```

### storage-pinned-by

```code
(storage-pinned-by path [svc]) -> :nil | (member ...)

the members that have that path pinned, that hold all of its object,
as far as this system knows. Every member is told what each has pinned
```

### storage-pins-missing

```code
(storage-pins-missing [svc]) -> :nil | (name ...)

the blocks of what is pinned that this system has not got yet, in
hex. None, and it is all here
```

### storage-put

```code
(storage-put path data [from svc]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:lost :nil)

a path is set to an object of this data, as (storage-put-stream)
```

### storage-put-few

```code
(storage-put-few svc stream size) -> :nil | (blocks hashes mbox)

the next few blocks of a stream, their names, and the service asked
which of them it has, the answer to be read from mbox. :nil at the end
```

### storage-put-file

```code
(storage-put-file path file [from svc tick]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:lost :nil) | (:none :nil) | (:stopped :nil)

a path is set to an object of what is in a file of the host, of any
length, as (storage-put-stream). :none if there is no such file
```

### storage-put-land

```code
(storage-put-land flight most how quiet) -> (flight how quiet)

the answers to blocks put, ((mbox hash) ...), the oldest first, till
no more than most are on their way. :full if one said there was no
room, :lost if one said nothing. Once one has said nothing in the
time, the rest are not waited for, only looked at
```

### storage-put-stream

```code
(storage-put-stream path stream [from svc tick]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:lost :nil) | (:stopped :nil)

(tick byte_count) -> :nil | :t
a path is set to an object of what is read from a stream, to its
end, provided it is now the object from: its name, "" for none, and
not given, not to say. :stale with what it is if it is not that. It
is read a few blocks at a time, so what is put can be of any length,
and only the blocks the service has not got are sent. tick, if given,
is told how many bytes more have been read each time, and says :nil to
stop: :stopped, and the path is as it was.

The blocks go as a steady few on their way, +storage_put_window, the
next sent as each is answered, from one few read to the next. Sent a
few at once and all waited for, they were a burst on the line and then
nothing: 8MB to another machine 5.8 s, and a film played over the
same line waited 153 ms for a block; sent so, 4.0 s, and it waited 2
```

### storage-puts

```code
(storage-puts svc blocks hashes) -> :ok | :full | :lost

blocks put to a service all at once, not one after the other, and
then what it said of each looked at, (storage-put-land)
```

### storage-read

```code
(storage-read path offset len [svc]) -> :nil | data

part of an object, only the blocks that part is in, and the blocks of
the manifest that name them, are asked for
```

### storage-record

```code
(storage-record rec member kind [what]) -> rec

a thing done, kept to be sent, if there is a recorder
```

### storage-record-ask

```code
(storage-record-ask svc mbox [stop]) -> :nil | :t

a member is to tell that mailbox what it does, for so long, or with
stop, not to. With :nil for the mailbox, it is to tell nobody
```

### storage-record-members

```code
(storage-record-members [group]) -> (netid ...)

the services of every member of a store of that group that is there,
on every machine, *Storage if not given
```

### storage-record-name

```code
a block as a record names it, enough of it to be told from the rest,

- for none, a path deleted
```

### storage-record-new

```code
(storage-record-new) -> rec

what a task of a member keeps of its recorders: each, (mbox until),
and the lines it has still to send
```

### storage-record-run

```code
(storage-record-run write until [group stop]) -> lines

what every member of a group does, each line given to write as it
comes, till the time is until, (pii-time), or a mail is on the stop
mailbox. Each member is asked again each second, and one that has
come since is asked then too. write is given :nil when nothing has
come for a tenth of a second, for one that holds lines back to send a
few at a time. How many lines there were. Its names
are its own, record_..., so that write finds its own
```

### storage-record-seed

```code
(storage-record-seed write [group]) -> lines

what every member of a group has now, as the lines a recording of it
from the start would have left, each given to write: who each sees,
what each has each path as, the blocks of each object, and which of
them each keeps. So a recording begun now has what came before. How
many lines there were. Its names are its own, seed_..., so that write
finds its own
```

### storage-record-send

```code
(storage-record-send rec) -> rec

what was kept is sent, in one mail
```

### storage-record-to

```code
(storage-record-to rec text) -> rec

a recorder, the mailbox in hex, is told from now, or for longer. -
and a mailbox, that one is not, and - alone, none is
```

### storage-recording?

```code
(storage-recording? rec) -> :nil | :t

is a recorder told, those whose time is up are forgotten
```

### storage-rename

```code
(storage-rename from to [was svc]) -> (:ok entry) | (:stale entry) | (:none :nil) | (:lost :nil)

the path to is given the object the path from is, and from is then no
more, in one step: nothing is copied, a path is only the name of the
object it is. Provided to is now the object was, "" for none, :nil not
to say, :stale with what it is if it is not. :none if from is not.
What a program does that is to come through anything: write a path of
its own, see that all went as it should, and rename it to where it is
to be, and who reads that has the old object or the new, whole
```

### storage-resize

```code
(storage-resize megabytes [svc]) -> :nil | path

the store of this member put on a volume of that many MB, a copy on
this machine, and the file it is in now: storage/store.8192MB.img for
storage/store.img. A machine whose member it is starts it from there
from now on. :nil if it is that size already, or can not be made so,
and it is as it was. The member answers nothing while it copies
```

### storage-resized-name

```code
(storage-resized-name image megabytes) -> path

where a store of that file is put when it is made that size: beside
it, the size in the name, storage/store.8192MB.img
```

### storage-restore

```code
(storage-restore name [prefix svc]) -> :nil | (restored newer)

the objects whose paths begin so are as they were in the snapshot,
all of it if not said, how many were set back, and how many paths
there are now under the prefix that the snapshot has not, which are
left. :nil if there is no such snapshot
```

### storage-result

```code
(storage-result answer) -> (:ok entry) | (:stale entry) | (:missing names) | (:full :nil) | (:none :nil) | (:lost :nil)

what the service said of a write, as (store-commit) gives it. :lost
if it said nothing
```

### storage-retire

```code
(storage-retire start [svc]) -> (:ok member ...) | (:none) | (:many id ...) | :nil

the member whose id starts so retired, case aside, as (storage-service-on)
takes the start of a system id. Only if one member's id starts so:
:none if none does, and :many and theirs if more than one, none retired
```

### storage-same-file?

```code
(storage-same-file? path file [svc]) -> :nil | byte_count

an object, read as a stream, is what is in a file of the host, byte
for byte and no longer. How long that is
```

### storage-seen

```code
(storage-seen path [svc]) -> :nil | (seen members)

how many of the members are known to have what a path is now, and
how many members there are: seen by 4 of 5
```

### storage-send

```code
(storage-send svc type [body]) -> mbox

one thing asked of a service and not waited for. Where what it says
will be, to be read when it is wanted: several can be asked at once,
of several services, and be on their way together
```

### storage-service

```code
(storage-service [name]) -> :nil | netid

the Storage service of this system, or one of another name, a test's
```

### storage-service-of

```code
(storage-service-of who [name group]) -> :nil | netid

the Storage service of a store by its id, or of a machine by the start
of its system id, as mesh lists it: what is in it looked at, put or
got, as a client, this machine no member of it if it is another's
```

### storage-service-on

```code
(storage-service-on system) -> :nil | netid

the Storage service of another machine, by the start of its system id
in hex, as mesh lists it: what is in its store looked at, put or got,
as a client, this machine no member of it
```

### storage-settle

```code
(storage-settle [svc wait]) -> :nil | (met fetched dropped)

the member's tender is told to look now, and what it did is waited
for: how many members it compared notes with and found something
new, how many blocks it fetched, and how many it let go of
```

### storage-snapshot

```code
(storage-snapshot name [prefix svc]) -> :nil | count

a snapshot of the objects whose paths begin so, all if not said, kept
as snapshots/name/ and their paths, how many: no block is copied, see
lib/fs/store.inc. :nil if the name is not one a snapshot may have,
not empty, no / or space
```

### storage-snapshot-drop

```code
(storage-snapshot-drop name [svc]) -> :nil | count

a snapshot is gone, how many paths it had. Its blocks are let go of by
a sweep, if nothing else is made of them
```

### storage-snapshots

```code
(storage-snapshots [svc]) -> :nil | ((name count) ...)

the snapshots there are, and how many objects each is of
```

### storage-start

```code
(storage-start image [:size bytes :id str :name str :block bytes :force :t

	:group str :member str :tick us :grace us :copies num :node node :wait s
	:stop mbox]) -> :nil | netid
the service is started on this node, or that one, to keep the store that is in
that file of the host. If there is none there and a size is given,
one is made of that many bytes, the store id, and this system its
member. :nil if there is no store and none could be made. What is
there and is not a store is left as it is, unless force: then it is
made one, and what was there is gone, a disk that is to be a store.
If the service of that name is there already, it is that one.

name is what it is known by on this system, @Storage. group is what
the members of a store find each other by, over every machine,
*Storage. member is who it is, this system: another only for a test
of several members on the one machine. tick is how often its tender
looks, 0 for only when it is told to, and grace how long a member is
not heard from before what it kept is kept by others.

wait is how long it is given to say it is up, 30 s, or :t, as long
as it takes while its task is there, or its node, on another: a big
store is minutes opening, and one given up on comes up all the same.
Mail to stop, a mailbox of the caller, while it waits, and the service
is told to give up its open: the caller is to go, and the store is to
be another's. That mail is left there for the caller to read

node is the node it is started on, this one if not said. Another
was tried, so that the hashing of a block and its writing were done
beside what the asker does: each block's crossing of the link cost
more than the second core gave, a copy into a store fell 61 to 50
MB/s, a read from it 116 to 60
```

### storage-stat

```code
(storage-stat path [svc]) -> :nil | entry

what a path is now, :nil if there is no object of that name
```

### storage-state

```code
(storage-state [svc]) -> :nil | emap

what a member is, as its tender and other members ask it: :member
:store :digest :members :retired :cut :tender
```

### storage-state-read

```code
(storage-state-read answer) -> :nil | emap

what a service said of itself, as (storage-state) gives it
```

### storage-stop

```code
(storage-stop [svc]) -> :nil | :t

the service puts what it has on the volume and goes
```

### storage-stop-here

```code
(storage-stop-here) -> (netid ...)

each store kept on this node puts what it has on its volume and goes,
(storage-stop), those of the *Storage group: a node that is to end
ends with no volume part written
```

### storage-stores

```code
(storage-stores [name group]) -> ((id svc member) ...)

each store of the mesh, by one member of it that is up, as the group
says who is there, this machine's first if it has one, its member :nil:
the members of a store have the one tree. The group's name, the
service, its machine, and the store and member. A name and group of
their own are a test's
```

### storage-stream

```code
(storage-stream path [mode svc ahead]) -> :nil | stream

an object as a stream, as a file is, for what knows nothing of a
store, mode as (file-stream) has it.

+file_open_read, or no mode: to read, (read-line) (read-blk)
(read-char) (stream-seek) and the rest. It has a block of the object
at a time, and the next few on their way, ahead, 4 if not said: so
the object can be of any size. :nil if there is no object of that
path.

+file_open_write: to write a new object, of nothing to begin with.
+file_open_append: to write on the end of the object that is there,
or a new one if there is none. The path is set to what was written
when the stream is flushed, (stream-flush), and when it is let go
of, as a file is: not before, and whoever sets it last has it. One
opened to write and let go of with nothing written is an object of
nothing, as a file would be. :nil if there is no service
```

### storage-stream-ask

```code
(storage-stream-ask st at) -> :nil | mbox

a block is asked for, and not waited for: of the service if it has
it, and if not of a member that keeps it, one after another of them
as the blocks go, so that what is ahead comes from several at once.
Where the answer will be, :nil if its part of the manifest can not be had
```

### storage-stream-fill

```code
(storage-stream-fill st) -> :nil | data | (:lost hex)

the next block. The blocks after it are asked for as this one is
read, Chris: "We could implament read ahead at the point of
consumtion ?", so that they are here, or on their way, when wanted.
One that did not come, or is not what its name says, is had the slow
way, from any member that has it, again and again for a while, a link
that dropped is made again in a few seconds. One that can not be had
is the stream's fault, (:lost hex) with its name, so that a reader can
know it is not the end of the object, (stream-fault)
```

### storage-stream-land

```code
(storage-stream-land st most) -> st

the answers to the blocks on their way, the oldest first, till no more
than most are. One not put as it should be, and the path is never set
```

### storage-stream-next

```code
(storage-stream-next st) -> :nil | data | (:lost hex)

the next block, had of the service, (storage-stream-fill)
```

### storage-stream-put

```code
(storage-stream-put st data flush) -> :nil | (:ok entry) | (:stale entry) | (:full :nil) | (:lost :nil)

more of an object that is written, and if it is a flush. Each whole
block is put as there is one, so what is written can be of any
length. At a flush the path is set to the object of the blocks so
far and what is left over, a last short block: till then it is what
it was, and one who reads it sees the old or the new and never a
part. What is left over is kept, a stream can be written on after
a flush, and the next sets the path again
```

### storage-stream-seek

```code
(storage-stream-seek st offset whence) -> pos

it is read from there from now: from the start, from where it is, or
from the end. What was asked for ahead is not waited for, its
answers are to mailboxes nobody reads, and what is ahead of the new
place is asked for at the next read. That read waits for a block,
Chris: "a seek, pays the cost, but it allways does in any streaming
object"
```

### storage-sweep

```code
(storage-sweep [svc]) -> :nil | num

the blocks no object is made of are let go of, how many. Waited for
while the service is there, it reads every folder of blocks
```

### storage-there?

```code
(storage-there? svc) -> :nil | :t

is the task of a service there still: one of this node can be asked,
one of another only if its node is
```

### storage-unclaim

```code
(storage-unclaim image)

the store in that file is nobody's to serve, if it was this process's
```

### storage-user-pin

```code
(storage-user-pin [svc file]) -> :nil | prefix

on a machine that travels, the area of the user of this session,
usr/<user>/, is pinned here, so that when it is taken away it has all
of it. The user is the session's own, run.sh -u name, or the one the
machine has, usr/current. :nil if it does not travel, or there is no
user, or no service
```

### storage-volume-check

```code
(storage-volume-check [svc mend]) -> :nil | (line ...)

what is wrong with the volume the store is on, a line each, (exfat-check):
a cluster two files have, one in use marked free, a chain cut short, a
directory kept that is not as the device has it. With mend, a cluster
in use is marked so, one nothing has is free, and a last line says
so. Waited for while the service is there, it reads every directory
```

### storage-wait

```code
(storage-wait path [wait want svc]) -> :nil | (seen members)

wait till most of the members have what a path is now, or as many as
want, and not longer than wait, seconds, 10. :nil if they have not by
then: a member that is cut off from most of the others has that
every time, and that is how a writer knows.

A write is taken by the one member whoever can be reached. One that
most members have keeps its path when members that were apart meet,
(store-keeps), so a writer that must not have its write set aside
waits for this, and takes :nil as not written
```

### storage-walk

```code
(storage-walk path state visit [at wait svc]) -> :nil | (state trail)

visit is '(lambda (state data at count) ... (list state next))
a gopher is sent to an object. It has what it was given, state, and
a function, visit, and goes to the
blocks of the object one at a time, the first, or at: the function is
given what it has, the block, which block it is and how many there
are, and gives what it has now and the block to go to next, :nil when
it is done. What it has then comes straight back here, with its
trail, ((member at) ...), the members it was at in the order it went
to them and the block it came to each for: where
a block it wants is not kept by the member it is at, it is sent on,
as it is, to one that keeps it, and carries on there.
:nil if there is no such object, a block it went to could not be had,
the function threw, or nothing came back in the time, seconds.

visit is the function written out, quoted, not a function: it is
sent as text, with what it has, and that is all there is of the
gopher, so it can be sent on to wherever the next block is. What it
has must print as it reads, numbers, strs, lists of them.

Each member has a task that runs the gophers that are at it, a block
of each in turn, ./gopher.lisp. A function has a second for a block:
it is made to give way and to look at the clock each time it goes
round, and one that has had its second is done with, :nil comes back.

The rules of ChrysaLisp are the rules of a visit: it does not call
itself. It goes round with a loop, or by asking for the block again
```

### storage-walk-answer

```code
(storage-walk-answer mbox [wait]) -> :nil | (state trail)

what a gopher sent with (storage-walk-send) came back with, as
(storage-walk), waited for so many seconds at most, or with :t till
it comes
```

### storage-walk-send

```code
(storage-walk-send path state visit [at svc]) -> :nil | mbox

a gopher sent, as (storage-walk), and not waited for: where what it
comes back with will be, for (storage-walk-answer). So many can be
out at once
```

### storage-where

```code
(storage-where name [svc]) -> (netid ...)

the other members a block of that name may be had from, those that
are to keep it first. The service says who, it does not ask them
```

### store-at

```code
(store-at store) -> str

where its count of changes is now, to give back to (store-since)
```

### store-block-drop

```code
(store-block-drop store name) -> :nil | :t
```

### store-block-file

```code
(store-block-file store name) -> path

where on the volume a block of that name is kept, or is to be put
```

### store-block-get

```code
(store-block-get store name) -> :nil | data

the block of that name. :nil if it is not kept here, and :nil if what
is kept is not it: it has gone wrong, and is no use to anyone
one that is not kept is known not to be, with no look at the volume:
a member is asked for many it has not got, by those looking for one
```

### store-block-has?

```code
(store-block-has? store name) -> :nil | :t

is a block of that name kept here. The names of what is kept are
held, read from the volume once as it is opened: to look one up on
the volume is to read two directories of it
```

### store-block-put

```code
(store-block-put store data) -> :nil | name

a block of this data is kept, and its name. If it is kept already
there is no more to do. :nil if there is no room for it
```

### store-blocks

```code
(store-blocks store) -> (name ...)

every block that is kept here, whatever is in it, as the volume has it
```

### store-blocks-found

```code
(store-blocks-found store [going]) -> :nil | ((name folder) ...)

every block that is kept here, whatever is in it, as the volume has
it, and the folder it is in. With going, it is asked before each
folder is read, the long part of a big store's open, and if it says
:nil the walk is given up, :nil. A block is in a folder of blocks/,
so the folders are listed one after another, no walk of a tree: the
blocks of one share the one string of its path
```

### store-buckets

```code
(store-buckets count least) -> num

how many buckets a map of a store has for so many in it: one for every
+store_per_bucket. A find of a str whose hash it has already is a look
through its bucket, and so many is no slower than one a bucket, timed
```

### store-check

```code
(store-check store [mend]) -> (name ...)

the blocks kept here that are not what their names say, gone wrong
on the disk, all at once, (store-check-step). With mend they are let
go of, to be had again from another member that has them right
```

### store-check-begin

```code
(store-check-begin store [mend])

a check of every block on the volume, a step at a time,
(store-check-step). One under way is let go of
```

### store-check-busy?

```code
(store-check-busy? store) -> :nil | :t
```

### store-check-end

```code
(store-check-end store) -> :nil | (name ...)

a check is over, the blocks it found wrong
```

### store-check-step

```code
(store-check-step store [until]) -> :nil | :t

more of a check, till it is time until, if there is one. :t if there
is more to do. A folder of blocks at a time, then each of its blocks
read: one whose data is not what its name says, or that is not known
to be kept, is wrong, and with mend let go of. One let go of since its
folder was listed is not
```

### store-close

```code
(store-close store) -> :nil

all that it has is on the device: a save under way is done
```

### store-cluster-shift

```code
(store-cluster-shift size block_size) -> num

the clusters of a store's volume no bigger than its blocks: a block is
a file, and takes a cluster at least, so of 64KB blocks on clusters
of 128KB, those of a volume over 32GB, half of it was never used. No
smaller than exFAT's own for its size, nor than 4096 bytes
```

### store-commit

```code
(store-commit store path names size [from]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:missing names)

a path is set to the object of these blocks, which are kept here
already, provided it is now the object from: "" for none, :nil not
to say. :stale with what it is if it is not. :missing with those of
the blocks that are not kept here
```

### store-commit-root

```code
(store-commit-root store path hash [from]) -> (:ok entry) | (:stale entry) | (:missing names)

a path is set to the object of the manifest of that name, as
(store-commit), every block of the manifest and of the object kept
here already: what is not is :missing, the blocks of the manifest that
are not, or if they all are, those of the object. So the writer of a
big object sends the blocks of its manifest as blocks, and then only
the name of its top, (store-manifest-make)
```

### store-copies

```code
(store-copies store path [copies]) -> :nil | num | (:ok entry) | (:none :nil)

how many members are to keep the blocks of the object a path is: the
dial. As many as the store says, unless it is set, to more for what
must not be lost or is read a great deal, to fewer for what is big
and can be had again. 0 sets it back to what the store says.

It is a write of the path like any other, by this member, and the
others hear of it as they do of any: then those that are now to keep
its blocks fetch them, and those that no longer are let go of them.
Without copies, what it is, :nil if there is no such object
```

### store-count

```code
a store counts the changes to its path map from when it was opened,

and has for each path the count at its last change, so that another
member can be told only what is new since it last asked,
(store-since). The counts are of this opening of it, which has a
name, :epoch: one who knew the counts of another is told everything
```

### store-cut

```code
(store-cut store data) -> (block ...)

an object as the blocks it is kept in, each the block size but the
last. One of nothing is no blocks
```

### store-delete

```code
(store-delete store path [from]) -> (:ok entry) | (:stale entry) | (:none :nil)

there is no object of that name from now, provided it is from, as
(store-commit). Its blocks are there till they are swept
```

### store-digest

```code
(store-digest store) -> hash

the path map and the members, as one name: two members with the same
have nothing to tell each other. It is asked for by every member each
time it looks. Of the paths, it is kept as the map changes,
(store-digest-mix): made of every path each time something changed it
was 940 ms of a map of 220000. It is held till something changes
```

### store-digest-mix

```code
an entry into the digest of the path map, or out of it, the same: each

is the hash of its line, and they are put together by xor, in any
order. So the digest is kept as the map changes, (store-digest). Not
while the map is read as a store is opened, the file has it
```

### store-entries

```code
(store-entries store) -> (entry ...)

every entry of the path map, those deleted too, what is told to
another member
```

### store-entry-line

```code
the path is last, it may have spaces in it

how many copies, if it is said, is after the deleted, 0/5: an entry
written before there was such a thing reads as not said
```

### store-find

```code
(store-find store path) -> :nil | entry

what a path is now, one that is deleted too, or gone
```

### store-fold

```code
(store-fold store path state step) -> :nil | (state)

(step state data index) -> state
an object read a block at a time, in order, each given to a function
with what the last one gave: what it gives at the end, as (store-walk).
A name is found where a function is called from, not where it is
written: what (store-walk) calls its function must not be step, or
the step below would be this very lambda
```

### store-folder

```code
(store-folder store) -> path

the folder blocks are put in now, the next once one has so many
```

### store-get

```code
(store-get store path) -> :nil | data

all of an object
```

### store-gone-read

```code
(store-gone-read store data) -> count

the lines of a file of the gone into :gone, how many. Of two of a path
the later is kept, whichever file it is in
```

### store-grow

```code
(store-grow table count [per]) -> table

a map of a store made twice as big when it has more than so many to a
bucket, +store_per_bucket if not said, as the store grows: once in a
while, not at every insert
```

### store-held

```code
(store-held store) -> (name ...)

the names of the blocks kept here, as they are held: what
(store-block-has?) goes by. No reading of the volume
```

### store-held-read

```code
(store-held-read store) -> :nil | ((folder names) ...)

the blocks kept here as the file held has them, (store-held-save). :nil
if there is none, or it is not whole
```

### store-held-save

```code
(store-held-save store) -> store

the names of the blocks kept here, and their folders, as the file
held: what a store is opened with next time, in place of reading
every folder of blocks/, which of a million blocks took minutes. Each
folder, how many, then their names as they are, 32 bytes each; and at
the end how many in all, so that a file not all written is not taken
```

### store-held-stale

```code
(store-held-stale store) -> store

what is kept here is about to change: the file held is no longer
what is kept, and goes, before the change is made
```

### store-holders

```code
(store-holders store name [among copies]) -> (member ...)

the members that are to keep a block of that name, as many as there
are to be copies, the store's if it is not said, of the members, or
of those given, the ones that are there. Each member is given a
number made from its id and the name, and those with the greatest
keep it: so every member works out the same, nobody has to be asked,
and when a member comes or goes only the blocks that are its share
move

What was worked out is kept, the members in the block's order, for
as long as it is asked of the same members: a member asks it of
every block it knows of each time it looks to its share, and it is a
hash and a sort for each
```

### store-info

```code
(store-info store) -> (objects blocks free)

how many objects, how many blocks kept, and the room left in bytes
counted, not listed and put in order to be counted: it is asked often
```

### store-join

```code
(store-join store members [retired later]) -> :nil | :t

these are members too, and those are retired, as another member has
it. Both only ever grow, so two that are put together are the same
whichever way round, and a member that is retired stays retired. Was
there anything new
```

### store-journal-add

```code
(store-journal-add store entries) -> :nil | :t

entries of the path map are on the volume, at the end of the journal,
as the one write. Three quarters full, a save is begun, so it is done
before the journal is full; full, the save under way is done now, and
one begun, to the other journal. :nil if there is no journal, or the
entries are more than one holds
```

### store-journal-open

```code
the two journals of a store that has just had its map read, the

older first: what each has that is later than the map is taken, and
the later is added to from where it ends. One that is not there is
made. How many entries were taken
```

### store-journal-read

```code
(store-journal-read store name want) -> :nil | (name clusters size count at lines)

a journal, made of want bytes if there is none: its count, where it
ends, and its lines that are whole and of that count
```

### store-journal-reset

```code
it has nothing in it, as it does when the map has just been written
```

### store-journal-switch

```code
changes go to the other journal from now, begun again, its count one

more than either's. The one they went to is as it was, and read as
the store is opened, till a map that has all that is in it is
written. Only so: if it is not yet, they go on where they were
```

### store-journal-write

```code
bytes of the journal, where they are on the volume
```

### store-keeps

```code
(store-keeps store a b) -> a | b

of two entries for a path that were written apart, the one that
keeps it. One that most members have, over one that they have not.
Else the one written more times, and else the one whose object has
the greater name: that is only so that every member chooses the same
```

### store-later

```code
the path map or the members are not as they were, and it is not

written yet: what was learnt from another member can be learnt
again, so whoever keeps the store writes it when it has a moment,
(store-save), and till then :dirty says there is something to write
```

### store-lines

```code
(store-lines text) -> (line ...)
```

### store-list

```code
(store-list store [prefix deleted]) -> (entry ...)

the paths that begin so, in order, with those deleted if asked
```

### store-make

```code
(store-make path | stream size id member [block_size label copies]) -> :nil | :t

a new store with nothing in it, on a new volume of that many bytes.
id is the store's, any str with no space in it, member the id of the
member whose it is, the system id of its machine in hex. A path is a
new file of the host, a stream is written where it is and must be
that long. copies is how many members keep a block, 3
```

### store-manifest

```code
(store-manifest store hash [parts]) -> :nil | (size names tree)

the object of that name, if all its manifest is kept here, as
(store-manifest-walk). One that has been read is held: a name is of
the one thing for ever, and what an object is made of is asked again
and again
one that is held is so while its blocks are all still kept here
```

### store-manifest-make

```code
(store-manifest-make size names put) -> :nil | hash

(put data) -> :nil | hash
the manifest of an object of these blocks, each block of it given to
put, which keeps it and says its name: the name of its top. One of no
more than +store_manifest_names blocks is the one block, as it always
was. A bigger one is a tree of them, no block of it bigger than a
block of the object, so no message is ever the whole of it. Only the
top says how long the object is. :nil if put could not keep one
```

### store-manifest-read

```code
(store-manifest-read data) -> :nil | (size height names)

a block of a manifest. Of height 0 its names are of the object's
blocks, of more they are of blocks of the manifest one lower
```

### store-manifest-text

```code
(store-manifest-text size names) -> data

what is kept for an object: how long it is, and its blocks in order
```

### store-manifest-walk

```code
(store-manifest-walk hash fetch [parts]) -> :nil | (size names tree)

(fetch name) -> :nil | data
the object a manifest is of, each block of the manifest had by fetch:
how long it is, the names of its blocks in order, and the names of
the blocks of its manifest, the top first. :nil if a block of the
manifest can not be had. parts, if given, a list of two lists, is
given the names of the blocks of the manifest had and those not
```

### store-map-insert

```code
an entry goes in the path map, in place of what that path was. How

many objects there are is kept as it goes, it is asked with every
put, and to count them was a walk of the map each time.

A delete every member has is gone: out of the map, kept by itself in
:gone, and told as an entry is, (store-since). Without it a member
whose store was put back from before the delete would have the path
had again, and one told late of it would take it back. An entry
after it takes it out of :gone
```

### store-map-size

```code
the path map of a store as it is opened, a bucket for every

+store_held_per of so many paths. Made again only if that is not what
it is: each is put in its bucket again
```

### store-meet

```code
(store-meet store entries [later]) -> (changed ...)

what another member has in its path map is set against what this one
has. The paths that are not as they were here, their entries now.

An entry of theirs that comes after mine is taken, one that comes
before is not, mine will be taken there. The same entry: each now
knows the other has it. Two written apart: one keeps the path,
(store-keeps), with the counts of both, so that it comes after both
and whoever meets it next takes it; the other, if it is an object and
not a delete, is kept under another name, (store-other-name). Both
members come to the same, whichever does this. With later it is not
written to the volume now, (store-later)
```

### store-members

```code
(store-members store) -> (member ...)

who the members are meant to be, in order: every one that was ever
joined and has not been retired, away or not
```

### store-moment

```code
(store-moment store) -> moment

a walk of the path map as it is now, (store-moment-next)
```

### store-moment-end

```code
(store-moment-end store moment)

a walk is over, done or not
```

### store-moment-next

```code
(store-moment-next store moment) -> :nil | (entry ...)

the entries of the next bucket of the map as they were at the moment,
:nil when there are no more, and the walk is done
```

### store-most?

```code
(store-most? store entry) -> :nil | :t

do most of the members have this entry, as far as is known here. At
most one of two entries written apart can be so
```

### store-names

```code
(store-names data at count) -> (name ...)

names one after another in a str, 32 bytes each, count of them from at
```

### store-now

```code
(store-now store path) -> hash

the name of the object a path is now, "" if there is none: what a
writer says it is setting it from
```

### store-open

```code
(store-open path | stream member [going]) -> :nil | :stopped | store

a store that is there. :nil if the volume is not one. It is opened by
the member it was made for, or last opened by. Opened by another, a
machine given a new id, a disk moved to another machine, that member
takes the place of the one it was, in the members too: there is not
one more member, and (get :was store) is who it was. going is as
(store-blocks-found) has it: an open given up is :stopped, and has
written nothing but a journal where there was none
```

### store-open-leftovers

```code
the files a save that was not done left, of another save than gen or

gone past hi, to be removed by the next, and no number of theirs had
again
```

### store-open-line

```code
an entry of the map as it was written, as the store is opened. One

gone since, or that goes now, a member retired, is not had in the
map: it is pushed to out, it is in the digest that was written.

The rest go in the map as (store-map-insert) would put them, less what
has no part in an open, nothing walks the map nor plans yet and the
digest is the one written, and less a find of each, a save has a path
once: 100k read 257 -> 173 ms
```

### store-other-name

```code
(store-other-name entry) -> path

the name an entry is kept under when another keeps its path: the
path, and the start of the name of its object. Every member makes
the same name of it
```

### store-pin

```code
(store-pin store prefix [off]) -> store

this member holds all of every object whose path begins so, wherever
else it is kept, and does not let go of it. With off it no longer
does
```

### store-pinned-by

```code
(store-pinned-by store path) -> (member ...)

the members that hold all of the object of that path, as far as is
known here: it is under what they have pinned. Not one that is retired
```

### store-pinned-lines

```code
(store-pinned-lines store) -> (line ...)

what every member has pinned, as lines, member count prefix: a line a
prefix, the prefix last, it may have spaces in it. A member that has
none pinned now is a line with no prefix, so that is known too
```

### store-pinned-read

```code
(store-pinned-read store lines) -> :nil | :t

lines of (store-pinned-lines), as another member has them or as they
were kept: of each member, what is of a greater count than is had
here is taken. If it is of this member, its pins are that now: an
image put back from an older copy. Was anything new
```

### store-pinned-take

```code
(store-pinned-take store lines [later]) -> :nil | :t

what another member says is pinned, taken in and kept
```

### store-pinned?

```code
(store-pinned? store path) -> :nil | :t
```

### store-pins-missing

```code
(store-pins-missing store) -> (name ...)

the blocks of what is pinned that are not kept here yet, in hex.
None, and what is pinned is all here: the machine can be taken away
```

### store-plan-adds

```code
(store-plan-adds store paths)

these paths are to be added to each plan there is, when there is
time, (store-plan-step). One walked already is walked again
```

### store-plan-begin

```code
(store-plan-begin store among)

a plan made anew, of every path as it is now, a walk at a time,
(store-plan-step). What is added meanwhile goes in it too
```

### store-plan-block

```code
a block of an object: this member's to keep, or if not, others' with

who they are, and if it is here it is theirs to have. One of another
object too may have more keepers, or be mine for that one
```

### store-plan-busy?

```code
(store-plan-busy? store) -> :nil | :t

there is more to add to a plan, or one is being made
```

### store-plan-dropped

```code
a block that is no longer kept
```

### store-plan-forget

```code
(store-plan-forget store)

what a member is to keep is to be worked out again
```

### store-plan-free

```code
what is kept to be let go of, let go of, 1024 at a time, till it is

time until if there is one. :t when it is all gone
```

### store-plan-held

```code
a block that is kept now
```

### store-plan-let-go

```code
a plan no longer wanted, kept to be let go of a part at a time by

(store-plan-step): one of a million blocks is millions of entries,
20 ms let go of at once
```

### store-plan-object

```code
(store-plan-object store plan path entry) -> :nil | object

the manifest of a path's object, every block of it wanted, a big
one's are a tree of them, and the object if it is all here: its blocks
are each to be placed, (store-plan-block). If it is not all here,
what the object is made of is known when the rest of it comes
```

### store-plan-step

```code
(store-plan-step store [until]) -> :nil | :t

more of the plans worked on, till it is time until if there is one:
what is to be added to them first, then what is to be let go of, then
a plan being made anew, which when it is made is the plan, the old
one to be let go of. :t if there is more to do
```

### store-plan-walk

```code
(store-plan-walk store walk plans [until]) -> :nil | :t

the paths of a walk into each of those plans, so many blocks at a
time, till it is time until, if there is one. :t when it has been
through them all. A path is as it is in the map when it is come to
```

### store-plan-want

```code
a block this member is to keep: wanted, not another's, and missing

if it is not here
```

### store-plans

```code
(store-plans store) -> (plan ...)

the plan there is, and the one being made, if they are
```

### store-put

```code
(store-put store path data [from]) -> (:ok entry) | (:stale entry) | (:full :nil)

a path is set to an object of this data, provided it is now from, as
(store-commit). Nothing is kept if it is not
```

### store-rank

```code
(store-rank name among copies) -> (member ...)

of those members, the ones that are to keep a block of that name, as
many as there are to be copies. It is worked out of the name and who
they are and nothing else: anything that knows the two knows who
keeps a block, a gopher too, and has nobody to ask.

The members are put in an order that is the block's own, and the
first so many keep it. So to ask for more copies adds members to
those that keep it and moves it from none, and to ask for fewer
takes the last of them away
```

### store-read

```code
(store-read store path offset len) -> :nil | data

part of an object, only the blocks that part is in are read
```

### store-rename

```code
(store-rename store from to [was]) -> (:ok entry) | (:stale entry) | (:none :nil)

the path to is set to the object from is, with its copies, and from is
then no more, provided to is now the object was, as (store-commit). The
two in one call: a service, one task, answers nothing between them
```

### store-resize

```code
(store-resize store path size) -> :nil | store

the store moved to a new volume of that many bytes, made there: every
file of this one copied to it as it is, the blocks above all, and
then the path map, the members and the pins written there as the
store has them, which a store that was full may not have had room to
write, and a journal of the new volume's own size. A copy on the one
machine, no member asked for anything: bigger, or smaller if what
there is fits. :nil if it can not be made or does not fit, and the
store is on the volume it was on, as it was. The old volume is left
as it was
the names the function given to (exfat-walk) uses are not names it
has, vol and path, it is called from inside it and would have those
```

### store-restore

```code
(store-restore store name [prefix]) -> :nil | (restored newer)

the objects whose paths begin so are as they were in the snapshot,
all of it if not said: each path that is not as it was is set back,
and one deleted since is had again. How many were set back, and how
many paths there are now under the prefix that the snapshot has not,
which are left. All at once, (store-snap-step). :nil if there is no
such snapshot
```

### store-save

```code
(store-save store) -> store

the path map, the members and the pins, as they are now, written all
at once: a save under way is done, and one begun and done
```

### store-save-begin

```code
(store-save-begin store)

a save of the path map as it is now, (store-save-step). Not if one is
under way
```

### store-save-busy?

```code
(store-save-busy? store) -> :nil | :t
```

### store-save-finish

```code
(store-save-finish store) -> store

a save under way is done now, all of it
```

### store-save-lines

```code
the lines of these entries to those of the file being made
```

### store-save-part

```code
the lines made so far, a file of that name. :nil if there is no room
```

### store-save-step

```code
(store-save-step store [until]) -> :nil | :t

more of a save, till it is time until, if there is one, one thing at
least: a bucket of the map, a file written, some of the gone, the
file paths, or a file of the save before removed. :t if there is more
to do. One that can not write a file, there is no room, is given up:
the journal is not begun again till one is written
```

### store-seen

```code
(store-seen a b) -> (member ...)

the members that are in either list, once each, in order
```

### store-set

```code
the one way a path is changed here. from is what the writer says it

is now, :nil if it does not say. How many copies there are to be of
it is of the path, and stays as it is unless it is given
```

### store-sets

```code
(store-sets store sets) -> count

sets: ((path hash size deleted copies) ...)
paths changed as (store-set) with nothing said of what they are now,
many at once, the journal written the once for them all
```

### store-settled?

```code
(store-settled? store entry) -> :nil | :t

a delete every member has: it need be in the path map no longer, and
is gone, (store-map-insert)
```

### store-share

```code
(store-share store among) -> (wants extras)

this member's share, among the members that are there: the blocks it
is to keep and has not got, names, and those it has and is not to
keep, each (name holders), the members that are to.

It is to keep every manifest, a member has to know what an object is
made of to look after any of it. Of the blocks of an object, those
whose keepers it is one of, (store-holders), and all of them if its
path is pinned. How many keepers a block has is its object's to say,
(store-copies), and one that two objects are made of has as many as
the one that asks for more. A block that no object is made of is
neither, that is for (store-sweep)

What it is to keep is worked out the once, a plan, and kept up to
date: a path set adds its object to it, and what it wants and what
is others' are kept as blocks come and go. A tender asks this many
times a look, and to work it out each time was a walk of every block
of every object. Made anew only when the pins or who is there change,
or something was deleted or replaced, and this is the plan as it
would be made now, (store-share-now)
```

### store-share-now

```code
(store-share-now store among [until at_most]) -> :nil | (wants extras)

this member's share, as (store-share), with no more time taken at
the plan than till it is time until, if there is one, the rest of it
done later, (store-plan-step), and no more than at_most of each, if
given: a store's are a million and more. :nil if there is no plan yet for these
members, and none of what is others' while what was set is still to
be added: a block of it may be mine now.

A plan with more in it than there need be, a path deleted, is used as
it is while it is made anew: what it says is mine is mine or was, and
what it says is others' is theirs
```

### store-since

```code
(store-since store [at]) -> (entry ...)

the entries of the path map, those deleted too, that are not as they
were at that count, as (store-at) gave it. All of them if it is not
given, or is of another opening of the store
```

### store-snap-begin

```code
(store-snap-begin store kind name [prefix]) -> :nil | :t

a snapshot, :snapshot, a restore of one, :restore, or its drop, :drop,
of the paths that begin so, all if not said, done a step at a time,
(store-snap-step), of the map as it is now. :nil if the name is not
one a snapshot may have. One under way is let go of
```

### store-snap-end

```code
(store-snap-end store) -> :nil | (kind name got)

a snapshot, restore or drop is over, done or not, and what it came to:
how many set, of a restore (restored newer), :nil if it found no such
snapshot
```

### store-snap-step

```code
(store-snap-step store [until]) -> :nil | :t

more of a snapshot, restore or drop, till it is time until, if there
is one, a bucket of the map at least, the paths set by it written to
the journal the once. :t if there is more to do. A path it has set
already is not set again, it may come round as it was
```

### store-snapshot

```code
(store-snapshot store name [prefix]) -> :nil | count

a snapshot of the objects whose paths begin so, all if not said, how
many, all at once, (store-snap-step). Not of the paths of other
snapshots. :nil if the name is not one a snapshot may have
```

### store-snapshot-drop

```code
(store-snapshot-drop store name) -> count

a snapshot is gone, its paths deleted, how many, all at once,
(store-snap-step). Its blocks are let go of by a sweep, if nothing
else is made of them
```

### store-snapshot-name?

```code
(store-snapshot-name? name) -> :nil | :t

a name a snapshot may have: not empty, and no / or space in it
```

### store-snapshots

```code
(store-snapshots store) -> ((name count) ...)

the snapshots there are, and how many objects each is of
```

### store-span

```code
(store-span store) -> num

how many blocks the objects of a store are made of at most, how long
they are in blocks, or how many it keeps if more: what a map of its
blocks is to be big enough for
```

### store-stat

```code
(store-stat store path) -> :nil | entry

what a path is now, :nil if there is no object of that name
```

### store-sweep

```code
(store-sweep store) -> num

the blocks that no object is made of are let go of, how many, all at
once, (store-sweep-step). Not while an object is half written: its
blocks are kept before its path is set
```

### store-sweep-begin

```code
(store-sweep-begin store)

a sweep, of every path as it is now, a step at a time,
(store-sweep-step). One under way is let go of
```

### store-sweep-busy?

```code
(store-sweep-busy? store) -> :nil | :t
```

### store-sweep-end

```code
(store-sweep-end store) -> :nil | num

a sweep is over, how many it let go of. Its sets are let go of a part
at a time, (store-plan-step): of a million blocks they are millions
```

### store-sweep-step

```code
(store-sweep-step store [until]) -> :nil | :t

more of a sweep, till it is time until, if there is one. :t if there
is more to do. First what every path is made of, a manifest or 256
of its blocks at a time, then the blocks kept, a bucket of them at a
time: one that no object is made of, and that was not put since the
sweep began, is let go of. A path set meanwhile is walked before any
more are: its blocks may have been put before the sweep began
```

### store-text

```code
(store-text lines) -> text
```

### store-touch

```code
a path is not as it was
```

### store-tree-text

```code
(store-tree-text size height names) -> data

a block of the manifest of a big object, over the blocks of its
manifest that are one lower, the lowest of them over its blocks
```

### store-vv-bump

```code
(store-vv-bump vv member) -> vv

one more write by a member. A vv is ((member count) ...), in the
order of the members' ids, so two that say the same are the same
```

### store-vv-cmp

```code
(store-vv-cmp a b) -> :same | :after | :before | :apart

a against b: after it, it has as many or more of every member's
writes, before it, or apart, each has some the other has not
```

### store-vv-count

```code
(store-vv-count vv member) -> num
```

### store-vv-merge

```code
(store-vv-merge a b) -> vv

the most of each member's writes that either has
```

### store-vv-total

```code
(store-vv-total vv) -> num

how many times the path has been written, as far as it knows
```

### store-walk

```code
(store-walk store path state visit [at]) -> :nil | (state)

(visit state data at count) -> (state next)
an object read a block at a time, where the reading says to go. The
function is given what it had, a block, which block it is and how
many there are, and gives what it has now and the block to read
next, :nil when it is done. It starts at the first, or at at. What
it has at the end is given in a list, so that an end of :nil can be
told from :nil: there is no such object, or a block it went to is
not kept here. A block there is not, past the end, is the end.

This is how a search is sent to the data: what it has is small, and
with the function is all there is of it, so it can be carried on by
whoever has the next block
```

### store-walk-new

```code
(store-walk-new paths) -> walk
```

### store-wanted

```code
(store-wanted store [prefix]) -> (held missing)

the blocks the objects of these paths are made of, as two sets of
names in hex: those kept here, and those that are not. The blocks of
its manifest are of an object too. An object whose manifest is not
all kept here has those of it missing, what its other blocks are is
not known
```

### str-only

```code
(str-only str char_class) -> str

each char of a str that is not of the class made a _, to be a file's name
```

### str-tree

```code
(str-tree str) -> tree

the tree of a text, or of its binary, (tree-str) the other way
```

### str?

```code
(str? form) -> :t | :nil
```

### str??

```code
(str?? form) -> :t | :nil
```

### streak-side

```code
(streak-side to way) -> doubles

the unit side of a streak along way seen from the eye, square to both
the line to it and its way; any side square to way where the two are one
line, a bolt of your own seen from the cockpit
```

### stream-diff

```code
(stream-diff a b c)

difference between streams a and b, write to stream c
outputs in standard "Normal diff" format
```

### stream-patch

```code
(stream-patch a b c)

patch stream a with stream b, write to stream c
accepts standard "Normal diff" format
```

### strip-buffer?

```code
(strip-buffer? named) -> :t | :nil
```

### strip-carry

```code
where the instances a draw carries are in those of its job, (offset

length): a floats of them or its bytes, put there the once however
many draws of the job have them, a thing drawn in the frame and in
each map of its light. Of (shader-strip), whose lists these are
```

### strip-cull

```code
:nil or :none none, :front those that face us, :flat none and with no

depth, any other those that face away
```

### strip-draws

```code
the draws of a strip, or of a pass, each as +strip_draw and its blocks

and names, and its own cull if it says one, :none to draw every
triangle of an open mesh in a frame that culls. One that is the draw
before but for its mesh and its instances says so, and no more; and
the run of one, (mesh inst run), a nums of the meshes and instances of
those after that are the same, is put after it
```

### stripes-apply

```code
(stripes-apply doc items text) -> :nil | version

make a copy of a document what the text of a delta says it is. items
is the copy's items by id, an Fmap, those that are not sent again are
kept, with what they are flattened to. The version it is then at
```

### stripes-delta

```code
(stripes-delta doc log have version) -> text

what a copy of the document at version have needs to be the document
as it is, at version: the layers, as the ids of their items, and the
items that changed, or all of them
```

### stripes-full?

```code
(stripes-full? log have version) -> :t | :nil

does a copy at version have need the whole document to be at
version. log is ((version changes) ...), the newest last, changes is
ids or :all. It does if what happened since have is not all in the
log, or any of it was :all
```

### strips

```code
a job for each child of the CPU's farm, a strip of the frame, or with

no rows a job of nothing, which has a child fetch every mesh and
picture and say it is ready
```

### structure-field

```code
a line that is not a union, the base after it
```

### structure-line

```code
a line of a structure, the base after it. A union is lines that all

start at the one base, and it ends where the longest of them does. A
union can have a union in it. This did call itself for each, by name,
and it is a function of a module, its name is gone once the module
has loaded, so a structure with a union in it could not be made. The
unions that are open are a list, each (lines next base longest)
```

### sub-frames-frame

```code
(sub-frames-frame render draws passes n frame mesh [over]) -> :nil | :t

a frame given to the render, (. render :frame), as the mean of n
sub-frames if the GPU draws it and n is more than one, after the
passes, else as it is: no sub-frames on the CPU. mesh is the number of
the render's square, (sub-frames-mesh), frame the count of frames.
The draws are as (. render :frame) takes them, their blocks made or
not; each is named the render's files, a pass having no pair of its
own, and one whose blocks are made all the rows. over, for the GPU
alone, is (files pvals pictures draws), to change the whole picture
before it is shown, one sub-frame or more: the mean drawn by files, a
pixel shader with textures for the four and then for pictures, and
floats second third fourth, 1 for each counted, and then draws, over it
```

### sub-frames-mesh

```code
(sub-frames-mesh render mesh) -> render

the square over all of the frame the mean is drawn on, as the mesh of
that number of the render's
```

### sub-frames-past

```code
(sub-frames-past rung) -> num

the rung of the app's own ladder at a rung of the GPU's, the rungs of
the sub-frames being on top
```

### sub-frames-rung

```code
(sub-frames-rung rung) -> num

how many sub-frames at a rung of the GPU's ladder, 0 all of it
```

### sub-frames-status

```code
(sub-frames-status render n) -> str

how many sub-frames a frame is the mean of, for a line of status:
", AA n" or ", AA off" when the GPU draws, else ""
```

### sub-frames-turns

```code
(sub-frames-turns n frame) -> (angle ...)

the way round the ring of each of n sub-frames, frame the count of
frames, whose oddness turns them half the way between two
```

### substr

```code
(substr text substr) -> matches

the text as it is, every character itself; an empty one is never found
```

### sv-agree

```code
what is known both ways, either :nil if there is no such way
```

### sv-apply

```code
a built in op whose args are all worked out before it, they are in a,

b and c, as many as it has
```

### sv-arith

```code
one step of + - * /, by the types of the two sides
```

### sv-at

```code
-> (register offset [:t])

where a slot of the frame is, and :t if it is a single there, 4 bytes
a slot, the attrs of a vertex of a floats
```

### sv-atan2

```code
the angle of the point x y, both kept, to a new register, by the

function of sys/math of the singles, the floats' own. Each to its place
from where it was put by if it was, as sv-pow
```

### sv-back

```code
a value that waited, in registers again, any it gave up, (sv-evict)
```

### sv-block

```code
code for the statements of a function
```

### sv-buf-data

```code
(sv-buf-data name data) -> address

where the elements of a buffer of a pixel shader are, 4 bytes each: a
:buf's block, a floats' singles or a str's bytes. There is nothing a
buffer not there could be read as, so it is an error
```

### sv-buf-slots

```code
room in the frame for the buffers of a program, for each where its

elements are, found there by its name
```

### sv-called

```code
(sv-called ((label code) ...) keep) -> code

the code of some functions, each called only by those after it, but for any that
is not called now, all its calls being written in place, nor of the labels to keep
```

### sv-calls

```code
(sv-calls code) -> (label ...)

the functions code calls, each once
```

### sv-calls?

```code
does this expression call a function of the shader ? Walked with a

list as the stack of what is still to be looked at
```

### sv-code-text

```code
(sv-code-text) -> str

the code so far as lines of VP source, all of it if a native function
can hold it on any CPU, +sv_piece_most. If not its biggest functions
are each made a native function of its own, with a copy of the small
ones it calls, till what is left is no more than that: those are put
in pieces, (sv-pieces-text), and what calls one has its constants
had back after. All of a frame's slots are the one function's
whichever native it is in, as none calls itself
```

### sv-const

```code
a float constant, to a new register, the nearest single, kept as one
```

### sv-d

```code
the double of a float register, the one register
```

### sv-define

```code
a new variable, set to the value of an expression
```

### sv-doubles

```code
a doubles of n numbers, all 0
```

### sv-element

```code
(sv-element buf at) -> num

what a register that is where an element of a buffer is is known by, the slots of
the buffer and of the variable that says which it is; never that of a slot
```

### sv-emit

```code
a call of the system can lose the registers things are reached by
```

### sv-evict

```code
a float register given up by the value furthest from being wanted, the

first of those that wait for their op, (sv-run), which goes to a slot
of its own: where the value has its registers it has the slot's
offset, till it is wanted, (sv-back). -> :nil if none waits
```

### sv-fill-code

```code
the code that walks the triangles, to the code list. The slots are

those of the bindings in (sv-fill-source)
```

### sv-fill-source

```code
-> (text frame_size params vary_slots)

the VP source of the native function that fills triangles with a
pixel shader. params is where in the frame the caller's numbers go,
(ntris stride tstride vw vh cx0 cy0 cx1 cy1 cull dy vary), vary is the
first of a slot for each number of the varyings, where in a placed
vertex that number is, in bytes
```

### sv-floor

```code
floor of a register, in place
```

### sv-func

```code
(sv-func name) -> a +sv_func
```

### sv-func-source

```code
-> text

the VP source of the native function for a function of a file of
functions. It is called from Lisp as any native function is. Its
frame is on the stack, or one of more than +sv_frame_stacked, that a
task's stack might have no room for, is off the heap. A number arg is copied to it. A doubles arg is
read where it is, by a register, the first three of them, if the
function never sets it, else it is copied too. What it gives is a
new double, num or doubles, and a doubles is made first and written
straight into.
```

### sv-getf

```code
a register to write. One that nothing is known of, as its value may

be wanted again, else the one free the longest
```

### sv-getr

```code
as (sv-getf), and the last that was free if something is known of each
```

### sv-index

```code
(sv-index node) -> (node num)

where an element of a buffer is, as what is to be worked out and how
many on from there, that goes in the load or the store: the numbers
of a sum of ints
```

### sv-int

```code
(sv-int node) -> :nil | num

the number an int expression is, if it is one written there, or a
constant that is one: it goes in the instruction, and is not loaded
```

### sv-keep

```code
(sv-keep name func info) -> native

keep the numbers that go with a native function just made
```

### sv-kept

```code
(sv-kept name) -> :nil | native

the native function of that name if it is there from before, and
the numbers that were kept with it, +native. Nothing of the program is read
to find out. The numbers are written last, after the function is
whole, so if they are there it is. Many nodes meet a program at once,
the children of a farm: one may find the function there and its
numbers not yet, or half written, by another node making it. It waits
a while for them whole, ending ")", before it makes it itself
```

### sv-kernel-source

```code
-> (text frame_size)

the VP source of the native function for a kernel. Its frame starts
with the inputs, then where each buffer's elements are, then what
the loop keeps
```

### sv-knows

```code
(sv-knows what) -> :nil | r

an integer register that is known to hold this, a free one first
```

### sv-ld

```code
a float from a slot of the frame, or from where that slot really is
```

### sv-ldf

```code
a float to a register, where it is, (sv-at): of the frame or a floats

the single it is, of a doubles the nearest single to its double
```

### sv-ldi

```code
(sv-ldi offset) -> r

an int from a slot, in a register that is the caller's to write
```

### sv-ldn

```code
a float from a slot, in a new register
```

### sv-leaf

```code
a value with nothing under it, the registers that hold it
```

### sv-learn

```code
what an instruction does to what is known of the registers. The

last arg of an instruction is what it writes
```

### sv-lin

```code
(sv-lin items) -> steps

lay out what is to be done, in order. What is still to be laid out is
on a stack, a list, and the next thing is the last of it
```

### sv-lin-branch

```code
the steps of a jump to a label if a bool is as sense says. The label

is in a cell, a list of it, it may not be made till the steps are done
```

### sv-lin-call

```code
(sv-lin-call node) -> items

a call of a function of the shader, each arg and what is done with it,
but one that is the same variable to every call, (sv-same). Then its
statements, if it is one that is written in place, or the call
```

### sv-lin-expr

```code
the steps of an expression, those under it still to be laid out
```

### sv-lin-stmt

```code
(sv-lin-stmt stmt) -> items

the steps of a statement. A label is in a cell, a list of it, that is
made as the steps are done
```

### sv-lines

```code
(sv-lines code) -> str

code as lines of VP source
```

### sv-mat

```code
code for an expression that is a matrix, where in the frame it is. A

variable is where it is kept. A product is worked out into new slots,
each number of it a row of the one by a column of the other. With
into, the last product of a chain is worked out there, a place that
is no part of what it is made from.
A product can be of products. It is laid out as steps first, a list
as the stack of what is still to be laid out, and the steps are then
done with a list of where each matrix so far is
```

### sv-mat-copy

```code
a matrix from one place in the frame to another
```

### sv-mat-vec

```code
a matrix times a vector that is in registers, to new registers. A

vec3 is by the 3 by 3 of the matrix
```

### sv-math

```code
sin, cos, exp, log, tanh, asin, acos or atan of a register, which is given up, to a new

register, each by the function of sys/math of the single as it is,
the float methods' own, so the two agree to the bit
```

### sv-name

```code
the name of the native function of a program, from the hash of its

source, and which make of this back end it is, and of the translator
of this CPU and the ops it knows: a VP64 function of the ops as they
were numbered before is not the function now
```

### sv-pieces-text

```code
(sv-pieces-text) -> str

the native functions of the pieces of a program, (sv-code-text), each
with its constants to hand
```

### sv-place

```code
(sv-place buf at) -> r

where an element of a buffer is, by the slots of the two, in a register to be read
and not written: it is free, and what is known of it stays so till it is wanted
```

### sv-place-again

```code
as (shader-vp-place), for a result that is used at once and let go

of, (sv-place-done), as a draw does. One let go of is used again,
every number of it is written, so there is no new one to make and
clear for each object of each frame. None is had by two draws: a task
gives way as it fills, and another may draw meanwhile
```

### sv-place-done

```code
what (sv-place-again) gave, let go of
```

### sv-pow

```code
x to the power y, both kept, to a new register. The power of the

system is of doubles, of the singles, its answer made the nearest single.
Each to its place from where it was put by if it was, it may be where
the other goes, else from its register, which the call leaves
```

### sv-program

```code
-> (main_param_offsets main_ret_offset), or those of the entry named

the code of a program, after its inputs have been given their slots.
A label that sets its constants and globals, then each function at a
label of its own. The labels start with the prefix, so that the two
programs of a pair can be in the one native function.
```

### sv-reached

```code
(sv-reached funcs entry) -> funcs

the functions that main, or the entry, calls, and those they call, and no other
of the file: each has room in the one frame, that may be on the stack
```

### sv-return

```code
the end of a function, or of one in place of a call. A return that is the

last thing has no jump to make
```

### sv-room

```code
n float registers free, or as many as there can be, before code that

may be jumped over, or a call: none may be given up in the one, as it
would be on the one way and not the other, nor between the other and
what is put by round it, (sv-spill), had back
```

### sv-run

```code
(sv-run steps) -> values

do the steps, the code comes out as they are done. The values are a
stack, a list, each the registers a value is in. While it waits there
it may have to give some up, (sv-evict), so it is had back as it is
taken, (sv-back)
```

### sv-same

```code
(sv-same funcs entry) -> fmap

the params that need not be passed: each call there is gives the same
input, varying or constant, or a param that is itself one of these,
and nothing sets the one or the other, by (sv-param), which it is. A
light's function is given the sun, the sky and the eye by each that
calls it, and gives them on. A function calls only those before it, so
they are looked at from the last, those that call each known by then
```

### sv-sets?

```code
does any statement of a block set this variable. The block is walked

with a list as the stack of what is still to be looked at
```

### sv-simple?

```code
(sv-simple? node) -> :t | :nil

is an int a variable, in its slot, and no number
```

### sv-slots

```code
room in the frame for a value of this type
```

### sv-source

```code
-> (text frame_size)

the VP source of the native function for a program
```

### sv-spill

```code
save the live registers, all of them or those of a list
```

### sv-src

```code
a float goes with every component of a vector
```

### sv-stf

```code
a float register to the frame or a floats as the single, to a doubles

as the double of it. Then the register is the double, every store is
of a register that is given up after, or loaded again before it is
used
```

### sv-store-part

```code
one register of a value to its slot
```

### sv-stored

```code
(sv-stored r at)

a slot is of this register now, and of no other, nor is any element where the
variable that was there said
```

### sv-take

```code
a register that is free, in use
```

### sv-taker

```code
an integer register that is free, in use
```

### sv-tex-coord

```code
a place of 0 to 1 that goes round again, in a float register, as

which pixel of that many it is, to a new int register. limit is
where in the frame the many is. The float register is used up
```

### sv-tex-mix

```code
two spread pixels, a and b, the second weighed w of 256, the first the

rest, to a, spread. b and t are used
```

### sv-tex-row

```code
the two pixels of a row, where it starts in y, at x0 and x1, mixed by

w, to y, spread
```

### sv-tex-slots

```code
room in the frame for the textures of a pixel shader, after its

inputs: for each where its pixels are, how wide and how high it is,
and how many bytes a row of it is, 8 bytes each. -> where each begins
```

### sv-tex-spread

```code
a pixel of 32 bits in r, each of its four bytes to 16 bits of its own,

blue, red, green and alpha from the bottom, so all four are weighed
and added at once with no carry from one to the next. t is used
```

### sv-tex-wrap

```code
a place of 0 to 1 that goes round again, in a float register, used

up, as the two pixels of that many either side of it, round again,
and how far it is from the first to the second, of 256: three new int
registers. limit is where in the frame the many is
```

### sv-texture

```code
the color of a picture at a place, four new float registers. at is

where in the frame the picture is said, uv the two registers of the
place, which are used up. The one pixel the place is in. A picture
of no width is none, and is nothing
```

### sv-texture-mip

```code
the color of a picture at a place, read filtered, (deftexture name

:mip), four new float registers: the four pixels round it blended, as
much of each as it is near, round again at the edges, the bytes of
all four at once in one register. The copies each half the size a GPU
reads far off are not had, it is the picture as it is. A picture of
no width is none, and is nothing
```

### sv-unread

```code
the stores of a function's own floats that nothing loads, as whatever

wanted them had them yet in a register, taken out of the code
```

### sv-var

```code
the frame offset of a variable, the last one of that name declared
```

### sv-vertex-source

```code
-> (text frame_size attr_slots out_slots)

the VP source of the native function that places vertices
```

### sv-verts-count

```code
how many vertices of a floats
```

### sv-want

```code
what is known by that name, (sv-learn), in a register that is the

caller's to write: a free one that has it yet, a copy of one in use,
or it is loaded from where it is
```

### sv-ways?

```code
(sv-ways? block) -> :t | :nil

is there more than one way through some statements
```

### sv-with

```code
(sv-with label parts apart) -> (label ...)

a function and all it calls, and those call, but for those apart
```

### svg-alpha

```code
(svg-alpha argb opacity) -> argb

the color's alpha by the opacity, a color of full alpha as it was
```

### svg-at

```code
(svg-at attrs sizes key default size) -> fixed

a coordinate of a gradient by its name, or its default, of the size it
is a % of, (svg-coord)
```

### svg-attr

```code
(svg-attr keys vals key) -> :nil | str

an attribute of an element, its style's properties among them,
(svg-styled)
```

### svg-bounds

```code
(svg-bounds paths) -> (x y w h)

the box of what the paths, ((closed path) ...), cover, of their points
```

### svg-char-len

```code
(svg-char-len text) -> bytes

the length of the first character of a UTF-8 string
```

### svg-chars

```code
(svg-chars text) -> (str ...)

the characters of a UTF-8 string, each cut from it where it is
```

### svg-coord

```code
(svg-coord str size) -> fixed

a coordinate of a gradient, a % of the size, 1 of a box, the
viewport's of the user's space
```

### svg-fill

```code
(svg-fill canvas clip blur rule polys)

a fill of the paint the canvas has, kept to the clip it is in, if it
is in one, put on after the paint, (canvas-clip); blurred if it is,
(sx sy): its coverage recorded, blurred, kept to the clip, and the
paint drawn through it, (canvas-clip-blur), its colours never
```

### svg-filter-blur

```code
(svg-filter-blur id log ids) -> :nil | (sx sy)

the deviations of the first feGaussianBlur of a filter kept in the
log, (SVG-load), across and down in the user space of what it is on
```

### svg-fit

```code
(svg-fit w h vw vh par) -> (sx sy tx ty)

a viewBox of vw by vh into a viewport of w by h as preserveAspectRatio
says, by default xMidYMid meet: none stretches it, meet fits all of it
in, slice fills the viewport with it, and the align places what is
left over
```

### svg-font

```code
(svg-font family weight style px) -> font

the face nearest of the .ctf fonts there are
```

### svg-geom

```code
(svg-geom keys vals names viewport) -> (fixed | :nil ...)

a shape's own geometry, never its parent's, SVG does not inherit it: a
size not given or not known none, a place 0, a % of the viewport's
width, its height, or of a radius its diagonal over root 2
```

### svg-gradient

```code
(svg-gradient id log ids) -> :nil | (kind attrs stops)

a linearGradient or a radialGradient kept in the log, (SVG-load), its
attributes over those of the one its href names, and so on, eight at
most, and its stops, or those of the nearest of them that has any
```

### svg-offset

```code
(svg-offset str) -> fixed

0 to 1, or a %; one not known 0
```

### svg-paint

```code
(svg-paint canvas val opacity paths m defs) -> :nil | :t

the canvas told to draw with a gradient, (:url id fall), defs the log
and the ids, (SVG-load): :t if it is to be drawn, a gradient or a color,
:nil if not. Of the gradient's box, objectBoundingBox by default, the
box of the paths, its gradientTransform, then m, the element's
```

### svg-painted

```code
(svg-painted canvas val alpha paths transform defs) -> :nil | :t

the canvas told to draw with a fill's or a stroke's paint, a gradient's
or a color's: :t if there is any to draw
```

### svg-passes?

```code
(svg-passes? keys vals) -> :t | :nil

the tests of an element as a switch has them: no requiredExtensions,
and a systemLanguage, if given, of English, en or en-
```

### svg-path-at

```code
(svg-path-at segs d) -> (x y ux uy) | :nil

the point a distance d along segments, and the unit way it goes there
```

### svg-path-segs

```code
(svg-path-segs paths m) -> ((x0 y0 x1 y1 len) ...)

the segments of a path's paths, by its own matrix if it has one, a
closed one closed, a move between them none
```

### svg-shift

```code
(svg-shift keys vals entry) -> fixed

a tspan's or a textPath's baseline as its parent's moved up by its
own baseline-shift: a length, a % of its font's size, or
sub and super by Open Sans's offsets for them
```

### svg-stop

```code
(svg-stop keys vals) -> (offset argb)

a stop of a gradient, its color with its stop-opacity
```

### svg-styled

```code
(svg-styled keys vals) -> (keys vals)

an element's attributes with the properties of its style attribute
over them, name: value; ..., as CSS has it: where both say a thing the
style is the one. The lists themselves if it has no style, else new
ones, the style gone from them, each of its properties in the place
of the attribute of its name, or after them all
```

### svg-text-decos

```code
(svg-text-decos val) -> (kind ...)

the decorations a text-decoration names, those that are drawn
```

### svg-text-lists

```code
(svg-text-lists keys vals) -> ((x ...) (y ...) (dx ...) (dy ...) (rotate ...))

the lists of a text's or a tspan's x y dx dy and rotate, one for each
character in turn, each last first to be popped
```

### swap

```code
(swap list idx idx) -> list
```

### swatch-colors

```code
(swatch-colors) -> (argb ...)

row by row: light to dark, a hue each 30 degrees across, then grey
```

### swatch-tip

```code
(swatch-tip what val [long]) -> :nil | str

what a cell is, in words, short as the toolbars' tips are; a colour
has none, as an ink of the bar has none
```

### swatches-on

```code
(swatches-on board) -> (swatches ...)

those open on the board
```

### sweep-along

```code
(sweep-along s spine i0 i1 section attrs [open t0 t1])

the section run along the path from sample i0 to i1 into the solid s:
(section i) -> ((d drop kind [from to]) ...), from and to what the edge
from the point to the next is drawn with across at each end, else its
d at each, the same number of points at every
sample, counter clockwise looking back along; (attrs along d kind) ->
doubles, what else a vertex is drawn with, along how far along the
path; open :nil, the default, both ends capped, :t neither, or a list
of two, each end :t open, as a ring all the way round is; t0 how far
into its first segment it starts, and t1 how far into its last it ends,
0 and 1 the default, so it may start and end between samples, there
the section and the places the straight between the samples'. Both
functions run in the caller's scope, never this one's, so no name
here hides one of theirs, (callback)
```

### sweep-area

```code
(sweep-area pts) -> double

twice the area of a section, more than 0 if it goes counter clockwise,
d to the left and up
```

### sweep-at

```code
(sweep-at spine k t d drop) -> doubles

the place d across and drop under the path t of the way from sample k
to the next, (path-at) at each, the straight between
```

### sweep-cap

```code
(sweep-cap s spine k t pts way attrs along)

the section pts t of the way from sample k to the next as a face of the
solid s, facing way, 1 on along the path, -1 back: its triangles of its
ears as it lies, banked, (sweep-ears), each counter clockwise there,
all turned the one way, as a turn that way faces there, left across up
of the path's frame, each place the very sum the sides' is, all of the
kind of the section's first point; a section of no area, the sides
meeting in a line, none
```

### sweep-ears

```code
(sweep-ears pts) -> (((d drop kind) ...) ...)

a simple polygon of points (d drop kind), counter clockwise as
(sweep-area) has it, cut into triangles of its points by its ears, each
of three in turn round it, so each counter clockwise, or flat where its
points lie in a line, to +sweep_flat, or are the same: those last, so
every point is a corner and the triangles meet each edge of it whole
```

### sweep-inside?

```code
(sweep-inside? pts p a b c) -> :t | :nil

is point p of a section in the triangle a b c of it, or on its edge
```

### sweep-ring

```code
(sweep-ring spine k t section) -> (left up (place ...))

the path's way across and its up at the sample nearest, and where each
point of the section is t of the way from sample k to the next, the
first again after the last: worked out the once for all the faces that
meet there
```

### sweep-section

```code
(sweep-section section k t) -> ((d drop kind [from to]) ...)

the section t of the way from sample k to the next, each point the
straight between its two, of the kind it is at k, and its across from
and to if it has them; caller, of (sweep-along), its caller's scope
```

### sweep-turn

```code
(sweep-turn pts a b c) -> double

twice the area of the triangle of points a b c of a section, more than
0 if they go counter clockwise, d to the left and up
```

### sym-code-hex

```code
a code as four hex digits, the high byte first
```

### sym-font

```code
(sym-font symbols radius joint cap) -> str

the whole of a .ctf, of symbols each (name items), in the order they
are given, from +sf_base
```

### sym-glyph

```code
(sym-glyph code paths) -> str

a glyph of a .ctf, docs/ai_digest/ctf_command.md. Its left edge is at
0, and its advance is how wide its ink is
```

### sym-names-text

```code
lib/consts/symbols.inc, the name of each symbol and its code
```

### sym-paths

```code
(sym-paths items radius joint cap) -> paths

the outlines of a thing, at the size they are worked in. radius is
half the weight of a stroke, on the grid
```

### sym-wind

```code
(sym-wind paths) -> paths

the outlines of one item, all turned if they must be so that the
biggest goes round the one way. A glyph is filled by the non zero
rule, and two outlines that go round opposite ways cut a hole where
they overlap, a disc on the end of a stroke did
```

### sym?

```code
(sym? form) -> :t | :nil
```

### sync-clean

```code
(sync-clean root [kept top]) -> :nil | (commit time top)

the waypoint a tree is at, if it is exactly that and changed in
nothing since, :nil if it has none or is not. top, if it is known
```

### sync-file-hash

```code
(sync-file-hash path size) -> str

the SHA-256 of a file, 32 bytes: read whole if small, the most of them,
else a piece at a time, so a file of any size is had, one bigger than
a string may be among them
```

### sync-from

```code
(sync-from node said root kept me [named herd_only]) -> :rig | :herd | :no

what a machine may do here, by who it is and the waypoint it says it
is at: anything, if it is this machine or one named, unless it asks
only as the herd; as the herd, if this tree has no .git and is at a
waypoint and it is at a newer one, or this tree is already exactly the
one at its waypoint, and only the waypoint is to be noted; or nothing
```

### sync-hear

```code
(sync-hear reply_mbox [wait]) -> :nil | (status data)

what it says back, :nil if it does not in the time
```

### sync-ignored?

```code
(sync-ignored? rules segs is_dir) -> :nil | :t

is a path, as its parts, left out ? The folders above it are taken
to have been asked of already, as a walk down the tree does
```

### sync-inside?

```code
(sync-inside? root path [double]) -> :nil | :t

is a path, safe as written, under the root as the host has it ? Every
folder on the way has to be a folder, and the file a file, or not
there yet. A link is neither, so a link in the tree to somewhere else
is never gone through, and nothing is written or removed beyond it.
double is a set of the folders found to be so, to ask the host the once
```

### sync-kept

```code
(sync-kept root) -> :nil | path

the file the hashes of a tree are kept in from one asking to the next,
with what else is built: the system's own tree only
```

### sync-kind

```code
(sync-kind folder entry) -> :nil | kind

what the host says an entry of a folder is, "d" a folder, "f" a file,
"l" a link to a file. :nil if it is not there, a link to a folder for one
```

### sync-list

```code
(sync-list root rules [kept live]) -> ((path size hash mode) ...)

the files of a tree, with the size and the SHA-256 of each. With a
file to keep them in, a hash is not worked out again for a file whose
time and size are as they were. A file's time is in seconds, so one
changed again in the same second, to the same size, looks the same: a
hash taken within two seconds of the file's time is kept with no time,
-1, and worked out again the next time.
live is a map to hold them in between one call and the next, for a
task that stays, a service. The file is then read the once, and is
what is there when the task starts again
```

### sync-named

```code
(sync-named [file]) -> (system_id ...)

the machines named in this machine's sync_from, or that file, each the
32 hex digits of a system id on a line of its own
```

### sync-no-modes?

```code
(sync-no-modes? machine) -> :nil | :t

is either end a host with no modes for its files, this one or the one
named, "cpu/os" as a service says it: then none are sent or asked for
```

### sync-of?

```code
(sync-of? node systems) -> :t | :nil

is a node one of the machines of those system ids
```

### sync-own-rules

```code
(sync-own-rules root) -> rules

the rules of a tree, its own .gitignore, and what is the machine's own
and not the tree's: its waypoint, who it takes a sync from, its key
and its keyring
```

### sync-prune

```code
(sync-prune root path) -> count

the folders above a path just removed that it left empty, removed from
the bottom up, never the root. One with anything at all in it is left,
what the rules leave out too, so a folder of obj/ stays. git does the
same, a tree has no empty folder, and none is sent
```

### sync-push

```code
(sync-push svc root rules_text [check remove kept no_modes herd_only])

	-> :nil | :old | :refused | (sent byte_count removed failed send gone remoded)
make the tree a sync service has the same as the one under root. With
check nothing is changed there. With remove, what is there and not
here is removed. send and gone are the paths that differ, and the ones
only there. A file is given the mode it has here, who may read, write
and run it, and one that is the same but for its mode has that set,
unless no_modes, for a host that has no such thing. :nil if the
service does not answer, :old if it is from before there were trees,
:refused if it takes nothing from this one, (Who takes a sync). With
herd_only it is asked to take it only as the herd would, not as one of
the machines it names
```

### sync-root

```code
(sync-root svc rules_text [no_modes wait]) -> :nil | :old | hash

the top of the tree a sync service has, by those rules. It works it
out when asked, and keeps it to be asked of its folders. :nil if it
does not answer, :old if it is a sync from before there were trees
```

### sync-rules

```code
(sync-rules text) -> rules

the rules of a .gitignore, each (anchored dir_only segments). Those
that take back a rule, !, are not known and are left out. The .git
folder is never listed
```

### sync-rules-text

```code
(sync-rules-text root) -> str

the rules of a tree as its .gitignore has them, "" for none
```

### sync-safe?

```code
(sync-safe? path) -> :nil | :t

a path the service will write to, by how it is written. Under its
root, and not up out of it. No .., no start at the top of the host's
files or of a drive, no ~, and no character below a space. Nor what
is the machine's own, whatever the rules of one that sends say: its
key in use and its keyring, who it takes a sync from, its waypoint
```

### sync-seg?

```code
(sync-seg? pat seg) -> :nil | :t

does one part of a path match one part of a rule, which may have a *
```

### sync-services

```code
(sync-services [name]) -> ((mbox system_id machine root) ...)

the machines that will take a sync, as their services say
```

### sync-tell

```code
(sync-tell svc reply_mbox kind data [at total mode])

a message to a sync service
```

### sync-top

```code
(sync-top root [kept]) -> hash

the top of the tree of hashes of a tree, by its own rules
```

### sync-tree

```code
(sync-tree root rules [kept no_modes live]) -> tree

the tree of hashes of the files under a root. The mode of a file is
part of it, unless no_modes, for a host that has no such thing. kept
and live are as (sync-list) has them
```

### sync-walk

```code
(sync-walk root rules) -> paths

every file under the root that the rules do not leave out, each a
path from the root, in order
```

### sync-waypoint

```code
(sync-waypoint root) -> :nil | (commit time top)

the waypoint a tree was last at, as its file waypoint says: the commit,
when it was made, and the top of the tree of hashes it had then
```

### sync-waypoint-text

```code
(sync-waypoint-text commit time top) -> str
```

### table-arc

```code
(table-arc from to double double [:t | :nil]) -> place

so much of the way, k, from one place to another, over what is between: so high half way, or near it from the
first to the last if it is a flat one
```

### table-aside

```code
(table-aside :t|:nil num) -> doubles

where a side's man who is taken stands, on the table behind his own edge of the board: 0 to 7 the rank
further off, the a file first, and 8 to 15 the one next to the board, as the ranks they began in are
```

### table-auto

```code
(table-auto :t | :nil)

a game that is there made to play itself, from its start if it is at its end, or to stop
```

### table-auto-button

```code
(table-auto-button) -> button
```

### table-board-made

```code
(table-board-made scenery :t|:nil)

the board: one slab, whose edge is the frame, so that there is no join in it, a slab of the
inlay over the middle of that, that shows as a line in it, and a square of its own to each square, no two
cut from the same of it, a1 a light one or a dark
```

### table-board-on

```code
(table-board-on)

the board of the game put on the table, with no men on it yet
```

### table-box-span

```code
(table-box-span from way lo hi) -> :nil | t

how far on a line goes into a box
```

### table-chairs

```code
(table-chairs)

the signs of the two chairs, the full circle and the empty one, by the theme: in a light ink it is the full
one that is white, and in a dark one the empty
```

### table-click

```code
(table-click at) -> :t | :nil

a square is clicked by a person whose move it is: a man of theirs is picked, as the button goes down, or the
one that is goes there, as it is let go of. :nil if there is nothing in it
```

### table-clock-at

```code
(table-clock-at in up along) -> doubles

a place of the clock, so far in from its face, up that from its foot, and along it
```

### table-clock-made

```code
(table-clock-made scenery)

the clock, all that stands still of it: its case, a wedge, as the rest of it is in the table, and each side's
dial, with a mark to an hour, every third a big one
```

### table-clock-on?

```code
(table-clock-on?) -> :t | :nil

does the clock go: from a game's first move to its end, while it is the last of it that is looked at, and as a
game of others plays itself, for how long each side's moves are here; but not for one that has its own times
```

### table-clock-side

```code
(table-clock-side :t|:nil in up) -> doubles

the same, in the middle of a side's half, that is the one nearer its chair
```

### table-config

```code
(table-config) -> map

which view, and the eye as it is turned from that: round, up, flat and how near; the chair last sat in, and how
far round and up from it; where in the day it is; and the game as text, :nil for a new one, how far on in it is
looked at, :nil the last of it, what each side has used of its time, and had at each place of it if it tells
```

### table-config-back

```code
(table-config-back)

all as it was left. What was kept may be of a game with more sets than this
```

### table-config-file

```code
(table-config-file) -> path
```

### table-config-save

```code
(table-config-save)

a view on its way is kept as what it was going to, and what an older one had here is not kept on
```

### table-disc

```code
(table-disc [(stroke ...)]) -> shape

a round man up to his top: a plain edge with a line of trim about it. And his top, a ring of trim round what is
let in, a side's jewel, if it is not said
```

### table-disc-stuffs

```code
(table-disc-stuffs num) -> (name ...)

what both sides' round men are of in a set, for (:stuffs) of a game. In the first both are of crystal, and told by
what is let in: clear men and dark were not told apart. In the others that is of what they are
```

### table-drag-way

```code
(table-drag-way msg) -> 1d | -1d

which way the board turns as it is dragged to the right by where a mouse event is, so that what is held
goes with the hand: the half of it beyond its middle one way, and the half this side of that the other
```

### table-dragged?

```code
(table-dragged? (x y)) -> :t | :nil

has the pointer gone so far since it was pressed that a man is taken along by it, and it is no press alone
```

### table-draw

```code
(table-draw)
```

### table-ended?

```code
(table-ended?) -> :t | :nil
```

### table-eye

```code
(table-eye) -> (eye forward right up high flat)

where the eye is, its ways, how high what it sees is, and are its lines side by side. All of the board is
in the frame, (table-fit), and then as much nearer or further as the wheel has it. When its lines are side by
side it sees as much as it did at the last before, so nothing jumps
```

### table-fit

```code
(table-fit right up forward spread lens [places]) -> (across high off)

how far the eye goes across and up from the middle of the board, and back from it, for a frame that sees
so far each way at a distance of 1.
It is *fit_places* that are to be in it, or others, *fit_round*
```

### table-fit-eased

```code
(table-fit-eased lens) -> (across high off)

on the way from what was seen as a swing began to what will be at its end, straight, with no look at what is
in the frame between: for a board with no corners to come out of it
```

### table-fit-ends

```code
(table-fit-ends (num ...)) -> (least most)
```

### table-fit-middle

```code
(table-fit-middle (num ...) (num ...) num) -> num

the middle moved to where what is furthest to each side of it is seen as far off it as the other
```

### table-fit-round

```code
(table-fit-round (place ...)) -> (place ...)
```

### table-game-pick

```code
(table-game-pick at)

a game of the list, from its start, playing itself, all of the board in sight
```

### table-game-row

```code
(table-game-row at) -> button

a game of the list, how it ended, a draw as a half, and by who, when and what
```

### table-games-ask

```code
(table-games-ask str file form)

games from elsewhere asked for, by a task of its own, (task-away), that gives (file games why); said while it
is at it. One at a time, as those who are asked would have it
```

### table-games-came

```code
(table-games-came msg)

what was had, or what there was already, and why there is no more
```

### table-games-open

```code
(table-games-open file what)

a file on the disc, its games, and what they are
```

### table-games-show

```code
(table-games-show file games said)

the list of a file's games in the panel, and what is said of them
```

### table-glide-place

```code
(table-glide-place go time) -> (place part)

where a man on his way is, and how much of it he has gone. One that slides is off the board by a little as
he goes, one who leaps more, at each of his leaps if he comes down between, and one that goes over the others
is up at once and down at the last
```

### table-go

```code
(table-go)

the game is at another place, and what is seen goes there
```

### table-go-men

```code
(table-go-men)

the game is at another place: each man who is to be somewhere else than he is seen goes there from that,
whatever has changed, a move, one taken back, or all of a game. Who is taken goes to his rank behind the
board, over the others, and comes from there so
```

### table-lamp-by-day

```code
(table-lamp-by-day)

the lamp on or off, by how dark it is, the picture made anew with it
```

### table-lamp-made

```code
(table-lamp-made scenery)

the lamp on the table: its foot and its stem, and its shade over what shines
```

### table-lay

```code
(table-lay)

all that moves, men if the game does not say what, (:lay)
```

### table-lay-men

```code
(table-lay-men)

all the men as they stand, the marks, and the hands of the clock
```

### table-light

```code
(table-light) -> ((name val) ...)

the sun as the day has it, less and less till it is down, and then the moon, more and more, (day-state); and
the lamp while it is on
```

### table-main

```code
(table-main game)

an app's main: a game played, what of one is its own (Table-game) has
```

### table-making

```code
(table-making) -> (what left)

what the first frame waits for besides its shaders, (hold-on?)
```

### table-materials

```code
(table-materials num :t|:nil [(name ...) (set ...)]) -> (name ...)

what each +part is of, in a set, and the lamp, lit or not, the clock and the marks, the same in all. A
game's men may be of others, the six of them, than those of Chess, or all its sets its own
```

### table-men-sides

```code
(table-men-sides design) -> (design design)

white's men of a design, (((shape rise) ...) ...), drawn in the sizes of a square of 10, and black's, each as big
as it is on the board
```

### table-met

```code
(table-met from way) -> :nil | place

where a ray that goes down comes to the top of the board, or to that on and on past its edges
```

### table-move

```code
(table-move move)
```

### table-near

```code
(table-near by)

the eye so many times as far off as it is, within how far it may be
```

### table-new

```code
(table-new)
```

### table-next-frame

```code
(table-next-frame)
```

### table-no-gpu

```code
(table-no-gpu)

the window, with only why there is nothing in it, till it is closed
```

### table-panel-open?

```code
(table-panel-open?) -> :t | :nil

a view that is hidden is in nothing
```

### table-panel-place

```code
(table-panel-place)

the panel where it goes over the picture, down its right side
```

### table-panel-show

```code
(table-panel-show :t | :nil)

the panel of games put up, the famous ones in it at first, or taken away
```

### table-part

```code
(table-part time began us) -> double

how much of its time what began then has gone, 0 to 1
```

### table-per

```code
(table-per g at row) -> num

the most cells of g to a row, a power of two, that fit in every row,
the first starting at at, the others at row, or all of them in the one
```

### table-plan

```code
(table-plan f n)

a table over more than one line: what heads it, then its cells in rows.
A cell is a name and its value in a table of bindings or properties, a
form in a table of lists, else an atom. A row is a power of two of cells,
the most that fit, the same in each, but a table of lists takes as many
as fit. A comment, or a blank line, starts a row
```

### table-play

```code
(table-play)
```

### table-put

```code
(table-put)

all that moves where it is now, and what is to be done after it, once it is there
```

### table-put-men

```code
(table-put-men)

all the men where they are now, those that go somewhere on their way
```

### table-ray

```code
(table-ray msg) -> (from way)

the line of sight a mouse event of the picture is on
```

### table-redo

```code
(table-redo)

what was last taken back made again, as much of it as is taken back at once
```

### table-redo-one

```code
(table-redo-one)
```

### table-run-flip

```code
(table-run-flip)

the machine held, what it was thinking let go of, or let play on. A person may move, and go about in the
game, while it is
```

### table-say

```code
(table-say +ended)

it ends by a word, and what was picked, or asked of a move, goes with it
```

### table-seat-keep

```code
(table-seat-keep)

the eye has been dragged: how it is turned from its chair, if it is in one, is kept
```

### table-seat-of-sides

```code
(table-seat-of-sides) -> +seat

the chair to sit in by who plays: white's, unless only black is a person
```

### table-seat-round

```code
(table-seat-round +seat) -> turn
```

### table-seat-view

```code
(table-seat-view +seat) -> (round up flat)

where the eye is in a chair, turned as it was left. One that was dragged round to the other's side is there
already as the other is sat in
```

### table-set

```code
(table-set num)
```

### table-settle

```code
(table-settle)

the picture is another from now, and nothing in it goes on moving: all of it, smooth, at once
```

### table-show

```code
(table-show at)

gone to a place in the game
```

### table-shown?

```code
(table-shown?) -> :t | :nil

is it a game of others, by its names, and not one played here
```

### table-side-by

```code
(table-side-by) -> +by

who plays the side to move
```

### table-square

```code
(table-square num num [num]) -> doubles

the middle of a square, a1 0 0, so far up. White sits at the low z, with a on the left of
one that looks to z, that is the high x
```

### table-square-place

```code
(table-square-place at) -> doubles
```

### table-square-seen

```code
(table-square-seen msg [:t]) -> :nil | at

the square a mouse event is on: that of the man who is seen there, or that of the board. A man of the side
to move is always himself, but where one is let go of, drop; of any other it is the board behind him, if the
man that is picked may go there and may not to that of this one
```

### table-status

```code
(table-status) -> str

how the game stands, its last moves, what the game calls that, and what the machine makes of it
```

### table-steps

```code
(table-steps lambda)

a move, and the machine's too if a person plays it and it is theirs to go, one after the other
```

### table-stir

```code
(table-stir)

the picture is another from now, and drawn as one that moves for a while
```

### table-swing

```code
(table-swing)

the eye on its way to a view, begun and ended gently
```

### table-think

```code
(table-think)

the machine's part of a tick: it begins on a move that is its own, and makes the best it has when it is time
```

### table-think-on?

```code
(table-think-on? mbox deep) -> :t | :nil

others have their turn, and then: has a child any more to do here, or is it told to leave off, or has another
been as deep
```

### table-think-stop

```code
(table-think-stop)
```

### table-thinks

```code
(table-thinks msg mbox lambda lambda)

a child's job: (made power [key]) is the table of a key, or one of its own, :nil if there is none of that key,
on another machine; and (think state deep) looks so deep and gives (done nodes worth best), asking
(table-think-on? mbox deep) now and then if it is to go on
```

### table-time

```code
(table-time)

the day goes on, and apart from it the time of the side to move, and both wait as the game is held, (table-run-flip)
```

### table-turn-near

```code
(table-turn-near turn) -> turn

the same way round, no more than half of one from none
```

### table-undo

```code
(table-undo)

the last move of a person's taken back, and what the machine said to it
```

### table-undo-one

```code
(table-undo-one)

the move before this place taken back, as it is seen to go, and so (table-redo-one) the next made again
```

### table-unflat

```code
(table-unflat)

the lines of sight that were side by side, straight over the board, on their way to those of an eye
```

### table-used

```code
(table-used) -> (secs secs)
```

### table-used-said

```code
(table-used-said) -> str

what each side has used, or the one there is, h:mm:ss
```

### table-view

```code
(table-view +seat [:t])

the eye gone to one of the views, or on its way there, the shorter way round, or, half way round, by the side
the lamp is not on
```

### table-ways

```code
(table-ways round up flat) -> (out forward right up lens spread)

the ways of an eye in a view, and how far it sees each side of straight on. As it comes to where its lines
are side by side its lens is less, and so it is further off
```

### talk-given

```code
(talk-given str tools) -> (name json)

what a tool it calls is called and given, from how it was taught to say so. What is not to be a str is said as JSON
```

### talk-laid

```code
(talk-laid body) -> (head rest)

a question as it is asked of a server, a pmap of :messages, :tools and :reasoning_effort, laid out as the model was
taught: each a list of texts, a str, and of the tokens that are no text, a sym. The head is all it is told of
itself, the same from question to question
```

### talk-put

```code
texts next to one another are one, as they are cut into tokens together
```

### talk-split

```code
what is between each of a text and the next, and before the first and after the last
```

### talk-whole

```code
(talk-whole str) -> num

how much of it is whole characters: what may be the start of one at the end is not
```

### talker-ask

```code
(talker-ask folder body lambda) -> :nil | why

a question put to the model of a folder, and each event of its answer told, (talker_told event), or (talker_told :nil)
now and then. If that gives :stop it is left off. What went wrong but for what the events say
```

### talker-service

```code
(talker-service) -> :nil | net_id
```

### talker-state

```code
(talker-state) -> str
```

### task-away

```code
(task-away file form mbox)

the form evaluated by a task of its own, on whichever node of this
machine has the least to do, with file
imported for it, and its value mailed to mbox, as (away-value) reads
it: :nil if it threw. The form and its value are plain data, as (str)
writes them
```

### task-band

```code
(task-band :bot | :app | :background) -> :t

the band the task runs in. A bot is a task that works by itself for
others, a Storage service, its tender, a gopher: one that is ready
runs before any app, and after the GUI. A background task is work
done ahead of need, a farm's child making a world a chunk at a time:
it has the lesser share of the node beside an app that is ready,
sys/task/class.inc. +tk_priority, sys/task/struct.inc
```

### task-breathe

```code
(task-breathe)

(task-slice), and for a bot, every so often, +bot_work, a rest of all
the bots of the node, +bot_rest, so the apps of the node have a turn:
a bot gives way only to its own band and those before it, and one at
work for a second held every app of its node for that second.
Measured, 20 gophers that never came back, the apps waited 9.1 s
```

### task-mboxes

```code
(task-mboxes size) -> ((task-mbox) [temp_mbox] ...)
```

### task-nodeid

```code
(task-nodeid [mbox]) -> nodeid
```

### task-started?

```code
(task-started? net_id) -> :t | :nil

did a task start, by the net id (open-child), (open-remote) or a kernel
gave for it: its mailbox is 0 if it could not
```

### tenths

```code
(tenths n [short]) -> str

so many tenths as a number to one place, 41.2; short, with no .0
```

### text-left

```code
where in the field its text starts, past whatever border and room the

user's look has: what is drawn or pressed on is measured from there
```

### text-most

```code
(text-most text) -> text

the text, or its first +text_most bytes, cut between characters
```

### texture-metrics

```code
(texture-metrics texture) -> (handle width height)
```

### texture-sized

```code
(texture-sized texture) -> (texture width height)

what a view's :ctx_blit is given, the texture itself, which the view's
list of draws keeps while it has it, and its size
```

### theme-current

```code
(theme-current home) -> name

what a user has, home is usr/<user>/. It is read by every app as it
starts, before there is a lock service to ask, so with no lock, and a
file that does not read is one never written
```

### theme-file

```code
(theme-file symbols) -> file

the font of that name, that of the first if there is none
```

### theme-looks

```code
(theme-looks) -> (look ...)

the names of the themes there are, in order
```

### theme-named

```code
(theme-named look symbols) -> name

the two of a choice as the one str
```

### theme-parts

```code
(theme-parts name) -> (look symbols)

the two of a choice, one there is no such of the one who has not chosen has
```

### theme-path

```code
(theme-path look) -> file
```

### theme-props

```code
(theme-props look file) -> ((key val) ...)

the names of a theme and their values, its fonts made, file the font of
its symbols
```

### theme-save

```code
(theme-save home name)

what a user has from now on
```

### time-as-clock

```code
(time-as-clock seconds [hours padded]) -> str

a time as a clock shows it: of seconds m:ss, or h:mm:ss with hours, as
a player has where it is; of the minutes of a day h:mm, a clock's with
no seconds. Its first part is of two digits as the rest are if padded,
09:05, as a clock of the day has it
```

### time-from-date

```code
(time-from-date td) -> secs
```

### time-in-seconds

```code
(time-in-seconds time) -> str
```

### time-report

```code
(time-report)

each heading of (time-add), its total, how many times and the longest
one time, the longest total first, then they are all forgotten
```

### time-sum

```code
(time-sum heading us)

us added to the heading's total, one to how many times, and the
longest one time kept
```

### timed-out

```code
a child whose time was up is started again, and counted, one that was

not up yet and one that was: each makes the next of its kind wait
twice as long. Only the time, a child that went or a node that went
is no sign that the time was short
```

### timezone-init

```code
(timezone-init tz_loc) -> tz
```

### timezone-lookup

```code
(timezone-lookup query [field]) -> tz | :nil
```

### timezone-offset-seconds

```code
(timezone-offset-seconds tz) -> seconds
```

### title-window

```code
the window a title is in
```

### tls-certificates

```code
(tls-certificates msg [v12]) -> (cert ...)

the certificates of a Certificate message, read, :nil for one that
does not read. Of 1.2 there is no context before them and nothing
after each
what the server sent, so no index past what is there
```

### tls-client-hello

```code
(tls-client-hello host public random) -> str
```

### tls-close

```code
(tls-close conn)

a close told to the server, and the connection let go of
```

### tls-fill

```code
(tls-fill state) -> :nil | str

what the server says next, a record of it. What it says about
itself after the handshake, a ticket, is read past
```

### tls-handshake

```code
(tls-handshake state host) -> :nil | :t
```

### tls-handshake12

```code
(tls-handshake12 state host transcript secret crandom sh) -> :nil | :t

the rest of a handshake of TLS 1.2, RFC 5246 7.3, after the
ServerHello: the server's Certificate, its share signed, perhaps a
request for one of this side, which is sent none, and its done. Then
this side's share, the keys, a change of cipher spec and this side's
Finished, and the server's two, checked
```

### tls-handshake13

```code
(tls-handshake13 state host transcript secret share) -> :nil | :t

the rest of a handshake of TLS 1.3, after the ServerHello
```

### tls-keys

```code
(tls-keys secret) -> (key iv)
```

### tls-label

```code
(tls-label secret label context len) -> str

HKDF-Expand-Label of RFC 8446 7.1
```

### tls-message

```code
(tls-message state) -> :nil | (type whole)

the next handshake message, from as many records as it takes, the
whole of it with its head, as the transcript has it
```

### tls-nonce

```code
(tls-nonce iv seq) -> str

the iv with the number of the record in its last 8 bytes, xor
```

### tls-open

```code
(tls-open host port [unchecked]) -> :nil | (in out state)

a connection that is private between here and the host, which has
shown it is the host. unchecked :t, and who answers is not asked to
show it. :nil if not, (tls-why) says why
```

### tls-open-record

```code
(tls-open-record state) -> :nil | (type data)

the next record that is not a change of cipher spec, opened with
the keys of the other side if it is sealed
```

### tls-open12

```code
(tls-open12 state type body) -> :nil | data

a record of TLS 1.2 opened with the keys of the other side
```

### tls-prf

```code
(tls-prf secret label seed len) -> str

the PRF of TLS 1.2, RFC 5246 5, P_SHA256
```

### tls-record-read

```code
(tls-record-read state) -> :nil | (type body)
```

### tls-scheme

```code
(tls-scheme scheme) -> :nil | (way hash_name)

a signature scheme of TLS 1.3 as lib/crypto/x509.inc has it
```

### tls-seal

```code
(tls-seal state type data)

data of a type, sealed with the keys of this side, as a record
```

### tls-server-hello

```code
(tls-server-hello hello) -> :nil | (version suite random share ems)

what the server took of what was offered: TLS 1.3 and the one suite,
its X25519 share, or TLS 1.2 and a suite of it, and whether it makes
the keys of the whole handshake, ems. A HelloRetryRequest, a random of
a set value, is not taken: there is no other group to offer it. Nor a
server of 1.2 whose random says it has 1.3
```

### tls-server-kx

```code
(tls-server-kx msg cert crandom srandom) -> :nil | (group public)

the server's share of a ServerKeyExchange of 1.2, X25519 or P-256, if
it is signed, with both randoms, by the key of its certificate. cert
:nil, and it is not checked
```

### tls-vec

```code
(tls-vec len_bytes data) -> str

data after its length, as a vector of TLS is
```

### tls-verify

```code
(tls-verify cert msg transcript) -> :t | :nil

the server's CertificateVerify, a signature of the handshake so far by
the key of its certificate, RFC 8446 4.4.3
```

### tls-why

```code
(tls-why) -> :nil | str

why the last (tls-open) of this task gave :nil
```

### tls-write

```code
(tls-write state data flush)
```

### tokenize-line

```code
(tokenize-line line [state]) -> (token_list state_list state)

a line as its tokens, and what each of them is: :text :symbol :keysym
:number :comment :string1 :string2. state is what the line before
ended in, :text if it is not given, and the state that comes back is
what this one ends in, to give with the next: it is not :text when a
string is still open
```

### told-linear

```code
what a linear attention takes of some tokens, and what it keeps of them. What it is given is at given
```

### told-many

```code
the same of many tokens, so many at a time: what their keys and queries are to each other, for all of them at once, and

then by turns three products each, on what is kept. There is room for it after what it is given
```

### tool-arc-points

```code
(tool-arc-points out cx cy r a0 a1 seg) -> out

points round part of a circle, from one angle to the other, whichever
way that is, no further apart than seg, pushed on a list as x y
```

### tool-catch

```code
(tool-catch edge band) -> (points ...)

the outlines of where an edge catches a pen: every point no more than
the band from it. Each a closed line, x y x y ...
```

### tool-glyph

```code
(tool-glyph what [mode]) -> shapes

the sign of a part of an instrument, about 0 0, some 20 across: an
arrow that goes round for :turn, one with two heads for :size, a
cross for :close. For :mode, in a ring, what the instrument is set
to draw: an arc, a slice of pie, or a circle, either of those filled
```

### tool-magnet

```code
(tool-magnet angle) -> angle

an angle, in radians, or the one that matters that it is near
by 180 and then over pi, and back by pi and then over 180: a degree
in radians is too small a number to be held well
```

### tool-rub-area

```code
(tool-rub-area shape) -> (path ...)
```

### tool-ticks

```code
(tool-ticks x0 y0 x1 y1 nx ny step [small mid big]) -> d

marks along a line, every step from its start, each a little line
the way nx ny points, which is one long. Every fifth is longer and
every tenth longer still
```

### touch-apart

```code
(touch-apart) -> double

how far apart the first two fingers are
```

### touch-event

```code
(touch-event msg [pinched]) -> msg

a message of the window's as the app's loop is to read it: a finger's, or
a pen's, as the mouse's, and any other as it is. The mouse is let go of
as a second finger lands, and then (pinched ratio) is called as the two
move, if there is a wheel it is to do the work of, over 1 the further apart
they go, till all are lifted
```

### touch-mouse

```code
(touch-mouse msg buttons) -> msg

a pointer's message as the mouse's
```

### touch-one

```code
(touch-one key way)

a thing touched now, of :update, in its frame: come in if new, or a
surface facing well round from where it did when it last came in
```

### track-at

```code
(track-at way s) -> (z y az ay)

where s along a way is, and the way it goes there. Out from the wheels is
(neg ay) of z and az of y
```

### track-half

```code
(track-half wheels) -> wheels

those of them, in order along, that a track over them touches, but for the
last, that the other half begins with
```

### track-links

```code
(track-links way many gone) -> ((z y az ay) ...)

the middles of so many links, spread evenly along a way, once they have gone
so far along it
```

### track-path

```code
(track-path ((z y) ...) out) -> way

the way round some wheels, doubles, two or more, out from their middles. One
that is inside of the others is not touched
```

### tracker-at

```code
(tracker-at song rate start) -> player

a player of a song from where an order starts, (tracker-start), as
libxmp seeks: its speed, tempo and global volume as they were there,
its channels as at the song's start, a note already sounding then
not heard. The rows come to before are not known to it, so its end is
known by the song's length
```

### tracker-chans-play

```code
(tracker-chans-play player fn)

a tick of each channel, (fn chan), and the voices as they are then.
For a length only, of an S3M or an XM, what moves the song on is of
its rows, but for a note delayed to a later tick, whose cell, its
jump say, is read then, and a global volume slide, the volume an order
starts with: the channels with one are played, no others, and no
voices
```

### tracker-length

```code
(tracker-length song rate) -> frames

how long a song plays for, to its end, its ticks played and not mixed
```

### tracker-measure

```code
(tracker-measure song rate) -> measure

a player of a song that only finds how long it is: no past notes, as
voices are not what that is of, so they do not pile up unmixed. And
no channel's ticks but those that move the song on, a delayed note's
and an IT's tempo slide, (tracker-chans-play) and (it-measure-tick)
and where each order starts as it plays, (tracker-start)
```

### tracker-measure-step

```code
(tracker-measure-step measure time) -> :nil | frames

its ticks played for so long, and how long the song is once ended
```

### tracker-mix

```code
(tracker-mix player frames) -> str

so many frames of the voices as they are now
```

### tracker-next

```code
(tracker-next player) -> str

the frames of the song's next tick
```

### tracker-player

```code
(tracker-player song rate) -> player

a player of a song at a rate of frames a second
```

### tracker-playing

```code
(tracker-playing player) -> (sample ...)

the samples of the song that sound now, each once: those of the voices
the mixer plays to either side, or an AHX's voices' instruments
```

### tracker-row

```code
(tracker-row player [row]) -> (cells at)

the cells of the pattern the player is at, and where in them its row
starts, or that row of it: a channel's cell is +mod_cell_size on from
the last
```

### tracker-seek

```code
(tracker-seek player frames [from]) -> frames

a player played on to the first tick at or past so many frames, from
its start, or from where it has got to, from, its rows as they are
played and its voices moved on, nothing mixed, and where that is
```

### tracker-sine

```code
(tracker-sine pos) -> num

the sine of a vibrato or a tremolo at pos, 0 to 63, -255 to 255
```

### tracker-skip

```code
(tracker-skip player frames)

each voice moved on so many frames, as the mixer would, nothing mixed:
round its loop, back and forth along it, or ended
```

### tracker-start

```code
(tracker-start player frames) -> start

where an order starts, as a player comes to it: its first frame, the
order and row, the speed, tempo and global volume, and a MOD's frames
carried over, (frames order row speed bpm gvol carry)
```

### tracker-tick

```code
(tracker-tick player) -> frames

one tick of the song, and how many frames it lasts
an AHX's a frame of its replayer, a MED's by its time factor, else
2.5 / bpm seconds: for a MOD what is over a whole frame carried to the
next, as the Amiga's timer, the others whole frames, as their trackers
```

### tracker-voices

```code
(tracker-voices player)

each channel's voice for the mixer, as the channel is now
```

### tracker-vslide

```code
(tracker-vslide chan param mem down)

a volume slide: x0 up, 0y down, each tick but the first, down first if
both and down; xF up and Fy down at once; 00 the last, of mem
```

### transfer

```code
(transfer src_map dst_map [key val] ...) -> dst_map

transfer a list of [key val]
```

### tree-bin-atom

```code
(tree-bin-atom stream atom)

an atom, its tag and itself. A float is a double and a double a
fixed, as their types have it
```

### tree-bin-blk

```code
(tree-bin-blk stream size) -> str

all of so many bytes, a stream that ends before them is a tree cut short
```

### tree-bin-get

```code
(tree-bin-get stream) -> forms

the typed lists, or an atom, the binary form after its magic is, as
the text's are once read and decoded: a map's items its keys and
values one after another, an array's its bytes
```

### tree-bin-put

```code
(tree-bin-put stream forms)

the typed lists of a collection, or an atom, in the binary form, each
value in the order the reader takes them
```

### tree-bits

```code
(tree-bits array) -> str

the hex of the one number of an array, its bits
```

### tree-buckets

```code
(tree-buckets collection type) -> num
```

### tree-chunks

```code
(tree-chunks str) -> (str ...)

a str in chunks of +tree_chunk_size bytes or less, none ending inside a
UTF-8 character
```

### tree-collection?

```code
(tree-collection? type) -> :nil | type
```

### tree-decode

```code
(tree-decode atom) -> atom

an atom as (tree-encode) wrote it, or wrote it before the reader had doubles and floats, the reader having
taken its escapes
```

### tree-encode

```code
(tree-encode atom) -> atom

an atom as text the reader takes back the same
```

### tree-form?

```code
(tree-form? node [head]) -> :nil | nodes

what is in a form, if it is one, and, given a head, if the first
thing in it is that symbol, "defun" say
a node that is not there, :nil, is no form
```

### tree-forms

```code
(tree-forms tree key_filters) -> forms

the typed lists of a collection and all it holds, what the text and the
binary forms both write: a collection a list, its first item (type
size), a map's items each (key value), an array's its array, an atom
as it is
```

### tree-hex

```code
(tree-hex array) -> (str ...)

the hex of an array's bytes, a line of it each +tree_line elements
```

### tree-load

```code
(tree-load stream) -> tree | :nil

the tree on a stream, the text form or the binary, and nothing after
it but space and comments, so a file edited by hand and broken, a
bracket too many, is not read as a part of itself. :nil if there is no
stream, or nothing in it to read. A stream of several, (tree-load-all)
```

### tree-load-all

```code
(tree-load-all stream) -> (tree ...)

the trees on a stream, one after another to its end, each in the text
form or the binary, as (tree-save) wrote each, an empty list if none
```

### tree-load-tree

```code
(tree-load-tree items decode to_bytes) -> tree

the collection the typed lists are, and all it holds: an atom made by
decode, (tree-decode) of the text, as it is of the binary, a line of an
array's by to_bytes, (hex-decode) of the text
```

### tree-make

```code
(tree-make ((type [buckets])) -> collection
```

### tree-next

```code
(tree-next stream c) -> :nil | (root c)

the tree on a stream that starts with the char c, read already, the
text form or the binary, told by its first byte past any space, and
the char after it; :nil if there is none. A root that is not a
collection, a list whose first item is a list, is an atom
```

### tree-print

```code
(tree-print stream forms)

the typed lists of a collection written as text, indented, each atom
as the reader takes it back, (tree-encode)
```

### tree-read

```code
(tree-read stream [end heads]) -> (nodes open stray)

the nodes of a file, how many brackets were not closed, 0 for one
that is whole, and how many closed nothing: those are left out. Only
its first end lines, if given. Given heads, ("import" "defun") say,
only the forms at the top whose first thing is one of them: a form at
the top opens at the start of a line, as the source is laid out, and
the lines between those wanted are read only for a string they leave
open, nothing of them is kept
```

### tree-said

```code
(tree-said node nodes at [most]) -> (comment_node ...)

what is said of a form, node, which is nodes at at: the comments
on the lines after its first. Of one that is all on a line, those on
the lines after it, the next things in nodes. Of one that goes on,
the first comments in it, if no more than most things are before
them, default 3, its head, a name and what it takes, and they are
not on its first line, a note on the end of that is not of it
```

### tree-save

```code
(tree-save stream tree [key_filters binary]) -> tree | :nil

the tree as text, or with binary in the binary form; an atom alone
```

### tree-save-all

```code
(tree-save-all stream trees [key_filters binary]) -> trees | :nil

each tree after the one before, as (tree-save) writes one, for
(tree-load-all) to read them all
```

### tree-str

```code
(tree-str tree) -> str

a tree as its text
```

### tree-sym-plain?

```code
(tree-sym-plain? sym) -> :t | :nil

does a symbol print as itself, the reader taking it back the same
```

### tree-text

```code
(tree-text node) -> str

a node as it would be written on one line, comments and empty lines
left out. A list of what is left to write, it does not call itself
```

### tree-text

```code
(tree-text str) -> str

a str as the text inside its quotes, the reader's unescape taking it
back to the byte: printable ASCII and UTF-8 as they are, the reader's
escapes, (escape), and any other byte \xHH
```

### tree-type

```code
(tree-type collection) -> type
```

### tri-area

```code
(tri-area xs ys ring) -> double

twice the area of a ring, more than 0 if it goes counter clockwise
```

### tri-bridge

```code
(tri-bridge xs ys outer hole) -> nums

a hole joined to the ring it is in, as one ring: from the hole's
rightmost point m a line right meets the ring's nearest edge at i, the
point of that edge furthest right, p, is seen from m, unless a corner
of the ring that turns in is in the triangle m i p, then of those the
one nearest the line right; the ring goes to p, to m, round the hole,
back to m and to p again. The ring as it was if no edge is met
```

### tri-crossed?

```code
(tri-crossed? xs ys ring a c) -> :t | :nil

does an edge of a ring cross the line from a to c, through it, not at
a place of a or c: where a ring touches itself, a corner in it twice,
a triangle may reach past the touch with no corner inside it
```

### tri-ears

```code
(tri-ears xs ys ring out) -> out

a ring, counter clockwise, cut into triangles by its ears, pushed to
out, three indices each: a corner that turns left with no other point
inside its triangle, but one at the same place as a corner of it, is
cut off; if none is, one in a line, then the one that turns the most
```

### tri-holds?

```code
(tri-holds? xs ys ring x y) -> :t | :nil

is a place inside a ring, by how many of its edges a line to the right
of it crosses
```

### tri-in-at?

```code
(tri-in-at? (ax ay bx by cx cy) x y) -> :t | :nil

is a place in a counter clockwise triangle of places, or on its edge
```

### tri-in?

```code
(tri-in? xs ys p a b c) -> :t | :nil

is point p in the counter clockwise triangle a b c, or on its edge
```

### tri-inside

```code
(tri-inside xs ys hole) -> (x y)

a place just inside a hole, clockwise: off the middle of its longest
edge to its right, never on the ring it is in, as a corner of it may be
```

### tri-right

```code
(tri-right xs ring) -> num

where in a ring its rightmost point is
```

### tri-rings

```code
(tri-rings xs ys rings) -> nums

rings of points, outers counter clockwise and holes clockwise, cut
into triangles, three indices each: each hole bridged into the outer
it is in, the least such, those rightmost first, (tri-bridge), each
outer then cut by its ears, (tri-ears). A hole in no outer is left out
```

### tri-same?

```code
(tri-same? xs ys a b) -> :t | :nil

two indices of the one place
```

### tri-turn

```code
(tri-turn xs ys a b c) -> double

twice the area of the triangle of points a b c, more than 0 if it goes
counter clockwise
```

### tri-wedge?

```code
(tri-wedge? xs ys a b c p) -> :t | :nil

is point p inside the corner at b of a counter clockwise ring, its
edges a to b and b to c: left of both if it turns left, of either if
it turns right
```

### trim

```code
(trim str [cls]) -> str

when it is all cls the end is before the start, and slice would reverse
```

### trim-end

```code
(trim-end str [cls]) -> str
```

### trim-start

```code
(trim-start str [cls]) -> str
```

### tsort

```code
(tsort roots dep_fnc) -> order

iterative topological sort using a heap-allocated DFS stack
```

### tube-verts

```code
(tube-verts segs flare) -> floats

an open tube of segs sides, a column, its top of radius 1 at 0 and its
foot flare wide at -1, a vertex its place, 3 numbers, three to a
triangle, counter clockwise as seen from outside
```

### turn-step

```code
(turn-step angle) -> num

where a slider is for an angle, the nearest
```

### turned-band

```code
(turned-band low high square slope curve stuff) -> doubles
```

### turned-knots

```code
(turned-knots (lambda (part)) -> (y out lean)) -> ((y out lean) ...)

a curve's places, from 0 to 1 of the way along it
```

### turned-most

```code
(turned-most band) -> double

how far out a band is, where it is the furthest
```

### turned-smooth

```code
(turned-smooth ((y out lean) ...) stuff) -> (doubles ...)

the bands through so many places, each so high, so far out and going out so much for each
so far up: two from each to the next, that leave the one and come to the other as they
lean, and meet half way, so there is no edge in it
```

### turned-swell

```code
(turned-swell y out high more) -> ((y out lean) ...)

the places of a bead, or of a groove if more is less than 0, by how far round it they are
```

### type-to-size

```code
(type-to-size sym) -> num
```

### ui-find

```code
(ui-find view key value) -> :nil | view

the first of view and those in it, depth first, whose key is value, a
:type by its name, Button or :Button, any other as it prints
```

### ui-merge-props

```code
(ui-merge-props props) -> props
```

### ui-save

```code
(ui-save stream view [depth keys]) -> tree | :nil

the tree of a view and those in it, each its :type, its :bounds in
its parent, and its properties: atoms, flat sequences of atoms, fonts
as (name pixels). depth the levels of children saved, :nil for all, a
view at the last has :children_count in place of its children, as has
a subtree in it, the child of a Scroll, a page of the Docs app say,
unless it is the view saved. keys the properties saved, :nil for all.
A symbol not a plain :keyword is saved as its text, as the words of an Md
are symbols, with spaces and brackets in them, that a tree writes bare
and could not read back
```

### ui-save-atom

```code
(ui-save-atom atom) -> atom
```

### ui-sets

```code
(ui-sets name props erased) -> forms

what gives a view its properties, and takes away those erased
```

### ui-symbols

```code
(ui-symbols symbols) -> strs

what a bar's buttons show, as text. A symbol of the symbol font by its
name, +sym_undo, lib/consts/symbols.inc, or by its code, and a str is
itself. A name is in a list that is not run, so it is looked up here
```

### ui-tool-tips

```code
(ui-tool-tips view tips)
```

### unified-pass

```code
Each file is read as a tree, lib/text/tree.inc, and every form of it

looked at in the order they are written, those inside others too, a
(def-func) in a (validatecase) say. A list of where it is in each list
of nodes it is part way through, each (nodes at)
```

### unique

```code
(unique seq) -> seq
```

### unpark

```code
the GPU's farm that was set aside is the farm again, on its mailboxes,

the CPU's let go of, not it, (farm-end) would end both
```

### unzip

```code
(unzip seq cnt) -> seqs
```

### url-decode

```code
(url-decode str [query_flag]) -> str
```

### url-encode

```code
(url-encode str [query_flag]) -> str
```

### url-ext

```code
(url-ext url cx [ctx]) -> str

what all of them go on with, as far as they are alike
```

### url-ext-index

```code
(url-ext-index urls) -> num

how many characters they all begin with alike, of one or more
```

### url-exts

```code
(url-exts url cx [ctx]) -> (str ...)

what each path that begins as the one before cx does goes on with
```

### url-format

```code
(url-format u) -> str
```

### url-kept-path

```code
(url-kept-path root url [decode]) -> path

where what is fetched from an address is kept, under a folder of the
tree: the host and its folders, each a plain name, what is not a
letter, a digit or . _ - made _, so none climbs out of the folder;
their escapes undone first if decode
```

### url-moved

```code
(url-moved base to) -> url

where an address of base says to go instead, a Location: a whole
address, or one from the host's root, or from where base is
```

### url-parse

```code
(url-parse url_str) -> pmap
```

### url-path-query

```code
(url-path-query u) -> str
```

### url-query-format

```code
(url-query-format q) -> str
```

### url-query-parse

```code
(url-query-parse query_str) -> pmap
```

### url-scheme-port

```code
(url-scheme-port scheme) -> num
```

### url-split

```code
the folder and the start of a name, a path from / of the host's as it is
```

### usort

```code
(usort list [fcmp start end]) -> list
```

### utf8-cells

```code
(utf8-cells str) -> str | nums

a line for a Vdu, a cell a character: a string of plain ASCII as it is, else
the code of each. A byte that is no part of a character is 0, shown as a dot
```

### utf8-code

```code
(utf8-code str i) -> (code bytes)

the character at i, and how many bytes it is. What is no part of one is a byte by itself
```

### utf8-place

```code
(utf8-place str n [i]) -> i

where in a string n characters from i are past, or its end
```

### utf8-size

```code
(utf8-size str i n) -> 0 | bytes

how many bytes the UTF-8 character at i of a str of n is, 0 if none
starts there: its lead, then those after it, the first in a range of
its lead's, no overlong form, surrogate or past 0x10FFFF, the rest
0x80 to 0xBF
```

### utf8-stand-in

```code
(utf8-stand-in code) -> :nil | code

what is shown for a character few fonts have that has one near to it, or is a
space of some other width, :nil for one that only says how others are shown
```

### vec-angle-wrap

```code
(vec-angle-wrap a) -> a

an angle as one of more than -pi and no more than pi
```

### vec-bounds-2d

```code
(vec-bounds-2d paths) -> (min_v2 max_v2)
```

### vec-bounds-ball

```code
(vec-bounds-ball verts [stride]) -> (centre radius)

a ball vertices a stride apart in a doubles are in, x y z the first
three of each: the middle of their box, out to the furthest of them,
(vec-extents) and (vec-far)
```

### vec-bounds-box

```code
(vec-bounds-box verts [stride]) -> (lo hi)

the box vertices a stride apart in a doubles are in, x y z the first
three of each, its least corner and its most, (vec-extents)
```

### vec-bounds-sphere

```code
(vec-bounds-sphere verts [stride]) -> (center_v3 radius)

Ritter's ball the vertices are in, of the class of verts: their box's
middle and half its widest side, then each in turn, one further out
taking the ball out to it, (vec-ritter), in doubles, a floats made
doubles first and its answer singles
```

### vec-box-join-2d

```code
(vec-box-join-2d a b) -> box | :nil

the box round two boxes, either can be :nil
```

### vec-box-of

```code
(vec-box-of (vec ...)) -> (lo hi)

the box places are in, a list of them, (vec-bounds-box) being of one
doubles of them all
```

### vec-box-round

```code
(vec-box-round ((lo hi) ...)) -> (lo hi)

the box round boxes
```

### vec-collide-boxes-2d

```code
(vec-collide-boxes-2d a b) -> :t | :nil
```

### vec-collide-line-box-2d

```code
(vec-collide-line-box-2d x0 y0 x1 y1 bx by bx1 by1) -> :t | :nil

does a line from one point to another touch a box, be in it, cross
it or end in it. The line is cut to each side of the box in turn, and
touches if anything of it is left
```

### vec-face-normal

```code
(vec-face-normal p0 p1 p2 none) -> vec3

the normal of a triangle, the way it faces when its corners go round
counter clockwise, none if it has no area and faces no way. Of the
class of none, its corners of that class too, doubles or floats
```

### vec-lerp

```code
(vec-lerp p1 p2 t [out]) -> vec

the place t of the way from p1 to p2, p1 + (p2 - p1) t
```

### vec-nearest-on-line

```code
(vec-nearest-on-line p p1 p2) -> doubles

what of a line from p1 to p2 is nearest a place, p1 if it has no length
```

### vec-nearest-on-line-2d

```code
(vec-nearest-on-line-2d x y x0 y0 x1 y1) -> (px py t)

the point of a line nearest a point, and how far along it that is, 0 to 1
```

### vec-once

```code
(vec-once p) -> (name first)

an argument a macro uses more than once, worked out the once: a name
is used as it is, anything else is bound to a new name where it is
first used, first, and read by that name after
```

### vec-point-in-polygon

```code
(vec-point-in-polygon p paths winding_mode) -> :t | :nil
```

### vec-unit

```code
(vec-unit p none) -> vec

p made of length 1, or a copy of none where p has no length
```

### vec3-of

```code
(vec3-of x y z) -> doubles

a place or a way of numbers as they are written, of any kind
```

### vertex-interp

```code
(vertex-interp isolevel p1 p2 valp1 valp2) -> p
```

### view-ball?

```code
(view-ball? sides eye centre radius) -> :t | :nil

is any of a ball seen, (view-way?)
```

### view-event

```code
(view-event msg event) -> id

what a message is for, its target, or event, that of the button that
runs and holds the app, if it is Esc pressed: once a press, as a key
held down comes again and again, and not one typed in a text field of
the app's *window*, which keeps if Esc is down
```

### view-filled

```code
(view-filled view) -> :nil | argb

what is under all that is in a Flow or a Grid, its :filled, a colour or
the name of one the theme has, :paper_page
```

### view-fit

```code
(view-fit x y w h [edge]) -> (x y w h)

as far as the screen lets it, and as it is with no screen to fit, a node
with no GUI, whose (gui-info) is :nil, or a GUI with no screen open.
So much of each side as edge may be off it, what is within that on it: a
window's border and shadow, the user's, if it is not said
```

### view-follow

```code
(view-follow look pace at vel dt ease) -> (look pace)

a place looked at, that moves at a pace, on by dt after a thing at a place
and a velocity: it comes to go as that does, and to be where it is, ease of
the way in a second, so one that runs steadily is in the middle of the
view, and not ahead of it as far as it runs in that while
```

### view-lens

```code
(view-lens spread_x spread_y near far [reversed]) -> mat4x4

the lens of a frame spread_x wide either way and spread_y high at a
distance of 1, the frustum's edges at its near plane. Its depth, z
over w, -1 at the near plane to 1 at the far; or with :reversed 1 at
the near to 0 at the far, for a vertex shader with (defreversed),
which keeps the same share of a distance near and far
```

### view-locate

```code
(view-locate w h [flag edge]) -> (x y w h)

where w by h goes about the pointer, :center, or with its :top, :left,
:bottom or :right there, as far as the screen lets it, (view-fit),
with edge so much of each side may be off it
```

### view-location

```code
(view-location child flags)
```

### view-look

```code
(view-look right up forward) -> mat4x4

how an eye looks, its rows the eye's ways, it looks along minus z
```

### view-loops

```code
(view-loops view) -> ((holder key) ...)

(loops) of a tree of views, a view's children under it. An app's
window should have none
check off, View? is the GUI's, there when there are views to look at
```

### view-matrix

```code
(view-matrix lens look [eye]) -> mat4x4

a place of the world to the frame, through an eye at a place; of no
eye, its turn only, for what is placed from the eye
```

### view-middle

```code
(view-middle high reach over off) -> num

how high up a thing that stands on the ground an eye is to look, for as much room
over it in the view as under it: so high, reaching so far out from its middle, the eye
so far over it, radians, and so far off. What is near looks the larger, and that
is its feet from low down and its head from high up
```

### view-nearest

```code
(view-nearest places eye way big slack) -> :nil | num

which of some things a line from an eye goes to, a way of length 1, what
the pointer is on: the one whose middle it goes nearest, if by no more
than one is big, or slack of how far off it is, that a far one can be
pointed at
```

### view-ray

```code
(view-ray right up forward spread_x spread_y x y) -> way

the way, of length 1, from an eye of those ways and spreads through a place
of its frame, x from -1, its left edge, to 1, y from -1, its foot, to 1
```

### view-resolve

```code
(view-resolve view) -> view

each view of it, it too, given a variant for a plain property has the
variant's value, found from where it is. Which variant it was is
kept, :variants, with the value it gave, so a new theme or user can be
found again by it. A value given by hand since, not the one it gave,
is the view's own, the variant is let go. Those above first, a
composite says what a role is for those in it
```

### view-room

```code
(view-room w h fw fh [screen]) -> (w h)

a view of w by h with fw by fh round it, a window's title and
toolbars, as big as the screen, (gui-info) or (x y w h), has room for,
no bigger than w by h and of its shape; as it is with no screen to
fit, as (view-fit). The side that is the limit is all the room there
is, the other of the shape, rounded down: the other worked out from
it, and it again from that, rounded down twice, could be a pixel short
```

### view-sides

```code
(view-sides forward right up spread_x spread_y) -> (side side side side)

the four sides of a frame that is spread_x wide either way and spread_y
high at a distance of 1 along forward, each side the way into the view
across it, of length 1: left, right, bottom, top
```

### view-solid?

```code
(view-solid? col) -> :t | :nil

is a colour one that nothing is seen through
```

### view-spread

```code
(view-spread spread_y w h) -> double

how far across the frame sees at a distance of 1, of its shape, w by
h, and how far up
```

### view-variant

```code
(view-variant view key variant) -> view

a plain property of a view made by hand, not by a ui- form, given its
variant's value, the user's, as a ui- form gives it, and which variant
it was kept, :variants, so a theme or a user finds it again by it,
(view-resolve). (view-variant label :font :font_small)
```

### view-way?

```code
(view-way? sides way radius) -> :t | :nil

is any of a ball seen, way the way to it from the eye, no further
outside any side than its radius, as a world's view has it
```

### voice-duplex

```code
(voice-duplex voice on)

half duplex, on to begin with: one heard of late is not spoken over.
Off with headphones, where nothing heard is heard by the microphone
```

### voice-hear

```code
(voice-hear in out inbox ctl said talk)

a stage that is both ends: what comes to inbox played, each that sends
on a stream of its own, in the order it was said, till ctl is sent e.
p and a tap's mailbox hex, or p alone, as voice-send. said, the ctl of
the voice-send beside it, is told h as another is heard, half duplex.
talk, if not :nil, is told T and who, hex, as each is heard
```

### voice-inbox

```code
(voice-inbox voice) -> hex

where what is to be heard here is sent, to tell the others
```

### voice-loop

```code
(voice-loop voices at ls le len pingpong)

a voice's loop, from ls to le, back and forth if so, or none, ls less
than 0, and its end the sample's
```

### voice-mix

```code
(voice-mix in out tap own ctl)

a source: what comes to tap made one sound, till ctl is sent anything.
What is said here, from own, hex, is the clock: as each piece of it
comes, it is written with the next of each other's added in. One
further ahead than +voice_mix_ahead has its oldest let go
```

### voice-mute

```code
(voice-mute voice on)

none of what is said here sent, while on
```

### voice-piece

```code
(voice-piece from seq data) -> str
```

### voice-play

```code
(voice-play voice path)

the sound file at path sent in place of the microphone till it ends,
"" to stop it. 16000 a second, mono, 16 bit, as the microphone is
```

### voice-send

```code
(voice-send in out ctl from talk)

a sink: each piece mailed, numbered, to each that is to hear it. ctl
is sent t and who that is, the mailboxes hex, a comma between; m1 or
m0, muted or not; p and a tap's mailbox hex, or p alone for none; d1
or d0, half duplex or not, on to begin with; h, another was heard; f
and the path of a sound file, f alone for none: what it has is sent
in place of what the microphone hears, a piece of it for each piece
of the microphone, so at the pace it is heard, till it ends.

Only speech is sent, the gate: quiet, nothing goes, no hiss and no
traffic. And half duplex: one heard of late is not spoken over, unless
this one was speaking first, so what another says, played from the
speaker here and heard by the microphone, is not sent back to them.
Headphones have no need of it, d0. talk, if not :nil, is told T and
from, hex, while this one is sent, who is talking
```

### voice-sending?

```code
(voice-sending? sending now speech_until heard_until muted duplex) -> :nil | :t

speech, not muted, and not over another unless this one was first, by
the times as voice-send has them
```

### voice-stage

```code
(voice-stage fn [arg ...]) -> stage

a stage of this module
```

### voice-start

```code
(voice-start [talk]) -> voice

the microphone sent to none yet, and what is sent here heard. talk, a
mailbox, is told T and an inbox, hex, as each in it talks, this one too
```

### voice-stop

```code
(voice-stop voice)

neither said nor heard any more
```

### voice-tap

```code
(voice-tap voice mbox)

mbox sent all that is said and heard, to be mixed, (voice-mix); :nil
for none
```

### voice-to

```code
(voice-to voice to)

who hears what is said here now: their inboxes, hex
```

### vox-block

```code
(vox-block canvas) -> buf

the ints of a picture
```

### vox-colours

```code
(vox-colours ((of rgb mirrors gloss glow strong finish) ...) [(name ...)]) -> canvas

a picture of what each stuff is, *vox_stuffs*, a row of it to each
+vox_row, and of an app's own, from +vox_mat_own_first on, by their names in the palette
```

### vox-made-of

```code
(vox-made-of of name) -> (of rgb mirrors gloss glow strong finish)

a material of the palette as a stuff is said, so all that asks only that much of one may
```

### vox-shared

```code
(vox-shared w h) -> canvas

a picture in memory the GPU's child reads too
```

### vp-compile

```code
(vp-compile file) -> ((name code) ...)

within a compile env, the VP of the functions of a source file, an
entry each, as a bundle has them. Nothing is translated or saved: what
is done with them, and where it is kept, is the caller's
```

### walk-begin

```code
the state to begin in at a place, by the character beside it, none

looked at if it is the one whatever that is
```

### walk-label

```code
(walk-label tag index) -> sym

the label of a state, or of the end of them all, -1
```

### walk-often

```code
(walk-often kind_of) -> (sum ...)

how much of a text is of the kinds before each, and of them all
```

### walk-rows

```code
(walk-rows tag rows ends leaf)

on by the character's kind in ch: some of the rows left go at each
branch, and (leaf target hit end) writes what is done at the one it
comes to, end if that is the last. The last row is not gone to past the leaf if it may be the end
```

### walk-split

```code
(walk-split rows lo hi) -> index

where to part the rows so that neither side has much more of a text
```

### walk-text

```code
(walk-text name prog classes) -> :nil | text

the VP of a program's states, :nil if there are too many
```

### watch-alone

```code
(watch-alone name) -> :nil | watch

a run of which there is one at a time declared, (watch-open), unless one
of its name is going already; of two started at once the one whose
mailbox comes first goes on, the other let go of, :nil
```

### watch-ask

```code
(watch-ask run thing)

a run asked a thing, a tree as what is said is, (:stop) say
```

### watch-asked

```code
(watch-asked watch) -> (thing ...)

what the run has been asked since, and no more
```

### watch-bundle

```code
(watch-bundle texts next) -> str

things said, as text, in one message: "B", the number of the thing said
next, ":", and each its length and text, in order, (watch-read)
```

### watch-close

```code
(watch-close watch)

the run no longer declared
```

### watch-forget

```code
(watch-forget watch kinds) -> watch

the things kept of those kinds let go of, so one that comes to watch
from now is not told them, a run's history cleared
```

### watch-join

```code
(watch-join run mbox)

a run's mailbox told to say all it says to mbox; sent again every
+watch_renew while it watches, the lease renewed, or the run lets it go
```

### watch-leave

```code
(watch-leave run mbox)

a run told to say no more to mbox
```

### watch-mine

```code
(watch-mine what) -> watch

a run of the user's to be watched, (watch-open), named by what it is and
who they are, no comma in it, a service's info its last field: a second
of theirs numbered, so that each has a name, and a tab, of its own
```

### watch-open

```code
(watch-open name) -> watch

a run to be watched, declared, named: (entry mbox watchers said asked
next), each that watches (mbox heard), its mailbox and when it was last
heard, next the number the next thing said is given
```

### watch-poll

```code
(watch-poll watch) -> watch

each that has come to watch since told all that was said before, now,
so one that joins a run that is quiet a while is not left waiting; one
that watches already its lease renewed; and those not heard from in
+watch_lease let go of
```

### watch-read

```code
(watch-read reader msg) -> (bundle things)

what a message a run sent says, in the order it was said: the bundle,
bundle :t, all said before it and then any held that come after it; a
thing, numbered "S", ":", its text, with any held that follow it, if it
is the next; held if it is early or no bundle has come; let go of if
the bundle had it
one it cannot read, of no number, or a run of another make of this,
passed over, never taken for a length to read
```

### watch-reader

```code
(watch-reader) -> reader

what one that watches keeps to read a run in order, (watch-read): (next
held), the number of the thing it reads next, :nil till the bundle has
come, and those come early by their numbers, each (text when)
```

### watch-runs

```code
(watch-runs) -> ((name mbox) ...)

each run there is to watch, its name and its mailbox
```

### watch-say

```code
(watch-say watch thing) -> watch

a thing said to each that watches and kept, one of +watch_last in
place of the last of its kind; one that ends the kinds of +watch_until
kept till it, those let go of; first each that has come to watch
since is told all that was said before
```

### watch-stalled?

```code
(watch-stalled? reader) -> :t | :nil

no bundle come though things have, the oldest +watch_gap ago: the bundle
lost, to a node gone or the mesh split, and the run, which takes this
one to watch already, never to send another. One that watches lets it
go, its mailbox too, and joins again with fresh ones, (watch-join), so
the run sends all again
```

### watch-start

```code
(watch-start task name) -> :t | :nil

the run of a task started, its main the run, on a node of this machine,
where its files are, that shows no desktop, unless there is a run of
its name already; :t if it was started. Not waited on: the kernel's
word that it started goes to a mailbox of its own no one reads, so a
node gone meanwhile holds nothing up, (watch-runs) seeing the run
```

### watch-step-of

```code
(watch-step-of thing) -> :nil | step

the step a thing of a training's history is of, if it is of one
```

### watch-stop

```code
(watch-stop name)

every run of a name asked to stop, whoever started it and wherever
```

### watch-trim

```code
(watch-trim history) -> history

of a training's history, or of more it said with that, only its last steps,
+watch_steps of them, as many of its last measures, tests and publishings,
that are a round or more apart, and its last joins and drops
```

### ways-back

```code
(ways-back froms after before) -> (hit tests)

the tests that some elements are reached from with no character taken
between, a hit if the start of the program is one
```

### ways-on

```code
(ways-on froms before after) -> (hit tests)

the tests reached from some elements with no character taken, in the
order they are to be tried, none behind the end of the program, a hit
```

### weight-at

```code
(weight-at key) -> num
```

### weights-laid

```code
(weights-laid tensors ((key name ...) ...)) -> (size places copies)

where in a buffer what is wanted goes, and what is to be read for it. A matrix of bytes is known by its key as
a +matrix of places, and any other tensor by the one place. Several names are laid one after another as the
rows of one matrix, for what takes them all at once. copies are ((tensor at) ...)
```

### weights-load

```code
(weights-load (size places copies)) -> (buffer places)

a buffer of the GPU made and filled
```

### weights-open

```code
(weights-open path) -> tensors

where each tensor of all the files of a folder is, by its name
```

### wheel-push?

```code
(wheel-push? dx dy) -> :t | :nil

a turn not running on from the one before: the other way, or bigger
```

### whole

```code
a frame is whole, and is shown as it was made: one the GPU drew is on

the back canvas, which gives the app's what it has
```

### whole

```code
a matrix of +wide by the numbers of each token, each answer whole
```

### window-action

```code
(window-action func [arg ...]) -> val | :t

an action of an app that says nothing of its own, (dispatch-action): an
error is told of by (action-failed), and the app goes on
```

### window-aspect

```code
(window-aspect x y x1 y1 mode cw ch aw ah min_w min_h) -> (x y x1 y1)

where a window being dragged goes for a view of it to stay aw to ah. cw
and ch are how much bigger the window is than the view. mode is the drag's,
the edges held, bits of +drag. A side held says how
big, the top or the bottom only if no side is, and the far edges stay put
```

### window-attach

```code
(window-attach window) -> window

a window is put on the user's root of its own task as it is made, so
what it does not set it finds there as it is laid out, and its
variants are found. Shown, it goes onto the screen, which has the same
properties. Not the screen before then: a window an app made and did
not show would be left on it when the app has gone, and its class
with the app, the login app's of a session of a user say
```

### within-compile-env

```code
(within-compile-env lambda)
```

### word-cased

```code
(word-cased word as) -> str

a word with a capital if what was typed has one
```

### word-parts

```code
(word-parts word font room) -> (part ...)

a word too long for a line, a file path or a link, as the parts that
do fit. It is cut after a / _ - . or ) where it can be, and where a
run between two of those is still too long, after any character
```

### words-kind

```code
(words-kind str i) -> (kind bytes)
```

### words-next

```code
(words-next str i) -> i

where the piece that begins at i ends
```

### words-run

```code
(words-run str i kind char_class) -> i

where a run of a kind ends
```

### words-table

```code
(words-table path) -> str

the tokens of a vocab.json made what is kept: their bytes one after another, where each is, and the table
```

### words-tables

```code
(words-tables words) -> str

for each character the words it is the first of, a bit each, then those
it is the second of, any if there is none: a place none has a bit of in
both is not looked at again. Past eight words the bits are shared
```

### wreck-adrift?

```code
(wreck-adrift? this rec) -> :t | :nil

is this a mass whole and loose with no floor to land on, which a
shot's blast opens into its parts and a missile's makes dust of, all
of it
```

### wreck-aim-nest

```code
(wreck-aim-nest this key f) -> (ids rows)

the nest of what key says, made the first time a line is tried on it,
kept as a mass's boxes never change
```

### wreck-aim-parts

```code
(wreck-aim-parts this from way far mask small) -> :nil | along

how far along a way the first part of the types of mask is: what stands
as built by its leaves, (wreck-stood-aim), looked for the once, as the
way first goes into a box of it; what has fallen, moving or at rest, by
its box, but if small is given a leaf, however long, a shed's panel
7 m, a piece no longer than that, or of a tree's leaves. Each not met looked past from its far side, at most
+aim_past of them; one of no record yet, or none now, met
```

### wreck-bay-walls

```code
(wreck-bay-walls ni nj c) -> (k ...)

the wall cells along the side of bay square c of a floor, none if it
is not at an edge, two at a corner, (wreck-wall-bay)
```

### wreck-bbox

```code
(wreck-bbox this thing rec) -> (lo hi)

a part's box square to the world: as it was built, its node's, while
it stands in its cell; once it has moved, its body's, +shrink of it,
made as big as the part again about its middle
```

### wreck-blast-ring

```code
(wreck-blast-ring this at reach from to since) -> broke

what a blast at a place, reaching so far, does to what is from so far
to so far from it, the last of it what is further still: the wholes
near it opened, the sections near it broken, further off knocked
loose, further again shaken; what has nothing to stand on falls
after, (wreck-stands); none of what it moved itself since a time, if
it has been going out since then. How many it broke
```

### wreck-blown

```code
(wreck-blown this thing rec at) -> doubles

what a blast at a place adds to the velocity of a thing loose, its
throw, (wreck-kick), only that: one flying keeps what it had, never
given it twice; as the app throws a thing of its own, (:blown)
```

### wreck-box

```code
(wreck-box lohi ps) -> :nil | (lo hi)

the box round sections ps of a mass, of the boxes of them all, six
numbers each, :nil if there are none
```

### wreck-box-near

```code
(wreck-box-near this thing rec at) -> double

how far a place is from a part's box, turned as it lies
```

### wreck-boxed

```code
(wreck-boxed this rec) -> :nil | (mid turn dims)

a thing about to be made given the box of its own leaves if one turned
is less, (wreck-fit), its size that box's and its leaves in it, about 0
```

### wreck-break

```code
(wreck-break this thing blast) -> :t | :nil

a part a rung down: a whole standing in its cells opened, (wreck-open),
one fallen or at rest broken into its sections where it is, if there
is room for them among those moving, else to dust, a section
into its leaves, a leaf to dust if blasted, its glass shattered if a
window's; :nil if a leaf not blasted, or of a shape spared; one of the app's own rung its
own to break, (:break_own); a missile's blast making dust of
a section or a whole fallen at once, (wreck-pulverise), and of one
adrift, (wreck-adrift?), with nothing of it left
```

### wreck-burst

```code
(wreck-burst this) -> num

how many parts of a storey of an island, or of a clump, a blast in the
air throws out of it: +isle_burst, or one in +pulverise of that if a
missile's
```

### wreck-carried?

```code
(wreck-carried? this thing rec) -> :t | :nil | :open | (dx dz)

is a part standing as built carried: by the joined rule if the app
anchors its mass, (wreck-joined-carried), else by its rigging,
(wreck-rigged?)
```

### wreck-carrying

```code
(wreck-carrying this lost got)

the parts standing as built that may have been carried by cells lost,
each mass and its storeys, (wreck-lost-rows), put in the set got: those not carried, (wreck-row-loose), of the wall ring and floor of each storey the
cells were in or stood under, (wreck-reach), as a floor is carried
across from its edges; and of a mass's top storey or the whole of
it, the first storey's walls of any mass on it; and of a mass with a
storey newly too weak to carry what stands over it, (wreck-weak), all
that stand from it up, and any mass on it; of a mass the app anchors,
all of its parts held no longer by the joined rule, (wreck-joined). A
cell held again, as a whole is opened into its parts, (wreck-open),
lost no longer
```

### wreck-cell

```code
(wreck-cell this d box far) -> cell

the square of the ground, +far_cell a side, a mass's middle is in, the
mass put in it: the masses of it as they are seen far off, (parts-far),
which of them have lost nothing, (wreck-look-lost), those one mesh and
the rest another, made again if dirty, and the box round them
```

### wreck-cell-holder

```code
(wreck-cell-holder mass p) -> thing | -1

what holds cell p of a mass, -1 if nothing stands there
```

### wreck-celled

```code
(wreck-celled this ((key insts) ...) [from]) -> ((key insts cell) ...)

a thing's leaves, as (wreck-carry) takes them: their instances
floats, a tree's pieces doubles, and with them the cell of their key,
all the wreck's of it the one, (key placed), where those that move are
placed each frame, (:batches), those from each other wreck apart
```

### wreck-clump

```code
(wreck-clump this got)

things, each (thing lo hi), let fall as one, a clump: (dy vel far got
lows parts box isle), how far it has fallen and how fast, how far
it has to, (wreck-gap), its things, those of them lowest each so far
apart, that come down on what is under them first, its leaves by
their shapes, (key insts mesh), as they lay, the box round it, and
the island it lies on, if one let go of this step is under it,
falling with it, (wreck-drop), till the storey it lay in is crushed.
None of its things a body of the world as it falls, so a thousand are
as cheap as one
```

### wreck-clump-lost

```code
(wreck-clump-lost this clump)

a clump of a wreck with no floor fallen as far as a thing goes before
it is let go of, (:floor): all of it gone at once, as each thing of it
would have been
```

### wreck-clumps

```code
(wreck-clumps this)

all let fall this step, (wreck-fall), those near each other together,
by the cells of +clump_cell they are in, those beside each other
joined: so many or more a clump, (wreck-clump), unless +clump_most
are falling, fewer woken each to fall for itself, or dust if there
is no room for it among those moving. With no weight none is a clump,
which only falls, and nothing meets: all are woken, and go as one,
slowly off from the last blast, turning, (wreck-parted)
```

### wreck-clumps-blast

```code
(wreck-clumps-blast this at) -> count

the clumps falling a blast reaches burst, (wreck-landed); how many
things of them it broke
```

### wreck-clumps-drop

```code
(wreck-clumps-drop this dt)

the clumps falling, (wreck-clump), moved on as one each: with the
island it lies on till the storey it lay in is crushed, then for
itself; as it has fallen as far as it had to, if what it would have
come down on is gone further yet, else landed, (wreck-landed); of a
wreck with no floor, let go of as far down as a thing is,
(wreck-clump-lost)
```

### wreck-crushed

```code
(wreck-crushed this isle band [blast])

the lowest storey of an island come down to what it fell on: some of
it rubble, falling on, spread through it, as many as there is room
for among those moving, no more than +isle_rubble, the rest one puff
of its dust, and heard; or one burst in the air by a blast, +isle_burst
of it thrown out, room or not, (wreck-thin) making it of the lowest
```

### wreck-cut

```code
(wreck-cut this mass low isle) -> mass

a mass's storeys from low up made a mass of its own, of an island
falling, isle, its things no bodies of the world, what lay on them let
fall, (wreck-went); its details the old one's but its own meshes, the
storeys shown its and no longer the old one's
```

### wreck-dirty

```code
(wreck-dirty this rec)

the still instances of a thing's batch to be made again
```

### wreck-drop

```code
(wreck-drop this mass j)

storey j of a mass too weak to carry what stands over it, (wreck-weak):
it and all over it, and any mass on it, let fall as one, an island:
(dy vel front bands under), how far it has fallen and how fast, how
high what it falls on is, its storeys, (lo hi mass j), the lowest
last, and the island under it, one cut from, (wreck-split), or :nil.
Each mass of it one of its own, (wreck-cut), drawn so far down as it
has fallen, so however many its things it costs a step next to
nothing, (wreck-drops)
```

### wreck-drops

```code
(wreck-drops this dt)

the islands falling, (wreck-drop), moved on as one each, and each
storey of one that has come down to what it fell on crushed there,
(wreck-crushed), the lowest first, slowing it a little and the pile
it makes meeting the next the higher
```

### wreck-dusty?

```code
(wreck-dusty? this rec blast) -> :t | :nil

a whole that would open into its sections, half of them or more dust
by a blast to come, (wreck-section-dust?)
```

### wreck-fall

```code
(wreck-fall this thing rec)

a still thing nothing holds let fall: rubble let fall so before and
come to rest, not fallen since, (:step), pinched by the sides of what
is round it, broken a rung down, a piece a puff of dust; else no more
of what stands or lies, what lay on it let go of too, (wreck-went),
and kept with its box for the end of the step, to fall with all that
falls near it, (wreck-clumps)
```

### wreck-far-show

```code
(wreck-far-show det p on)

section p of a mass as it is seen far off shown if on, else of no size
```

### wreck-fit

```code
(wreck-fit this groups dims) -> :nil | (mid turn dims)

the box of a thing of these leaves, as they stood, if one turned is
less than that square to the building, dims: a leaf's turned as it is,
an awning's, or if one of them does not fill its own, (:leaf_verts), a
panel of a sloped roof, that baked of all their corners, (bound-bake).
A box square to the building round a thin slope is as deep as the
slope is high, and it lies, and what lies on it, held up by nothing
seen
```

### wreck-fixed-key

```code
(wreck-fixed-key this o) -> :nil | num

a building whole, or what else of the app's is fixed, by its body, as
what rubble lies on is kept, (wreck-link): under 0, no thing's number,
(:fixed_key)
```

### wreck-floor

```code
(wreck-floor det mass j) -> floats

storey j's floor of a mass as it stands: its bay squares shown, as
few boxes as cover their slabs, each as wide along the
bays as it may then as deep, the first square's first piece's
instance made the size of its box, so one whole is a box where its
pieces were each four
```

### wreck-foot?

```code
(wreck-foot? this mass k) -> :t | :nil

does the foot of first storey wall cell k of a mass stand: the ground,
or the roof of the mass under it, its bay square under the cell's
middle, so long as +carry_share of the wall ring of that mass's top
storey stands, for a roof carried across from a few walls carries
itself, never a mass on it
```

### wreck-from

```code
(wreck-from this d) -> :nil | from

where mass d of it came from, (:take_loose), :nil its own
```

### wreck-gap

```code
(wreck-gap this lows dy) -> double

how far boxes, each (thing lo hi), dy below where they are kept, may
fall before the first of them comes down on the ground, the top of a
building whole, or a part still
```

### wreck-gone

```code
(wreck-gone this thing rec)

a thing no more, the still looked at again, (wreck-stands)
```

### wreck-groups

```code
(wreck-groups this rec) -> ((key insts cell) ...)

the leaves of a part by their shapes' keys, their instances as they
stood: a leaf's whole, a section's its own, a whole's all its
sections', made the first time they are wanted
```

### wreck-hand

```code
(wreck-hand this thing)

a whole about to be opened, its parts standing where it stood: what
lies on it asked again which of them holds it, not let fall
```

### wreck-held?

```code
(wreck-held? mass row bays k reach) -> :t | :nil

is cell k of a storey's wall ring, or of its floor if bays, carried, by
the ring's or floor's reach, (wreck-reach): a bay square by a wall at
its side or near enough one carried; a wall cell of the first storey on
its foot; another by the one under it or near enough one carried, over
a hole more than a storey deep only right beside it
```

### wreck-hide

```code
(wreck-hide work at n)

n instances of a buffer from at hidden, their sizes none
```

### wreck-inst

```code
(wreck-inst at turn size kind id start u0 v0 ci cj) -> doubles

an instance of a shape: where its corner is, its turn, a quaternion,
its size and kind and its building's number; the rest the app's
shaders', where it starts on each axis, its own start of each mark,
and its bay and storey
```

### wreck-inst-turn

```code
(wreck-inst-turn inst) -> doubles

an instance's turn, x y z w in it, as (quat-vec3-rot) takes one, w x y
z: of an instance of doubles
```

### wreck-islands

```code
(wreck-islands this)

all that lay on what moved or went, (wreck-went), let go of at once:
a thing whose last hold went falls, (wreck-fall), and so what lay on
it, on and on up, never looked for, so a clump whose foot went falls
whole the step it went, and costs as much as falls; one still held by
another asked again, if it is balanced on that
```

### wreck-isle-box

```code
(wreck-isle-box this isle band) -> (lo hi)

where a storey of an island is now
```

### wreck-isles-aim

```code
(wreck-isles-aim this from way far) -> :nil | along

how far along a way the first storey of an island falling is
```

### wreck-isles-blast

```code
(wreck-isles-blast this at) -> count

the islands a blast reaches as they fall, each cut at its storey the
nearest, (wreck-split), and what is left of it either side again if
the blast is more than a shot's, till it reaches none of them; about
how many parts it broke
```

### wreck-join

```code
(wreck-join insts axes) -> insts

instances of a box a unit across from its corner, (wreck-inst), as few
as cover the same: those end to end along one of axes, 0 x, 1 y, 2 z,
their own, alike in all else, turn, size across, kind and the app's
numbers, made one, the first of them that much longer, starting where
it did. For an app whose shaders lay its look by where a thing stood,
not by which leaf it is, so the one looks as they did
```

### wreck-joined

```code
(wreck-joined this mass [again]) -> :nil | nums

of each cell of a mass held by the joined rule, (wreck-joined-cells),
if the app anchors it, (:anchors), else :nil, it is rigged; worked out
again if asked, as cells are lost, else as it was last
```

### wreck-joined-carried

```code
(wreck-joined-carried mass thing held) -> :t | :nil | :open

is a part standing as built held by the joined rule, (wreck-joined):
all its cells, :t, none, :nil, or a whole only some of them, :open
```

### wreck-joined-cells

```code
(wreck-joined-cells perim floors wcells bcells ni nj anchors) -> nums

of each cell of a mass, its walls then its floors' bays, 1 if it is
held, 0 if not, by the joined rule, as in space, where nothing is
held up by what is under it: a cell standing is held if it is joined
to one of the anchors, cells numbered so, through those standing, by
two ways at least, so one hung by a single join tears off,
(wreck-joins), done in VP, (wreck-walk)
```

### wreck-joins

```code
(wreck-joins perim floors ni nj) -> (from to)

what each cell of a mass is joined to, its walls then its floors' bays,
those of cell k numbers from k of from up to k + 1 of to: a wall cell
to those beside it in its ring and over and under it, a bay square to
those beside it in its floor, and one at an edge to the walls along it
of its storey and the storey over it, (wreck-bay-walls): made once for
all masses of as many each way
```

### wreck-kick

```code
(wreck-kick this v at blast) -> doubles

the velocity of a part thrown from at: v, and if a blast, out from it,
the nearer the faster, and up, and a little of its own
```

### wreck-laid

```code
(wreck-laid groups (mid turn &ignore))

a thing's leaves, (wreck-groups), as they are in its box, whose middle
was at mid and turned by turn as it stood, (wreck-fit)
```

### wreck-landed

```code
(wreck-landed this clump [blast])

a clump come down, or burst in the air by a blast: one come down
slower than +clump_soft laid as it is, (wreck-lay), its wholes broken;
a faster one some of it falling on, +clump_rubble spread through it,
as there is room, or +isle_burst thrown out by a blast, the lowest
+clump_laid of the rest laid, all else one puff of dust as big as it;
heard
```

### wreck-lay

```code
(wreck-lay this thing rec)

a thing of a clump come down laid at rest where it is, a body again,
among the rubble, asked what holds it, (wreck-stands), let go of
instead if it is far off, (:far?) (:let_go)
```

### wreck-leaf-aim

```code
(wreck-leaf-aim this det i from way most) -> :nil | along

how far along a way leaf i of a mass's details is, as it is drawn, one
whose box is not square to the building, (wreck-fit)
```

### wreck-leaf-inst

```code
(wreck-leaf-inst det i) -> (key inst)

leaf i of a mass's details, its shape's key and its instance as it
stood, all its faces shown
```

### wreck-leaves

```code
(wreck-leaves det sec) -> (leaf ...)

the leaves of a section of a mass's details, each (name at d lo hi
key), of its mass's, (wreck-tree)
```

### wreck-legged

```code
(wreck-legged this thing rec)

a patch come loose, one box till now, of the few that fit it,
(wreck-legs), if those are less: what flies through where there is
none of it goes by, and what hits an end of it turns it
```

### wreck-legs

```code
(wreck-legs this rec) -> (box ...)

the boxes, (lo hi), as it was built, a patch of a storey is of, one of
its walls along each face and one of its floor, if it is not filled
well by the one round it all, +leg_waste; else none
```

### wreck-levels

```code
(wreck-levels) -> (num ...)

a count of none for each rung, and for all of an app's own
```

### wreck-link

```code
(wreck-link this thing by)

rubble at rest held by the parts by, (wreck-on?), each told it lies on
it, so as one goes all that lies on it, and on that, is known and
never looked for, (wreck-islands); none by, what is fixed holds it
```

### wreck-look-lost

```code
(wreck-look-lost this det)

a mass that has lost something is drawn by its leaves from now on, its
look while whole, if it has one, (:make-tree), let go of, and no more
one of the whole, nor of the whole of its square
```

### wreck-loose-dust?

```code
(wreck-loose-dust? cell) -> :t | :nil

is a section of a cell, knocked loose by a missile's blast, dust, not
thrown whole, one in +pulverise_loose of them: the same each time it
is asked, as it is opened and as it is blasted
```

### wreck-loosen

```code
(wreck-loosen this thing rec)

a thing one of those that move, as fast as it goes: what the wreck
pulls it by, and what it meets to turn it; a patch by boxes that fit
it, (wreck-legged)
```

### wreck-lost-rows

```code
(wreck-lost-rows lost) -> ((mass rows all) ...)

of the cells lost, each (mass ps), or (mass :all) of a mass whole gone,
the storeys they were in, each mass the once: rows a number of each
storey's wall ring and of its floor, the one after the other, 0 if none
of it was lost, 1 if some was but is held again, 2 if some is gone; all
:t if it went whole, its storeys lost since it was opened told too. A
blast loses hundreds of cells of a few storeys, so what is done for a
storey is done the once, not for each
```

### wreck-many

```code
(wreck-many this) -> num

how many things move, of it and of the wreck that takes what comes
loose of it, (:beside), if one does: no more than +moving_most of all
```

### wreck-mask

```code
(wreck-mask inst shown) -> doubles

an instance of a shape hiding its faces not of the bits of shown, 0
none, as its vertex shaders are to
```

### wreck-mass-of

```code
(wreck-mass-of this tree flat) -> (mass box)

a mass of a tree, (wreck-tree), nothing of it standing yet, and the box
round what it is of, (lo hi), :nil if nothing, its details with the rest
of the wreck's
the mass it stands on, if not the ground, and its floors' bay
squares, where the first starts and how big each is, (wreck-carried?)
```

### wreck-mirror

```code
(wreck-mirror this thing rec)

a part that stands met where it is in the world this wreck stands in,
(:stand_in), if it does: its box a wall there; one of a mass whole
only if it is said so
```

### wreck-near-open

```code
(wreck-near-open this at far [time]) -> :t | :nil

the wholes a blast at a place reaches standing in their cells opened, a
mass into its storeys, a storey into its patches and they into
sections, till none it reaches is whole; a whole fallen or at rest is
as any other part. Of a blast yet to come, (:ready), till time us are
gone but always one, or a slow machine would never be done, :t if
there may be more, but those most of which it will make dust of, its
own to open, (wreck-section-open)
```

### wreck-nest

```code
(wreck-nest lohi ids) -> (ids rows)

boxes ids of a run of them, lo then hi, six numbers each, as a nest for
a line to be tried on, (wreck-nest-ray)
```

### wreck-nest-ray

```code
(wreck-nest-ray from way (ids rows) most) -> ((along id) ...)

the boxes a line meets before most, (wreck-nest), the nearest first,
how far along each is gone into, 0 if it starts in it
```

### wreck-node

```code
(wreck-node det mass p) -> (name slots d lo hi (first count))

section p of a mass, made from its numbers in its details the first
time it is wanted, (wreck-tree)
```

### wreck-on?

```code
(wreck-on? this thing) -> :t | :nil | way

is a thing held by what is under its box, (wreck-bbox): in a slab of
it, a little in from its sides, from +stand_up over its foot to
+stand_down under, the ground, a plinth, a building whole or what else
is fixed, (:fixed_types), holding it, or other parts still reaching lower than its foot,
not those beside it nor those falling past, holding it only if its
middle is over the span of them under it, as its weight is: :nil if
nothing is under it, else the way, x z, its middle is off that span,
the way it tips; :on_by the parts under it, or the buildings whole
and what else is fixed, (wreck-fixed-key), none if the ground or a
plinth holds it
```

### wreck-open

```code
(wreck-open this thing rec [blast ready])

a whole standing broken open where it stands, each part whole and
asleep: a mass into its storeys, a storey into its patches, or its
sections if it has few, a big patch into small ones, a small one into
its sections, (wreck-parts); by a blast, at blast, the finer near it,
and a missile's, some of those sections dust, (wreck-section-open),
none yet if it is to come, ready, (:ready)
```

### wreck-part-spares?

```code
(wreck-part-spares? this det part) -> :t | :nil

as (wreck-spares?), of a part not made yet, a section's node or a leaf
of one, (wreck-leaves)
```

### wreck-parted

```code
(wreck-parted this got)

things nothing holds, each (thing lo hi), of a wreck with no weight,
let go together: all of them off from the last blast, +parted_speed,
turning about their middle, so slowly they go as one, each a body yet;
dust, the smallest first, if there is no room among those moving
```

### wreck-parts

```code
(wreck-parts this det ps at) -> ((p ...) ...)

what sections ps of a storey, or of a patch of it, open into: big
patches, +patch_big a side, and only those of them a blast at a place
reaches, if one does, or if there is but one, small ones, +patch_side:
so the far side of a storey hit is a few things, not hundreds
```

### wreck-parts-in

```code
(wreck-parts-in rec) -> num

how many sections or leaves a part is of, a whole its own
```

### wreck-patches

```code
(wreck-patches det ps side) -> ((p ...) ...)

sections ps of a storey in patches, those whose middles are in the
same square so big a side, in the order first met
```

### wreck-place

```code
(wreck-place src p q) -> floats

instances, (wreck-inst), each turned by q about the origin, then moved
by p, (quat-place)
```

### wreck-pose

```code
(wreck-pose mover thing rec) -> (p q)

how a thing is now, from where it stood: its
leaves turned by q, then moved by p, (wreck-place)
```

### wreck-puff

```code
(wreck-puff this thing rec [glass])

a piece gone, for the app to show as it likes, (:dusted), its
particles: where it was, its size, how fast it went, if leaves, a
whole's box as it lay, (dims turn), and if glass, a window's pane
burst
```

### wreck-puffs-join

```code
(wreck-puffs-join this from)

the puffs of dust made since there were from of them, those near each
other, by the cells of +puff_cell they are in, made one as big as all
of them, going as they did: a blast that makes dust of hundreds shows
a cloud for each few metres of what went, not one for each thing, of
glass if any of it was
```

### wreck-pulverise

```code
(wreck-pulverise this thing rec blast)

a part fallen, or a section, gone in a puff of dust as big as it, but
one in +pulverise of the parts it is made of, thrown, as there is room
for them among those moving
```

### wreck-pulverise?

```code
(wreck-pulverise? this blast) -> :t | :nil

is this a blast bigger than a shot's, a missile's, which makes dust of
what it breaks, and not parts that would break again as they land: one
that reaches further than the app says its shots do, (:shots)
```

### wreck-reach

```code
(wreck-reach this mass row bays) -> nums

a storey's wall ring's, (wreck-ring-reach), or its floor's if bays, of
each bay square how many it is from one carried, +carry_bays and one
more at most: by a wall cell along its side that is itself carried
from under, never by walls hung over a hole, so the parts of a storey
do not hold each other up by their floors; or of a run unbroken
across the floor the short way, both its ends carried so, a span, not
an overhang, (wreck-spread-floor): kept as a ring's is
```

### wreck-rec

```code
(wreck-rec this thing rec)
```

### wreck-rigged?

```code
(wreck-rigged? this thing rec) -> :t | :nil | :open | (dx dz)

is a part standing as built carried, by the rigging of its mass, not
by what boxes are under it: a wall cell stands on the wall cell under
it, a storey's floor on that storey's walls at its edges and carries
nothing, each joined to those beside it, a mass's first storey on its
foot, the ground, or the roof of the mass under it, (wreck-foot?).
+carry_share of its cells must be, (wreck-held?): so a storey on two
corners falls and one a shot took a few walls from stands, a wall cell
over a hole hangs between its neighbours, and a floor carried on one
side reaches a little out from it, never across. Over a storey too
weak to carry what stands over it, (wreck-weak), nothing is carried,
and tips the way the middle is off what stands of it. A storey or patch
whole only some of it carried, :open, to be opened into its parts, each
then asked
```

### wreck-ring

```code
(wreck-ring this mass j) -> (count u v)

how many wall cells of storey j's ring stand, and the middle of them,
in bays from the ring's corner, (wreck-wall-bay), summed, if not all
do: kept till one is lost, (wreck-stale)
```

### wreck-ring-reach

```code
(wreck-ring-reach this mass row) -> nums

of each cell of a storey's wall ring how many cells it is through
those standing from one that stands on the one under it, the first
storey's on its foot, (wreck-foot?), -1 if none or further than any
may be and be held, +carry_wall and one more, (wreck-spread-ring):
kept till a cell it goes by is lost, (wreck-stale)
```

### wreck-room

```code
(wreck-room this)

room made among what moves for what a blast of :blast_reach throws,
what is out of the app's view the first to go, (wreck-thin), of the
wreck that takes what comes loose of this, if one does
```

### wreck-row-loose

```code
(wreck-row-loose this mass row bays got)

the parts standing in a storey's wall ring, or its floor if bays, any
of whose cells there is not carried, (wreck-held?), put in the set got
to be asked, (wreck-carried?), all if it or one under it is too weak,
(wreck-weak)
```

### wreck-row-nodes

```code
(wreck-row-nodes this slot) -> (node ...)

the sections of a whole, its slot (name :nil 0 lo hi d j ps)
```

### wreck-section-aim

```code
(wreck-section-aim this det d p from way most) -> :nil | along

how far along a way the first leaf of section p of mass d is
```

### wreck-section-dust?

```code
(wreck-section-dust? this det mass p blast) -> :nil | (lo hi mid)

would a missile's blast, at blast, knock section p of a mass loose and
make dust of it, not near enough to break it nor out of its reach: its
box and its middle if so; never one with a leaf spared
```

### wreck-section-open

```code
(wreck-section-open this det mass p id blast)

section p of a whole just opened standing in its cell, but one a
missile's blast, at blast, would knock loose and make dust of a puff
of it at once, its cell left empty, never made a body to be gone the
same step
```

### wreck-section-stand

```code
(wreck-section-stand this det mass p id)

section p of a mass standing in its cell
```

### wreck-shake

```code
(wreck-shake this thing rec)

a still part shaken a while where it is
```

### wreck-sheltered?

```code
(wreck-sheltered? this rec) -> :nil | index

is a part of a mass that no blast breaks, (:shelter)
```

### wreck-show

```code
(wreck-show this d j)

storey j of mass d drawn as it stands: each section shown if it stands
there still, else not, its keys' instances to be made again,
(wreck-drawn), and if a bay square of its floor, the storey's floor,
(wreck-floor)
```

### wreck-slab

```code
(wreck-slab det p) -> (key at) | :nil

the first piece of the slab of a mass's section of a bay square, its
key and where its instance is
```

### wreck-slots

```code
(wreck-slots det nodes) -> ((key insts) ...)

the leaves of sections of a mass's details by their shapes' keys, their
instances as they stand, each with the faces no other of its section
hides
```

### wreck-spares?

```code
(wreck-spares? this rec) -> :t | :nil

has a section or a leaf a leaf of a shape the app has spared, (:spare)
```

### wreck-spin-pull

```code
(wreck-spin-pull spin centre axis) -> (pull place velocity) -> acceleration

the pull of a frame that turns, spin radians a second about the axis,
a unit way, through centre, for (:gravity) of a wreck that lives in
it, as a station's ring does: out from the axis, as fast as it turns
squared and as far out, and across the way it moves, Coriolis, twice
as fast as it turns. In its frame what is let go falls out from the
axis and curves as it falls, as in the world it flies on straight. Its
numbers put in it as it is made, the scope being dynamic, and by exec
expanded and bound
```

### wreck-split

```code
(wreck-split this isle k blast)

storey k of an island's, of its bands, burst by a blast as it falls,
(wreck-crushed), and the island cut in two there: what is over it an
island of its own, slowed, falling on what is under it
```

### wreck-stale

```code
(wreck-stale this lost)

what was worked out of the storeys cells lost were in or carried,
(wreck-reach), and how weak their masses are, (wreck-weak), let go of,
each mass and its storeys, (wreck-lost-rows): a wall ring's it and its
floor and those over it, a floor's itself; those of masses on a mass,
and the mass it is on
```

### wreck-stand

```code
(wreck-stand this mid dims rung slot mass cell id) -> thing

a part of a building standing where it is, asleep, among the still of
its storeys' meshes, its box its own
```

### wreck-stands

```code
(wreck-stands this dt)

what nothing holds falls, and all on it with it, the same step: what
one round, (wreck-stands-round), lets go of the next asks what was on
it, round after round till nothing more falls, so a clump whose floor
went falls as one, not a layer a step from its foot up, or till the
time a step may take is gone, the rest the next. Not in the step of a
blast, a frame's work of its own, but the one after, or if others
come on its heels after +wave_steps
```

### wreck-stands-round

```code
(wreck-stands-round this dt began time)

a round of (wreck-stands), till time us from began:
each still thing that may be held no longer asked, and woken to fall
if it is not: a part standing as built not carried by the rigging,
(wreck-carried?), asked only if it stood on or beside cells lost,
(wreck-carrying); rubble come to rest, or that lost one of those it
lay on or lay on a whole opened, on nothing, (wreck-on?), what holds
it kept, (wreck-link), so as that goes it falls unasked,
(wreck-islands); each the lowest first, the two by turns, so long a
step and no more, the rest the next
```

### wreck-still

```code
(wreck-still this thing rec [batch])

a thing still, standing in a storey's mesh, :storey, or come to rest
among the rubble, :tree, or of the one it was in, if it was shaken
```

### wreck-stood-aim

```code
(wreck-stood-aim this from way far) -> :nil | along

how far along a way what stands as built is first met, its leaves as
they are drawn, not the boxes round them, which a balcony or a roof's
slope makes metres more: each mass the way goes into, its sections
that stand, and their leaves, the nearest first
```

### wreck-stood?

```code
(wreck-stood? rec) -> :t | :nil

is it a part standing as built, still in its cells, met by its leaves,
(wreck-stood-aim)
```

### wreck-strayed

```code
(wreck-strayed this)

what drifts, (wreck-weightless?), gone once it is as far any way from
where it stood as (:floor) says a thing falls before it is lost, a puff
of dust if the app sees it go, (:seen?)
```

### wreck-thin

```code
(wreck-thin this [room])

more moving than +moving_most, less the room for more if asked: so many
over of the sections and leaves moving puffed to dust, (wreck-puff),
those out of the app's view first, (:seen?), then the lowest,
then the longest moving, never a whole, a storey, a patch or a mass, the
top of a fall, nor what is spared, (wreck-spares?); no more than +thin_most a step, the rest the next, so a
fall broken into thousands at once halts nothing
```

### wreck-tipped

```code
(wreck-tipped rec was)

a thing tipped off what held it, or fallen since, so it may be again
```

### wreck-tipped?

```code
(wreck-tipped? rec) -> :t | :nil

was it tipped, and has it not fallen since
```

### wreck-track

```code
(wreck-track rec) -> doubles

a thing's track, made the first time it is wanted: never moved, the
ground under it not asked for, as if asked a world away
```

### wreck-tree

```code
(wreck-tree nodes cuts) -> (keys names masses snames)

the masses of a tree of parts made flat, of each how it is cut into
sections, (floors perim bays ni nj): how many storeys, how many bays
of wall round each, and the bay squares of its floors, each (middle
dims at), ni by nj a storey, the roof last: the keys of their leaves' shapes; the names of their leaves;
the masses; and the names of their sections. Of each mass, (bufs hidden
secs slots lohi boxes lkeys lplaces cut runs shown rows rboxes), which the app is to put itself
seen far off on the end of, floats, an instance a section of its shape
"far", of no size where there is no section, or none, and after that,
if it has it, its look while nothing of it is lost, ((key insts) ...),
fewer instances of the same shapes, those not seen from outside left
out and those that may be joined, (wreck-join): of each key the
instances of its
sections' leaves, a section's together, and those of leaves none of
whose faces are seen; and its sections in the order of its wall cells,
storey by storey, then of its floors' bay squares, +sec_size numbers
each, its name + 1, 0 where there is none, where its slots start in
slots and how many numbers, and its leaves, the first of the mass's
and how many, in order; its slots (key at count ...) of its leaves'
instances in the bufs; its box, lo then hi, six numbers each; of each
leaf its box, lo then hi, its key whole and name, key * +parts_names +
name, and where its instance is, (key + 1) * +parts_at + at, key -1 of
hidden; how it is cut, (floors perim ni nj square slabs), where its
first bay square starts and how big it is, x z of each, and the box of
each square's slab, lo then hi; of each key the runs of its sections'
instances, (p at count ...), all of a wall's and of a floor's but its
slab's pieces; is each section there, 1, or of no leaves, 0; and of
each storey its sections that are, and the box round them,
(wreck-box), :nil if none
```

### wreck-tree-break

```code
(wreck-tree-break this thing rec blast [few])

a part a rung down as it falls or where it lies: a whole into its
sections, a section into its leaves, each placed where it was in it,
and with no floor, where what is loose drifts, a section of one leaf
is that leaf at once, nothing of it left to open,
thrown; no more than there is room for among those moving,
+moving_most, the rest one puff of dust as big as it, (:dusted), never
made only to be thinned, (wreck-thin); or no more than few, spread
through it, the rest gone, its dust the caller's, (wreck-crushed)
```

### wreck-tree-moved

```code
(wreck-tree-moved flat by id [step]) -> flat

a mass's tree made flat, (wreck-tree)'s, so far over and of so much
higher a number, what is the same in both shared: many alike are one
made and the rest moved. It and its look while whole, if it has one,
as seen far off. An instance has by added to where it is and where it
stood, and id to its number; or step, a floats an instance long, if an
app keeps other things in one
```

### wreck-tree-rest

```code
(wreck-tree-rest this thing rec)

a section or leaf come to rest: its leaves placed where it lies, among
the rubble's buffers, each key's in parts of +rubble_most at most, each
part (floats mesh dirty box), its box grown round each come to it,
never shrunk, (:draws)
```

### wreck-turn

```code
(wreck-turn dims dv) -> doubles

the spin a push of dv gives a part of a size: struck at a place on it,
off its middle, it turns about the cross of the two, the faster the
smaller it is
```

### wreck-turned-aim

```code
(wreck-turned-aim from way mid turn half most) -> :nil | along

how far along a way a box is met, its middle, turn and half its size,
:nil a turn if it is square to the world
```

### wreck-unhold

```code
(wreck-unhold this thing rec)

a thing no longer in its cell, of its walls or floors, the cells lost
kept, (mass ps), or (mass :all) of a mass whole, for what stood on
them to be looked at, (wreck-carrying)
```

### wreck-unlink

```code
(wreck-unlink this thing [by])

rubble no longer on what held it, each of those told so, but for any
of by, what holds it now: a list of what lies on a thing is of what
does, not of all that ever did
```

### wreck-unmirror

```code
(wreck-unmirror this thing)

a part that stands no more met no more there, (wreck-mirror)
```

### wreck-unrubble

```code
(wreck-unrubble this rec)

a thing no longer among the rubble at rest: its places in the
rubble's buffers hidden
```

### wreck-wake

```code
(wreck-wake this thing rec vel [turn])

a thing awake and falling, a velocity added to what it has, at rest
none, and a spin if said, else none, the wreck's gravity, (:gravity),
and what it meets to turn it. A section that is no one solid thing,
(:apart?), goes as its leaves, each with that velocity
```

### wreck-wall-bay

```code
(wreck-wall-bay ni nj k) -> c

the bay square of a storey's floor at the foot of wall cell k, the
walls round a mass's faces as (wreck-tree) is given them: along z1 from
x0, down x1 from z1, back along z0 from x1, up x0 from z0
```

### wreck-walled

```code
(wreck-walled this ni nj) -> nums

the bay square at the foot of each wall cell of a ring, (wreck-wall-bay),
made once for masses so many bays each way
```

### wreck-wave

```code
(wreck-wave this wave) -> :t | :nil

a blast going out, (at reach step broke since new), a step further, as far
as the square root of its share of them, so it covers as much each, the
last as far as it shakes; :nil once it is done, and told, (:waved)
```

### wreck-weak

```code
(wreck-weak this mass) -> (j [(dx dz)])

the lowest storey of a mass whose wall ring cannot carry what stands
over it, of its own storeys and those of a mass on it, the mass's
floors if none: too little of it stands, +carry_share and
+load_storey more for each storey over it, or what stands is off to
one side, its middle further than +load_off of half the ring's width
from the ring's; and the way the ring's middle is off it, to tip what
falls: kept till what stands changes, (wreck-stands)
```

### wreck-weightless?

```code
(wreck-weightless? this) -> :t | :nil

is nothing pulling on it and is there no floor, as in space: what is
loose is not slowed, never comes to rest, and drifts on
```

### wreck-went

```code
(wreck-went this thing)

a still thing that holds nothing now, what lay on it kept to fall or
be asked again, (wreck-islands)
```

### wreck-whole-key

```code
(wreck-whole-key b n) -> num

building n of block b as what rubble lies on, (wreck-fixed-key)
```

### wreck-whole-stand

```code
(wreck-whole-stand this det mass j id ps rung [box])

sections ps of a mass standing whole, one thing in all their cells:
rung +rung_mass the mass, j -1, +rung_storey storey j, +rung_patch a
patch of it; its box round them, (wreck-box), if not given; none if ps
is empty
```

### write-nums

```code
(write-nums stream nums) -> byte_count

the elements of an array of numbers or a raw array, as bytes, at the
width of its kind. Of none, nothing
```

### x25519

```code
(x25519 secret point) -> str

the secret, 32 bytes, times the point, 32 bytes, the u of a point
of the curve, the low byte first
```

### x25519-public

```code
(x25519-public secret) -> str

the public half of a secret, to give the other side
```

### x25519-swap

```code
p and q swapped if bit is 1
```

### x509-alg

```code
(x509-alg oid) -> :nil | (scheme hash_name)

how a certificate is signed, from the identifier of the way
```

### x509-bits

```code
(x509-bits data item) -> str

what a BIT STRING has, after the byte of how many bits are not used
```

### x509-chain-check

```code
(x509-chain-check certs host [roots now checked]) -> :nil | why not

:nil if the first of certs is for the host, each is issued by the
next, up to one issued by a root, or a root, and each is in date.
The signatures of pairs found signed before, in checked or those kept,
are not checked again
```

### x509-checked

```code
(x509-checked) -> Fset

the pairs of a certificate and its issuer found signed, read from the
file kept the first time they are wanted in a task. One of too many
starts again
```

### x509-digits

```code
(x509-digits text from to) -> num
```

### x509-extensions

```code
(x509-extensions cert data item) -> cert

the names it is for, and whether it may issue others
```

### x509-host?

```code
(x509-host? cert host) -> :t | :nil

is the certificate for the host, by one of its names, a name that
starts *. for any one name more in front of the rest
```

### x509-issued?

```code
(x509-issued? cert issuer [checked]) -> :t | :nil

(x509-signed?) of a pair checked once: found signed it is put in
checked, an Fset, or if none is given the ones kept, (x509-checked),
and their file
```

### x509-key

```code
(x509-key cert data spki) -> cert

the kind of key, :rsa :p256 :p384 :ed25519, and the key. Of RSA, its
n and e
```

### x509-parse

```code
(x509-parse der) -> :nil | cert

:der :tbs, what was signed, :sig_alg :sig :issuer :subject, as
their DER, :from :until in seconds, :key_kind :key :names :ca
```

### x509-pem

```code
(x509-pem stream) -> (der ...)

the certificates of a PEM file, each between its BEGIN and END lines
```

### x509-root-file

```code
(x509-root-file) -> :nil | path

the file the host's roots are read from, the first there is
```

### x509-roots

```code
(x509-roots) -> (cert ...)

the roots the host keeps, read the first time they are wanted
```

### x509-sig-check

```code
(x509-sig-check kind key scheme hash_name data signature) -> :t | :nil

a signature of data by a key, signed one of the ways, scheme :pkcs1,
:pss, :ecdsa, :ed25519, with a hash, as a certificate or TLS has it
```

### x509-signed?

```code
(x509-signed? cert issuer) -> :t | :nil

is cert issued by issuer: named so, and its signature that of the
issuer's key
```

### x509-time

```code
(x509-time data item) -> seconds

a time of UTCTime, YYMMDDHHMMSSZ, the years 1950 to 2049, or of
GeneralizedTime, YYYYMMDDHHMMSSZ, as seconds from 1970
0, long ago, if it is too short to be a time
```

### xm-envelope

```code
(xm-envelope data at points flags sus ls le) -> envelope

an envelope's points, tick and value of each, on if it says so and has
some, its sustain point and its loop
```

### xm-pattern

```code
(xm-pattern data at channels) -> (rows cells next)

a pattern's cells unpacked and where the next pattern is: a byte
with its top bit set says which of the five follow, else it is the
note and the other four do
```

### xm-read

```code
(xm-read data [bare]) -> :nil | song

the song of an XM's bytes, :nil if they are not one; bare, its
samples' bytes not had
```

### xml-entities

```code
(xml-entities str) -> str

the text with each entity what it stands for: &lt; &gt; &amp; &quot;
&apos; and &#n; &#xh; as UTF-8. One it does not know is left as it is
```

### zip

```code
(zip seq ...) -> seq
```

### zip-end

```code
(zip-end data) -> :nil | at

where the record that ends the zip is, looked for from the end back
```

### zip-find

```code
(zip-find entries name) -> :nil | entry

the one of that name, or the one whose name ends so, a file in a
folder of the zip given by its own name
```

### zip-list

```code
(zip-list data) -> :nil | ((name method packed full at crc) ...)

what is in a zip, its directory. A folder is a name that ends in /.
:nil if it is not a zip
```

### zip-read

```code
(zip-read data entry out) -> :nil | :t

what one thing of a zip is, to a stream. :nil if it was packed some
other way, or is not all there
```

### zip-write

```code
(zip-write out files [stamp]) -> :nil | count

a zip of files, ((name data) ...), to a stream: each packed by DEFLATE,
or stored as it is when that is no smaller, a name that ends in / a
folder, then the directory and the record that ends it. stamp is the
time each is said to be of, (date), now if not given. :nil if there
are more than 65535 or it would be past 4GB, which want ZIP64
```

