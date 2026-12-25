# Credits

## The game

Low Water is an original game by Anthony Green, written in Common Lisp,
<https://github.com/atgreen/low-water>. Copyright 2026 Anthony Green
<green@moxielogic.com>, licensed under the GNU General Public License,
version 3 or later, `LICENSE` of this folder. It was built with Claude Code.

This is a port of its version 1.2.2, commit
`d20268a107d0cc184e0ab6665d10a6e841e2e532`, to ChrysaLisp, made with Claude
Code in December 2026. All that is in this folder, and its tests,
`tests/apps/games/low_water/`, is his work or made from it, and is under his
licence, version 3 or later, not that of the rest of the tree, version 2 with
the Classpath exception. Each file says so at its head; what can not, the
recordings of `sounds/` and `score/`, is said here.

## The score, `score/`

The music, `mission_*`, `tidal_*`, `storm_*`, `core_*`, `title`, `victory`,
`defeat` and `credits`: original compositions by Anthony Green, made with his
Gloopy, <https://github.com/atgreen/gloopy>, GPL-3.0-or-later. Its projects,
what it is edited in, are in `music/` of his repository. The instruments heard
in it are the Versilian Community Sample Library, VSCO 2 CE,
<https://github.com/sgossner/VSCO-2-CE>, CC0 1.0, public domain; no credit is
asked for, and it is given.

Each is his WAV, 48 kHz stereo, `assets/music/`, 86 MB of them, as an MP3:

	ffmpeg -i in.wav -c:a libmp3lame -b:a 96k -joint_stereo 1 -map_metadata -1 -id3v2_version 0 -write_xing 0 out.mp3

What is heard under it, `bed_*`, the place, and `under`, with the head under
water, is from `sounds/render.cl`, below, the same but `-b:a 80k`.

## The sounds, `sounds/`

No recordings: every one is made by the synthesiser of his `src/audio.lisp`,
GPL-3.0-or-later. His game makes them as it starts; these are what it made,
written to files by `sounds/render.cl`, and then each:

	ffmpeg -i in.wav -ac 1 -ar 22050 -c:a pcm_s16le out.wav
