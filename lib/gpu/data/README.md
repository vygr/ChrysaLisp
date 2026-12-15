# The GPU library's data

Pictures the shaders of more than one app draw with.

## The map of the moon

`moon.cpm` is a map of the whole Moon, east to the right and north at the
top, twice as wide as it is high, 512 by 256, kept as a `.cpm` of 16 bits a
pixel, packed. It is a work of the United States government, and in the
public domain: NASA, GSFC and Arizona State University, the Lunar
Reconnaissance Orbiter Camera wide angle mosaic of June 2013, a grey map,
the 1024 sample of the USGS Astrogeology Science Center,
`moon_lro_lroc-wac_mosaic_global_1024.jpg`.

That sample has columns at its edges that are not of the map, its first and
its last two, so a globe had a seam where they meet. They were made again,
row by row, a blend across the seam from the good column on one side to that
on the other. It was then made half the size, each pixel the mean of four.

To make one: resample the source to the size wanted, save it as a TGA that
is not packed, 24 bits a pixel, and `tocpm -f 16 -l file.tga`.

## The sky of deep space

The Pillars of Creation, in the Eagle Nebula, M16, as the Hubble Space
Telescope saw them in visible light in 2014, are on the sky of deep space,
Space's and Trench's, `space_sky.cpm`. Their picture is not kept: a bake
wants it as `space_pillars.cpm`, the whole of
the picture made 1024 by 1024, a `.cpm` of 24 bits a pixel, packed, made
from Hubble's as below, and it goes again after.

Credit: NASA, ESA/Hubble and the Hubble Heritage Team. It is ESA/Hubble's
image heic1501a, the large copy, 6780 by 7071, released under the Creative
Commons Attribution 4.0 International license: it may be reproduced provided
it is clearly and visibly credited, so the demo shows the credit in its
window too.

Each of the other files is made by a bake of its own, so remaking one
leaves the others as they are, each run as
`lisp -r (import "lib/gpu/bake_space_nebula.lisp")` and the like:

*	`space_nebula.cpm`, `bake_space_nebula.lisp`: a map of all of the sky
	round the eye,
	made from the Pillars, their own nebula carried out past their edges into
	the dark, the galaxy's band round all of it and a nebula of their colours
	on the far side, 32 bits a pixel. The sky shader lays the picture on the
	sky in one direction over it, so the picture has no frame. Made again
	after a change to the picture or to where it is, `space_sky.inc`.

*	`space_sky.cpm`, `bake_space_sky.lisp`: the one map of all of the sky
	the apps read,
	4096 by 2048, the nebula, the Pillars and the stars, all of it, the
	Pillars laid on it from their picture, their edge uneven. The stars are
	drawn by the bake, `space_stars.inc`, of the size they are seen at, black but
	for them, the bright ones with Hubble's spikes on the Pillars'
	diagonals, and kept only in it: at random, so a bake is new stars. Each
	pixel is kept as the root of half of what it is, so a star on the
	galaxy's band, brighter than white, is not cut off, and the dark has
	more steps. Made again after the nebula's bake. The app reads the
	nebula too, small, for the light of the sky on the rocks.

To make `space_pillars.cpm` for a bake, from Hubble's heic1501a.jpg downloaded,
with the tree's own loader and resize, the picture being some 190 MB of
pixels:

	(import "gui/lisp.inc")
	(import "lib/image/cpm.inc")
	(defq big (canvas-load "heic1501a.jpg" +load_flag_noswap)
		square (Canvas 1024 1024))
	(. square :resize big)
	(CPM-save square (file-stream "space_pillars.cpm" +file_open_write) 24 :nil :t)
