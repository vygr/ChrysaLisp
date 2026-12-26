# Meshes

`lib/mesh/` is a kit for building meshes of triangles that are right by
construction: solids that are closed and wound the way their normals say,
built along a line, and land, one height a place, made a mesh a chunk at a
time. With it, measures of a mesh, so a fault a tool makes is counted, not
found by eye.

A vertex is a doubles: its place, 1, its normal, then what else the app
draws it with, as `lib/gpu/` draws triangles, three vertices a triangle.

```vdu
(import "lib/mesh/sweep.inc")
(import "lib/mesh/land.inc")
(import "lib/mesh/check.inc")
(defq spine (path-make xs zs hs txs tzs banks step half) kit (solid-make))
(sweep-along kit spine i0 i1 section attrs)
(bind '(lo hi) (solid-box kit))
(defq verts (solid-verts kit))
(bind '(open doubled) (mesh-edges verts 10))
```

| | Library | What it does |
|---|---|---|
| a path | `lib/mesh/path.inc` | the frames along a line, for what is built on it |
| a solid | `lib/mesh/solid.inc` | triangles wound by their normals, and a box |
| a sweep | `lib/mesh/sweep.inc` | a section run along a path, its ends capped |
| land | `lib/mesh/land.inc` | one height a place: bounds, slopes, a mesh |
| reduce | `lib/mesh/reduce.inc` | a height field made of fewer triangles |
| morph | `lib/mesh/morph.inc` | levels of detail that become one another |
| a field | `lib/mesh/field.inc` | the surface of a field written as a shader |
| checks | `lib/mesh/check.inc` | measures of what no tool may make |

Drive builds its whole world with these, `docs/apps/drive.md`, "How the
world is built, in order"; why the land is made as it is, and how faults
are scanned for and fixes judged, is `docs/ai_digest/land_and_structure.md`.

## Paths

A path is a line of samples, and at each where it is and its ways: across,
under, along, an up its faces are lit by, a bank and how far along it is.

*	`(path-make xs zs hs txs tzs banks step half) -> spine`, the path of a
	road: a closed curve with heights and banks, `docs/lisp/curve.md`,
	across level to the left, under straight down.

*	`(path-frames origins acrosses unders ways ups banks half alongs
	[loop]) -> spine`, any other line, its frames as given: the arch of a
	tunnel's mouth, across out of its face and under into the bore.

*	`(path-at spine i d drop) -> (p up)`, a place d across and drop under
	sample i, on its bank as far as half across and level past it;
	`(path-level spine i d rise)` level, `(path-lift spine i d)` the bank's
	lift there, `(path-way spine i)`, `(path-out spine i side)`,
	`(path-along spine i t)` between two samples, `(path-index spine i)`,
	`(path-n spine)`.

## Solids

A solid is built a face at a time, each turned by the normal given, so no
face is ever turned in by hand.

*	`(solid-make [bare]) -> solid`. A vertex is its place, 1, its normal and
	its attrs, or bare, with no 1, for a shader that has no use for it. Each
	goes in by one native, `(mesh-put)`, so all that is made of these is as
	quick as that is.

*	`(solid-face s a b c d n0 n1 attrs_a attrs_b attrs_c attrs_d [out])`,
	four places, or three with the fourth the third, an outward normal at
	its first two and its last two: two triangles going round the way the
	normal says, or as out says.

*	`(solid-prism s corners lo hi attrs)`, an upright prism of a polygon, a
	column.

*	`(solid-loft s rings attrs [edge])`, a skin over rings of as many places
	each, its ends filled, flat faced.

*	`(solid-skin s rings attrs_of front back)`, a loft that is smooth, for what
	is all curves, a car's body: `(attrs_of normal place)` is what each face
	of four is drawn with, front and back its two flat ends.

*	`(solid-oval many put along wide low high top bottom [side]) -> ring`, a
	cross section for either, as square above and below as the powers top and
	bottom, 2 an ellipse. The rings between a few of them are
	`(curve-through keys sub)` of `lib/math/curve.inc`.

*	`(solid-hull s put rings attrs [edge])`, a loft of rings of eight, each
	`(along low_wide high_wide low high cut [side])`, its corners cut: a hull,
	a limb, a box with its edges off. `(put x h along)` gives the place of a
	corner, so it lies which way it says. `edge` is what its bevels are drawn
	with, for paint that is worn there. Armour's machines and Robots' droid
	are of it.

*	`(solid-turned s sides axis at profile attrs [soft])`, what is turned on a
	lathe about an axis, 0 x, 1 y or 2 z, through a place: a drum, a bearing,
	a piston, a lens. The profile is `(radius along [attrs])` a ring, along
	going up, a radius of 0 at both ends for it to be closed; `soft` has its
	rings smooth too.

*	`(solid-verts s) -> doubles`, its triangles; `(solid-box s) -> (lo
	hi)`, its box.

## Sweeps

*	`(sweep-along s spine i0 i1 section attrs [open t0 t1])`, a section run
	along the path from sample i0 to i1 into the solid s. `(section i) ->
	((d drop kind [from to]) ...)`, a closed polygon across the path, d to
	the left of its middle and drop under it, counter clockwise looking back
	along, the same number of points at every sample, so it may change along
	the way: a barrier rising at its ends, a girder less deep at a bridge's
	ends. `(attrs along d kind) -> doubles`, what else a vertex is drawn
	with. Both run in the scope of what called `(sweep-along)`, so any name
	of its own is theirs to use. Each edge of the section is a face from sample to sample, its
	normal its own, so corners are sharp. Each end is capped, (sweep-cap),
	cut by its ears, (sweep-ears), so any simple polygon caps; open says
	which ends are left open, a ring has neither. t0 and t1 start and end
	it between samples.

A solid is of the samples it is swept along, so what is built along a
line in pieces is built once, by the piece that holds its samples.

## Tracks

`lib/mesh/track.inc` is the way of a track round its wheels, a tank's, a tracked
robot's, a conveyor's, and where its links are along it.

```vdu
(defq way (track-path (list (list z y) ...) out))
(each (lambda ((z y az ay)) ...) (track-links way 26 gone))
```

* It is in one plane, `z` along and `y` up, all doubles. The wheels may be in any
  order and may move: a way is made again as they do. `out` is how far the middle
  of the track is from theirs. A wheel that is inside of the others is not touched.

* The way goes over the top toward more `z` and back along the bottom. So of a
  machine that goes toward more `z`, `gone` is how far its wheels have rolled, and
  the links on the ground lie still. Each side of it has its own.

* A link is where its middle is and the way it goes, `az` along and `ay` up. Out
  from the wheels is `(neg ay)` along and `az` up.

* `(track-at way s)` is the one place `s` along it.

Armour's tanks have their links made into a mesh at some phases, and Robots'
tracker has each link an instance, as its wheels ride up and down.

## Land

Land is one height for each place of a grid, fitted to bounds, made a mesh
a chunk at a time. The caller decides what the bounds are; the library
gives them slopes, fits the heights to them and makes the mesh.

*	`(land-slabs x0 z0 cell v xs zs txs tzs ks step spread inside reach_at
	start visit)`, each sample of a closed line whose slab, `(reach_at i)`
	across, reaches a grid of v by v places from x0 z0, cell apart:
	`(start i) -> ctx`, then `(visit ctx i q a d ad dx dz)` for each place q
	in its slab, a along the line from the sample and d across it, to the
	left more than 0. A slab is fanned by how sharp the line bends, so the
	slabs of a tight bend meet on its outside and none crosses the bend's
	middle on its inside. The caller sets a place's bounds in visit.

*	`(land-spread vals w cell slope up)`, a grid's seeds spread, in place:
	each place the lowest of every seed's value plus slope a metre the way
	from it, or with up the highest less it, so nowhere is it steeper than
	slope, and the bounds of two lines meet with no step. A cutting's
	ceiling and a bank's floor. Its passes are native,
	`(land-spread-grid)`, `lib/mesh/lisp.vp`, corners and all.

*	`(land-fit hs los his hlo hhi floors soft share)`, native, each height
	held up to its soft floor, los, and down to its soft ceiling, his, the
	ceiling winning, a cutting's top eased over a shoulder, lower by the
	square of how far it is into it over four shoulders, then between its
	hard bounds, hlo and hhi.
	`+land_no_lo` and `+land_no_hi` are no bound.

*	`(land-crop a w m v)`, the v by v grid of a w by w grid made m places
	bigger each way: a grid made bigger so a line just past it shapes it as
	it shapes its neighbour, then cut back.

*	`(land-normals hs v cell)`, each inner place's height and the normal of
	the slope across it.

*	`(land-mesh fine rim coarse x0 z0 cell cells extras floors faces
	face_near side_reach eps skirt flat) -> (verts lo hi)`, the mesh of a
	chunk of cells by cells: two triangles a cell; each vertex too the
	height and normal of the level up, coarse, so the two morph one into
	the other; a skirt hung from each edge, not below floors, so chunks of
	other levels meet with no crack; the cells a face crosses, faces each
	`(x z wx wz near edges)`, cut along it eps behind it, the step closed by
	a wall of the land facing its lower side but open within side_reach of
	the face's middle, a mouth; the cells not cut made of fewer triangles,
	within flat, (mesh-reduce), the border and where extras change kept.
	rim is the grid fine is of, a place more all round, so a cut's points
	on a chunk's border are the same in both chunks.

*	`(land-edge edges across) -> :nil | height`, what stands along a face
	across from its middle, edges each side `((across height) ...)`, the
	land behind the cut meeting its top.

Every height of a land's mesh is of the one grid: where a cut crosses a
cell's side, each side's point has that side's height along the cut,
between that side's places next to the cut, so its edge is no staircase,
or behind it the top of what stands there. A place of the grid within
`+land_weld`, a centimetre, of the cut is on it, its two points there, so
no point of the cut is a hair from a place; a step of less than that is
the one point. Past all that stands along the face, and where the cut
ends, there is no step, the point on the side as the grid has it. A cut
along a cell's side has its one wall, of the cell it is the top or right
side of, and no triangle with a corner twice is made. No tool makes a
vertex a hair from another.

## Reduce

*	`(mesh-reduce verts tris locked tol plan held) -> tris`, a height field
	made of fewer triangles: tris each `(a b c)` of verts, going round the
	one way seen over the plane; plan the two of a vertex's doubles that
	are its place, `(0 2)` for land; held those that must stay within tol,
	its height and any other. A vertex not locked is taken out where the
	hole it leaves, cut by its ears, is within tol of every place taken out
	under it, as first made, so no taking out adds to another's error. A
	surface's border is locked, so its neighbour meets it. Its fit and its
	ears are native, `(reduce-fits)` and `(reduce-ears)`.

## Checks

`lib/mesh/check.inc`, each a measure of what a mesh must not have. Places
are the same within `+mesh_near`, a tenth of a millimetre. A wall is a
triangle `+mesh_wall` steep or more, an upright, not a slope.

*	`(mesh-edges verts stride) -> (open doubled)`, edges with no triangle
	the other way, and with more than one the same way: a closed solid has
	none of either.

*	`(mesh-open-inside verts stride x0 z0 x1 z1 [hole]) -> num`, a
	surface's open edges with an end inside its border, a hole in a chunk
	of land; hole names one it is meant to have.

*	`(mesh-misturned verts stride) -> num`, triangles going round against
	the normal of their first corner, seen only from behind when culled.

*	`(mesh-slope verts t stride)`, a triangle's rise over its run;
	`(mesh-steep verts stride slope) -> (t ...)`, those steeper than slope
	but not walls, a spike or horn of land.

*	`(mesh-folds verts stride turn) -> ((t u) ...)`, two triangles meeting
	over a crest sharper than turn, the cos, a saw's tooth against the sky.

*	`(mesh-hairs verts stride near) -> (pairs slivers)`, vertices within
	near that are not the same place, and triangles of less than near
	squared in area.

*	`(mesh-overshoot verts stride x0 z0 cell tol) -> ((p by) ...)`, a point
	of a surface made of a grid, not on a place of it, above the highest
	corner of its cell or below the lowest by more than tol: a horn or a
	pit, where it should be of the land between them.

*	`(mesh-turn verts t stride)`, a triangle's way out by twice its area,
	`(mesh-flat? verts t stride)`, `(mesh-place verts i stride)`.

`tests/lib/mesh/sweep.lisp` tests the kit on things made by hand: paths
round a circle, level and on a banked hill, a box and a road with a kerb
swept closed and wound right, started and ended between samples, a grid
reduced with its border kept and a bump kept; and each measure on meshes
made to have just the fault it counts, and none.

### A scan

The measures are for a scanner: make a great many meshes, measure each,
and write a line a fault, its kind, where, and how bad. A fix is judged by
the counts across them all, kept only if they drop and it is general.
Drive's land scanner, over thousands of circuits, is
`docs/apps/drive.md`, "How its meshes are checked".

## The surface of a field

A shape that is grown, not built, a rock, a stone, a crown of leaves, is a
field: a near distance to its surface at every place, less than 0 inside.
`lib/mesh/field.inc` takes a field written in the shader language,
`docs/ai_digest/shader_language.md`, a file with

```vdu
(defun field :float (:vec3 p) ...)
```

and what inputs and buffers it reads of its own, the numbers of a shape.
It makes it a kernel and runs it over a whole grid of places in one call
of native code, then marches the cubes the surface goes through, in VP,
`(field-march-cubes)` of `lib/mesh/lisp.vp`.

```vdu
(import "lib/mesh/field.inc")
(defq field (field-load "apps/demos/water/sandstone.shader"))
(field-corners field size vals bufs) -> floats
```

*	`(field-load file) -> field`, the kernel of a field, its native code
	assembled the first time a CPU meets it and kept.

*	`(field-corners field size [vals bufs flat]) -> floats`, the mesh of a
	shape in the cube -1 to 1 at `size` samples each way: its corners, x y
	z 1 and the normal, three a triangle, as the shaders want them. `vals`
	are the field's inputs, `((name val) ...)`, `bufs` its buffers, a floats
	each, in the order it has them. A normal is the slope of the field at
	the corner, of the grid, so the mesh is lit smooth with nothing welded;
	`flat`, each triangle's own.

*	`(field-grid field x y z stride step side [vals bufs]) -> floats` and
	`(field-march grid side x y z stride step [flat]) -> floats`, the two
	halves, for a world made a chunk at a time: the field's values at
	`side` places each way, the first at `x y z`, whole numbers, each
	`stride` on, a place those times `step`; and the surface through them,
	the cubes of the grid but for the one all round, kept for the slopes.

*	`(mesh-islands corners [stride]) -> (floats ...)`, the islands of a
	mesh, each the triangles that share corners with each other and with
	no other, a corner the one place by its bits, as the march gives two
	triangles the same; `stride` the floats of a corner, 7 if not said.
	The corners as they were, a list of the one, if they are all the one
	island. `(mesh-mainland corners [stride]) -> floats` sorts them by size
	and keeps the biggest, every other dropped, whatever its size.

A field marches every place it goes under 0, so a part of it apart from
the rest is a piece of the mesh floating apart. The rock's field,
`lib/mesh/rock.shader`, and Water's sandstone are written so it cannot
be: each is how far the shape goes along each way out from its middle,
its cuts, bites, beds, ledges and wear all taking from that, so every
way out leaves it the once and it is the one closed piece. They stay
inside the cube they are made in, so the coarsest grid never cuts them
open. `(mesh-mainland)` takes off only a speck the grid makes of a part
finer than it.

It is the same on the same machine, every node and every run, so what two
chunks share lines up:

*	The kernel is run on the CPU, by the VP back end, the same native code
	on every node, never on the GPU, whose last bits are its own.

*	A field is a function of the place and the shape's numbers alone.

*	A place is so many whole steps from 0, the one product each way, never
	an origin and a sum: a place two grids share is the one sum in both,
	and they have the same numbers there to the bit.

*	What is random of a shape, its picks, is made by Lisp of a seed,
	`(iso-picks)`, and given to the field as its inputs and buffers; the
	noise of a place is `lib/gpu/shaders/noise.shader`'s, whole numbers
	permuted, exact everywhere.

A buffer carries a list, a rock's cuts, a stone's beds; a shader's loop
has a fixed end, so the field loops to the most it takes and an input says
how many there are.

A stone of Water 44 samples across, some 26,000 corners, is made in
52 ms, where a field in Lisp asked a place at a time, `(Mesh-iso)` of an
`(Iso-field)`, took 342: its 97,000 places 51 ms where they were 229 to
290, and the march 0.6 where the cube loop and the weld were 100. Its
basalt columns, 88 across, with their coarser level and their morph,
125 ms where they were 2400; a rock of Space 64 across 122 where 1420.

## Levels of detail that morph

A thing far off is drawn of fewer triangles than near, a level of detail
each, and where one level takes the place of the next a jump shows, unless
the finer is the coarser's shape by then. `lib/mesh/morph.inc` gives each
corner of a finer mesh the nearest place to it of the surface of a coarser
mesh of the same thing, and the normal there, for the vertex shader to
mix toward as it goes further off.

```vdu
(mesh-morph fine coarse [stride normal_at]) -> floats
```

A mesh is its corners as the shaders want them, `(mesh-corners-smooth)`,
seven floats each, x y z w and the normal, three a triangle; out comes
each corner of fine followed by its place and normal on coarse, thirteen
floats. coarse `:nil` is the coarsest, each corner its own place again.
Corners of an app's own layout are morphed so too, `stride` floats each,
the place the first three and the normal the three at `normal_at`, six
more after each: Drive's car, x y z, its normal and its part, is 7 and 3.
The coarser's triangles are put in a grid of cells by their middles,
`(mesh-grid)`, and `(mesh-nearest)`, native, looks for each corner in rings
of cells round its own till no triangle further off could be nearer: a
rock of 50,000 corners onto one of 4,000 triangles in some 75 ms on the
M4. A mesh of another layout, Drive's cars, calls `(mesh-grid)` and
`(mesh-nearest)` itself, the place written into its own vertices at the
stride and offset it says.

The vertex shader takes the two as attributes and a distance band as an
input, and mixes:

```vdu
(defattr :vec3 coarse coarse_normal)
(definput :vec2 morph)
(defq blend (clamp (/ (- far (:x morph)) (- (:y morph) (:x morph))) 0.0 1.0)
	p (mix (:xyz position) coarse blend) n (mix normal coarse_normal blend))
```

with `morph` from 0.6 to 0.95 of the way to where the next level takes
over, so the finer is wholly the coarser's shape a little before it goes.
Levels of a thing that is centred, a baked rock, are all moved by the one
middle. Drive's trees and cars, Space's rocks, Water's stones and weed.
`tests/lib/mesh/morph.lisp`.
