# Wreck

```image
docs/reference/classes/Wreck.cwb
```

```code
(Wreck render ids [vertex shape within]) -> wreck

the buildings made live, none yet, their parts drawn by the render, if
any: their leaves as the library's, of each shape's mesh, (shape key),
their instances' meshes with the vertex shader, vertex; their meshes
numbered from ids, the first +wreck_batch of them the app's own,
never one a wreck before had. In a world of its own, or within one of the
app's, a Physics, that has more in it, how what it is of meets, (. physics
:boxes), the app's to say
```

### :aim

```code
(. wreck :aim from way far [past without]) -> :nil | (along whole)

how far along a way the first of the buildings is, a building whole,
(b n id), or :nil for the parts of those broken, their ground or
what else is fixed: what stands met by its leaves as they are drawn,
what has fallen by its box; past the small
pieces, flying or at rest, if asked, a missile's, (wreck-aim-parts);
through what is of the types of without, a mask, if given. Each
asked no further than the nearest yet
```

### :aim_small

```code
(. wreck :aim_small) -> double

how long a piece fallen may be and a missile fly past it,
(wreck-aim-parts), +aim_small, Armour's leaves but not its sections
```

### :anchors

```code
(. wreck :anchors mass) -> :nil | (p ...)

the cells of a mass held from outside it, walls then bays numbered
as (wreck-cell-holder) has them, so held by the joined rule, as in
space, (wreck-joined-cells), each part held only by being joined
to them; :nil if it is rigged, standing on what is under it, the
first storey on its foot: :nil, as built
```

### :apart?

```code
(. wreck :apart? rec) -> :t | :nil

does a section come loose as its leaves, not as one thing: one of
leaves with nothing between them, a slope metres over its ceiling,
is no solid, and would turn and lie as if there were: never, as
built
```

### :batches

```code
(. wreck :batches) -> wreck

this frame's instances, by their meshes: each mass's standing, by
its leaves' shapes, and the rubble's, each a mesh of
the render's made again only as it changes, so the GPU is given it
the once; and what moves, shakes and flies, carried by the draw.
Each (mesh inst leaf box drop when whole), box what it is all in, (lo
hi), or :nil for what moves, its box not known, when, :near what is
too small to see in a wide map of the light, :wide what is drawn in
that alone, else in all, and whole :t if of masses that stand and
have lost nothing. A mass whose square of the ground is all so
far off its leaves are brought to nothing, (:morph), is drawn as
the square is, (wreck-cell), as every one is in the wide map
```

### :beside

```code
(. wreck :beside other) -> wreck

what comes loose of it is another's from now on, that takes it,
(:take_loose), so there is room for no more than are loose of both,
and what has to go to make some goes of that
```

### :blast

```code
(. wreck :blast at [far]) -> broke

a blast at a place, reaching +blast_reach or as far as asked, all of
it at once, (wreck-blast-ring). How many it broke
```

### :blast_own

```code
(. wreck :blast_own at reach) -> wreck

what a blast at a place, reaching so far, does to what is the
app's own, after it has done the rest, (wreck-blast-ring)
```

### :blown

```code
(. wreck :blown rec kick) -> doubles

what a blast's throw, kick, (wreck-kick), is to a thing, as heavy
as the app says it is
```

### :break

```code
(. wreck :break thing) -> :t | :nil

a thing a rung down, by no blast, (wreck-break)
```

### :break_own

```code
(. wreck :break_own thing rec blast) -> wreck

a thing of a rung of the app's own, from +rung_size, broken, as a
blast at blast, if one, does it, (wreck-break)
```

### :clear_far

```code
(. wreck :clear_far near far over) -> count

the sections and leaves moving that are too far off to matter let
go of, as the app sees them, (:looked): one in its view further than
far times its size, a puff of dust, (wreck-puff), one out of it
than near times, nothing left; +clear_look of them looked at a
call, the next the next, and +clear_most let go of at most. And
over of them more, whatever their distance, those out of view
first, then those in it, of each the furthest first. A whole only out
of view and that far off, as if no bigger than +clear_whole, all of
a mass as big as +clear_mass or bigger that, as it is looked for
where it went. What
is spared, (:spare), goes as the rest does out of view; in it, never
for how far off it is, and the last of all. How many went. As it looks it
counts what moves, as of the last time it had been through it all:
:levels, how many of each rung, an app's own the last, (wreck-levels),
and :could_be, how many bodies they may yet come to, a whole as many
as the parts it is of, (wreck-parts-in)
```

### :crashed

```code
(. wreck :crashed) -> :nil | (count at)

the things that met what they fell on or into, a jolt over
+crash_jolt, since this was last asked, (:step), how many and the
middle of where they met it
```

### :crush

```code
(. wreck :crush d at fast few room) -> :nil | parts

what still stands of mass d falling in to a place, a few things of
it a step, till none is left, :nil: each torn loose and off toward
it so fast, while no more than room of the wreck are moving, the
rest gone, no dust, how many parts of it
```

### :draw_in

```code
(. wreck :draw_in at size far k dt [keep torn]) -> num

what is loose within far of a place drawn to it for dt seconds, k
metres a second squared at most, as hard as that half as far off as
far or nearer, less further out, and round it as it comes, what it
goes wide of it slowed, so it spirals in: what it reaches into, size about it, gone, with no dust,
however big, but one with what is kept in it broken; what is held from it by what
stands, still for +draw_held, crushed where it is, broken or a puff
of dust, +draw_crush a step; and leaves of the shapes of keep left.
With torn a section that comes that near is broken into its leaves,
and a whole twice as far off into its sections, +draw_crush a step.
How many parts went; and :drawn, how many are left within half of
far, a whole as many as it is of, but none of those of keep
```

### :draws

```code
(. wreck :draws vals pvals pics files own_files [seen wide from whole_pvals]) -> draws

this frame's batches as draws of the render, (:batches), each its
mesh and its instances, a mesh's number or carried, the leaves with
the shaders of files, the app's own batches of own_files; only those whose box
(seen lo hi) says is seen, if it is given, and those of no box; the
leaves in a box each their morph, (:morph); for a wide map of
the light if wide, what is far off as all of it is; and of what it
has taken from other wrecks, (:take_loose), only that from one, if
said, else none of it; the masses that have lost nothing with
whole_pvals in place of pvals, if given
```

### :dusted

```code
(. wreck :dusted) -> ((at size vel leafy box glass) ...)

the parts gone since this was last asked, for the app to show in
its particles, (wreck-puff): where each was, how big, how fast it
went, if leaves, a whole's box, (dims turn), else :nil, and if a
window's pane burst
```

### :far?

```code
(. wreck :far? thing rec) -> :t | :nil

a leaf or a section come to rest let go of, (:let_go), never asleep
among the rubble: never, as built
```

### :fixed_key

```code
(. wreck :fixed_key o) -> :nil | num

what a fixed body that holds rubble is kept as, (wreck-link): a
building whole by its block and place, (wreck-whole-key), so the
same when it comes near again; :nil the ground or a plinth, which
never go
```

### :floor

```code
(. wreck :floor floor lost) -> wreck

has it a floor, :t as built: :nil, in space, nothing it falls on or
is laid flat on, nor any air to slow it, or :things, only what is fixed
in its world, that has no one height, so what falls together falls each
for itself, not as a clump, and is laid as rubble is,
said before a building is made live; and how far under its ground,
what (:foot) says, a thing goes before it is lost, +lost as built,
or with no gravity either, any way from where it stood
```

### :give

```code
(. wreck :give ds other) -> other

its masses of those numbers made another wreck's, as they stand,
all that is gone of them gone, their meshes and all, drawn and met
there just as they were here: a part of it that goes its own way,
the app moving all of that wreck as one. The other is new, given
none before, or was given of this one; each mass has the number it
had, and there is none of it here from then on. What is loose
stays
```

### :gravity

```code
(. wreck :gravity gravity [pull]) -> wreck

its gravity, a vector, +gravity, down, as built; none in space, or
a pull of its own, (pull place velocity) -> acceleration, the
wreck's gravity and more, each step for each thing that moves, as a
turning frame or a black hole has. Each thing moving given it now
```

### :height

```code
(. wreck :height x z) -> y

how high the ground is at a place
```

### :leaf_verts

```code
(. wreck :leaf_verts key) -> :nil | doubles

the corners of a shape at unit size, 3 numbers each, if it does not
fill its box, a slope's panel, so what is of it has a box baked of
them, (wreck-fit): none, each a box
```

### :leafy?

```code
(. wreck :leafy? kind) -> :t | :nil

is a piece of this kind leaves, green dust when blasted, nothing a
fire burns on
```

### :let_go

```code
(. wreck :let_go thing rec) -> wreck

a thing let go of, as the app says, (:far?) (:look_at?): gone
```

### :live?

```code
(. wreck :live? id) -> :t | :nil
```

### :look

```code
(. wreck :look) -> (x z far section)

where the app looks from, x z, how far off a thing moving is asked
about, (:look_at?), a section as far as section times a leaf,
every +far_every steps, (wreck-move): never, as built
```

### :look_at?

```code
(. wreck :look_at? thing rec p air) -> :t | :nil

a thing moving at p, far from where the app looks, (:look), let go
of, (:let_go): air how much more of falling it gains a step than it
has landed: never, as built
```

### :looked

```code
(. wreck :looked look) -> wreck

how the app sees what is loose of it, for one adrift with no ground
to look across: (look p size) -> (far seen), how far a place is from
its eye, and is a thing so big there in its view, or was of late
```

### :loose

```code
(. wreck :loose d at turn id) -> thing

one more of mass d, (:mass), whole, of no building, asleep at a place,
held, and turned so, its building's number id: as it is broken,
(:break), its sections come loose, that break in their turn
```

### :made

```code
(. wreck :made ms) -> wreck

a building made live, ms its masses, (:make-tree), before they are,
for the app to make what it stands on and round it, and say how
high its ground is, :ground
```

### :make-tree

```code
(. wreck :make-tree ms tree) -> wreck

a building broken into its sub-objects, of its tree of parts,
(wreck-tree): each mass whole, a thing asleep where it stands, in
all its cells, which a blast opens into storeys and they into
sections, (wreck-open). Of each mass its details: its sections, the
keys of its leaves' shapes, its perimeter and bays a storey, which
storeys to be drawn again, (wreck-show), of each key its instances
as they stand and as they are drawn, their mesh and whether to be
made again, the instances of leaves none of whose faces are seen,
which sections are shown, of each leaf its box, key whole and name,
the names, and where its instance is, (wreck-leaves), (wreck-tree)
```

### :mass

```code
(. wreck :mass tree) -> d

what the first mass of a tree is made of, (wreck-tree), known, none of
it standing, and none drawn by (:batches): a kind of thing there are
many of, (:loose), whose wholes the app draws
```

### :mesh_of

```code
(. wreck :mesh_of old got vertex) -> :nil | id | floats

a mesh of instances, got, with the vertex shader, its last, old, let
go: its number, of the wreck's, (:unmesh), or with no render the
instances, :nil if none
```

### :morph

```code
(. wreck :morph box) -> double

how far the leaves in a box, (lo hi), are brought to what they are
far off, 0 to 1, live.shader's (leaf-morphed): never, as built
```

### :parts

```code
(. wreck :parts d) -> num

how many parts mass d has as it is built
```

### :ready

```code
(. wreck :ready at far time) -> :t | :nil

a shot on its way to a place, its blast to reach +blast_reach or as
far as asked, :nil not: the wholes there opened as it will have
them, nothing seen of it, till time us are gone, so there is the
less to do as it lands; :t if there is more of it to do yet
```

### :rested

```code
(. wreck :rested thing rec small) -> wreck

a thing come to rest, asleep among the rubble, small if a leaf or a
section, for the app to know
```

### :scale

```code
(. wreck :scale unit density section piece) -> wreck

of a world whose metre is so many units: how heavy a unit each way of
a thing is, and how fast, in units, a land breaks a section and a
leaf. What is loose goes by it, how it is thrown, slows, lies and is
held. How a building stands, how far a blast reaches, and what falls as
one, a clump, do not: a floor in such a world is :things, (:floor),
which has none. (:shots) is said after it
```

### :seen?

```code
(. wreck :seen? p) -> :t | :nil

is a place in the app's view, for what goes first when more move
than +moving_most, (wreck-thin), and if one gone is to leave dust:
as (:looked) says, none if it has not been
```

### :shelter

```code
(. wreck :shelter ds) -> wreck

the masses of these numbers broken by no blast, (:blast) (:tear),
till said again: what a shield is round
```

### :shots

```code
(. wreck :shots reach) -> wreck

how far the blast of the app's shots reaches at most, +blast_reach
as built: one that reaches further is a missile's, and makes dust
of most of what it breaks, (wreck-pulverise?)
```

### :spare

```code
(. wreck :spare keys) -> wreck

the shapes of leaf, by their keys, no blast makes dust of, only
throws, nor are gone to make room: what an app has more to do
with, (:take)
```

### :stand_in

```code
(. wreck :stand_in world key frame type [whole moves of]) -> wreck

what stands of it stands in another world too, a wall there of a
type to what is loose in it, each of its parts by its box, where
the frame it is made in is there; and what comes to stand of it
from now on, and none of what no longer does. By a key, a number
as far from any other's as there may be things in it. A mass whole
only if whole, else as it is opened, (:stand_open); and moves is
whether it is moved there, (:stand_moved), and of the thing of that
world it is, (. world :fix) :of, knocked by what meets it, if any
```

### :stand_moved

```code
(. wreck :stand_moved frame moves) -> wreck

where its frame is in the world it stands in now, (:stand_in), and
is it still to move, before that world's next step
```

### :stand_open

```code
(. wreck :stand_open d) -> wreck

mass d a wall there too, though it is whole, (:stand_in)
```

### :stand_out

```code
(. wreck :stand_out) -> wreck

it stands in no other world any more, (:stand_in)
```

### :standing

```code
(. wreck :standing d) -> num

how many parts of mass d stand
```

### :steep

```code
(. wreck :steep) -> slope

the steepest it is anywhere, or more, its height is asked again
only as a thing has gone so far it may not be near what it was,
45 degrees if not given
```

### :step

```code
(. wreck :step dt now) -> wreck

what moves moved on: one landed hard a rung down, one at rest a
while asleep where it lies; the shaken still again
```

### :stepping

```code
(. wreck :stepping) -> wreck

what the app does each step, (:step), before what moves is moved
```

### :stood

```code
(. wreck :stood [ds]) -> num

how many parts of the masses of those numbers stand, all if none are
given, as they were last counted: each the first time it is asked
of, and one of them again a call, in turn
```

### :take

```code
(. wreck :take at reach keys) -> num

the leaves loose, of the shapes of keys, within reach of a place,
taken, gone with no dust: how many
```

### :take_loose

```code
(. wreck :take_loose other key from frame [vel round mid only]) -> wreck

all that is loose of another wreck, that is made in a frame, (at
turn), of this one's, taken from it, where it is and going as it
goes: so what comes loose of many is met, moved and counted as one.
If that frame goes, how fast, and turns, round, a way as long as
how fast, radians a second, about mid; or only those things of it.
The other is by its key, a
number no other has, and what is of it drawn apart by from,
(:draws)
```

### :tear

```code
(. wreck :tear at near mid far few) -> num

what stands round a place, past what a blast there has broken,
(:blast), torn off whole, the nearest first and the further off the
bigger: from near to mid patches of a storey, few of them at most, and
from mid to far a storey, one. How many came away
```

### :top

```code
(. wreck :top m) -> y

how high a mass whole is
```

### :unmesh

```code
(. wreck :unmesh) -> wreck

every mesh of it there is let go of by the render, its box's too: for
a wreck done with, as another takes its place
```

### :unwhole

```code
(. wreck :unwhole id [b n]) -> wreck

a building whole let go of, far off; or broken into its sub-objects,
its block and place in it b and n, what lay on its roof asked again
what holds it, (wreck-hand)
```

### :wave

```code
(. wreck :wave at far) -> wreck

a blast at a place, reaching so far, that goes out from it as one
does, the slower the further: its share of the ground it covers
each step, +wave_steps of them, the first now, so what a big one
does is no one frame's work. What it broke is told once it is done,
(:waved)
```

### :waved

```code
(. wreck :waved) -> ((at far broke) ...)

the blasts gone out as far as they reach, (:wave), since this was
last asked, and how many things each broke
```

### :whole

```code
(. wreck :whole id b n ms) -> wreck

a building whole, one object of the world: its masses' boxes fixed,
(:whole_boxes), which another meets and a shot hits,
(:aim), its block and place in it, (b n id)
```

### :whole_boxes

```code
(. wreck :whole_boxes m) -> ((mid half turn top) ...)

the boxes a mass whole is met by, each its middle, half its size,
its turn, :nil if square to the world, and how high its top is, what
lies on it is held at, :nil if it slopes: one, from a metre under
its foot to its top, (:top)
```

