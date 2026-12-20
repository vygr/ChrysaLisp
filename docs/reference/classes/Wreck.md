# Wreck

```image
docs/reference/classes/Wreck.cwb
```

```code
(Wreck render box_files ids [vertex shape]) -> wreck

the buildings made live, none yet, their parts drawn by the render, if
any: their leaves as the library's, of each shape's mesh, (shape key),
their instances' meshes with the vertex shader, vertex; a box, a shard
or a plinth, of box_files; their meshes numbered from ids, a box's
first, never one a wreck before had
```

### :aim

```code
(. wreck :aim from way far [past no_trees]) -> :nil | (along whole)

how far along a way the first of the buildings is, a building whole,
(b n id), or :nil for the parts of those broken, their ground or a
tree; past the small pieces, flying or at rest, if asked, a
missile's, (wreck-aim-past); through the trees and posts standing if
asked, a shot in flight that was not aimed at one, whose trunk and
crown are boxes round them
```

### :aim_small

```code
(. wreck :aim_small) -> double

how long a piece fallen may be and a missile fly past it,
(wreck-aim-past), +aim_small, Armour's leaves but not its sections
```

### :batches

```code
(. wreck :batches) -> wreck

this frame's instances, by their meshes: the plinths', each mass's
standing, by its leaves' shapes, and the rubble's, each a mesh of
the render's made again only as it changes, so the GPU is given it
the once; and what moves, shakes and flies, carried by the draw.
Each (mesh inst leaf box drop when), box what it is all in, (lo hi),
or :nil for what moves, its box not known, and when, :near what is
too small to see in a wide map of the light, :wide what is drawn in
that alone, else in all. A mass whose square of the ground is all so
far off its leaves are brought to nothing, (wreck-morph), is drawn as
the square is, (wreck-cell), as every one is in the wide map
```

### :blast

```code
(. wreck :blast at [far]) -> broke

a blast at a place, reaching +blast_reach or as far as asked, all of
it at once, (wreck-blast-ring). How many it broke
```

### :burning

```code
(. wreck :burning key) -> :nil | (at rests)

where what a fire is on is now, its key (:kindle)'s, and if it is
at rest, :nil if it is gone, or falling as one with what it lay on
```

### :crash

```code
(. wreck :crash at r) -> :nil | :t | (b n id)

what standing a ball at a place meets: a building whole, (b n id),
else :t for a part still held in its cells; what has fallen or come
to rest, rubble, :nil, passed through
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
(. wreck :crush at r) -> count

what is underfoot crushed: each part a ball at a place meets that
no longer stands in its building, rubble, broken a rung down where
it is, a piece to dust, (wreck-break); what stands left to (:crash).
How many
```

### :draws

```code
(. wreck :draws vals pvals pics files box_files [seen wide]) -> draws

this frame's batches as draws of the render, (:batches), each its
mesh and its instances, a mesh's number or carried, the leaves with
the shaders of files, the boxes of box_files; only those whose box
(seen lo hi) says is seen, if it is given, and those of no box; the
leaves in a box each their morph, (wreck-morph); for a wide map of
the light if wide, what is far off as all of it is
```

### :dusted

```code
(. wreck :dusted) -> ((at size vel leafy box) ...)

the parts blasted to dust since this was last asked, where each
was, how big, how fast it went, if leaves, green dust, and a
whole's box, (dims turn), else :nil
```

### :effects

```code
(. wreck :effects shards near most) -> wreck

how much of its effects: the most shards a pane bursts into, how
near the debris at rest out of the walker's view is let go of, a
share of the furthest, 1 as far, and how many at most at a time,
(:tidy); in view always as far, so none is seen to go
```

### :fell

```code
(. wreck :fell at r [way blast]) -> count

the trees a ball at a place meets felled, (wreck-fell), away along
way if given, else from the place; how many
```

### :felled

```code
(. wreck :felled) -> (id ...)

the trees felled since this was last asked, for the app to leave
their stumps
```

### :felled_kind

```code
(. wreck :felled_kind kind) -> kind

what a piece of what is planted is once it is down, a lamp's head
gone dark
```

### :foot

```code
(. wreck :foot x0 z0 x1 z1) -> y

how low a building over x0 z0 to x1 z1 reaches, so no side of it is
off the ground
```

### :height

```code
(. wreck :height x z) -> y

how high the ground is at a place
```

### :kindle

```code
(. wreck :kindle at r n) -> ((at key) ...)

what a fire may burn on near a place, rubble, moving or at rest,
not of leaves nor too small, at most n, spread through what there
is: each where it is and the key to ask by, (:burning)
```

### :land

```code
(. wreck :land x0 z0 x1 z1 [most]) -> :nil | :t

the ground from x0 z0 to x1 z1 made in the world where it is not
yet, of tiles, (wreck-tiles), none if not given; no more than most
pieces of it if said, :t if there may be more to make
```

### :leafy?

```code
(. wreck :leafy? kind) -> :t | :nil

is a piece of this kind leaves, green dust when blasted, nothing a
fire burns on
```

### :live?

```code
(. wreck :live? id) -> :t | :nil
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

### :plant

```code
(. wreck :plant id parts) -> wreck

a tree standing, fixed, its instances, its trunk first, each (key at
inst): its trunk's box and its crown's, which a shot
meets and a blast and the walker fell, (:fell)
```

### :pole?

```code
(. wreck :pole? kind) -> :t | :nil

is what is planted with a trunk of this kind a pole, not a tree
```

### :posts

```code
(. wreck :posts at r) -> ((x z) ...)

where the trunks of the trees and the posts of the street lamps
standing about a place are, no further off than r, what is over
them, crown or arm, gone under
```

### :ready

```code
(. wreck :ready at far time) -> :t | :nil

a shot on its way to a place, its blast to reach +blast_reach or as
far as asked, :nil not: the wholes there opened as it will have
them, nothing seen of it, till time us are gone, so there is the
less to do as it lands; :t if there is more of it to do yet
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
while asleep where it lies; the shaken still again, the shards
flown and gone
```

### :sweep

```code
(. wreck :sweep far) -> wreck

how far from the walker the debris at rest in its view is let go
of, as far as the app draws the buildings round in full, and out
of view half as far, nearer as (:effects) says
```

### :swept

```code
(. wreck :swept) -> ((x z size) ...)

the things at rest swept away since this was last asked, (:tidy),
where each lay and how big it was
```

### :tidy

```code
(. wreck :tidy x z way spread) -> count

the loose at rest let go of, so many at most, as if blasted to
nothing, and what lay on them woken: a leaf or a section further
than so far from the walker at x z, as (:effects) says, nearer if
it is out of its view across, way the doubles x z it faces, spread
its view's either side at a distance of 1, (wreck-far?); those that
have moved since they came to rest no longer looked at. Only so many looked at a call, the
next so many the next, round them all, so the time it takes does
not grow with them: one far as it comes to rest is let go of then,
(:step), so these are those the walker has left. How many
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
from a metre under their foot to their top, a shed's ridge,
(:top), which another meets and a shot hits,
(:aim), its block and place in it, (b n id)
```

