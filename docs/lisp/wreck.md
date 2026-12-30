# What Can Be Wrecked

`lib/wreck/` is scenery that can be shot down: a building, or anything made of
storeys of walls and floors, one thing while it is whole, opened into its
parts only where it is hit, and no more of it than the shots have reached.
It stands on a `Physics` world of its own, `docs/lisp/physics.md`, and adds
what that has nothing of: what holds what up, when a part falls, what it
breaks into and when it may rest. Armour's city is made of it,
`docs/apps/armour.md`, and a plain tower of nothing but boxes,
`tests/lib/wreck/wreck.lisp`, is the least an app has to give.

`wreck.inc` is the class, `tree.inc` makes an app's tree of parts flat, to
keep in a cache or send from a farm's child, `format.inc` is the numbers
they share, and `lisp.vp` the natives, their records in `consts.inc`.

## A Tree of Parts

An app makes its thing as a tree: the whole, of masses, each of storeys, each
of sections, the bays of its walls then the bay squares of its floors, each of
leaves, the pieces. A leaf is an instance of a shape, placed, turned and
sized, so a thousand bricks are one mesh.

```vdu
(name verts hidden lo hi parts link bys)
```

*	`lo` and `hi` are a node's box, `parts` what it is of, and a leaf's `link`
	is `(key inst)`, the key of its shape and its instance.

*	`bys` is of a section: of each leaf, which other leaf hides each of its
	six faces, -1 none. A face hidden is not drawn while the section stands.

*	`(wreck-inst at turn size kind id start u0 v0 ci cj) -> doubles`, an
	instance: where its corner is, its turn, its size, its kind and the number
	of the thing it is of. The rest is for the app's own shaders.

*	`(wreck-mask inst shown) -> doubles`, one hiding the faces not of the bits
	of `shown`. Each face of a shape has a bit of its own in its vertices'
	places, 1, 2, 4 and on, and the vertex shader draws one hidden nowhere: a
	shape whose faces share a bit is lost whole as one of them is hidden.

*	`(wreck-tree nodes cuts) -> (keys names masses snames)`, the masses made
	flat. Of each mass how it is cut, `(floors perim bays ni nj)`: its
	storeys, the bays of wall round each, and the bay squares of its floors,
	each `(middle dims at)`, `ni` by `nj` a storey, the roof last. All that can
	be worked out of it ahead is, as it is made on a child of a farm, and not
	in the frame it is hit in. The app pushes on the end of each mass what it
	is seen as far off, a floats of an instance a section, or an empty one,
	and after that, if it has it, its look while nothing of it is lost,
	`((key insts) ...)`: fewer instances of the same shapes, drawn till
	something of it goes, and its leaves from then on.

*	`(wreck-tree-moved flat by id [step]) -> flat`, a mass's flat tree so far
	over and its instances numbered so much higher, what is the same in both
	shared: many alike are one made and the rest moved. Moved after what is
	seen far off and the look while whole are pushed on it, they move with it.
	An app that keeps other things in an instance gives a `step`, a `floats` an
	instance long, added to each in place of that.

*	`(wreck-join insts axes) -> insts`, boxes end to end along one of `axes`,
	0 x, 1 y, 2 z, their own, and alike in all else, made one: for such a
	look, where the app's shaders lay a thing's paint by where it stood and
	not by which leaf it is. The leaves none of which is seen are the app's to
	leave out.

## The App's Own

An app makes a class over `Wreck`, `(Wreck render ids [vertex shape])`, and gives the methods its scenery needs. `:kind_plain` is the kind
of a floor drawn as boxes.

*	`(. wreck :height x z) -> y` and `(. wreck :land x0 z0 x1 z1 [most]) ->
	:nil | :t`, the ground: how high it is, and the tiles of a piece of it
	put in the world the first time it is wanted, by `(wreck-tile)` and
	`(wreck-tiles)`. Given `most`, no more pieces than that, `:t` if there
	may be more to make: only the ground within 25 m of a thing is made as
	it is opened, the rest, out to 120 m, a piece a step after.

*	`(. wreck :steep) -> slope`, the steepest the ground is anywhere, or a
	little more, 45 degrees, 1, if it is not given. How high it is under a
	thing is asked again only once the thing has gone so far that it might
	not be what it was, so a truer slope asks less; one less than the
	ground has leaves things leaning or laid flat by the wrong height.

*	`(. wreck :foot x0 z0 x1 z1) -> y` and `(. wreck :top mass) -> y`, how low
	and how high a mass whole reaches.

*	`(. wreck :whole_boxes mass) -> ((mid half turn top) ...)`, the boxes a mass
	whole is met by, one to its top as built. Armour's shed gives three, its
	walls and its roof's two slopes, so a shot over its eaves goes by.

*	`(. wreck :leaf_verts key) -> :nil | verts`, the corners of a shape of leaf
	that does not fill its box, a panel laid to a slope, 3 doubles each: its box
	is then baked round them, turned as they lie, `(bound-bake)`. `:nil`, as
	built, for one that does.

*	`(. wreck :apart? rec) -> :t | :nil`, does a section come loose as its
	leaves, not as one thing: one with nothing between them, a shed's sheets
	metres over its ceiling, is no solid. `:nil`, as built.

*	`(. wreck :leafy? kind)`, `(. wreck :pole? kind)` and
	`(. wreck :felled_kind kind)`, of trees and posts: what is green dust, what
	is no tree, and what a piece turns to once it is down.

*	`(. wreck :aim_small) -> double`, how long a fallen piece may be and a
	missile's aim, `(. wreck :aim from way far :t)`, look past it, flying or
	at rest, as it does a tree's leaves and any leaf loose, however long: 2.5
	m. A section, and what stands as built, it always meets.

*	`(. wreck :gravity gravity [pull])`, its gravity, a vector, `+gravity`,
	down, as built, Armour's; none, `(doubles 0 0 0)`, in space; and a pull
	of its own if given, `(pull place velocity) -> acceleration`, the
	gravity and more, asked each step for each thing that moves, as a
	turning frame or a black hole has. What falls in a clump or an island,
	and a shard, falls by its gravity's up and down.

*	`(. wreck :anchors mass) -> :nil | (p ...)`, the cells of a mass held
	from outside it, walls then bays numbered as the mass keeps them: so
	held by the joined rule, as in space, `What Holds It Up`. `:nil` as
	built, rigged. Fleet's ring anchors a section at its spoke's foot and
	at each wall cell of its ends whose fellow across the joint stands.

*	`(wreck-spin-pull spin centre axis)`, the pull of a frame that turns,
	for `(:gravity)` of a wreck that lives in it, as a station's ring
	does: out from the axis, and Coriolis across the way a thing moves. A
	wreck in a frame of its own, turning or not, is given what it meets,
	its blasts, shots and aims, turned into its frame by the app, and what
	it gives, its dust, crashes and draws, the app turns back out, its
	draws with the frame as their model.

*	`(. wreck :shots reach)`, how far the blast of the app's shots reaches at
	most, 7 m as built. A blast that reaches further is a missile's: most of
	what it breaks is dust, where a shot's comes off as parts.

*	`(. wreck :spare keys)`, the shapes of leaf, by their keys, that no blast
	makes dust of, only throws: what an app has more to do with. In view
	they are the last to go to make room for more, and never for how far
	off they are; out of it they go as the rest does. `(. wreck :take at reach keys)`
	takes those of them loose within reach of a place, with no dust, and
	says how many.

*	`(. wreck :draw_in at size far k dt [keep])`, all that is loose within
	far of a place drawn in to it for a step, k metres a second squared at
	most, round it a little as it comes; what it reaches into, size about
	it, gone, however big, what is held from it by what still stands gone if
	it is near and else crushed where it is, but leaves of the shapes of
	keep. It says how many parts went.

*	`(. wreck :crush d at fast few room)`, what still stands of mass d torn
	loose, few things of it a step, off toward a place so fast, while no
	more than room of the wreck are moving, the rest gone with no dust. It
	says how many parts went, `:nil` once none is left. Fleet's black hole is
	these two, and a small blast as it goes through.

*	`(. wreck :floor floor lost)`, has it a floor, `:t` as built: `:nil`,
	in space, no plinth is made under a building, nothing is laid flat or
	propped as it slows, what falls together lands on no ground, and no
	shard lands. A whole that is loose lands on nothing, so it drifts till a
	blast opens it, and a section of one leaf in it is that leaf at once. It
	is said before a building is made live. And how far under its ground,
	what `(:foot)` says, a thing goes before it is lost, `+lost`, 60 m, as
	built. With no gravity either, `(:gravity)` nothing and no pull, all that
	is loose drifts on, slowed by nothing, never comes to rest, and is lost
	once it is that far any way from where it stood. Where the ground is, if
	any, is the app's `:height`, `:foot` and `:land`, as ever.

	`:things` is a floor that is only what is fixed in its world, with no
	height to ask for: what falls together there falls each for itself.

*	`(. wreck :scale unit density section piece)`, of a world whose metre is so many
	units: how heavy a unit each way of a thing is, and how fast, in units, one
	lands to break, a section and a leaf. How what is loose is thrown, slows, lies
	down and is held goes by it. How a building stands does not, nor how far a blast
	reaches, which the app says as it makes one, nor what falls as one, so its floor
	is `:things`. `(:shots)` is said after it.

A wreck may be in a world of the app's, that has more in it, `(Wreck render ids
vertex shape within)`, a `Physics`. How its parts, of the kind `:part`, bounce off
each other and off the rest is then the app's to say, `(. physics :boxes)`, and the app
steps the world while nothing of the wreck's moves. Voxel's panes of glass are so,
`apps/demos/voxel/glass.inc`.

A thing its class needs to be made with is made before the class: Armour's
`City-wreck`, `city_wreck.inc`, is given the city's plan.

## Wrecking It

*	`(. wreck :whole id b n masses)`, one whole, fixed, that a shot meets;
	`(. wreck :unwhole id [b n])` as it is let go of, or first hit.

*	`(. wreck :make-tree masses tree)`, one hit made its parts, asleep where
	they stand.

*	`(. wreck :mass tree) -> d` and `(. wreck :loose d at turn id) -> thing`, what is of
	no building and there are many of: what one is made of, known the once, and one
	more of it, whole, asleep where it is put. `(. wreck :break thing)` opens it.

*	`(. wreck :plant id parts)` and `(. wreck :fell at r [way blast])`, a tree
	or a post, and those near a place felled. A tree torn apart by a blast
	throws its pieces as heavy as they are, out `+tree_throw` as fast as a
	building's, up and down as fast, up no faster than `+tree_up`,
	`(tree-kick)`, by every blast that meets them after as well. A blast
	adds a thing's throw to what it has, `(wreck-blown)`, so one flying
	keeps its own velocity, never given it twice.

*	`(. wreck :aim from way far [past without]) -> :nil | (along whole)`,
	what a shot meets, what stands by its leaves as they are drawn, not the
	boxes round its parts, through the trees and posts standing if asked, as a
	shot in flight that was not aimed at one, and `(. wreck :crash at r)`,
	what a thing walking meets.

*	`(. wreck :ready at far time) -> :t | :nil`, a shot on its way to a place:
	what its blast will open opened, nothing seen of it, for so many
	microseconds but always one thing, so it is done in the end on any
	machine, `:t` if there is more to do.

*	`(. wreck :wave at far)`, a big blast, a missile's, that goes out from a
	place over a few steps, `+wave_steps`, and `(. wreck :waved) -> ((at far
	broke) ...)`, those done since last asked.

*	`(. wreck :blast at [far]) -> broke`, a small one, all of it at once, and
	`(. wreck :crush at r)`, what is
	underfoot.

*	`(. wreck :step dt now)`, all that moves moved on, and what has lost what
	held it let go.

*	`(. wreck :dusted)`, `(. wreck :crashed)`, `(. wreck :swept)` and
	`(. wreck :felled)`, what has happened since each was last asked, for the
	app's dust, sounds and stumps; a puff of dust is a `+dusted`, read by its
	names. `(. wreck :kindle at r n)` and
	`(. wreck :burning key)` are for its fires.

## Torn By How Far Off

`(. wreck :blast at reach)` breaks what is by a place into leaves and knocks
bays loose round it. `(. wreck :tear at near mid far few)`, after it, takes what
stands further off whole: from `near` to `mid` patches of a storey, `few` at
most, and from `mid` to `far` one storey. Each is one thing till it breaks, so
a great deal of a wreck comes away for little.

* What is torn off is met by boxes that fit it: a patch of wall and floor is
  an L, or three sides of a corner, and the one box round it is half air or
  more. As it comes loose it is given one for its walls along each face and
  one for its floor, `(wreck-legs)`, `(. world :part)` of an offset, if
  those are less, so what flies through the corner of it goes by, and what
  hits an end of it turns it.

`(. wreck :shelter ds)` says which of its masses, by number, neither of them
breaks, till it is said again: what is behind a shield, with the rest of the
wreck open beside it.

What draws things in, `(. wreck :draw_in at size far k dt keep torn)`, breaks
them again as they come: a whole into its bays at twice `torn`, those into
their leaves at `torn`. Fleet's bomb does both.

## How Much Of It At Once

A scene of many things that can be wrecked has to say how much of it may be in
pieces at once. `lib/wreck/budget.inc` has one sweep for all of them, a
`Budget`, called once a frame:

```vdu
(defq budget (Budget 400 16000))
(. budget :sweep (list (list wreck :nil)) near far)
(if (. budget :room? parts) ...)
```

* `(. budget :sweep wrecks near far)` lets go of what is loose and too far off
  for its size, and of what is over the most that may be loose, the furthest
  first. A storey or more, whole, goes only where it is not seen, once it is
  as far off as a piece of 4 m would. Each wreck is given with the numbers of its masses that are open, or
  `:nil` for all.

* As it goes it counts: `:loose`, how many things are; `:levels`, how many of
  each, leaves, walls, floors, masses, storeys and patches, and an app's own;
  `:could_be`, how many bodies those may yet come to, a storey adrift being
  all of its parts to come; and `:standing`, the parts that still stand of what is open.

* `(. budget :room? parts)` only reads that: can what is of so many parts be
  opened as well, and all of it come apart. A shield, a door or a building
  that is not to be hit yet asks it.

## Drawing It

`(. wreck :batches)` makes a frame's instances, a buffer made again only as
what is in it changes, and `(. wreck :draws vals pvals pics files own_files
[seen wide from whole_pvals]) -> draws` gives them as draws of a render, those
whose box `(seen lo hi)` says is in view; `wide` for a map of the light seen
from far off. What stands and has lost nothing is drawn with `whole_pvals` in
place of `pvals`, if given: a building is made live as a shot sets out for it,
and Armour's keeps its lights till the shot lands.

`(. wreck :unmesh)` has the render let go of every mesh of it there is, for a
wreck done with as another takes its place.

`(. wreck :give ds other) -> other` makes its masses of those numbers another
wreck's, as they stand, their bodies, their meshes and what is gone of them, for
an app to move all of that one as one. The other is new, or was given of this
one before; each mass keeps its number, and there is none of it here from then
on. What is loose stays. An engine of 900 parts of Fleet's is 5 ms.

`(. wreck :sweep far)`, `(. wreck :effects shards near most)` and `(. wreck
:tidy x z way spread)` say how much rubble is kept, how far off, and let go of
the rest, out of view first.

## Many Of Them In One World

A wreck has a world of its own, in the frame it was made in, where what stands
is square and upright, and that is how it knows what falls. A scene of many,
each turned its own way, or moving, has one more, for all that is loose, whose
frame is the scene's, so what comes off one is met by the rest, and there is one
limit for all of it:

```vdu
(. hull :beside loose)
(. hull :stand_in (get :world loose) key frame type)
(. loose :take_loose hull n from frame vel round mid)
```

*	`(. wreck :beside other)`: what comes loose of it is to be the other's, so
	there is room for no more than may move of both.

*	`(. wreck :take_loose other key from frame [vel round mid only])`: all that is
	loose of the other, or `only` those things of it, made in a frame of this
	one's world, is this one's, where it is and going as it goes. To be called once the other has been blasted, torn
	or stepped. What is of it is drawn by `(:draws)` with its `from`, so it may be
	drawn as what it came off is.

*	`(. wreck :stand_in world key frame type [whole moves of])`: what stands of it is
	a wall in that world too, each part by its box, one fewer as it goes and
	more as it opens. A mass whole is one only if `whole`, or by `(:stand_open)`,
	for an app that has a better hull for it. `(:stand_moved frame moves)` is
	where it is now, `(:stand_out)` that it is there no more. `of` is a thing
	of that world the walls are of, a ship: what flies into one knocks that.

## No Frame With All Of It To Do

The first shot at a building had all of its work in the one frame, 26 ms of a
tall one's and 36 of a missile's. It is in many, and none of it is seen:

*	The ground under what falls is laid ahead of the walker, the app asking
	for it a piece a frame, `(. wreck :land x0 z0 x1 z1 1)`.

*	The building's parts are asked for as the shot is sent, not as it lands;
	read one frame and stood in its place the next, 1.4 ms of the tall one's.

*	While the shot flies what it will break is opened, 2 ms a frame,
	`(. wreck :ready)`, all but what it will make dust of, which is never
	made a thing at all.

*	What has lost what held it is asked for in the step after the blast's, 6
	ms of it after a missile at the tall one. How far each wall and floor is
	from what carries it is VP, `(wreck-spread-ring)` `(wreck-spread-floor)`,
	and which of them to ask, `(wreck-unheld)`, held to the Lisp they took
	over by `tests/lib/wreck/wreck_reach.lisp`.

*	A missile's blast goes out as one does, fast and then slower, over three
	frames, `(. wreck :wave)`: as far each step as makes what it covers the
	same, the first as it lands, so what is nearest goes at once. What it
	moved it does not move again. It breaks as many as one all at once, a
	twentieth of a second later at the furthest, and only then is what stood
	on it asked for.

A bolt then costs 1 to 3 ms as it lands, and a missile no more than 6 in any
frame, where it was 13 in the one at a tower of 88 m. A shot that lands before
all that is done does what is left.

## What Holds It Up

What stands as built is held by the cells of its mass, not by what its boxes
touch: a wall by the wall under it, a floor by the walls at its edges, so far
and no further. The weakest storey of a mass, too little of its walls left
for what is over it, drops all of it at once, as one thing, an island, its
meshes kept by the GPU and only drawn lower, crushed a storey at a time as it
lands. Rubble is held by what is under its middle, and as that goes it falls.
What is small and slow is settling, the Mover's `:settle`, `physics.md`: it is put up
out of what is fixed, the ground, a pavement or a roof, but no higher out of other
rubble, so a heap whose pieces are in each other does not rise as they are put apart.
What lands hard breaks a rung down, and what comes to rest sleeps, and costs
a step nothing.

In space nothing is held up by what is under it. A mass the app anchors,
`(:anchors)`, is held by the joined rule, `(wreck-joined-cells)`: a cell
standing is held while it is joined to an anchor through cells standing, and
by two ways at least, so what hangs by one join tears off. A wall cell is
joined to those beside it in its ring and over and under it, a bay square to
those beside it in its floor, and one at an edge to the walls along it of
its storey and the storey over it. One walk from the anchors finds the
bridges, Tarjan's, and what it reaches without crossing one is held; the
rest goes, each part of it falling together, a clump. A section of Fleet's
ring, 944 cells, is worked out again in 3 ms, once for each blast that loses
cells of it, not each step. The weakest storey and the share of a storey's
walls that must stand are the rigging's and are not asked.

What is done for each thing that moves is VP, and costs a fraction of a
microsecond: two parts that meet, `(. physics :boxes)`; the look at each
after a step, `(wreck-move)`, its speed, its jolt, its roll slowed, whether
it leans and is turned over, and if it broke, came to rest or goes on; and
its leaves placed for the frame, `(wreck-carry)`. So is putting together what
still stands of each shape, `(wreck-drawn)`. `(wreck-move)` stops and
says so for what is Lisp's to settle, the ground's height, whether one far
off is in view, one fallen out of the world, and is called again from
there. Four buildings shot down, 440,000 looks at a thing, went from 1.54
ms a step and its draws to 0.59, every piece and every instance the same
bits. `tests/lib/wreck/wreck_move.lisp` holds each to the Lisp they took over.

No more than 600 things move at once, `+moving_most`, what is over that going
to dust, the least to be missed first: those out of view, then the lowest, then
the longest moving, `(wreck-thin)`. A blast is given room among them before it
breaks anything, `(wreck-room)`, `+room_missile` for one bigger than a shot's
and `+room_shot` for the rest, so it throws some of what it breaks however
much already moves.

How far each of these goes was settled by shooting down set buildings and
counting what hung, what looked wrong and what it cost, `docs/apps/armour.md`.
