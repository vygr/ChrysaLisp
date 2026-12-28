# Bones and Walks

`lib/physics/` has the joints of a machine and its walk: `bones.inc`, a skeleton
and one machine's pose of it, and `gait.inc`, the steps of one on two legs.
Armour's mechs and tanks are made of them, `docs/apps/armour.md`.

What is drawn is rigid, a mesh a bone, its places from the bone's joint, so
nothing is skinned: a bone is an instance of its mesh, and a limb shot off is
an instance less.

In a bone's own frame x is right, y up and minus z ahead, as a view's is, and
a limb goes down from its joint, minus y along it.

```lisp
(import "lib/physics/bones.inc")
(defq bones (bones-make (list
		(list :hull :nil (doubles +double_0 +double_0 +double_0))
		(list :turret :hull (doubles +double_0 +double_2 +double_0))
		(list :gun :turret (doubles +double_0 +double_1 +double_-1))))
	rig (Rig bones))
(. rig :turn :turret (quat-axis-angle +rig_up +double_hpi))
(. rig :pose (doubles +double_5 +double_0 +double_5) (quat-unity))
(print "the muzzle is at " (. rig :place :gun (doubles +double_0 +double_0 +double_-4)))
```

## Bones

*	`(bones-make ((name parent at) ...)) -> bones`, a skeleton, shared by
	every machine of its kind: each bone's name, the one it is joined to,
	which comes before it, `:nil` the first's, and where on that one its
	joint is.

*	`(Rig bones) -> rig`, one machine's.

*	`(. rig :turn name turn) -> rig`, a bone's turn from how its parent is
	turned, a quaternion. `+rig_right`, `+rig_up` and `+rig_back` are the axes
	to turn about: nodding up, turning left and leaning left.

*	`(. rig :pose at turn [held]) -> rig`, the first bone at a place and turned
	so, and all the rest from it. What is asked of it after is as it was posed.
	`held` is for bones that something else has where they are, the bodies of a
	physics world: one for each bone, its `(place turn)` or `:nil`, and what is
	joined on by a held one goes with it. Robots' droid is so,
	`apps/demos/robots/droid.inc`.

*	`(. rig :reach upper lower to way [end]) -> place`, two bones, a thigh and
	a shin, reaching for a place, their joint bent toward `way`, as far as
	they are long: the foot where the ground is, not where a turn leaves it.
	`(limb-reach)` and `(limb-turn)` are its sums, for a limb of no rig.

*	`(. rig :place name [at]) -> doubles`, where a place on a bone is in the
	world, its joint if not said, a muzzle, a lamp; `(. rig :way name)`, the
	way it faces.

*	`(. rig :off name) -> ((name at turn) ...)`, a bone shot off, and all
	joined on by it, as they were; `(. rig :on? name)`.

*	`(. rig :each (lambda (name at turn) ...)) -> rig`, each bone still on, to
	draw.

*	`(rig-aim at) -> (turn lift)`, how far a bone turns about its up, to the
	left more, and then lifts about its right, up more, to look at a place
	in its frame, minus z ahead: a turret's house and its guns.
	`(rig-slew from to most) -> angle`, an angle toward another, the short
	way round, no further than `most`, as fast as it turns.

## Batteries

`lib/physics/battery.inc`, guns that turn and lift on what carries them, a ship's, a
station's, a robot's, over what of it is in the way and never through it. Fleet's
are these.

*	A make, a `+make`, is what is the same of all of a kind: how high its house
	turns, where its guns' axle is, how fast it turns, how far they lift and what
	they sweep. A
	battery, a `+battery`, is one of them on its host, `+battery_own` what the
	app keeps of it.

*	`(battery-host verts stride) -> host`, a host's triangles, of a mesh's
	corners.

*	`(battery-clear make at up host [out mount]) -> doubles`, its field of fire:
	the least its guns lift each of `+yaw_ways` ways round to clear its host, or
	with `out` to have so far of their line of fire clear of it. More than
	its make lifts is a way it can not face. `(battery-between ways)` is that for a
	yaw between two of them, `(battery-least ways yaw)`.

*	`(battery-facing up) -> quat`, `(battery-new make at mount clear fire [own])
	-> battery`.

*	`(battery-aim b host_at host_turn place) -> (yaw lift)`, how far it is to turn
	and lift to look at a place. `(battery-turn b yaw lift dt) -> b`, turned toward there, no faster than its
	make does: its guns lifted over what is in the way before it turns across it,
	and the long way round a way it can not face.

*	`(battery-muzzles b host_at host_turn) -> ((at way) ...)`, where its bolts
	leave it, `(battery-pose b)`, `(battery-places b [frame]) -> ((at turn)
	...)`, where its base, its house and its guns are, to be drawn.

`tests/lib/physics/battery.lisp`.

## The Walk

*	`(Gait apart stride lift high) -> gait`, feet so far either side of the
	middle, steps of `stride`, each foot lifted so high, the hips so high over
	them.

*	`(. gait :stand x z yaw ground)`, both feet set down under a body there.
	`(ground x z) -> y` is the app's, so feet come down on what is there,
	rubble too.

*	`(. gait :step x z yaw speed dt ground) -> :nil | (side at)`, the walk on
	by `dt`, its body now there, facing so and going so fast: the foot that
	came down in it, if one did, for its sound and its mark. One foot is on its
	way while the other stands, over to where the body will be half a stride
	past as it lands, and how far it has come is how far the body has, so a
	foot that stands never slides, whatever the speed. Turned where it stands,
	it steps round.

*	`(. gait :feet) -> ((at yaw up) (at yaw up))`, the left and the right, what
	the legs reach for.

*	`(. gait :hips x z) -> (at lean)`, the hips riding on the feet, dipping as
	each comes down and leaning over the one that stands.

`tests/lib/physics/bones.lisp` holds a leg's bones to their length and a walk's
feet to the ground.
