# Moving Things

`lib/physics/move.inc`, `Mover`, is the one way things move. A body has a
place and a velocity, a kick and a shove still to take up and, if it
tumbles, a spin and a turn, each with its own numbers, as a Nav has its
own. Kicks, shoves and hits change it, and a step moves every body.

It is the layer under `Physics`, `docs/lisp/physics.md`, which adds and
steps its bodies for an app with things in it; `(. physics :mover)` is the
world's Mover, for all that is done to a body.

It is not a physics engine: no forces are summed and there is no solver.
What steers a thing is the app's or a Nav's, `docs/lisp/nav.md`; how it
then moves, takes a knock and is kept out of what it meets is the Mover's.

```lisp
(import "lib/physics/move.inc")
(defq mover (Mover (doubles (n2d 100) (n2d 100) (n2d 100)))
	rock (. mover :add (doubles (n2d 10) (n2d 10) (n2d 10)) (doubles (n2d 2) +double_0 +double_0)))
(. mover :set rock :mass (n2d 8) :drag +double_1/10)
(. mover :impulse rock (doubles +double_0 (n2d 8) +double_0))
(. mover :step (/ +double_1 (n2d 60)))
(. mover :vel rock)
```

## Bodies

*	`(Mover [wrap])`, bodies in a box that goes on every way, `wrap` its size
	each way, or in all of space.

*	`(. mover :add place [vel spin shove]) -> id`, a body. Its place,
	velocity, spin and shove are the app's own doubles, or new, so what
	reads them reads them moved. A spin is `(wx wy wz qw qx qy qz)`, how
	fast it turns about which way, and how it is turned.

*	`(. mover :remove id)`, its id used again; none follows it after.

*	`(. mover :place id)` `(. mover :vel id)` `(. mover :turned id)`
	`(. mover :mass id)`.

## Its Numbers

`(. mover :set id key val ...)`:

| Key | What it is | Not said |
|---|---|---|
| `:mass` | how heavy; a kick moves it by its mass | 1 |
| `:drag` | its damping, a share a second of how much faster it goes than what it is in | 0 |
| `:flow` | the velocity of what it is in, a river's, a current's; else the mover's `:flow_fn` of its place, else still | `:nil` |
| `:accel` | a steady acceleration, gravity, a thrust held | `:nil` |
| `:top` | its most speed, 0 none | 0 |
| `:cruise` | a speed its drag takes it down to and no further, so only what is over it is damped; 0 none | 0 |
| `:take` | how fast it takes up a kick, a share a second, 0 at once | 0 |
| `:rate` | how fast a shove eases in, a share a second | 10 |
| `:bounce` `:grind` `:grip` | how it meets another: its bounce, the share of a slide it loses, how hard that slide spins it | 0.1 0 0 |
| `:gyre` | how far out its mass is, so how hard a hit off its middle spins it, 0 not at all | 0 |
| `:spin_top` | its most spin, 0 none | 0 |
| `:align` | how fast its velocity turns to the way it faces, `:face`, its speed kept | 0 |
| `:follows` `:follow_rate` | a body whose velocity it has, and how fast it comes to it, 0 at once | -1 0 |
| `:kinematic` | moved by the app alone: hits do not move it, but it moves what it meets as if too heavy to move | `:nil` |
| `:pull` `:pulls_back` | how hard it pulls another, `:attract`, and is it pulled by those it pulls, so two are pulled the once | 0 `:nil` |

So drag with a flow is a river that carries what is in it, a strong drag
swept along, a weak one drifting slowly into it; and a body's own flow is
the speed it would go, come to as fast as its drag: a swimmer, a sub.
`(def mover :flow_fn (lambda (place) ...))` gives the velocity of what is
there, or `:nil`, a current that changes from place to place. It sees the
names of whoever stepped the mover, or its world, not the library's.

## Changing How It Goes

*	`(. mover :impulse id dv)`, a kick, its velocity changed by `dv` over
	its mass: a missile, a blast.

*	`(. mover :push id dv [k])`, its velocity changed by `k` of `dv`,
	whatever its mass: a pull, a blast worked out by the app. A body with
	`:take` takes a kick or a push up over its steps.

*	`(. mover :shove id d [as_now])`, its place to change by `d`, eased in
	at its `:rate`, never a jump. With `as_now`, `d` is all it is still to
	change, a correction measured afresh each step.

*	`(. mover :spin id dw)`, its spin made faster about a way.

*	`(. mover :face id way)`, the way it faces, its velocity turned to it
	as fast as its `:align`.

*	`(. mover :hit a b way depth ra rb [ease arm_a arm_b]) -> closing`, two
	bodies meeting, `way` from a to b, `depth` how far one is in the
	other, `ra` and `rb` how far each reaches to where they meet. If
	coming together they are bounced apart, the lighter the more, the slide
	across taken down by their grind and spinning each by their grip; and
	shoved apart, the lighter the more, `ease` of it if not all. `arm_a`
	and `arm_b`, the way from a body's middle to where they meet, spin it
	by its `:gyre`. It gives how fast they were closing, under 0, or 0.

*	`(. mover :boxes a b way depth ha hb bounce grind)`, two boxes meeting,
	`b` `:nil` for a fixed thing, the ground, `ha` and `hb` their half
	sizes. Each is kicked at the corners of it in the other, those as deep
	as the deepest less `depth`, a few rounds over them as a solver does:
	a point closing is kicked to part, the more by `bounce` if it came in
	faster than 0.5, its slide taken by `grind` as far as the kick allows,
	each box turned as hard as a box its size, one the app moves not at
	all. Then they are shoved apart by all the shove still owed, the
	lighter the more, off a fixed thing all of it. A pile of broken parts
	settles by it, standing on its corners, not rolling as balls do. A
	world does it for two kinds of things in the sweep itself, `(.
	physics :boxes)`, `docs/lisp/physics.md`.

*	`(. mover :attract pairs reach soft k)`, the pulls of a step in one go:
	`pairs` three numbers a pair, two bodies and how many steps, as `(.
	physics :gather)` gives them. Each two no further apart than `reach`
	are pulled toward each other by `k` times the steps and the other's
	`:pull`, over the square of how far and `soft` more: a softened
	gravity.

*	`(. mover :step dt)`, every body on: its kick taken up, its velocity
	come to its leader's, turned to where it faces, its acceleration,
	damped, no faster than its top; its place on by it and by its shove,
	kept in the box; turned as it tumbles.

```image
docs/diagrams/move_hit.cwb
```

## Patterns

| A thing | How |
|---|---|
| a heavy drifting body | `:mass` its size cubed, `:spin_top` by its size, `:hit` as it meets another, `:push` for pulls and blasts |
| one that keeps station by another | `:follows` it, `:shove` out of what it is in |
| a craft under thrust | `:drag`, `:accel` while thrusting, `:align` to where it faces |
| a swimmer | its own `:flow`, the speed it would go, `:drag` how fast it comes to it, `:align` |
| a steered thing | its velocity set each step to where its steering would have it |
| the player moved by the app | `:kinematic` |

## Speed

A step is one loop over all the bodies, a native, `(move-step)`,
`lib/physics/lisp.vp`, work skipped for numbers left as they were. Only a
`:flow_fn` is Lisp, asked first of the bodies that want it. A hit,
`(move-hit)`, two boxes, `(move-boxes)`, the pulls, `(move-attract)`, and
what a flock steers by, `(move-flock)`, are natives too, so a world's bounce is never a call from
Lisp. Each is held by
`tests/lib/physics/move` to the sums of the Lisp it took over, to the bit. 450
tumbling bodies are stepped in 6 microseconds on an M4, 0.12ms on a Pi 4.
