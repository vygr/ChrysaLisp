# Navigation, Routes and Following

The navigation library is in `lib/nav/`. It is for anything that goes
somewhere: a player, a fish, a craft, a tour guide, a submarine in a tunnel.
It is told where a thing is, which way it faces, where it is to go and by
where, and it finds a route and keeps to it, turning as a thing of weight
does.

It has these parts, each usable alone:

*	`lib/nav/graph.inc`, a graph of places and links, and the route of least
	cost between two of them.

*	`lib/nav/path.inc`, paths, lists of places, made even and smooth, and how
	far along one a thing is.

*	`lib/nav/nav.inc`, the `Nav` class, which routes and follows, its parts
	that differ from one use to another given to it as functions, plugins.

*	`lib/nav/flood.inc`, all that can be come to from a start, the nearest
	first, and the way to each: of a board, or of the states of a game.

*	`lib/nav/maze.inc`, mazes of a seed, on a board or in the rooms of one.

## Graphs

A graph is plain data, `(places links)`: places a list of vec3 doubles, a
node its index in that list, and links a list of a `nums` for each node, the
nodes it links to. It goes in a message as it is.

```lisp
(import "lib/nav/graph.inc")
(defq g (graph)
	a (graph-node g (doubles +double_0 +double_0 +double_0))
	b (graph-node g (doubles +double_10 +double_0 +double_0)))
(graph-link g a b)
(graph-route g a b)
```

`(graph-route g from to [cost_fn])` finds the route of least cost by A*, its
nodes from first to last, or `:nil` if there is none. The cost of a link is
asked of `(cost_fn g a b)` as the search goes, so a link can cost more now,
or be shut by answering `:nil`. Without one the cost is the distance. The
search guesses the cost on to the end by the straight distance, so a cost
never less than the distance finds the least route.

`(graph-nearest g at [ok_fn])` gives the node nearest a place, of those
`(ok_fn g node)` allows.
A Nav routed by `nav-route-graph` asks it of its own `:ok_fn`, for
the node it starts from, each one by the way and the one it ends at: one
that can not climb starts from the nearest node of the floor, not the
nearest. With no node that will do it has no route, and is there at once.

A route by `nav-route-graph` leaves out its first node if the Nav is on
the link from it to the second, within `:near` of it, the nearest node
behind it. Back to that node and out again is a path that comes back along
itself, and a follower's aim, so far on along its path, is then where it
stands: led by `nav-aim-follow` alone it stopped there. The last node is
left out the same way, if the place it goes to is on the link to it.

## Paths

A path is a list of places, vec3 doubles, one after another.

*	`(nav-path-resample pts step)`, places along it no further apart than step.

*	`(nav-path-smooth pts [times])`, each place the mean of itself twice and its
	neighbours, the ends kept.

*	`(nav-path-on pts at cursor look)`, how far along it a thing at a place is, a
	cursor that never goes back: of the next `look` places, the one it is
	past.

*	`(nav-path-past pts cursor at)` and `(nav-path-ahead pts cursor far)`, how far
	past its cursor place it is, and the place so far on from there. Together
	they give an aim that slides on as the thing goes, not one that jumps a
	place at a time.

## The Nav Class

```file
lib/nav/nav.inc
```

`(Nav at way [up])` makes one at a place facing a way. Its state is its
place `:at`, its turn `:turn`, a quaternion, with `:way` and `:up` from it,
its turn rate `:spin`, and `:speed`.

*	`(. nav :go to [via])`, off to a place, through the places of via, its
	route asked for now.

*	`(. nav :routed path [more])`, the path it is to follow, given when it
	comes, or with more added to the end of the one it has.

*	`(. nav :step dt)`, a step of dt seconds.

*	`(. nav :matrix)`, its turn as a matrix for a model.

*	`(. nav :state [state])`, its state as data, to keep or to send, or set
	again from it.

### A Step

Each step it asks its `:aim_fn` what to steer at, and its `:avoid_fn` to bend
that round what is in the way. It turns toward that, with the up its `:up_fn`
wants, as its `:steer` says:

*	`:spring`, how fast it turns sprung toward the turn still to go, stiffness
	`:k`, damping `:zeta`: 1 just enough never to go past, more slower to
	get there, less swinging past.

*	`:lerp`, a share of the way each step, `:rate` a second.

Either no faster than `:turn_most` radians a second. Its speed is sprung to
what its `:speed_fn` wants, and it moves on, its `:move_fn` having the last
say on where it goes. Then it checks if it is there, and if it is stuck.

### Following Without Swinging

A thing that turns as a thing of weight does takes a while for its turn to
catch up with its aim. Aiming at a place on its path a little ahead, as it
is, it swings across its path and back, the see-saw of a pilot. So the
follower aims from where it will be when its turn has caught up, `:predict`
times the time its turn takes, 1/`:k` or 1/`:rate`, and steers along the
way from there to its aim. That damps the swing: from 3 units off a straight
path it settles onto it without going past. Near the end of a path it heads
for the end itself.

## Plugins

Each plugin is a property holding a function. It takes the Nav and reads
what it needs of its properties, so it works on any task that imports it.

| Property | Called | Gives | Given here |
|---|---|---|---|
| `:route_fn` | `(nav from to via)` | a path, or `:nil` for later | `nav-route-line`, `nav-route-graph` |
| `:refine_fn` | `(nav path)` | the path made fit, or `:nil` for later | |
| `:next_fn` | `(nav)` | where to go on arriving, or `:nil` | `nav-next-tour`, `nav-next-wander` |
| `:aim_fn` | `(nav dt)` | what to steer at, or `:nil` | `nav-aim-follow`, `nav-aim-seek`, `nav-aim-pointer` |
| `:avoid_fn` | `(nav aim)` | the aim bent round what is in the way | `nav-avoid-field`, `nav-avoid-cone` |
| `:speed_fn` | `(nav dt)` | how fast it would go | `nav-speed-cruise` |
| `:up_fn` | `(nav way dt)` | which way it would have up | `nav-up-level`, `nav-up-lean`, `nav-up-free` |
| `:move_fn` | `(nav to dt)` | where it goes | `nav-move-field` |
| `:arrive_fn` | `(nav)` | told it is there | |
| `:stuck_fn` | `(nav)` | told it is stuck | |

The defaults are a straight route, following it, its cruise speed, and level
of the world's up, but keeping its own up near straight up or down, where the
world's says nothing of roll.

### Avoiding

`nav-avoid-field` takes `:field_fn`, of a place how clear of what is in the
way it is, a distance field. A few places on the way to the aim not `:clear`
are moved up the field's slope till they are, and the first aimed at, so it
steers round or over. `nav-move-field` keeps the thing itself `:body` clear.

`nav-avoid-cone` takes `:clear_fn`, of the Nav and a way how clear going that
way is. If the way to the aim is not `:clear`, it tries ways round it, as far
as `:cone`, in `:cone_rings` rings of `:cone_count`, and takes the one that
clears, turning the least and keeping to the side it went round last,
`:cone_keep`, so it does not flip from side to side.

### A Player

`nav-aim-pointer` aims ahead, and across and up by the Nav's `:stick`, `(x
y)` each -1 to 1, as far as `:stick_reach`. `nav-stick` shapes each: nothing
in its `:stick_dead` middle, and past it to the power `:stick_bend`, 1
straight, 2 gentle near the middle and full at the edge.

`nav-turn-pointer` is a player's turn, taken in place of a step's: a share of
the way to the pointer's aim each step, `:point_rate` a second, no faster
than `:point_most`. With no spring it stops as the stick is let go and never
swings past. Its up is level and leant into the turn, `nav-up-lean`, so
`:lean 0` keeps it level. A pilot steered by a pointer and by an auto pilot
is the one Nav, `nav-turn-pointer` for the one and `nav-turn-to` for the
other.

## Floods

`(graph-route)` is for places a way apart and the one way of least cost
between two. A flood is for a board, where each step is as long as any other
and all that can be come to is wanted, or for a game, where what is come to is
a cell and what is left to use there, thousands of them.

What is come to is a state, a number: a node, such as a cell, times how many
states each may be in, and which of those it is. What a step does is kept as
what it adds to the number of a state, in one table: `+flood_ways` numbers for
each node, 0 for no such step, and then one more for each, a last step that is
not to a cell beside it, 0 if there is none.

```lisp
(import "lib/nav/flood.inc")
;three cells in a row, their ways up, right, down and left
(defq f (flood (cat (nums 0 1 0 0  0 1 0 -1  0 0 0 -1) (nums 0 0 0)) 3))
(flood-from f 0)
(flood-go f)		;how many it came to, 3
(flood-way f 2)		;the steps to the third of them, (1 1)
```

A step that does not do the same to every state of its node is
`+flood_each` in the table. The flood stops at a state with one, `(flood-go)`
gives which it is, less than `(flood-count)`, and is called again with a row,
what each step from that one state adds. So the rules of a game are in Lisp,
asked only where they matter, and the going round is native. A switch or a
key that runs out, uses that may be wasted, and `(flood-lost)`, how many of
the states have no way to an end, are in the header of the file and shown at
work in `apps/demos/worlds/solve.inc`.

## Mazes

A maze is made on the same table of steps, without the last ones: so it may be
of any shape, and is one of its own in each room if no step is from one to
another. Each has one way, and one only, between any two of its cells.

`(maze-dug adds been rnd)` goes on as far as it can and then back to the last
cell with a way on, long passages. `(maze-grown adds been live branch rnd)`
grows branches from any of the cells there are, round a way already laid say.
Each gives a 1 for every way out of a cell that is open, and the next number
of the seed: the same maze for a seed every time and on every machine.

## Uses

| A thing | Its plugins |
|---|---|
| a player | `nav-turn-pointer`, or `nav-aim-pointer` and `nav-up-lean` in a step, its own `:move_fn` for collisions |
| a fish, a craft | `nav-aim-seek` or a flocking aim of its own, `nav-avoid-field`, `nav-next-wander` |
| map routing | `nav-route-graph` with a `:cost_fn` and an `:ok_fn`, `nav-aim-follow` |
| a tunnel | `nav-route-graph`, a `:refine_fn` to the middle of the tunnel, heavy damping |
| a tour guide | `nav-next-tour` and a route between its stops |

A maze game, Worlds, is made and solved by the floods and the mazes.

## Tasks

The library knows nothing of tasks. A route can come later: a `:route_fn` or
`:refine_fn` answers `:nil`, the app sends the work to a child, and gives the
answer with `(. nav :routed path)`. Meanwhile the Nav heads for its goal. A
Nav's state is data, `(:state)`, and a graph is data, so either goes in a
message; functions do not, so a child imports the same plugins.
