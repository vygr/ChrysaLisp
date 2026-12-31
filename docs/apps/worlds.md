# Worlds

`Worlds`, in the demos, is a ball in a wooden box. Tilt the box, roll the
ball through the maze to the hole, and drop to the next level. A stack is ten
levels. The ball begins each level in the world it comes down in, and where it
begins is marked in that world alone. The hole is open in the one world only,
that or the other, and in the other there is a steel lid on it. There is no
switch of worlds on the lid: come to the hole in the world it is open in. The next level begins in
the world that the hole was open in. As it falls that level is seen, all of it, then all
of its other world, and then the view goes back to the ball. Each
world is seen for three seconds at experience 0, half a second less for each
more, one second at 4; any key goes straight to the ball, and `Esc` holds it there
for as long a look as you like.

For a new player, experience 0, the first level is a wooden box and no more.
Any other may be the steel drawer of a tool chest, worn and gone to rust, a
garden of gravel and clipped hedges, a yard of brick, a kitchen floor of
black and white tiles, worn flags in a ring of standing stones, a beach with
walls of sand, a rainy day with puddles to splash through, the far north
with walls of ice, the moon, where the ball is slow to get going and to stop
and the Earth is seen in it, a meadow with walls of straw and the wind in its
grass, a jungle with walls of bamboo, a party cake, a snow globe, a grid
of gloss and neon, white by day and black by night, where the ball leaves a wall
of light behind it, a fish tank with walls of coral, a space station, a geode,
a hall of mirrors, a pinball table, or a toy box. More often than not its two worlds are not of the
one stuff: wood in the light and steel in the dark, or any other two.

Three of them move as the box does. The walls of the cake are jelly, seen
through: they lean as the box is tilted, shake as they are knocked on, and
throw the ball back. The water of the tank runs to the low side as the box is
tilted and back again after: it heaps up against the walls it comes to, goes
over into what is open to it at the side, and through a gate, which leaks,
thins away to bare sand behind it, and takes the ball, and the fish, with it. The globe is a village, its walls
streets of small houses, their windows lit by night: tilt it one way and then
another and its snow flies up, the more the harder, so there is less to be
seen, and hold it still and that settles. Each knock on a house is the next
note of a tune, and what looks down into it is in the ball.

Five are one thing in the light and another in the dark. The station is white
gloss panels, and by night its floor is glass, with the stars and a planet
under it, a level's own: an Earth, a gas giant, one with rings, any that
`(planet-of)` of `lib/gpu/planet.inc` makes of the stack's name and the
level's number, `station 2`, so type that in Fleet and it is the planet there.
The level's light is its sun, so day goes round it as that is moved. The geode
is rough stone with a glint in its cracks, and then cracked open, its floor
agate, lit from within, and its walls cut amethyst. The mirrors of the hall
show the floor by them, and the ball as it goes by, and by night, their bulbs
out, they bend it. The table's rubber walls throw the ball back, and its lamps
come on in turn. The toy box is soft mats and building bricks, with stars on
the mats that glow in the dark; what looks down into it is in the ball.

The ball
sounds as what it is rolling on, and as what it knocks against. It throws up
dust on the moon, snow, sand, leaves and bubbles, and the water of a puddle,
and strikes sparks from steel, and a wall broken goes to pieces of its own
colours, `chip.shader`. It is slower
on gravel and on sand, and slides on snow and in the wet.

This page gives the rest away. The game itself has no manual: the first time
a thing happens to you it says what it was.

## Playing

| | |
|---|---|
| `W` `A` `S` `D`, or the arrows | tilt the box |
| space, or a right click | the other world |
| a tap on the ball, or on the sign of two ways | the other world |
| a tap on a power on the panel, or its number, `1` to `3` | use it |
| the glass or `H`, held | be played for, a few seconds |
| the wheel | see more of the level, or less |
| `Z` | see as much of it as at first |
| `Esc`, or the play button | hold it, for a close look at the ball, and play on. As all of a level is seen it is that which is held, and space goes from its one world to the other. A second on it stops drawing, till what is seen is changed |

The two buttons of who plays: it plays by itself, to be watched, or you do,
as you do the first time.
The name is the stack's, any name, and the same name is the same stack for
everybody. The number by it is your experience, how big and how hard a stack
is, 0 to 4: it goes up by one when you clear all ten by hand, and can be
turned up or back; a new name typed begins at 0. Turned back to 0 you are a
new player, and are told of each thing again. The next number is the level, 0 to
9, to go to any of them; the experience goes up only if none was gone past by
it. The slider is where the light is.

A bar at the right of the view's top is how long speed yet runs, there while
it does.

A tap is a left click. At the right of the view's foot is the sign of two
ways, and once the switches run out, how many are left under it, green, or red
with none.

Hold the glass, or `H`, and the ball is played on for you from where it is, let go and it is
yours again. There are five seconds of that a level, and five more for each
glass come to, a pad that gives it the once. What is not used is kept, fifteen
at the most, and how much there is is at the left of the view's foot. It
takes nothing from your experience. If the ball is lost while it is played on
for you, you have it back where it was as you asked, with the help you had then.

Close it and it goes on another time from where the ball was, with the powers,
the switches and the help you had.

## Training

The button of the toolbar with the sheets on it goes to the training, a stack
of ten rooms made by hand, `apps/demos/worlds/rooms.inc`. Each is for one
family of what there is in a level:

*	two worlds; pits and speed; keys; slopes and ramps; wind, glue and
	magnets;

*	senders; crushers, lasers and furnaces; weight; counted switches; and the
	black ball.

A room is one way that winds from its start to its hole, a lane to a row, and
each lane has one thing to learn in it. All of them are open: the spinner of
the level goes to any. What a thing is, is said each time it is met in a room,
not only the first time of all.

A ball lost is put back to the beginning of the lane it was in, with what it
had there. One with no way out left goes back to the start of the room, as
what it has used up is only there again from that.

No experience is had from it. Your own game is kept as you leave it, and the
button again, or the last room done, goes back to it as it was.

## Two worlds

There are two mazes in the one place, a light and a dark, and the ball is in
one of them. A wall stops it in its own world and is not there in the other.
Neither has a way through of its own, but for the first level of all, whose
two are the same.

* A wall of steel, a violet seam along it, is there in both, and so is a
  cracked one.

* A gate, a bar of coloured light along it, is there in both, till its key is
  come to: a pad of the same colour, with as many teeth as the bar has parts,
  in one of the worlds. Then it goes down, wherever it is, and stays down for
  that try. A key is at the end of a branch of the way, and with more than one
  it is for you to pick which to go for first.

* What ends a try, red, and every pad is in one world and does nothing in the
  other. A square pit is in both.

* What is red ends a try if the ball rolls onto it. Come to by a switch it is
  asleep, and dim, till the ball is off it.

* A pad acts as the ball comes to its middle.

* A long passage with steel down both its sides and across its end is a
  tunnel, not a dead end: its way out is a door in its side, by the end, that
  is open only in the world you did not come in by.

* Arrows point the way they blow, any of the four, and no wall is ahead of
  them. The way through a level goes with them, never against or aside.

* There are pits beside the way through as well as across it, more of them the
  higher the experience. Nothing you need is past one of those.

* A trapdoor is in both worlds too, right across the way.

* A pad that gives you something, a power, a weight or switches, does so once
  in a try, and then it is dim.

* Magnets come in rows as well, down a passage of steel, one in the one world
  and the next in the other: each switch that has one let go is to the world of
  the next. There are always enough switches to be had for it.

* A roof over a passage hides the ball while it is in it. It is there in the
  one world only, so a switch shows where the ball is.

* The hole may be next to where you start. The way to it is never short.

* A ball rolls over the lid of the hole, and can't switch worlds on it. The way
  through never needs that: it is in the right world before it comes to the hole.

| Pad | |
|---|---|
| a ring with a dot | where the ball began, no more |
| arrows | with them a kick, against them a crawl. One before a pit throws you over it, in its own world |
| lightning | speed: click, and a run at a pit leaps it |
| a weight | a step heavier, there and then or when you click, below |
| a balloon | a step lighter, the same way |
| two leaves of planks in a striped frame | a trapdoor: it bears a light ball, and drops any other |
| a key | the gate of its colour is open, in both worlds |
| a spiral | to another cell, to the other world, or both. A small one marks where it sends to; if a whole one of its colour is there, that sends back |
| a pink pool | glue: it lets you by at a crawl, and there is no run left in you at a pit |
| a red horseshoe, sparks at its ends | a magnet: it draws the ball in as it goes by and holds it there. It is in the one world only: switch, and it lets go |
| a pipe going down | a tunnel under the floor: you roll out of the other mouth of its colour, and can go back |
| a bridge | over the walls, whatever is there, and back: roll to the foot of its ramp |
| a coil and the point of an arrow | a spring: it flings you over the wall it points at, to the ring two or three cells on, and there is no coming back by it |
| marks that run one way, a bat by them | a flipper: it bats you down the run they point along, over any pit on it, to the ring at the far end |
| two steel jaws with red bars | a crusher: it shuts, and opens again, all the while, after a twitch. Go in just as it opens. It is in the one world only, and one you switch on to waits till you are off it |
| coals under a grate, hot bars along the walls | a furnace, a stretch of it: the ball gets hot, glows and hisses, and melts if you hang about. Keep rolling, and it cools once it is out |
| arrows of brass let into the floor, across a passage | a slope: the floor leans the way they point, and pulls the ball that way, hard. It ends no try, but what it is open to at its low side does, a pit or a trap: tilt against it all the way along. With one key held along it and one against it the ball goes straight |
| arrows of brass let into the floor, along a passage | a chute: up a step, and then down the way they point, at full speed with no tilt at all. The way turns off at the foot of it, and there may be a pit or a trap straight on: tilt back to brake, or you go straight in. A whole tilt climbs one the other way, slowly |
| two red beams, crossed, between four posts | a laser: it comes and goes, with a flicker before it is lit. Go through while it is out. It is in the one world only, and one you switch on to waits till you are off it |
| a question on a roof | there is a pad under it, none that ends a try: roll through and see |
| a glass | five seconds more of help |
| plus, minus | from the seventh level on the switches run out, and there are too few to begin with: all of them again, or one less |

## What the ball weighs

It is heavy, as it is, or light. A weight takes it a step one way and a balloon
a step the other, so a weight makes a light ball as it was, and no more than
that. A heavy ball is dull iron, a light one pearl.

Some of those pads give you a use of it, on the panel, for when you want it, and
some take hold as you roll onto them. They look the same, and there may be both
in a level: which is which is for you to find out. A use of a weight by a ball
that is heavy already is gone for nothing.

| | heavy | light |
|---|---|---|
| gets going, and stops | slowly | quickly |
| a slope | pulls it harder | is easy to hold |
| arrows | hardly move it, and never throw it over a pit | throw it about |
| glue | holds it longer | lets it go sooner |
| the black ball | is shoved by it | shoves it |
| a pit, at a run with speed | no | yes |
| a chute, up it | no | easily |
| a bridge, a spring | no | yes |
| a pipe | yes | no |
| a cracked wall | goes through it | no |
| a trapdoor | falls through it | rolls over it |
| a crusher | stops the jaws, the once | is crushed |
| a furnace | gets hot slowly, and cools slowly | gets hot sooner, and cools sooner: one of four cells or more melts it, on any floor |

A ball as it is does all of those but a cracked wall and a trapdoor, and is
crushed as a light one is. What it is too heavy or too
light for sends it back. It stays as it is till another pad or a use changes it,
or till it is spent: a cracked wall takes the weight of the ball that goes
through it, a crusher that of the ball it shuts on, and a trapdoor the lightness of the one it bears.

There are weights from experience 1, and balloons and trapdoors from 2.

## The black ball

From experience 3 there is another ball in most levels, black, as big as yours,
and against you. It comes to you round the walls, draws back, its eyes wide,
and goes at you, the way that has something deadly beyond you if there is one.
Then it lets you be for a moment. The tilt of the box moves it too, though it
leans against it.

* One with purple eyes is of one world. Go to the other and it can't touch you,
  though it keeps near in its own.

* One with red eyes comes after you, once you have been in the other world for
  seven seconds. One in four is of that kind at experience 3, and half at 4,
  the same for a level each time.

* It goes only where it can roll. With no way to you it comes as near as it
  can, and if that lasts it sinks into the floor, and comes up again some
  cells from you.

* A pit, a trap, a crusher, a laser and the hole are the end of it, till you
  try again. It keeps off them, but not as it goes at you.

If there is no way left to the hole the level says so and starts again. It says
so only when nothing a ball could do would get it there, by a corner cut round a
pad or a trap, a leap, a run up a chute or a crusher that takes a weight.

The tenth level done is the stack cleared: sparks out of the hole and all
over the box, for seven seconds or till a key is pressed, then the next.

## How it is made

| File | |
|---|---|
| `board.inc` | what a level is, and what each thing on one does, `*tricks*`, the once |
| `marks.inc` | the names that the Lisp and the shaders share: a `+trick`, a `+sign`, what a face is part of |
| `solve.inc` | the shortest way through a level from any state of play, or that there is none |
| `make.inc` | levels of a name and a grade |
| `roll.inc` | the ball, on `lib/physics` |
| `bot.inc` | what plays when no one does, with a player's controls and no more |
| `foe.inc`, `foe.shader` | the black ball |
| `nerve.inc`, `nerve.tre` | the small network that has a hand in the bot's tilt while the black ball is near, and what it has learnt |
| `train.lisp`, `train_child.lisp` | that network taught |
| `asked.inc`, `child.lisp` | levels made and boards solved by children, all of a stack at once, so the play never waits |
| `shape.inc`, `look.inc` | a level's meshes, and how one is drawn |
| `theme.shader`, `wood.shader`, `steel.shader`, `gravel.shader`, `brick.shader`, `kitchen.shader`, `stone.shader`, `sand.shader`, `rain.shader`, `ice.shader`, `lunar.shader`, `grass.shader`, `jungle.shader`, `jelly.shader`, `jelly_vertex.shader`, `globe.shader`, `flake.shader`, `flake_vertex.shader`, `grid.shader`, `neon.shader`, `spill.shader`, `station.shader`, `space.shader`, `geode.shader`, `gem.shader`, `mirror.shader`, `pinball.shader`, `toys.shader`, `bridge.shader`, `lamp.shader`, `glow.shader` | what every look shares, the wooden box, the tool drawer, the garden, the yard, the kitchen, the ring of stones, the beach, the rainy day, the far north, the moon, the meadow, the jungle, the party cake, whose walls shake, the snow globe and what flies in it, the grid, its neon and the light that throws on the floor, the station and what is out of its windows, the geode and what its crystal and agate are made of, the hall of mirrors, the pinball table, the toy box, and the bridges and the lamps in them all |
| `trail.inc`, `trail.shader`, `trail_vertex.shader` | the light a ball leaves behind it on the grid |
| `happen.inc` | what is heard, and said the first time, of each thing that happens |
| `app_impl.lisp` | the app |

The bot's way through is the solver's, and how it goes along it is written, but
for the black ball: while that is near, a network of two layers of 32 chooses,
four times a second, to leave the bot's tilt be, or to go on, back, to the side
the black ball is on, or the other, or to brake. It learnt that in drills of 25
seconds, `lib/nn/rl.inc`, begun where there is what ends a ball close by, half
of them those it had not won before. Of 1536 whole levels with a black ball in
them, at experience 3 and 4, on wood and on ice, the bot does not win 49, and
with the network 23. To teach it more, an hour on 16 cores, on from what it
knows, and `Telemetry` shows how it goes:

```code
lisp -r (import {apps/demos/worlds/train.lisp}) (nerve-train 3600 {apps/demos/worlds/nerve.tre} {apps/demos/worlds/nerve.tre})
```

The start, the hole and the first world of all ten levels come of the name
before any is made, so they are made at once, by as many children, the one to
be played first, in the background, so they give way to the play. What is asked
of the play has a child to itself, or it would wait on a level being made. A
level made is kept under `cache/worlds/`, sixteen megabytes of them, the least
lately played let go of first, till the code that makes it is changed.

A level is made by chance and kept only if the solver finds a way. The way
through is laid first, a trunk from the start to the hole and an arm off it for
each key, over three cells in five of the board, `(make-pieces)`: the gates are
at the end of the trunk and a key at the end of each arm, so all of it is to be
gone over, in the order you pick. A maze is grown round it, a second one within the same parts of it, the locks, the
pads, and then cuts in each world till neither will do alone. What is asked of
the board, where may a spring go, is asked of all its cells at once, a `nums`
with a 1 for yes, `(ways-hits)`, and picked from those kept. The mazes are
`lib/nav/maze.inc`. A cut goes only where what it parts are still joined by way
of the other world, `(make-cut)`. Where the traps on the way leave none through,
those that shut it are taken off and the rest are kept, `(make-passed)`, so that
board is mended and not made again. What is met on the way, the slopes, the
winds, the crushers and the rest, is put where the solver says the way really
goes, and then walls are put across every way round each, `(make-forced)`, and
what is still off it is taken away, `(make-pruned)`, and again
from the way there is then, `(make-bare)`, but for one that shuts a shorter way. The way is gone along once
more with each pad working the once, `(board-once?)`. Of the first few that will do, six at
experience 0 and one less for each up to two at 4, the one whose way goes over
the most of the board is taken, and then the one that switches the most, no longer a way than its grade allows, `+plan_way`. `*board_grades*` is a line of numbers for each grade.

A stack is made to be gone down in one go: each level begins at the cell that
the hole of the one before is over, in the world that hole is open in,
`+board_exit_in`, which is of the name too. A board is asked for one way, to the
hole in that world, and a way that comes to it in the other has a switch more.

The solver goes breadth first over the cell, the world, the powers and the
switches left, what the ball weighs, and which way it runs if a pit is next; a cell come to
with fewer switches left than it was before is not gone on from. That is a
flood, `lib/nav/flood.inc`, that has what most steps do in a table and asks the
rules for the rest, `(solve-row)`. The same is asked
of it as you play, from where you are, with the pads that are spent left off,
`(board-less)`. With no way found, a try is lost only if there is none by
`(solve-loose)` either, where a ball may do all it can and not only what a level
may ask of it. What a step wants of a weight, `(play-suited)`, and so when the
bot is to use one, `(play-wants)`, is in `board.inc` with the rest of the rules.

The suite has the bot play the levels it makes with the real ball, so a way
found on paper is one a ball can go.

## To add to it

* **A pad**: a name in `+trick`, of `marks.inc`, a row of `*tricks*`, its sign in
  `thing.shader`, a row of `*happens*`, and what puts it on a level in
  `make.inc`. The solver and the bot have it from the row, unless it changes
  how the ball rolls, as a wind does.

* **A look**: a pixel shader that imports `theme.shader`, one for the room
  round it, and a line of `*themes*`, with its feel, the colour of its lamps, what a chip off its walls
  is of, by day and by night, what a knock on them sounds like, and what a ball on its floor does, a row of `*floors*`.
  Every look adds the light of the lamps to that from all round,
  `(lamps-at)`, and what shines takes a quarter of it. Each world of a level
  has its own lamps, on posts that are there in it, `(look-lamps)`, and only
  one world's are lit at a time: those of the one are out half way to the
  other, and then its own come up, `(look-lamps-lit)`. Two worlds that are the
  same have the same lamps.
  A level has two, one for each world, never the same but in a new player's
  first, dealt out so none comes again in a stack till all have been, `(board-looks)`: as one gives way to the
  other the floor is drawn by both shaders, the dark world's over the light's
  as far as that is come, `only_dark`. Its picture is made once, by a script such as
  `bake_steel.lisp`.

* **A sound**: its row of `*happens*`.
