# Robots

`Robots`, in the demos, is begun and not done. It is to be robots made of a
bin of parts, that learn to use the bodies they are given, race over courses
made from a seed, and capture a core in teams:
[robots_design.md](../ai_digest/robots_design.md). What there is now is its
framework: the courses, the farm that makes them, and the eye, and a squad of a dozen
robots of joints and motors, no two of a kind, that go along them together, in a race
or as two teams on a battle ground. Half of them have had an evening of school, and
all are to have a night of it.

## The Window

| | |
|---|---|
| the name | a course's seed, or a battle ground's, any name; the same name is the same one for everybody |
| the number | its grade, 0 to 7, how long and how hard it is, or how large, and how many fight on it |
| `Esc`, or the first button | hold it, and let it go on; a second on it stops drawing, till what is seen is changed |
| a right click on one of the squad | that one is followed |
| a left click on one of the squad, or a tap | it is mended, whole again, even as it burns |
| a left click on a drone, or a tap | it is shot down |
| `1` to `9` and `0`, or the second button | which of them is followed, or the next |
| the third button | another race, or another match, now |
| the two buttons after it | a race, or a battle |
| a name on the board | that one is followed |
| the three buttons of the robots | walk, stand, or go limp, their motors let go of |
| the space bar | shoves the one that is followed, from one side and then the other |
| the three buttons of the eye | it follows a robot, tours the course by itself, or a hand moves it |
| `W` `A` `S` `D`, or the arrows | move over the ground, and the eye is then moved by hand |
| a drag, the right button's say, or a finger | turn round what is looked at |
| a click on the map, or a drag over it | the view goes there, and is then moved by hand; the start, and the blue base, are at the bottom of it, as in the view |
| the wheel, over the map too, or two fingers pinched | nearer, or further |
| the three buttons of the music | your Jukebox favourites, the one before, play and the next |
| the slider | the time of day, which goes on, and can be dragged |

Race or battle, the name, the grade, how many drones there are, the eye and whom it follows, the size, the music and the time of day are kept
in `robots.tre` of the user's folder.

## A Course

`apps/demos/robots/course.inc`. A course is a list of pieces, `(course-plan name
grade)`, a gate first and last and eight between them at grade 0, three more for
each grade. They are a flat, a ramp, hills, rubble, a pit and stairs at any
grade, and a gap, hurdles, a beam and a tunnel, one more of those from each of
the grades 1 to 4 on, the last a bridge to go under or over. Between them come corners, and climbs, a slope or steps.

* Each piece fills a square of 8 metres, and is flat where it begins and ends,
  so any may follow any. A corner turns the course across, or back along; it
  never doubles back, so no two parts of it are side by side.

* A square is at one of four levels, 1.2 metres apart, the ground solid under
  it. Only a climb goes to another, one up or one down.

* Each piece has a way for every one of the crew. A pit can be gone through, or
  round by its rim, which is narrower the harder the piece is. A bridge can be
  gone under, by those with room over their heads, `(piece-head piece)`, or up a
  ramp at either side, over it and down again.

* Rubble is boulders all over the square, small, then bigger, then small again, to
  be climbed, and a clear way through them that bends to one side and back,
  `(piece-bend piece)`. The middle of the course goes by that, `(course-at)`, so
  one that is steered along it is steered through.

* Nothing has a lip. A floor and the ground under it are as wide as each other, and
  a beam is a wall down to the ground, so that a foot that slips off a side can be
  lifted straight up again.

* Each is a record of its own, with who holds it and what has become of it, so
  that a piece can later be taken by a side, or change.

* A piece is made of boxes, `(piece-boxes piece)`, and nothing else. What is
  drawn is their faces, `(boxes-mesh boxes)`, and what a robot is to stand on
  will be the same boxes, so the two can not disagree.

* Every third square has a charge pack, a green cross that turns, `packs.inc`: one that
  is hurt and comes to it has half of what it can take back, and the pack is gone for
  twenty seconds. It is over the middle of a flat, and on any other square to one side
  where it begins, `(piece-pack piece)`. A battle ground has one at an end of each row
  of its squares and two in the middle row, as far from the one base as from the other.
  One that is hurt goes by the lane the next pack is in, the more so the more it is hurt,
  and one that is whole goes its own way. Before a beam a pack is in the middle.

* On a beam there is room for one at a time: one that has a mate just ahead of it,
  going its way, waits till that is on, `(. runner :wait mates)`. At a bridge none
  waits, as there they get by quicker and fall less with no queue. And a
  lane that has no floor in the square ahead is left before that is come to.

* The light's map is laid on the floor, `:floor` of `lib/gpu/shadows.inc`, so the shade does not
  crawl as the sun goes round, and the light is lifted above the day's own, which
  is low, for that and for the board to be seen by. The joints painted on a deck
  are never narrower than a pixel of it as it slants, so they do not break into
  dots on the far side of a hill.

## The Crew

`crew.inc` is who they are. Each is a body on legs of two parts, a motor at every
hip and knee, and at the end of each a foot or a wheel, held together by
`lib/physics/jointed.inc`. What they stand on is the same boxes the course is
drawn of, `(course-solids)`.

| | | Legs | Kilograms |
|---|---|---|---|
| 1 | the worker, No 7, a drum on its back | 4 | 21 |
| 2 | the stilts, tall, narrow and light, a head up on a neck | 4 | 12 |
| 3 | the crab, low and wide, under a shell of three plates | 6 | 18 |
| 4 | the bruiser, great shoulders and a small head sunk between them | 4 | 73 |
| 5 | the roller, a hull like a boat on four driven wheels | 4 | 25 |
| 6 | the tracker, on two tracks, three driven wheels in each, an eye on a mast | 6 | 36 |
| 7 | the hound, light, low and long, a head out before it, quick on soft legs | 4 | 16 |
| 8 | the launcher, the tracker's tracks under two big boxes of missiles | 6 | 41 |
| 9 | the buggy, on six fat wheels under a cage | 6 | 36 |
| 10 | the half track, a lorry, two wheels before and two tracks behind | 6 | 34 |
| 11 | the trike, light, four wheels in a diamond, one before and one behind each between two arms | 4 | 20 |
| 12 | the brawler, a deep hull hunched over two legs, an arm each side | 2 | 53 |

A kind is a `+frame`, no more than numbers: where its legs are and how long, what
each part weighs and meets the world by, how strong its motors are, and how it
goes. The kernels have it as a `+plan`, `(crew-plan kind)`, so the one pair of
shaders is the mind of all of them, and a new kind is one more frame and one more
look.

The tracker's legs are forks, a plate on each side of a track, which goes between
them however low it stands. Its tracks are looks: it is its wheels that bear and
drive it, and the links go round them as they ride up and down,
`lib/mesh/track.inc`, each side as far as its own wheels have rolled. Any one wheel
may have all of its side's motor, as a track gives it to those that bear.

`mind.inc` is what goes on in it, thirty times a second. It senses where it is on
its course, how it leans and goes, its legs, how hard its feet are pressed and how
high the ground is about it, `robot_sense.shader`, and where its mates are. A
network makes an act of that, fifteen numbers. Its motors trot, two legs across from each other at a time, and
the act is added to the trot: how far on and how high each foot is, how long and
how quick a stride, and how hard it turns, `robot_drive.shader`. One on
wheels rolls, and its legs carry it; a wheel in the middle of it goes as fast as those
at its sides do between them. One on two feet would fall: its toes push against the way it tips, and it steps on to catch itself. The network is a file for each kind in
`apps/demos/robots/nets/`, when there is one; with none the act is nothing, and a
trot does for the flats and the corners. At steps, gaps and pits it falls or gets no further,
and that is what it is to learn.

It does as it is asked, `(mind-ask mind pace [face])`: 1 is as fast as it can along
its course, less is that much of its trot's speed, 0 is to hold where it is and face
a way, and below 0 to back. What its act may do with its feet goes by that too, a
quarter of it as it holds, to keep its balance by. It senses its pace, and how much it carries, how hurt it is and where the next charge
pack is, `(mind-hurt)`. A net that learnt before it sensed all that is widened,
`(net-widen)`, and acts as it did till it has learnt more. Who asks is
not the legs' to know: a course now, and in the games to come a captain,
a network of its own, `docs/ai_digest/robots_design.md`.

`runner.inc` takes it along the course. One that has fallen gets up where it
lies, and one that falls there again, or gets no further for seven seconds, is put back
where it last stood well, a place it had come by: help never brings one on. As there is no
way round on a course, one three times in trouble at a square is put over it. One told to stand is asked to slow and then to hold where it
is, by its network, that keeps it on its feet. One that goes over the edge comes down on the
ground, `:aground?`, and that is the end of it, as if it were shot: it crumples,
burns and blows up. One that blows up, whatever for, begins the course again; one
mended on the ground before it does is back at its square. The line of status counts
the falls and the help, of the one that is followed.

## The Squad

`Squad` of `runner.inc` is some of them on the one course. Each is in a world of
its own, stepped by itself, with the parts of its nearest mate in it, sent there as
they are and as heavy as the mate is, `robot_squad.shader`: so they meet by the
boxes of their parts, climb on each other and push past, the light one giving way
to the heavy, and any number of squads can be stepped at once. One that is put back
on its feet is put to the side if a mate is in the way, and meets none of them till
it is clear of them all.

Each senses its mates as a bird of a flock does: how far off the nearest is and
how it goes, the middle of those near it and how that goes, and which way is away
from those too close. No rule of flocking moves them, and in the
school they earn nothing by it: they lose by a touch, and what they make of what they
sense is theirs to learn.

A course has seven lanes, `+lanes_many`, and each of them chooses one thirty times
a second, that which costs it least: by the mates ahead that get on slower than its
own trot, the more the nearer, and those beside it; by how much up and down there is
along it, or no floor; and a little by how far it is from the one it is in and from
the middle. It moves over to it, and where it is steered to is on that and not on
the middle of the course, so it goes round a slower mate, or a boulder, with the
network it has. In the school it pays a little for each metre it is out of its lane.
One that is too tall for a bridge ahead, `+plan_tall`, does not choose the lanes that
go under it, and it is put down at the foot of a ramp if it is put on that piece.

## The Race

`Race` of `race.inc`: they stand at the start for three seconds, two abreast, and go
three times round. Let go, one goes over from standing to its trot and what its net
asks for in half a second, `+going_rate`, so it sets off and does not leap. It is over once all are home, or a minute after the first is;
eight seconds later there is another, those who came in last at the front. One that
crosses the line is mended, one that is blown up begins that time round again, and
one that is helped over it has been round as well. It knows of no view.

The map in the top right of the view, `lib/nav/race_map.inc`, Drive's own, has the
course from above, a square a piece, its colour what kind of piece it is, the
lighter the higher; each of the squad on it a dot of its colour, the one you follow
bigger and ringed white, and the drones small and red.

It is a race the Telemetry app shows as it is run, on a tab of its own, `cast.inc`:
the order, how whole each is, its falls and the drones it brought down, what it has
shot, hit and been hit by, the map, and the last minute of the one you look at.

The board over the view has each of the squad always at the same button, in the
colours of its paint: its place in the race, `(. race :order)`, how often it has been
round and what the last took, then its time once it is home. The button of the one that is followed is much the lighter, and a name pressed is the one
followed. The best time of each is the tip of its name.

## The Battle

`arena.inc`, `ways.inc` and `battle.inc`. Two teams of six to twelve on a battle ground, each
with a glowing core on the pad of its base: get theirs, and bring it home.

A ground is made of a name and a grade as a course is, `(arena-plan name grade)`, of the
same squares, laid as a net and not one after another: three ways wide and five rows long at grade 0,
nine and thirteen at grade 7, `(arena-size grade)`, a base at each end, places to hide behind between the ways, and holes. The way down the middle is the
shortest and the hardest. Half of it is the other half turned right round, so neither
side has the better of it.

Each team is six at grades 0 and 1, eight at 2 and 3, ten at 4 and 5, and twelve at
6 and 7. They are picked from your squad by turns, those you have in it in the Telemetry
app, all of the dozen to begin with, blue one and red one, `(teams-draft name
grade)`: which team is first, and in what order they go, is the name's, so it is the same
match for everybody. Two of a class that are near of a weight go one after the other, so
the teams are even in light, medium and heavy, and no more than a sixth apart in weight.
Once all are gone they are all there again, and the team that was second is first, so
twelve a side of the whole dozen is the dozen against itself, and a squad of one is that
one against itself. A race is of your squad as well, and no others.

* One that comes to the other team's core picks it up, and has half its health back for
  that, wherever the core lies. It rides over the one that has it. Carried over
  its own start line that is one scored, the core is back on its pad, and who brought it
  is whole again. Three is the match, and eight seconds later there is another:
  no shot of the last is in the air, every charge pack is there, and the line under
  the picture says how many matches each has won.

* One that is shot down leaves the core where it is, and there it stays till another of
  its team takes it on: the core's own team can guard it there, but not put it back. One
  that goes over the edge with it loses it: the core is back where it began.

* One that is blown up is back after a few seconds at its own place on its team's start
  line, whole. One that falls gets up where it fell,
  and if it is in trouble there again it is put back where it last stood well and goes
  another way. No help brings one nearer to where it is to go, with a core or without. One
  four times in trouble at a square burns out there, and is back on its start line, its
  core left where it was. Each can take several times what
  it can in a race.

* The quickest third of a team attack, the third that can take the most defend, going round
  where their core is, on its pad or where it lies, and at any of the others that comes
  near it, and the rest go with those who attack. With their own core carried off those
  who defend go after it, and some of the rest.

* One that is badly hurt goes for the nearest charge pack there is, unless it has a core.

* Each team shoots at the other, and at the drones, which are nobody's, amber, and shoot
  at both. The hand from above works as it does in a race, for either team: a left click
  mends a robot, or brings down a drone.

No new brains were needed: a robot is given a course of its own, a list of squares from
where it is to where it is to go, `(. arena :route)`, each turned the way it goes over it,
and another whenever where it is to go moves to another square, `(mind-route)`. Each
likes one lane better than another, by chance, so they spread. What each is to do is a
rule, `(. battle :orders)`, and what is learnt goes on from that.

### Whom To Shoot At

Whom a robot's guns are on in a battle is a small network's to say, the threat controller, which
knows nothing of its legs. It is a chooser, `lib/nn/chooser.inc`: it sees the whole of
the battle first and then says what each it may shoot at is worth, so three by a core are
more than three times one. Both teams share the one, as all the crew do. It is a file,
`apps/demos/robots/minds/threat.tre`, `(threat-read)`, and where there is none the guns
are on the nearest.

Each of the others, and each drone, is told as a `+rival`, `threat.inc`: how far off it is
and is it in sight, how near its end, its bolts and its missiles, 0 if there is none or it is
spent, how near it is to either core, has it ours, who is with it, who is on it and is it on
me; and of the robot itself how hurt it is, its own charges, and is it to attack, escort or
defend. Two worths come of that, `threat_net.inc`, one for bolts and one for missiles. Each gun
is on the one worth most of those it can reach and see, and one worth 0 or less is not shot at.
How it aims and when it fires is still a rule.

It learns by whole battles that no one sees, `bout.inc`, a dozen at once:

```vdu
lisp -r (import {apps/demos/robots/minds_train.lisp}) (minds-train 3600)
```

It earns by the harm its guns do, by who is done for, and most by one who had our core. It
plays itself, those it was before, and those with no network, and every so often it is
measured on grounds it never learns on, each ground twice, once as either side. In 240
battles on other grounds again, against robots that shoot at the nearest, it brought home
83 cores to 51, and 779 were done for by it to 533, 2026-12-29.

The board has a row for each team, or two of a team of more than six, in its colour, with what each robot is at; the line of
status the score; and the map both teams, the drones, and the cores, ringed white.

## The Drones

`drone.inc` is what flies about them, as many as the toolbar's second number says,
the other side's in a game. One comes in from far off, from any
side, then holds, drifts from place to place or goes round the squad. As a battle
starts they are there already, spread evenly over the ground, each over its own
share of it, `(. swarm :share which)`, and go to the robots from there. It has four
fans, and can only be pushed the way they face: so it leans to go, rears back to
stop, banks as it turns, and at a steady speed leans a little against the air. It keeps clear of the others, of the
robots, and of the course and its lamp posts, `(course-world)`, a world of
`lib/physics/world.inc` it asks what is near where it is and where it will be, and
it goes nowhere that has something in the way. It looks at
the one nearest it, and has a gun slung under it.

Its fans are heard, a quiet buzz, louder the nearer the eye is and from the side it
is on, higher and louder as it pushes harder: `(. drones :heard)`.

One that has taken all it can is shot down, or by a click: sparks fly off it, and
from then on it is a box of the physics, that tumbles down over the course. Once it
lies still it smokes and burns, and then blows up in shards of its own paint,
`lib/gpu/blasts.inc`, and another comes in for it. Wind the number of them down and
one is picked at random and goes the same way, and none comes in for that. They are
painted by whose they are, a `+side`.

## Their Guns

`arms.inc`. A robot is a body, a `+crew`, and what is fitted to it. Each body has
its places for a gun, `+crew_mounts`, one on its back, or two, out from its sides as
arms are or side by side on its deck, and any weapon goes in any of them that is no
heavier than the body is, `+crew_class`:

| | bodies | weapons |
|---|---|---|
| light | worker, stilts, hound, trike | one light gun, two together, a pod of missiles |
| medium | crab, roller, buggy, half track | a lance, one heavy gun |
| heavy | bruiser, tracker, launcher, brawler | two heavy guns together, a big box of missiles |

So a heavy one may have a pair of light guns, and a light one no cannon. What each has
if nothing is said is `+crew_fits`: the hound a pair of guns and a pod side by side on its
saddle, the brawler cannon and missiles. A squad is a list of `(kind [weapons])`,
`+squad_first` the one the app has, `(Squad course members)`. A network is of a body
alone, so what is fitted to it can be changed and it goes as it did.

Each gun turns and tilts by itself, whichever way the legs go, with an aim and a charge
of its own. The missiles turn after what they are sent to, and leave a trail as
Fleet's do, by `lib/gpu/trails.inc`, as big as they are. A drone's gun is small
and slow to load, so they do best as a pack. A weapon is a row of numbers,
`+weapons`: how fast it turns, its charge, how fast it flies, how wide its shot is, how hard that knocks
what it hits and how hard it kicks. What a shot takes off what it hits is by how big
round it is, `(gun-harm)`: 1 a light bolt, twice that a pair, two and a half a heavy
one, near five a pair, between three and four a pod's missile, and between five and six
a big one.

Each is a battery of `lib/physics/battery.inc`, Fleet's, with a field of fire made of
the meshes of what it is on, so none shoots its own head, whichever way that is turned, or its beacon, or a drone its own fans; and of two guns on one body each
has a field of its own, that has the other in it whichever way that is turned.
A `Gunner` has one: it takes the nearest it can turn to and see, or in a battle the one worth
most, as above, leads it by how fast
it goes, and fires once it is on it. Its charge is
`lib/gpu/charge.inc`'s, as in our other demos: a few shots spend it, and it waits till
that has come back. The bars at the top of the view are of the one you follow: its
bolts from the left, its missiles from the right, and in the middle, blue, how whole
it is. On a course the drones take the
robot you follow to be a little nearer than it is, in a battle they favour no one.

Each of the squad can take so many hits, `+crew_armour`, the bruiser the most, and
the toolbar and the blue bar say how whole the one you follow is. One that is hurt smokes, then it
burns, and at the last it goes limp, blows up in shards of its own paint. For two
seconds there is none of it, and the eye stays to see that; then it is back at the
start line, whole. One that crosses the finish is mended too, and goes round again.

`fight.inc` is the two sides at it: `(. fight :step dt)`, and what came of that is
`(. fight :deeds)`, a gun fired, a shot that struck, a drone or a robot brought down, for the
app to show and to be heard. It knows of no view. The
squad's bolts are blue, the drones' red, and in a battle the blue team's bolts and
missiles are yellow, the red team's green and the drones' red, `(Shots colours)`. They, the missiles' motors, the fires and
the blasts light all that is round them, `lib/gpu/shaders/lights.shader`.

## Their Looks

`looks.inc` is what each is seen as, working droids of our own: their paint worn
through at the edges, a number on their flanks, bearings, pistons, hoses and
rivets, and a lit eye. Each mesh is about the middle of a part, so it can be made finer and
nothing changes of how it walks. `droid.inc` puts it together. Three things move
of themselves, worked out as it is drawn from how its parts are: a piston behind each knee, its rod as long as
is left, and its head, that looks where it is steered to, nods as it goes, and
hangs as it lies or is limp. It is bones, a `Rig` of `lib/physics/bones.inc` as
Armour's mechs are, those of its parts held where the physics has them, and each
bone an instance of its mesh, so any number of a kind are a draw a mesh. Each foot
is a cup on the ball of an ankle, a part of its own that bears him: a real ball
joint, that leans as far as the ball lets it, and a soft motor. The leg works out
the hip, the knee and the ankle at once, `robot_drive.shader`, the ankle to keep the
sole as level as his body, and as it is soft it lies as the ground does. On a flat
floor he goes as fast as his stride and his rhythm say. What he meets the world
by is the boxes of his frame, 19 of them, that lie along his meshes: his hull, the
drum on his back, his head and jaw, the bearings of his hips, his legs and his
soles, the soles of rubber that grips and the rest of steel that slides. His own legs
meet each other, and his body, by them. `droid_lit.shader` is
its paint, rust, dents, dust, steel with the sky in it, and the eye, that is lit
from inside, day and night.

## The School

`school.inc`. Some three thousand robots at once learn on the GPU, by
`lib/nn/rl_gpu.inc`, in squads of one of each kind, each kind a network of its own
and each squad on a course of its own among many, half of them from its end to its
start, so they meet as well as catch each other up, their bodies
stepped by `lib/physics/jointed_gpu.inc`. The two shaders of the mind are the same
ones: in a game they are native code for the one robot, in the school they are the
GPU's for all, so what is learnt there is what is done here.

It earns a metre for a metre, a treat for each piece it clears, and loses by a fall and
by each moment it touches a mate. It senses its mates, and is paid nothing for being near them. One whose trot is slow earns more a metre, by its own pace, else it would do
better to stand, and learn to. What it tries is a little off what it thinks best,
less so for those on two feet, that are soonest down by it. Its courses have every kind of piece in them, in eight levels from next to
nothing, a gap of no width and a stair lower than a walker's step, to as hard as they come, a gap as wide as a long step,
for none of them can leap, and it starts on any piece of
them, so none is met less than another, or where one of its
mates is. Three in ten times it is put down
facing any way, up to nearly right round, to learn to turn. Now and then it is shoved, where a gun on its back would kick. Half of them
carry something, up to two fifths of what their body weighs, and half of them are
asked for less than all they can, to hold and face a way, to go slower or to back,
and earn then by how near they do to that. What is asked changes every two or three
seconds. `(school-exam)`
has them each try one piece alone, no chance in it, or all of a squad a course at once,
half of them from each end of it, and each to go four pieces on through the others. It
says of each kind how many cleared it, fell or were stuck, and the best is chosen by
both of them.

`train.lisp` runs it, on a machine with a GPU. The Telemetry app starts it,
`train_task.lisp`, shows it as it goes, and stops it: its Robots training
tab, and the record button. Or by hand, for so many seconds:

```vdu
lisp -r (import {apps/demos/robots/train.lisp}) (robots-train 28800)
```

It goes on from where the last left off, kept in `cache/robots/`, the time before
beside it, or from those of the game if nothing is kept, which then sit the exam
first, to be bettered. One of the crew that is another robot than it was then begins
anew, with nothing of the old one's, the rest as they were. Those that have learnt something begin at the slowest rate,
which soon finds its own. Every few minutes
each kind sits an exam, always on the same pieces, from the middling levels and the
hardest, and is offered, in `cache/robots/new/`, if it is better than ever before, by
the pieces it cleared, three parts, and how well it did as it was asked, one. The
training only offers: those of the game, `apps/demos/robots/nets/`, are the user's to
change, in the Robots tab of the Telemetry app, `brains.inc`.

`rows.inc` has the names that the shaders and the Lisp share: where each thing it
senses, does and keeps is in its row. No number of a row is written in either.
`marks.inc` has what a box, a `+skin`, and a face of the crew, a `+hide`, is made of.

## The Night

As the day goes down the course lights itself, `(course-lamps)`: floodlights
under each gate, warm lamps on posts from the ground, by turns at the one side
and the other and on the outside of every corner, stripes that glow, and a light
in each robot's head that goes where it looks. Each has a beacon on its back too,
an amber lamp that turns, on by day a little: `(droid-lights)` says where the two
are, and all of the squad's light all there is, by `(beacons-as)`. Each piece, and each square of the
ground by it, is given the four lamps nearest it as the course is laid, by
`lib/gpu/lights.inc`, so a longer course costs no more a pixel. They cast no
shade; that is the moon's. No robot can walk into a post: they stand off the
side of the course.

## The View

From a corner of the squares, high up and far off, by a long lens: near things
and far ones are much of a size, as on a board, with a little perspective, so
how high a step is can be seen and which is the nearer. `+spread_y` of
`app_impl.lisp` is how long the lens is.

A finger is the mouse to the app and two are the wheel, by
`lib/gui/touch.inc`, for any app that reads the mouse in its own loop.

## Bodies On Other Nodes

What a robot does in a step, its mind and then its body, `(robot-on)` of `mind.inc`,
needs nothing of the others but the parts of its nearest mate, that are put in what
it goes on from first. So `bodies.inc` has them worked out on up to eight other nodes,
by `body.lisp`, `Keepers` of `lib/task/keepers.inc`. Each has the same robots each
time, and is sent one message a step: how they are now, and, the once, how they are
made, their course and what they stand on. What comes back is to the bit what it would
have been here.

A squad's step is `(:ask)` and `(:take)`. The app takes what it asked as the last frame
was made, works out the rest, the guns, the drones, the rules, asks for the next, and
draws while the others are at it. On a machine of one node, or for one not answered in
time, the app does it itself.

The ground and the robots are drawn as instances, `robot_vertex.shader` and
`droid_vertex.shader`: where each is, its lamps and its paint. A ground is two draws
whatever its size, and robots of a kind are a draw a mesh, whatever side they are on.
24 robots and 8 drones at grade 7 were 9 frames a second on an M4 before both, and are
57 with the window as big as it goes.

## The Farm

`jobs.inc` and `child.lisp`. A piece is a job, asked for by the course's name and
grade and which it is of it. The children are on this machine's other nodes, in
the background; they go when there is nothing for them, and come back with the
next work. A course that is asked for stays off show till all its pieces have
come, the last one drawn meanwhile, and the line of status says how many are
still being made. The trainings are to be jobs of such a farm too.
