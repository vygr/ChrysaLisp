# Robots

`Robots`, in the demos, is begun and not done. It is to be robots made of a
bin of parts, that learn to use the bodies they are given, race over courses
made from a seed, and capture a core in teams:
[robots_design.md](../ai_digest/robots_design.md). What there is now is its
framework: the courses, the farm that makes them, and the eye, and a plain robot
of joints and motors that walks along them. It has learnt nothing yet.

## The Window

| | |
|---|---|
| the name | a course's seed, any name; the same name is the same course for everybody |
| the number | its grade, 0 to 4, how long and how hard it is |
| `Esc`, or the first button | hold it, and let it go on |
| the three buttons of the robot | walk, stand, or go limp, its motors let go of |
| the space bar | shoves the robot over, from one side and then the other |
| the three buttons of the eye | it follows the robot, tours the course by itself, or a hand moves it |
| `W` `A` `S` `D`, or the arrows | move over the ground, and the eye is then moved by hand |
| a drag, or a finger | turn round what is looked at |
| the wheel, or two fingers pinched | nearer, or further |
| the three buttons of the music | your Jukebox favourites, the one before, play and the next |
| the slider | the time of day, which goes on, and can be dragged |

The name, the grade, the eye, the size, the music and the time of day are kept
in `robots.tre` of the user's folder.

## A Course

`apps/demos/robots/course.inc`. A course is a list of pieces, `(course-plan name
grade)`, a gate first and last and eight between them at grade 0, three more for
each grade. They are a flat, a ramp, hills, rubble, a pit and stairs at any
grade, and a gap, hurdles, a beam and a tunnel, one more of those from each of
the grades 1 to 4 on. Between them come corners, and climbs, a slope or steps.

* Each piece fills a square of 8 metres, and is flat where it begins and ends,
  so any may follow any. A corner turns the course across, or back along; it
  never doubles back, so no two parts of it are side by side.

* A square is at one of four levels, 1.2 metres apart, the ground solid under
  it. Only a climb goes to another, one up or one down.

* A pit can be gone through, or round by its rim, which is narrower the harder
  the piece is.

* Each is a record of its own, with who holds it and what has become of it, so
  that a piece can later be taken by a side, or change.

* A piece is made of boxes, `(piece-boxes piece)`, and nothing else. What is
  drawn is their faces, `(boxes-mesh boxes)`, and what a robot is to stand on
  will be the same boxes, so the two can not disagree.

* The light's map is laid on the floor, `(sun-lens-floor)`, so the shade does not
  crawl as the sun goes round, and the light is lifted above the day's own, which
  is low, for that and for the board to be seen by. The joints painted on a deck
  are never narrower than a pixel of it as it slants, so they do not break into
  dots on the far side of a hill.

## The Robot

`plain.inc` is a body with a head and four legs of two parts, a motor at each hip
and knee, 19 kilograms, held together by `lib/physics/jointed.inc`. What it
stands on is the same boxes the course is drawn of, `(course-solids)`.

`mind.inc` is what goes on in it, thirty times a second. It senses where it is on
its course, how it leans and goes, its legs, how hard its feet are pressed and how
high the ground is about it, `robot_sense.shader`. A network makes an act of that,
eleven numbers. Its motors trot, two legs across from each other at a time, and
the act is added to the trot: how far on and how high each foot is, how long and
how quick a stride, and how hard it turns, `robot_drive.shader`. The network is
`droid.tre`, when there is one; with none the act is nothing, and a trot does for
the flats and the corners. At steps, gaps and pits it falls or gets no further,
and that is what it is to learn.

`runner.inc` takes it along the course. One that has fallen is put back at the start of its square, and one that
falls twice there, or gets no further for seven seconds, is helped to the next.
The line of status counts both.

`droid.inc` is what it is seen as, a working droid of our own: its paint worn
through at the edges, a drum on its back, a number on its flanks, and one big eye
over a jaw. Each mesh is about the middle of a part, so it can be made finer and
nothing changes of how it walks. Three things move of themselves, worked out as
it is drawn from how its parts are: a piston behind each knee, its rod as long as
is left, and its head, that looks where it is steered to, nods as it goes, and
hangs as it lies or is limp. It is bones, a `Rig` of `lib/rig/bones.inc` as
Armour's mechs are, those of its parts held where the physics has them, and each
bone an instance of its mesh, so any number of robots are seven draws. Each foot
is a cup on the ball of an ankle, a part of its own that bears him: a real ball
joint, that leans as far as the ball lets it, and a soft motor. The leg works out
the hip, the knee and the ankle at once, `robot_drive.shader`, the ankle to keep the
sole as level as his body, and as it is soft it lies as the ground does. On a flat
floor he goes as fast as his stride and his rhythm say. What he meets the world
by is `+body_shapes` and those after it of `plain.inc`, 19 boxes that lie along his
meshes: his hull, the drum on his back, his head and jaw, the bearings of his
hips, his legs and his soles,
the soles of rubber that grips and the rest of steel that slides. His own legs
meet each other, and his body, by them. `droid_lit.shader` is
its paint, rust, dents, dust, steel with the sky in it, and the eye, that is lit
from inside, day and night.

## The School

`school.inc`. Some two thousand robots at once learn on the GPU, by
`lib/nn/rl_gpu.inc`, each on a course of its own among many, their bodies
stepped by `lib/physics/jointed_gpu.inc`. The two shaders of the mind are the same
ones: in a game they are native code for the one robot, in the school they are the
GPU's for all, so what is learnt there is what is done here.

It earns a metre for a metre, a treat for each piece it clears, and loses by a
fall. Its courses have every kind of piece in them, in eight levels from next to
nothing, a gap of no width, to as hard as they come, and it starts on any piece of
them, so none is met less than another. Now and then it is shoved. `(school-exam)`
has them each try one piece, no chance in it, and says of each kind how many
cleared it, fell or were stuck.

`rows.inc` has the names that the shaders and the Lisp share: where each thing it
senses, does and keeps is in its row. No number of a row is written in either.

## The Night

As the day goes down the course lights itself, `(course-lamps)`: floodlights
under each gate, warm lamps on posts from the ground, by turns at the one side
and the other and on the outside of every corner, stripes that glow, and a light
in the robot's head that goes where it looks. Each piece, and each square of the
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
`lib/events/touch.inc`, for any app that reads the mouse in its own loop.

## The Farm

`jobs.inc` and `child.lisp`. A piece is a job, asked for by the course's name and
grade and which it is of it. The children are on this machine's other nodes, in
the background; they go when there is nothing for them, and come back with the
next work. A course that is asked for stays off show till all its pieces have
come, the last one drawn meanwhile, and the line of status says how many are
still being made. The trainings are to be jobs of such a farm too.
