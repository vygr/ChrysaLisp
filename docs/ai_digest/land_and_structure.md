# Land and What Is Built

How a world of built things and land is made so that it is right
everywhere, not only where someone looked, and how a fault in it is found
and judged. Drive is the case, `docs/apps/drive.md`, its build in order;
the library it uses is `docs/lisp/mesh.md` and `docs/lisp/curve.md`.

## Structure decides, the land fills

The road and everything built along it are made first, of the seed alone,
and never change. The land comes last and decides nothing: it is filler
between what is built, meeting each edge it is given.

The other way round, land that decides, ties every built thing to every
hill: a bridge would have to look at the land to know how long to be, and
the land at the bridge to know how high, and a change to either moves the
other. With the structure first, each built thing is right by itself, and
the land has one job.

So a fault in the land is fixed in the land. Furniture is never added or
reshaped to hide one: in theory any furniture should work, and if the land
cannot meet it, that is the land's fault to fix.

## Bounds, not switches

The land is not told what to be at a place by a rule picked for that
place: under a bridge do this, by a tunnel that. Each sample of road says
what it wants of every place its slab reaches, a ceiling and a floor, and
the place takes the lowest ceiling and the highest floor of all of them.
The seeds are then spread at the land's slopes, so nowhere is it steeper,
and fitted.

Combinations need nothing of their own. A bridge, a tunnel and a crossing
in one chunk each write their own bounds, and the land between them comes
out of the same rule as anywhere. Where two roads leave no room for a
slope between them, the land is held to the lower: that place is a
junction's, a structure's to take, a matter for planning the track, not
for the land to settle.

A switch, a line where one rule hands over to another, is a step in the
land waiting to be found. Bounds have no line.

## One source for every height

Every height of a mesh comes from the one grid. Two grids of the same land
made two ways never quite agree, and where both are used side by side the
difference is a spike, a shelf or a hole. Consistency is what makes the
mesh tools predictable: what one tool makes, the next can rely on.

Every value is a function of the seed and the place, never of the chunk
or its cell: so every level of detail is the same land, neighbouring
chunks agree at their border to the millimetre, and any child on any
machine makes the same chunk.

## No hairs

No tool makes two vertices a hair apart, or a triangle a hair wide. Two
points within a centimetre are the one point; a place of the grid within a
centimetre of a cut is on it, the cut's points there its own; a cut is moved
a few centimetres so it keeps clear of the grid's places where it can. A hair is not seen as itself, but as a crack, a dark speck,
a triangle lit the wrong way, and the next tool, a morph or a reduce,
makes it worse.

## Judging a fix

* Measure the cause to the line of code before naming it. A picture says
  where to look, not why.

* Find faults by a scanner, not by driving: measures of a mesh,
  `lib/mesh/check.inc`, run over every chunk of thousands of circuits, a
  line a fault with where it is and how bad.

* Look into a fault as soon as it shows, while the scan goes on. When the
  cause is found and the fix works, stop the scan and start it again with
  the fix.

* Keep a fix only if its counts drop across the circuits and it is
  general, a technique that works over a wide area, not a one-off for one
  place. A change that does not fix what it was for comes out at once, so
  changes whose effect nobody knows do not pile up.

* Not every count is a fault: a hill steeper than a threshold is a hill,
  and the aim is not flat land. A pop that comes of distance alone, what
  can not be drawn at that range, is a limit, said plainly.

* See it as the app draws it: a view grabbed from the app on a hidden
  desktop, set up from the telemetry the app keeps of what it saw, not a
  picture drawn another way.
