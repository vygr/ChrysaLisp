# Triangulate

`lib/math/triangulate.inc` cuts a polygon with holes into triangles. Loom
makes each sector's floor and ceiling so, `docs/apps/loom.md`: the rings
of corners round a sector, cut into triangles of those corners, so two
sectors on either side of a line meet along it whole, at its own corners,
no crack between them.

```vdu
(import "lib/math/triangulate.inc")
(tri-rings xs ys rings) -> nums
(tri-area xs ys ring) -> double
(tri-turn xs ys a b c) -> double
```

## Rings

The points are two doubles, `xs` and `ys`, a point by its index. A ring is
a nums of the indices of its points in turn, closed, its first point not
again at its end. An outer ring goes counter clockwise, x right and y up,
a hole clockwise: `(tri-area)`, twice a ring's area, is over 0 for an
outer and under it for a hole.

`(tri-rings xs ys rings)` gives the triangles, three indices each, each
counter clockwise. A hole goes to the least outer it is in, one in none is
left out, and the holes are taken rightmost first.

## How

*	**A hole is bridged into its outer.** From the hole's rightmost point a
	line goes right to the nearest edge of the ring; the point of that edge
	furthest right is joined to it, unless a corner of the ring that turns
	in is inside the triangle that makes, then the one of those the line
	turns least to, as Eberly has it. The ring then goes out along the
	bridge, round the hole, and back. A line that meets a corner exactly
	joins to that corner. A point in the ring more than once, where an
	earlier bridge left and came back, is joined at the one whose corner
	the hole's point is inside.

*	**A hole that touches its outer** at a corner of both is joined there,
	with no bridge, at the corner the hole goes on into.

*	**Then ears.** A corner that turns left, with no other point in its
	triangle and no edge of the ring across its new side, is cut off, till
	three are left. A point at the same place as a corner of the triangle
	is not counted in it, so bridges and touches cut cleanly.

*	**A ring that will not close to ears**, its points in a line or
	crossing itself, is cut at a corner in a line, else the one that turns
	most, so it always ends.

No point is made: every triangle is of the points given, so rings that
share an edge are cut to triangles that meet along it. `tests/lib/math/
tests/lib/math/triangulate.lisp` holds it to the area of each shape, every triangle
counter clockwise, with holes, touching holes, holes bridged to an earlier
bridge, and lines that meet a corner. Over the 24879 sectors of Freedoom's
levels, the triangles of every one come to the area of its rings exactly.
