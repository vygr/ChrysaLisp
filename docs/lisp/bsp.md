# Binary Space Partitions

`lib/math/bsp.inc` is a tree of lines on a plane, each cutting what is under
it in two, down to the leaves, each a convex piece of the plane, a cell. It
says which leaf a point is in, the leaves in the order a point sees them,
and the cell of each leaf. A level of a game made by a node builder
is one, its nodes and subsectors: Loom reads them so, `docs/apps/loom.md`,
its floors the cells, and what a player stands on the leaf it is in.

```vdu
(import "lib/math/bsp.inc")
(defq bsp (list lines kids root))
(bsp-leaf bsp x y)
(bsp-order bsp x y)
(bsp-cells bsp (list x0 y0 x1 y1))
(bsp-cut poly x y dx dy)
```

## A Tree

A bsp is `(lines kids root)`:

*	`lines`, a doubles, four numbers a node: a point its line goes through
	and its way along, `x y dx dy`.

*	`kids`, a nums, two numbers a node: what is in front of its line and
	what is behind, each a node by its index, or a leaf by `(bsp-leaf-kid
	leaf)`, a number under 0, `(bsp-kid-leaf kid)` the leaf again.

*	`root`, the kid the tree starts at: a node, or a leaf for a tree of
	one leaf.

The front of a line is its right, looking along it, and its back its left.
A point on the line is of its back. This is the way a node builder for
the levels of a game of the WAD kind has it, so its nodes are a bsp as they
are.

## Asking It

*	`(bsp-front? lines node x y) -> :t | :nil`, a point in front of a
	node's line.

*	`(bsp-leaf bsp x y) -> leaf`, the leaf a point is in, down the tree from
	its root, the side of each line it is on.

*	`(bsp-order bsp x y) -> nums`, every leaf, in the order a point sees
	them: at each node the side the point is on before the other, so no
	leaf is behind one after it, as seen from there. It is not by how far:
	a leaf far off on the point's side of a line comes before one just over
	it.

## Cells

*	`(bsp-cut poly x y dx dy) -> doubles`, what of a convex polygon is in
	front of a line: its corners `x y` in turn, counter clockwise, a corner
	within `+bsp_on` of the line kept, and one made where an edge crosses
	it. Two corners within `+bsp_on` of each other are the one, so no cell
	has a hair of an edge. Empty if less than three corners are left, or it
	was empty.

*	`(bsp-cells bsp box) -> (doubles ...)`, the cell of each leaf, by its
	index: the box, `(x0 y0 x1 y1)`, cut by each line on the way down to it,
	the side the leaf is on. A leaf with none of the box has an empty one.

A cell is all of the plane the leaf has, so a leaf of a level that goes up
to a wall goes on past it to the next line of the tree: Loom cuts each cell
again by the segs of its subsector, the lines it is bounded by, to its
floor.

`tests/math/test_bsp.lisp` holds a tree of three leaves to each of these.
