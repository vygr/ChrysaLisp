# Plan

`lib/race/plan.inc` draws a circuit seen from above, a race's plan, on a
canvas at any size, and its cars as dots on it. A plan is data, so a game
makes it of its circuit, draws it, and sends it to any that watch its race,
which draw it the same: Drive's map in its corner and the Telemetry app's
map are one plan drawn by one piece of code.

```vdu
(import "lib/race/plan.inc")
(defq fit (plan-fit plan width height 10.0))
(plan-draw canvas plan fit)
(plan-dot canvas fit x y 0xffe03030 0xff202020)
```

## A plan

```code
(:plan width height layers [corner])
```

Its width and height in metres, its corner at 0 0, and its layers in the
order drawn, each one of:

* `(:fill argb path)`: the path filled.

* `(:stroke argb metres pixels least join cap path)`: the path stroked
  metres wide at the plan's scale, and pixels more, never less than least
  pixels, each a fixed; join `:round` or `:miter`, cap `:round`, `:butt` or
  `:square`.

Each path is fixeds, metres, x then y. A plan may end with where its
corner is in the world it was made of, so its maker can place things on
it.

## Drawing

* `(plan-fit plan width height margin) -> fit`: the plan fitted into a
  canvas, its shape kept, in the middle, margin pixels round it.

* `(plan-draw canvas plan fit)`: each layer drawn.

* `(plan-point fit x y) -> (x y)`: a place on the plan, metres, on the
  canvas.

* `(plan-dot canvas fit x y argb rim [size])`: a car, a dot of its colour
  ringed in rim, size times as big.

## A map in a corner

`lib/race/map.inc` has `(Minimap)`, a plan in the top right over a game's picture, a
third of its height, on a dark back that fades into it, with where all there is of the
race is drawn over it: Drive's map and Robots'.

* `(. map :plan plan lo)`: the plan it shows, and where in the world its corner is,
  x and z.

* `(. map :place backdrop size) -> :t | :nil`: on show over a picture of a size, in
  front of all on its backdrop; again when that is another size. `(. map :hide)`: off
  it.

* `(. map :clear)`, `(. map :dot x z argb [rim size])`, `(. map :show)`: the dots
  taken off, one put on at a place of the world, and all of them shown.
  `(. map :point x z)` is a place on it, for what else is to be drawn on the canvas
  `:clear` gives.

* `(. map :on_picture id rx ry) -> :nil | (rx ry)`: where on the picture a pointer
  over the map is.

`(map-canvas px)` and `(map-back canvas size)` are such a canvas and such a back, for
another thing over the picture.

Drive's circuits are made into plans by `apps/demos/drive/plan.inc`,
(circuit-plan): the gravel traps, the road with its edge, the bridges
edged red, the tunnels dim and dashed, the kerbs, the road over at each
crossing drawn again on top, and the start.
