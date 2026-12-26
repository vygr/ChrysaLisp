# Curves and Profiles

`lib/math/curve.inc` makes a closed curve on a plane, a line of samples
round a loop, and `lib/math/profile.inc` its heights. Drive's circuits are
made of them, `docs/apps/drive.md`; what is built along one is
`docs/lisp/mesh.md`.

A curve is two doubles, its xs and zs, the samples in turn round it.

```vdu
(import "lib/math/curve.inc")
(import "lib/math/profile.inc")
(bind '(xs zs) (curve-dense (curve-controls :knot 3 12 radius spread skew picks wander wide swell) 40 +double_1/4))
(bind '(xs zs step) (curve-resample xs zs (n2d 2)))
(bind '(xs zs step) (curve-round xs zs step (n2d 2) (n2d 15) 60 8 4000))
(bind '(txs tzs ks) (curve-ways xs zs step 12))
(defq hs (profile-make (length xs) step high grade crosses clears picks shape))
```

## Curves

*	`(curve-controls shape lobes n radius spread skew picks wander wide
	swell) -> ((x z) ...)`, control points round a `:loop`, a `:knot`, a
	Lissajous figure of so many lobes, one crossing fewer, or a `:ring`,
	twice round, crossing itself lobes times, each wandered by picks from
	0 to 1, `(iso-picks seed n)`.

*	`(curve-through keys sub) -> (doubles ...)`, an open curve through keys of
	any many numbers each, sub steps from one to the next: the cross sections
	of a hull.

*	`(curve-dense controls fine fine_most) -> (xs zs)`, the closed
	centripetal Catmull-Rom spline through them, no loops or cusps.

*	`(curve-resample xs zs most) -> (xs zs step)`, along the straights
	between samples, and `(curve-resample-spline xs zs most)` along the
	spline through them: a whole number of steps round, each a little
	under most.

*	`(curve-round xs zs step most least span look passes) -> (xs zs
	step)`, no sample turning tighter than least round: the stretch round
	one that does eased, its turn spread along it, then resampled.

*	`(curve-turn xs zs i)`, how sharp it turns at a sample, 1 over the
	radius, plus to the left; `(curve-ways xs zs step smooth) -> (txs tzs
	ks)`, the way along at each and its sharpness smoothed;
	`(curve-smooth? xs zs kink)`, no step turning more than kink, a cos,
	from the one before.

*	`(curve-grid xs zs cell)` and `(curve-near grid cell x z)`, the samples
	filed by place; `(curve-crosses xs zs grid cell far) -> ((i j) ...)`,
	where it crosses itself; `(curve-clear? xs zs grid cell gap far crosses
	near)`, whether parts far apart along it keep gap apart;
	`(curve-sine txs tzs i j)`, how squarely two samples cross;
	`(curve-apart i j n)`, how far apart two samples are round it.

## Profiles

*	`(profile-make n step high grade crosses clears picks shape) ->
	doubles`, the heights of a closed curve of n samples: waves round it,
	each a whole number of times round, as high as high, no steeper than
	grade and no crest or dip sharper than a radius; then the parts over and
	under each crossing bumped apart by just its clear, all found at once,
	the waves made less if the bumps make it too steep. shape is `(waves
	shortest radius crest less tries room share slope)`.

*	`(profile-steepest hs step)`, `(profile-sharpest hs step)`,
	`(profile-box hs w)` the running mean, `(profile-solve rows wants)` a
	few equations by elimination.

`tests/lib/math/curve.lisp` tests them.
