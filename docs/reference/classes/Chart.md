# Chart

```image
docs/reference/classes/Chart.cwb
```

## Figure

```code
(Chart width height title [invert fmt window step_fmt]) -> chart

a chart of that size, its top left at 0 0, titled: invert the lower
values at the top, fmt a value as words, (str) if none, window the most
steps shown, +chart_window if none, step_fmt a step as words, (str) if
none, a round said by the step it ended at say
```

### :draw

```code
(. chart :draw canvas dt) -> :t | :nil

the scene it is in gone on by dt and drawn on the canvas, cleared, if
it was given new lines or any of the scene is moving: :t if it drew.
A dt past its easing draws it as it will be
```

### :set

```code
(. chart :set series [span range name]) -> chart

its lines, series each (id colour points [dim]), points ((step value)
...), dim drawn faint, anything more passed over; of the steps of
span (first last), or of all
the points, at most its window of them, the last last; to range (lo
hi), or that of what is shown, (chart-range), and a little more;
name what the steps are, said at its foot
```

