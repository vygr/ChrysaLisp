# Day

```image
docs/reference/classes/Day.cwb
```

```code
(Day slider start slow [total]) -> day

where a day is as an app goes on, and the slider of it, of +day_steps
steps, that shows it and that a hand moves it by. It started at start,
and goes slow times slower than the app's seconds: of (day-state)'s
day, or one of its own, total long, once round
```

### :at

```code
(. day :at) -> at

where it was last, (:tick)
```

### :drag

```code
(. day :drag) -> day

a hand has moved its slider: it goes on from there
```

### :tick

```code
(. day :tick seconds) -> at

where it is so many seconds on from when the app began, and its
slider put there, unless a hand has had it in the last second
```

