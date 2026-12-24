# Budget

```image
docs/reference/classes/Budget.cwb
```

```code
(Budget loose_most parts_most [go_most]) -> budget

of a scene: how many things may be loose in it, how many parts in all,
loose or yet to be, and how many of those over go a sweep
```

### :busy

```code
(. budget :busy) -> num

how many parts there are in the scene, loose or of what is open, as
of the last sweep
```

### :over

```code
(. budget :over parts) -> num

how many parts have to go before what is of so many can be opened,
and all of it come apart, 0 if it can be now
```

### :room?

```code
(. budget :room? parts) -> :t | :nil

can what is of so many parts be opened, and all of it come apart
```

### :sweep

```code
(. budget :sweep wrecks near far [fnc]) -> budget

every wreck swept, each (wreck masses), the masses that are open, by
number, or :nil for all: (. wreck :clear_far near far over),
what is over from the one with the most loose, and the counts of all
of them kept. (fnc i) is called before each, for an app whose way of
seeing it, (:looked), goes by which it is
```

