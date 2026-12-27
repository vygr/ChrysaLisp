# Keepers

```image
docs/reference/classes/Keepers.cwb
```

```code
(Keepers path many) -> keepers

so many children of the task at path, (keeper-child)
```

### :ask

```code
(. keepers :ask keys bodies) -> keepers

each of those, (:up), asked its own
```

### :close

```code
(. keepers :close) -> keepers

all of them told to go
```

### :take

```code
(. keepers :take patience) -> (:nil | str ...)

what each that was asked last answers, :nil for one that has not in patience us
from now
```

### :up

```code
(. keepers :up) -> (key ...)

those that are there to be asked now, by their keys; one started again has
another. It does not wait: those that have come up are told hello, and those
that have gone are started again
```

