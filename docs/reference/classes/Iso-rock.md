# Iso-rock

```image
docs/reference/classes/Iso-rock.cwb
```

## Iso-field

```code
(Iso-rock size seed squash cuts bites [mid]) -> iso

a field of size cubed samples of a rock: seed where in the noise its
lumps are, a doubles, squash its three axes, (x y z), cuts a list of
(x y z d) of the planes it is broken by, each a way out and how far,
(iso-way), bites a list of (x y z r) of the balls taken out of it, and
mid how far out its lumps are, 0.55 if not said
```

### :field

```code
(. iso :field x y z) -> double
```

