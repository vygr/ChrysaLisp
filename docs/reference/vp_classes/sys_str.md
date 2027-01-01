# :sys_str

```image
docs/reference/vp_classes/sys_str.cwb
```

## VP methods

### :compare -> sys/str/compare

```code
inputs
:r0 = c string1 (pubyte)
:r1 = c string2 (pubyte)
outputs
:r0 = 0 if same, else -, +
trashes
:r0-:r3
```

### :copy -> sys/str/copy

```code
inputs
:r0 = c string (pubyte)
:r1 = c string copy (pubyte)
outputs
:r0 = c string end (pubyte)
:r1 = c string copy end (pubyte)
trashes
:r0-:r2
```

### :from_long -> sys/str/from_long

```code
inputs
:r0 = number (long)
:r1 = c string buffer (pubyte)
:r2 = base (long)
outputs
:r0 = c string buffer end (pubyte)
trashes
:r0-:r4
```

### :from_real -> sys/str/from_real

```code
inputs
:r0 = the bits of a double or a float (ulong)
:r1 = bits of its fraction, and the 1 over them, 53 a double, 24 a float (uint)
:r2 = where it goes, 48 bytes (pubyte)
outputs
:r0 = the end of it there (pubyte)
trashes
:r0, :r2-:r13
```

### :length -> sys/str/length

```code
inputs
:r0 = c string (pubyte)
outputs
:r0 = c string (pubyte)
:r1 = c string len (bytes)
trashes
:r1-:r2
```

### :read_utf8 -> sys/str/read_utf8

```code
inputs
:r0 = utf8 data pointer (pubyte)
outputs
:r0 = utf8 data pointer (pubyte)
:r1 = utf8 char (uint)
trashes
:r0-:r2
```

### :to_long -> sys/str/to_long

```code
inputs
:r0 = c string (pubyte)
:r1 = base (long)
outputs
:r3 = num | fixed (long)
:r4 = fixed point position (uint)
trashes
:r0, :r2-:r4
```

### :to_num -> sys/str/to_num

```code
inputs
:r0 = c string (pubyte)
outputs
:r3 = num | fixed (long)
:r4 = fixed point position (uint)
trashes
:r0-:r5
```

### :to_real -> sys/str/to_real

```code
inputs
:r0 = c string (pubyte)
:r1 = bits of its fraction, and the 1 over them, 53 a double, 24 a float (uint)
outputs
:r0 = the bits of the nearest one, without a sign (ulong)
trashes
:r0, :r2-:r13
```

