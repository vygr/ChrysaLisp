# Numbers and Vectors

ChrysaLisp has four kinds of number: integers, fixed point, doubles and
floats, and a vector of each, a typed array of their raw values. The number
classes are a ladder of what each kind can do, each doing all that the one it
comes of does and more, and a vector class sits beside each.

```image
docs/diagrams/numeric_types.cwb
```

## The ladder

```code
:num -> :fixed -> :double -> :float
:nums -> :fixeds -> :doubles -> :floats
```

How a kind keeps its value is its own affair, in the methods it overrides. What
the ladder says is what it can do:

* `:num`, the integers: arithmetic, compares, the bitwise operations.

* `:fixed` adds the fractions, what drawing works in: `(frac)` `(floor)`
`(ceil)` `(recip)` `(sin)` `(cos)`, as the Canvas, fonts and paths need.

* `:double` adds the real numbers beyond that: `(exp)` `(log)` `(tanh)`, the
inverse turns `(atan)` `(asin)` `(acos)` `(atan2)`, and `(quant)`. It is Lisp's
general real number.

* `:float` does what a double does, at 32 bits, the width of a GPU. Every
float is exactly a double, so a float can go wherever a double is asked for.

The vectors are the same: `:fixeds` adds `(fixeds-frac)` `(fixeds-floor)`
`(fixeds-ceil)` to what `:nums` does, `:doubles` the real numbers, and `:floats`
is a `:doubles` at 32 bits. Others to come, a vector of 16 bit floats, go
beside `:floats`, under `:doubles`.

So `(fixed? x)` asks whether x can do what a fixed does, and is true of a
double and a float; `(double? x)` is true of a float. Each has a `??` that asks
what x is exactly: `(fixed?? x)` is true only of a fixed, `(double?? x)` only
of a double. Code that reads a value as it is stored asks the `??`, so does a
VP function that takes its args by the signature of a class in capitals,
`(signature '(:DOUBLES))`, exactly that class; in lower case any that comes of
it.

## Numbers

### Writing One

A number says what kind it is by how it is written, in a source file, a `.tre`
or a message, and is read the same everywhere.

| Written | Is |
|---|---|
| `1` `-12` `0xff` `0b101` `0o17` | a num |
| `1.5` `1q` `1.5q` | a fixed |
| `1d` `1.5d` `1e9` `1.5e-3` `1.5e-3d` | a double |
| `1f` `1.5f` `1.5e-3f` | a float |

* A letter, last, always says: `d` a double, `f` a float, `q` a fixed. With no
letter an exponent is a double, a point a fixed, and the rest a num.

* In hex `d`, `e` and `f` are digits, so `0x1d` is a num.

* It is the nearest double or float there is to what is written, exactly, and
a tie goes to the even one.

* Every one written is the one instance of it, as a symbol is, so there is
nothing to gain by a `(const)` of it.

* `(n2d 0.05)` is another number than `0.05d`: it is 0.05 as a fixed, to the
nearest 1/65536, made a double.

What is printed is read back the same, to the bit. A double or a float is
printed with the fewest digits that are it, and its letter: `(/ 1d 3d)` is
`0.3333333333333333d`. One without end is `1e999d`, as anything too big is read
as it, and one that is not a number is `0nand`.

### Num

These are 64 bit integer numbers, the size of a VP register. The VP class,
`class/num/`, holds the integer in the `num_value` field, a `boxed` integer as
other languages say.

During `(read)` one written with no `.`, letter or exponent is a num. You can specify the base with a prefix of `0b`, `0x` or
`0o` for binary, hex or octal. Nums parsed during `(read)` are interned in a
similar manner to symbols.

Useful constants defined in `root.inc`.

`+min_long +max_long +min_int +max_int`

### Fixed

These are `48.16` fixed point numbers. The VP class, `class/fixed/`, holds a
fixed value in the `num_value` field. Most of the Canvas class drawing
operations take Fixed numbers for coordinates, and work in them inside.

During `(read)` one written with a `.` and no letter or exponent is a fixed, the
base given as for a num. Fixeds parsed during
`(read)` are interned in a similar manner to symbols.

In VP code a multiply of two is a `vp-mul-rr` followed by a `vp-asr-cr` of
`+fp_shift` bits, and a divide a `vp-shl-cr` of `+fp_shift` bits followed by
a `vp-div-rr`.

Fixed point vectors in VP code are held in registers named by `vp-rdef` and
worked a lane each by `vp-simd`, as the path generators and strokers of
`gui/path/` are.

Useful constants defined in `root.inc`.

`+fp_shift +fp_int_mask +fp_frac_mask +fp_2pi +fp_pi +fp_hpi +fp_rpi`

### Double

These are 64 bit IEEE doubles. The VP class, `class/double/`, holds a double
value in the `num_value` field.

Useful constants defined in `lib/math/vector.inc`.

`+double_0 to +double_10 +double_-1 to +double_-10 +double_1/2 to +double_1/20 +double_-1/2 to
+double_-1/20 +double_pi +double_hpi +double_2pi`

### Float

These are 32 bit IEEE singles. The VP class, `class/float/`, holds a float in
the low half of the `num_value` field, the upper half clear, so the same float
is always the same value. Its arithmetic and compares are in 32 bits, as a
GPU's are, so a float gives the same answer on every CPU and on a GPU.

## Conversions

There are four conversion functions built in. `(n2i)`, `(n2q)`, `(n2d)` and
`(n2f)`. These pass through, without change, a number that is exactly of the
kind asked for, otherwise they convert the input into the requested output.

Conversion to a fixed or an integer will lose fractional bits, they will be
discarded and not rounded. A double made a float is the float nearest it.

A fixed has 16 bits of fraction. Printed, its fraction is the nearest five
places, `(str (/ 1.0 3.0))` is `0.33333`, and read, a number written with a
point is the nearest fixed, `0.1` is 6554 sixty five thousand five hundred
and thirty sixths. Five places are within a third of a step of the value,
so every fixed printed and read again is the same fixed to the bit, however
often: in a `.tre`, a printed message or a form `(read)` again.

## Numeric functions

### Basic arithmetic

These operate on any number type and return the same number type.

`(+) (-) (*) (/) (%)`

### Extended arithmetic

These operate on any number type and return the same number type.

`(abs) (max) (min) (neg) (sqrt) (sign) (pow)`

These operate on a fixed, a double or a float, and return the same type.

`(recip) (sin) (cos) (frac) (floor) (ceil)`

These operate on a double or a float, and return the same type. Of a fixed
they are an error, fixed point is what drawing works in.

`(exp) (log) (tanh)`

`(atan) (asin) (acos)`, and `(atan2 y x)`, the angle of the point x y from
-pi to pi, of two doubles or two floats, every task's from `root.inc`.
Past 1 asin and acos are not a number.

`(quant double tolerance)` rounds a double to the nearest whole number of the
tolerance, for comparisons of doubles.

### Bitwise logical

These operate on any number type and return a num integer.

`(logand) (logior) (logxor)`

### Bitwise shifts

These operate on any number type and return a num integer.

`(>>) (>>>) (<<)`

### Comparison

These operate on any number type and return `:t | :nil`.

`(/=) (<) (<=) (=) (>) (>=)`

Of doubles and floats they are the CPU's own compares, as IEEE has them:
-0.0 is `=` 0.0, and a NaN is not `=`, `<`, `<=`, `>` nor `>=` anything,
itself too, it is only `/=`. `(eql)` is of the bits, so tells -0.0 from
0.0, and finds a NaN the same as itself, as a key of a map must.

### `root.inc` extras

`(neg?) (pos?) (odd?) (even?) (lognot) (log2) (ntz) (nto) (nlz) (nlo)`

## Vectors

Vectors are created with the `(nums ...)`, `(fixeds ...)`, `(doubles ...)` or
`(floats ...)` functions. The first three do not care what kind of number they
are given ! They just pack the `num_value` fields of the input parameters into
a typed array, a word an element. `(floats ...)` keeps each as a float, an element of 32
bits, 4 bytes, as a GPU buffer has them, and gives each back as a
`:float`. `(nums-convert)` makes a vector of one kind from one of another,
converting each element, a raw kind's too, below. It is the only op that takes two kinds: every vector
given to any other, the one it writes to as well, is of the one class, and an
op of two is an error, as a floats' elements are half the size of the others'.

The operations on them are native methods of their classes, each over the
whole vector in one call, with an optional output vector. An empty vector is
an error to every one of them: no identity is assumed, as `(+)` and a
`reduce` of nothing with no start are errors too, so a sum of nothing is
not a 0 made up, and a vector left empty by a fault is said at once:

`(nums-add) (nums-sub) (nums-mul) (nums-div) (nums-mod) (nums-min) (nums-max)
(nums-abs) (nums-scale) (nums-sum) (nums-dot) (nums-add-scaled) (nums-convert)`

`(fixeds-frac) (fixeds-floor) (fixeds-ceil)`

`(doubles-quant)` and the 4 by 4 matrix multiplies of `lib/math/matrix.inc`
are of exactly a `:doubles`.

The `lib/math/vector.inc` library provides a host of functions on vectors, from
simple operations such as `(vec-add ...)` to complex ones like
`(vec-dist-to-line ...)`, and constructor macros for common types,
`(Vec3-q ...)`, `(Vec4-q ...)`, `(Vec3-d ...)`, `(Vec4-d ...)` etc.

All base vector operations take an optional output vector. This avoids a memory
allocation and can provide faster operation. But be aware that the given
optional output vector will be the returned value from the call, you may mutate
an input vector !

Temp vector constants are defined in the `lib/math/vector.inc` file, such as
`+fixeds_tmp3`, `+fixeds_tmp4`, `+doubles_tmp3`, `+doubles_tmp4`, `+fixeds_zero3`,
`+fixeds_zero4`, `+doubles_zero3` and `+doubles_zero4`.

## Raw arrays

```image
docs/diagrams/array_kinds.cwb
```

`(bytes ...)`, `(shorts ...)` and `(ints ...)` are raw storage, of 1, 2 and
4 byte elements, named after the structure types. An element is its bits:
read, it is a `:num`, never sign extended; written, a number's low bits are
kept, so `(shorts -1 70000)` is `(65535 4464)`. They have every operation of
a sequence, `elem-get`, `slice`, `find`, `push`, `cat`, `splice` and the
rest, and no maths.

A `push` into any array of numbers or raw array takes a number, the low
bytes of its value, as many as an element of the array is, or what has raw
data: a str, an array of numbers or a raw array, of any width. Its bytes go
in as they are, in whole elements of the array pushed to, so `(push (nums)
(ints 1 2 3 4))` is two numbers, `(push (ints) (nums 1 2))` is `(1 0 2 0)`
and `(push (floats) msg)` is the floats a message holds. Bytes that do not
make a whole element are left. A list has no raw data, its elements are
objects: pushed into an array of numbers or a raw array it is an error, as
is anything else, and what came before it in the same `push` is pushed. To
push a list's numbers, `(apply (const push) (cat (list array) lst))`, or
make the array of them, `(apply (const nums) lst)`.

`(obj-set obj offset n val)` and `(buf-set buf offset n val)`, n a count of
bytes, take the same: n bytes of a str, an array of numbers or a raw array,
which must have that many.

For maths, `(nums-convert src dst [signed])` converts. Of a raw kind into
nums, fixeds, doubles or floats, each element is read signed if `signed` is
given and not `:nil`, so `(nums-convert (shorts 65535) (nums) :t)` is `(-1)`.
Of numbers into a raw kind, each element is made an integer as `n2i` makes
it, and its low bits kept. A raw kind into another is an error.

## Numbers at random of a seed

`(random num)` is the system's, of no seed. `lib/math/random.inc` gives the
same numbers of the same seed every time and on every node, so a node
given a seed makes what another made of it, and only the seed is sent: the
circuits of Drive, the rocks of Space, a network's trials of evolution
strategies, `docs/lisp/nn.md`.

* `(rnd-next state) -> (number state)`: a number from 0 to 1 of a state,
  and the next state.

* `(rnd-picks seed n) -> (number ...)`: n numbers from 0 to 1 of a seed.

* `(rnd-normals seed n) -> doubles`: n numbers of a seed spread as a bell
  is, mean 0 and spread 1, by Box and Muller's way.

## The maths beneath

The methods of the classes do their sums by the functions of `sys/math`, each
of a value in a register, given back in one: `q_` of fixed point, `d_` of a
double and `f_` of a single. The shader compiler calls the same ones from the
code it makes. They all keep to one set of what they may trash, `:r0` to `:r2`
and `:d0` to `:d3`, `sys/math/trashes.inc`, so what calls them keeps what it
wants in any other register, and `lint` says of one that goes outside it.
