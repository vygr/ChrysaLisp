# Collections, Maps, Sets and Trees

The collections classes are held in the `lib/collections/` folder. They consist
of various maps and sets. Each subclass implements a common API, but the
individual types are specialized for particular uses and performance
characteristics.

At the VP level, maps and sets are provided as lightweight, highly optimized VP
classes. In addition to the `:hmap` (used for Lisp environments), ChrysaLisp
features native `:pset` (Property Set) and `:pmap` (Property Map) classes that
provide fast, O(1)-cached lookups on flat sequence buffers.

## Sets

All set classes inherit from the `Set` base class, `lib/collections/set.inc`.

```file
lib/collections/set.inc
```

### Fset

The `Fset` is a set class built with multiple `(pset)` buckets. It uses the
`(hash)` function on the key to find the appropriate bucket, and the highly
optimized `(pfind)` FFI function to search that bucket for the key.

When you are dealing with a large number of keys, this type of set reduces the
maximum number of keys that need to be tested during `:find` operations.

### Xset

The `Xset` is a set class built with multiple buckets holding the keys. By
default, it uses the `(hash)` function on the key to find the bucket and the
`(eql)` function to search that bucket for key matches.

However, this set is extendable by providing your own hash and equality testing
functions on construction. This allows you to create arbitrary sets where the
keys can be anything your hash and equal function can work with.

### Lset

The `Lset` is a set class built with a single, native `(pset)` holding the keys.
It uses the fast, O(1)-cached `(pfind)` FFI function to search the key set for
`:find` operations.

When you are dealing with a relatively small number of keys, this type of set
has excellent cache line characteristics and minimal memory overhead.

## Maps

All map classes inherit from the `Map` base class, `lib/collections/map.inc`.

```image
docs/diagrams/map_kinds.cwb
```

```file
lib/collections/map.inc
```

### Emap

The `Emap` is a map class built on the VP level `:hmap` class. As such, the keys
can only be symbol objects.

It implements multiple buckets and has excellent performance characteristics due
to this and its implementation in VP machine code.

### Lmap

The `Lmap` is a map class built on a single, native `(pmap)` (Property Map)
structure. It uses the fast `(pfind)` FFI function to search the flat map for
`:find` operations.

When you are dealing with a relatively small number of keys and values, this
type of map has excellent cache line characteristics and avoids any list
partitioning overhead.

### Fmap

The `Fmap` is a map class built with multiple `(pmap)` buckets. It uses the
`(hash)` function on the key to find the appropriate bucket, and the fast
`(pfind)` FFI function to search that bucket for the key.

When you are dealing with a large number of keys and values, this type of map
reduces the maximum number of keys that need to be tested during `:find`
operations.

### Xmap

The `Xmap` is a map class built with multiple buckets, each holding a list of
keys and a corresponding list of values. By default, it uses the `(hash)`
function on the key to find the bucket and the `(eql)` function to search that
bucket for key matches.

However, this map is extendable by providing your own hash and equality testing
functions on construction. This allows you to create arbitrary maps where the
keys can be anything your hash and equal function can work with.

## Emptying a part at a time

`(. set :empty)` lets go of all of a set or a map at once. With a count,
`(. set :empty count)` lets go of about that many items and gives `:t`
while there are more, `:nil` when there are none, so a big one can be let
go of a part at a time, with other work between, and is as good as ever
meanwhile. Those of many buckets let go of a bucket at a time in turn,
from where the last call stopped; an `Lset` or `Lmap` lets go of its last
items. An `Emap`'s env is let go of as one, whatever the count.

```lisp
(defq big_set (Fset 101))
(each! (# (. big_set :insert (str (!)))) '() 0 10000)
(while (. big_set :empty 1024) (task-slice))
(. big_set :size)
```

## Trees

Trees are an arbitrary mix of maps, sets, lists, and arrays that can be loaded
and saved to and from streams.

Many applications adopt this format to save their state information, such as the
Editor and Terminal applications.

### Loading

Loading a tree can be performed by use of the `(tree-load stream) -> form`
function. It reads the one tree on the stream, and nothing may follow it but
space and comments: a file edited by hand and broken, a bracket too many, is
an error, not read as a part of itself.

Several trees may be on one stream, each saved after the one before, a log
that is added to, a stream of messages: `(tree-load-all stream) -> (form ...)`
reads them all, in order, an empty list if there are none, and
`(tree-save-all stream forms [key_filters binary])` writes them so.

For example, here is the `Editor` load state routine.

```file
apps/tools/edit/state.inc "state-load" ""
```

### Saving

Saving a tree can be performed by use of the `(tree-save stream form)` function.

Here again is the `Editor` save state routine.

```file
apps/tools/edit/state.inc "state-save" ""
```

### The format

A `.tre` is text the Lisp reader reads and the printer writes, and nothing
else is used to read it, so it stays fast and as it is. It is a tree: what is
in it is held once, and nothing in it holds anything above it.

What it holds:

| Kind | Written as |
|---|---|
| an integer | as it prints, `42` |
| a fixed | as it prints, the nearest five places, read back to the bit |
| a double | as it prints, `0.1d`, read back to the bit |
| a float | as it prints, `0.1f`, read back to the bit |
| a symbol or keyword | as it prints, `abc` `:k`; one that would not read back as itself, a space or a bracket in it, or the look of a number, `(:sym "name")` |
| `:nil` `:t` | as they print |
| a str | its text in quotes, `"ls -l"`; a long one `(:cat "..." "...")`, its chunks |
| a collection | a list, its first item `(type size)`, then what it holds |

The collections are `list`, `pset`, `pmap`, `Emap`, `Fmap`, `Lmap`, `Fset`
and `Lset`, a map's items a key then its value; and the arrays of numbers,
`nums`, `fixeds`, `path`, `doubles`, `floats`, `bytes`, `shorts` and `ints`,
each of no more than 16 elements its numbers, `((:doubles 2) 1.0d 0.1d)`, and a
longer one the hex of its bytes as they are in memory, little ended, a line of
it 16 elements and never part of one. A tree of an older version, with a double
alone as `(:double "hex")` and every array as hex, is read as it was. The size is a hint, the buckets of a hash
map or the room of a list or an array.

So a list whose first item is a list is a collection, and one whose first
item is a keyword is an atom with no text of its own. The root may be any of
them, an atom too, and `(tree-load)` of nothing is `:nil`.

Not in a tree: a function, an `Xmap` or an `Xset`, whose hash and compare are
functions, an env or an object of any other class, and a weak link: saving
one says so. A map's key is an atom.

A str, and the name of a symbol in `(:sym "name")`, is text, written so it
can be read and edited: printable ASCII and UTF-8 as they are, the reader's
escapes `\q` (a quote) `\\` `\n` `\t` `\r` `\f` `\v` `\b`, and any
other byte, one not of UTF-8 or a control, as `\xHH`. The reader takes the
escapes back, and nothing more is decoded. So, by hand:

*	a quote in a str is `\q`: a bare `"` ends it there.

*	`\x` is two hex digits, which the reader does not check: `\xZZ` is a
	wrong byte, not an error.

*	an array may be written as its numbers, `((:nums 3) 1 2 3)`, read as
	they are.

A long str is split at 512 bytes, never inside a UTF-8 character.

### The binary form

`(tree-save stream tree key_filters :t)` writes the same tree in binary, and
`(tree-load)` reads either, told by its first byte: a binary tree begins with
a 0 byte, then `TRE` and its version, which a text tree never does. Each value
is a tag byte and then:

| Tag | What follows |
|---|---|
| nil, t | nothing |
| int, fixed | 8 bytes, its value |
| double | 8 bytes, its bits |
| float | 4 bytes, its bits |
| sym, str | 8 bytes its length, then its bytes |
| list | a byte, its type's number, 8 bytes its size, 8 bytes how many values, then the values, a map's each key then its value |
| array | a byte, its type's number, 8 bytes how many elements, then its bytes as they are in memory |

all little ended. Trees one after another on a stream may be of either
form, each told by its first byte. It holds exactly what the text does, so one is made of the
other with nothing lost, `tre` in the terminal: `tre config.tre` prints a
tree of either form as text, `tre -b config.tre config.trb` writes it in
binary, `tre config.trb config.tre` back, every tree of the file. An array is its bytes, not their
hex, and nothing is parsed, so the binary is the smaller and the quicker.

## Tree nodes

`Tree-node`, `lib/collections/tree_node.inc`, is a node of a tree of objects,
not a form to save. A node has its children, in the order they were added, and
a weak link to its parent. The tree is owned from the top: letting go of the top
lets go of all of it, and a parent must outlive its children, a weak link to one
that has gone is not safe to follow.

A class that is a tree of things is made of it and adds what it is. `Scene-node`
of `lib/math/scene.inc` adds where an object is and its matrix, `Figure` of
`lib/motion/figure.inc` how it looks and moves. Its keys begin `:node_`, so a
class made of it can keep more in the same place.

```lisp
(import "lib/collections/tree_node.inc")
(defq top (Tree-node "top") a (Tree-node "a") b (Tree-node "b"))
(.-> top (:add_node a) (:add_node b))
(. a :add_node (Tree-node "a2"))
(map (# (. %0 :get_name)) (. top :find_nodes "a"))
```

* `:add_node` adds a child last, out of the parent it had.

* `:sub_node` takes a node out of its parent.

* `:set_children` sets all of its children, each given it as its parent.

* `:root` is the top of the tree a node is in.

* `:each_node` calls a function of a node and of every one under it, a parent
  before its children, they in order. What is still to come is a stack, the
  depth of the tree costs nothing.

* `:walk_nodes` calls one function going in to a node and another coming out of
  it, so a walk can keep a state per level, a matrix say. The first giving
  anything but `:nil` does not step into that node's children.

* `:find_nodes` is those whose names begin so.

```file
lib/collections/tree_node.inc
```

## Scatter and gather functions

As you can see in the two examples above, functions are provided that enable you
to easily find values in a map, and replace values in a map. These are known as
gather and scatter operations respectively.

Writing values can be done as follows:

```lisp
(defq my_map (Fmap) my_list (list))
(scatter my_map :x 45 :y "bert" :z (list 1 2 3))
(. my_map :each (# (push my_list (list %0 %1))))
my_list
```

Reading values can be done as follows:

```lisp
(defq my_map (Fmap))
(scatter my_map :x 23 :y "alf" :z '(a b c))
;read from the map
(bind '(x y z) (gather my_map :x :y :z))
(list x y z)
```
