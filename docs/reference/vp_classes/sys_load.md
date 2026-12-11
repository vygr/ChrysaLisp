# :sys_load

```image
docs/reference/vp_classes/sys_load.cwb
```

## Lisp Bindings

### (load-path) -> path

### (task-place natives) -> :t | :nil

### (task-server [folder]) -> :t | (folder ...)

## VP methods

### :bind -> sys/load/bind

```code
input
:r0 = c string function path name (pubyte)
output
:r0 = 0 else, function entry pointer (ptr)
trashes
:r0-:r7, :d0-:d15
info
of the task's function server first, if it has one, then the node's
own, loaded from the node's files if it has not been. Nothing is
loaded into a server by a bind, its functions are placed, (:place)
```

### :find -> sys/load/find

```code
inputs
:r0 = code pointer (ptr)
outputs
:r0 = 0, else function header pointer (ptr)
:r1 = function header offset (uint)
trashes
:r0-:r2
info
of the node's own functions, then of each server's
```

### :init -> sys/load/init

```code
inputs
:r0 = argv of the host (pptr)
:r1 = the host's function tables, os gui audio net gpu (pptr)
outputs
:r0 return code
trashes
:r0-:r14, :d0-:d15
info
called by the host, so its args are where the host's ABI puts them,
(vp-entry-abi) has them to :r0 :r1 as a host call would.
we need to keep the statics function on the front
of the tail block, even though it dosn't get used
because the boot image has relative link references
to the 'sys/statics/statics' string in its header !
```

### :load -> sys/load/load

```code
input
:r0 = c string function path name (pubyte)
output
:r0 = 0 else, function entry pointer (ptr)
trashes
:r0-:r7, :d0-:d15
```

### :place -> sys/load/place

```code
inputs
:r0 = list of str objects, native functions (ptr)
outputs
:r0 = 0 if one could not be placed or bound, else not 0
trashes
:r0-:r7, :d0-:d15
info
native functions put in the task's function server, none read from a
file: all of them copied in and on its list first, then each one's
Vtable bound, to them and the server's, then the node's, loading the
node's own as a bind would. So functions of the set that call each
other, in a ring too, bind. One that is not the length it says, or a
path there is none of, and the server's list is as it was
```

### :search -> sys/load/search

```code
input
:r6 = c string function path name (pubyte)
output
:r0 = 0 else, function entry pointer (ptr)
trashes
:r0-:r5, :r7
info
a function loaded already, of the server of the bind, then of the node
```

### :server -> sys/load/server

```code
inputs
:r0 = c string, the server's folder under the load path (pubyte)
outputs
:r0 = function server (ptr)
trashes
:r0-:r3, :r5-:r7, :d0-:d15
info
the node's server of that folder, made if it has none
```

### :sweep -> sys/load/sweep

```code
trashes
:r0-:r2, :r5-:r13, :d0-:d15
info
a server no task of the node has goes, its blocks and itself. Marked
by the tasks there are, not counted, so a task that went any way at
all, its server is let go of
```

### :vp_find -> sys/load/vp_find

```code
inputs
:r0 = c string function name (pubyte)
outputs
:r0 = 0, else the bundle it is in, to free (ptr)
:r1 = its VP text (pubyte)
:r2 = its VP text length, to the end of the bundle (uint)
trashes
:r0-:r9, :d0-:d15
info
the VP text of a function, from the bundles of its folder in obj/vp/,
of the mode the image is made in, as @Source finds it. A build makes
the VP once, for every CPU. Each entry of a bundle begins a line,
("name" and on, and the translator reads no further than its
instructions
```

