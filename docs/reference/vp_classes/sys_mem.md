# :sys_mem

```image
docs/reference/vp_classes/sys_mem.cwb
```

## VP methods

### :alloc -> sys/mem/alloc

```code
inputs
:r0 = minimum amount (bytes)
outputs
:r0 = address (ptr)
:r1 = size given (bytes)
trashes
:r0-:r2, :d0-:d15
info
never fails: a block the host will not give stops the task, Malloc
fail, as no caller is to go on without it
```

### :avail -> sys/mem/avail

```code
outputs
:r0 = available on free lists (uint)
trashes
:r0-:r4
```

### :bad_free -> sys/mem/bad_free

```code
trashes
none
info
a block being freed is not one that was given out, report and dump
```

### :calloc -> sys/mem/calloc

```code
inputs
:r0 = minimum amount (bytes)
outputs
:r0 = address (ptr)
:r1 = size given (bytes)
trashes
:r0-:r3, :d0-:d15
```

### :collect -> sys/mem/collect

```code
trashes
:r0-:r9, :d0-:d15
info
free all unused blocks
```

### :copy -> sys/mem/copy

```code
inputs
:r0 = source address (ptr)
:r1 = destination address (ptr)
:r2 = length (bytes)
outputs
:r0 = source address end (ptr)
:r1 = destination address end (ptr)
trashes
:r0-:r3
```

### :copy_from_ring -> sys/mem/copy_from_ring

```code
inputs
:r0 = source address (ptr)
:r1 = destination address (ptr)
:r2 = length of source data (bytes)
:r3 = length of ring buffer (bytes)
:r4 = start of ring buffer (ptr)
outputs
:r0 = source address end (ptr)
:r1 = destination address end (ptr)
trashes
:r0-:r3, :r5
info
wraps the memory copy if required
```

### :copy_in_ring -> sys/mem/copy_in_ring

```code
inputs
:r0 = source address (ptr)
:r1 = destination address (ptr)
:r2 = length of source data (bytes)
:r3 = length of ring buffer (bytes)
:r4 = start of ring buffer (ptr)
outputs
:r0 = source address end (ptr)
:r1 = destination address end (ptr)
trashes
:r0-:r3, :r5-:r8
info
copies within a ring buffer, handling wraps for both src and dst.
assumes non-overlapping regions.
```

### :copy_to_ring -> sys/mem/copy_to_ring

```code
inputs
:r0 = source address (ptr)
:r1 = destination address (ptr)
:r2 = length of source data (bytes)
:r3 = length of ring buffer (bytes)
:r4 = start of ring buffer (ptr)
outputs
:r0 = source address end (ptr)
:r1 = destination address end (ptr)
trashes
:r0-:r3, :r5
info
wraps the memory copy if required
```

### :fill -> sys/mem/fill

```code
inputs
:r0 = address (ptr)
:r1 = length (bytes)
:r2 = fill pattern (long)
outputs
:r0 = address end (ptr)
trashes
:r0-:r1, :r3
```

### :free -> sys/mem/free

```code
inputs
:r0 = address (ptr)
trashes
:r0-:r2
```

### :inuse -> sys/mem/inuse

```code
outputs
:r0 = in the cells that are in use (uint)
trashes
:r0-:r6
info
what is held, the cells of every block less those on the free lists,
each at the size it gives. Not the total less what is free, which has
in it the headers of free cells and the end of a block too short for
another, and moves as a heap takes a block or gives one back. And the
blocks of their own from the host, each at the size it gives
```

### :realloc -> sys/mem/realloc

```code
inputs
:r0 = block address (ptr)
:r1 = block size (bytes)
:r2 = new block min size (bytes)
outputs
:r0 = new block address (ptr)
:r1 = new block size (bytes)
trashes
:r0-:r5, :d0-:d15
```

### :recalloc -> sys/mem/recalloc

```code
inputs
:r0 = block address (ptr)
:r1 = block size (bytes)
:r2 = new block min size (bytes)
outputs
:r0 = new block address (ptr)
:r1 = new block size (bytes)
trashes
:r0-:r7, :d0-:d15
```

### :statics_deinit -> sys/mem/statics_deinit

```code
info
deinit mem statics
trashes
:r0-:r7, :d0-:d15
```

### :statics_init -> sys/mem/statics_init

```code
info
init mem statics
trashes
:r0-:r2
```

