# :stream

```image
docs/reference/vp_classes/stream.cwb
```

## :obj

## Lisp Bindings

### (stream-avail stream) -> num

### (copy-bits wstream rstream (nums bit_pool bit_pool_size) (nums bit_pool bit_pool_size) num_bits cnt) -> wstream

### (lines! lambda stream [start end]) -> :nil | val

### (stream-fault stream) -> :nil | fault

### (fill-bits stream (nums bit_pool bit_pool_size) data num_bits cnt) -> stream

### (stream-flush stream) -> stream

### (file-stream path [mode]) -> :nil | stream

### (io-stream io) -> :nil | stream

### (memory-stream) -> stream

### (read-bits stream (nums bit_pool bit_pool_size) num_bits) -> (data|-1)

### (read-avail stream) -> :nil | num

### (read-blk stream bytes) -> :nil | str

### (read-char stream [width]) -> :nil | num

### (read-char-be stream [width]) -> :nil | num

### (read-line stream) -> :nil | str

### (stream-seek stream offset whence) -> stream

### (string-stream str) -> stream

### (write-bits stream (nums bit_pool bit_pool_size) data num_bits) -> stream

### (write-blk stream str) -> bytes

### (write-char stream list|num [width]) -> bytes

### (write-char-be stream list|num [width]) -> bytes

### (write-line stream str) -> bytes

## VP methods

### :avail -> class/stream/avail

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = available space (bytes)
trashes
:r1-:r2
```

### :deinit -> class/stream/deinit

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
trashes
:r1-:r2, :d0-:d15
```

### :fault -> class/stream/fault

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = 0, else error object (ptr)
trashes
:r1
```

### :flush -> class/stream/flush

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
trashes
:r1
```

### :init -> class/stream/init

```code
inputs
:r0 = stream object (ptr)
:r1 = vtable (pptr)
:r2 = buffer object, 0 if none (ptr)
:r3 = buffer data, 0 if none (ptr)
:r4 = buffer start (pubyte)
:r5 = buffer length (uint)
outputs
:r0 = stream object (ptr)
trashes
:r1, :r5
```

### :read -> class/stream/read

```code
inputs
:r0 = stream object (ptr)
:r1 = buffer (pubyte)
:r2 = buffer length (uint)
outputs
:r0 = stream object (ptr)
:r1 = -1 for EOF, else bytes read (int)
trashes
:r1-:r6, :d0-:d15
```

### :read_bits -> class/stream/read_bits

```code
inputs
:r0 = stream object (ptr)
:r1 = num bits (uint)
:r2 = bit pool (long)
:r3 = bit pool size (uint)
outputs
:r0 = stream object (ptr)
:r1 = -1 if eof, else data (long)
:r2 = bit pool (long)
:r3 = bit pool size (uint)
trashes
:r1-:r4, :d0-:d15
```

### :read_char -> class/stream/read_char

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = -1 for EOF, else char read (int)
trashes
:r1-:r2, :d0-:d15
```

### :read_direct -> class/stream/read_direct

```code
inputs
:r0 = stream object (ptr)
:r1 = buffer (pubyte)
:r2 = buffer length (uint)
outputs
:r0 = stream object (ptr)
:r1 = 0 if not done, else -1 for EOF or bytes done (int)
trashes
:r1
```

### :read_line -> class/stream/read_line

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = 0 for EOF, else str object (ptr)
trashes
:r1-:r5, :r14, :d0-:d15
```

### :read_next -> class/stream/read_next

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = -1 for EOF, else more data
trashes
:r1
```

### :seek -> class/stream/seek

```code
inputs
:r0 = stream object (ptr)
:r1 = offset (long)
:r2 = whence (uint)
outputs
:r0 = stream object (ptr)
:r1 = -1 for error, else file position
trashes
:r1
```

### :type -> class/stream/type

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
:r1 = type list object (ptr)
trashes
:r1-:r3, :d0-:d15
```

### :vtable -> class/stream/vtable

### :write -> class/stream/write

```code
inputs
:r0 = stream object (ptr)
:r1 = buffer (pubyte)
:r2 = buffer length (uint)
outputs
:r0 = stream object (ptr)
trashes
:r1-:r5, :d0-:d15
```

### :write_bits -> class/stream/write_bits

```code
inputs
:r0 = stream object (ptr)
:r1 = data (uint)
:r2 = num bits (uint)
:r3 = bit pool (long)
:r4 = bit pool size (uint)
outputs
:r0 = stream object (ptr)
:r1 = bit pool (long)
:r2 = bit pool size (uint)
trashes
:r1-:r4, :d0-:d15
```

### :write_char -> class/stream/write_char

```code
inputs
:r0 = stream object (ptr)
:r1 = char (uint)
outputs
:r0 = stream object (ptr)
trashes
:r2-:r3, :d0-:d15
```

### :write_cstr -> class/stream/write_cstr

```code
inputs
:r0 = stream object (ptr)
:r1 = buffer (pubyte)
outputs
:r0 = stream object (ptr)
trashes
:r1-:r5, :d0-:d15
```

### :write_direct -> class/stream/read_direct

```code
inputs
:r0 = stream object (ptr)
:r1 = buffer (pubyte)
:r2 = buffer length (uint)
outputs
:r0 = stream object (ptr)
:r1 = 0 if not done, else -1 for EOF or bytes done (int)
trashes
:r1
```

### :write_next -> class/stream/flush

```code
inputs
:r0 = stream object (ptr)
outputs
:r0 = stream object (ptr)
trashes
:r1
```

