# :list

```image
docs/reference/vp_classes/list.cwb
```

## :array

## Lisp Bindings

### (copy form) -> 'form

### (list [elem ...]) -> list

### (lmatch? list list) -> :nil | :t

### (merge dlist slist) -> dlist

### (pivot lambda list start end)

### (sort list [fcmp start end]) -> list

## VP methods

### :append -> class/list/append

```code
inputs
:r0 = list object (ptr)
:r1 = source list object (ptr)
:r2 = element start index (uint)
:r3 = element end index (uint)
outputs
:r0 = list object (ptr)
trashes
:r1-:r3, :r6-:r9, :d0-:d15
```

### :cat -> class/list/cat

```code
inputs
:r0 = list object (ptr)
:r1 = list of list objects (ptr)
outputs
:r0 = new list object (ptr)
trashes
:r0-:r9, :d0-:d15
```

### :clear -> class/list/clear

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r2, :d0-:d15
```

### :collect -> class/list/collect

```code
inputs
:r0 = list object (ptr)
:r1 = list of seq objects (ptr)
:r2 = element index (uint)
outputs
:r0 = list object (ptr)
trashes
:r1-:r6, :r8-:r11, :r14, :d0-:d15
```

### :copy -> class/list/copy

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
:r1 = copy list object (ptr)
trashes
:r1-:r4, :r6-:r13, :d0-:d15
```

### :create -> class/list/create

```code
outputs
:r0 = list object (ptr)
trashes
:r0-:r2, :d0-:d15
```

### :deinit -> class/list/deinit

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r3, :d0-:d15
```

### :erase -> class/list/erase

```code
inputs
:r0 = list object (ptr)
:r1 = element iterator (pptr)
outputs
:r0 = list object (ptr)
:r1 = element iterator (pptr)
trashes
:r2-:r3, :d0-:d15
```

### :erase2 -> class/list/erase2

```code
inputs
:r0 = list object (ptr)
:r1 = element iterator (pptr)
outputs
:r0 = list object (ptr)
:r1 = element iterator (pptr)
trashes
:r2-:r3, :d0-:d15
```

### :fill -> class/list/fill

```code
inputs
:r0 = list object (ptr)
:r1 = length (uint)
:r2 = element object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r4, :d0-:d15
info
the elements there were let go, the list made length long, every
element the object, a reference to it for each. The references are
taken first, the object may be one of those let go
```

### :find -> class/list/find

```code
inputs
:r0 = list object (ptr)
:r1 = element object (ptr)
:r2 = start index (uint)
outputs
:r0 = list object (ptr)
:r1 = element object (ptr)
:r2 = -1, else index (int)
trashes
:r2-:r9
```

### :get_raw -> class/seq/get_raw

```code
inputs
:r0 = seq object (ptr)
outputs
:r0 = seq object (ptr)
:r1 = raw data (pubyte)
:r2 = length (elements)
:r3 = element size (bytes), 0 if none
trashes
:r1-:r3
info
a sequence as raw data, where it is, how many elements and how wide
each: a str and an array of numbers have it. One of objects, a list,
has none, an element size of 0, and this is that
```

### :min_length -> class/list/min_length

```code
inputs
:r0 = list of seq objects (ptr)
outputs
:r0 = list of seq objects (ptr)
:r1 = -1 if there are none, or minimum length (int)
trashes
:r1-:r5
```

### :print -> class/list/print

```code
inputs
:r0 = list object (ptr)
:r1 = stream object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r9, :r14, :d0-:d15
```

### :print_enter -> class/list/print_enter

```code
inputs
:r0 = list object (ptr)
:r1 = note, two ptrs on the stack of the print (ptr)
outputs
:r0 = list object (ptr)
:r1 = 0 if not being printed, and is now, else 1 (uint)
trashes
:r1-:r4
```

### :print_leave -> class/list/print_leave

```code
inputs
:r0 = list object (ptr)
:r1 = note it was entered with (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r2
```

### :push -> class/list/push

```code
inputs
:r0 = list object (ptr)
:r1 = args list object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r3, :r6-:r9, :d0-:d15
info
each of the args after the first onto the end, a reference each
```

### :ref_all -> class/list/ref_all

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
trashes
:r1-:r4
```

### :ref_back -> class/list/ref_back

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
:r1 = element object (ptr)
trashes
:r1-:r2
```

### :ref_elem -> class/list/ref_elem

```code
inputs
:r0 = list object (ptr)
:r1 = element index (uint)
outputs
:r0 = list object (ptr)
:r1 = element object (ptr)
trashes
:r1-:r2
```

### :rfind -> class/list/rfind

```code
inputs
:r0 = list object (ptr)
:r1 = element object (ptr)
:r2 = start index (uint)
outputs
:r0 = list object (ptr)
:r1 = element object (ptr)
:r2 = 0, else index (int)
trashes
:r2-:r9
```

### :set_elem -> class/list/set_elem

```code
inputs
:r0 = list object (ptr)
:r1 = element object (ptr)
:r2 = element index (uint)
outputs
:r0 = list object (ptr)
trashes
:r1-:r3, :d0-:d15
```

### :slice -> class/list/slice

```code
inputs
:r0 = list object (ptr)
:r1 = element start index (uint)
:r2 = element end index (uint)
outputs
:r0 = slice list object (ptr)
trashes
:r0-:r4, :r6-:r8, :d0-:d15
```

### :splice -> class/list/splice

```code
inputs
:r0 = src1 list object (ptr)
:r1 = src2 list object (ptr)
:r2 = nums object (ptr)
outputs
:r0 = splice list object (ptr)
trashes
:r0-:r11, :d0-:d15
```

### :truncate -> class/list/truncate

```code
inputs
:r0 = list object (ptr)
:r1 = length (uint)
outputs
:r0 = list object (ptr)
trashes
:r1-:r2, :d0-:d15
info
no longer than that, the elements after it let go of, the capacity
as it was. The length is no more than it was
```

### :type -> class/list/type

```code
inputs
:r0 = list object (ptr)
outputs
:r0 = list object (ptr)
:r1 = type list object (ptr)
trashes
:r1-:r3, :d0-:d15
```

### :vcreate -> class/list/create

```code
outputs
:r0 = list object (ptr)
trashes
:r0-:r2, :d0-:d15
```

### :vtable -> class/list/vtable

