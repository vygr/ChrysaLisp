# :vdu

```image
docs/reference/vp_classes/vdu.cwb
```

## :view

## Lisp Bindings

### (vdu-configure vdu)

### (create-vdu)

### (vdu-load vdu lines ox oy cx cy)

## VP methods

### :create -> gui/vdu/create

```code
outputs
:r0 = vdu object (ptr)
trashes
:r0-:r5, :d0-:d15
```

### :deinit -> gui/vdu/deinit

```code
inputs
:r0 = vdu object (ptr)
outputs
:r0 = vdu object (ptr)
trashes
:r1-:r4, :d0-:d15
```

### :draw -> gui/vdu/draw

```code
inputs
:r0 = view object (ptr)
outputs
:r0 = view object (ptr)
trashes
:r1-:r14, :d0-:d15
```

### :glyphs -> gui/vdu/glyphs

```code
inputs
:r0 = vdu object (ptr)
outputs
:r0 = vdu object (ptr)
trashes
:r1-:r14, :d0-:d15
info
the textures of its chars past those every font has from the start, each
made the first time it is one of them. The GUI, that draws, never makes
one: that may wait, and it must not. A char the font has not is left out,
and is drawn as a dot
```

### :init -> gui/vdu/init

```code
inputs
:r0 = vdu object (ptr)
:r1 = vtable (pptr)
outputs
:r0 = vdu object (ptr)
trashes
:r1-:r5, :d0-:d15
```

### :vtable -> gui/vdu/vtable

