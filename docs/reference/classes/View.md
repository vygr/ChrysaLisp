# View

```image
docs/reference/classes/View.cwb
```

```code
(View) -> view

override the default 'this' env with a View component
```

### :add_after

```code
(. sibling :add_after view) -> sibling
```

### :add_back

```code
(. view :add_back child) -> view
```

### :add_before

```code
(. sibling :add_before view) -> sibling
```

### :add_child

```code
(. view :add_child child) -> view
```

### :add_dirty

```code
(. view :add_dirty x y width height) -> view
```

### :add_front

```code
(. view :add_front child) -> view
```

### :add_opaque

```code
(. view :add_opaque x y width height) -> view
```

### :change

```code
(. view :change x y width height [flag]) -> view
```

### :change_dirty

```code
(. view :change_dirty x y width height [flag]) -> view
```

### :children

```code
(. view :children) -> (child0 child1 ...)
```

### :clr_opaque

```code
(. view :clr_opaque) -> view
```

### :connect

```code
(. view :connect id) -> view
```

### :constrain

```code
(. view :constrain [flag]) -> view
```

### :constraint

```code
(. view :constraint) -> (width height)
```

### :constraints

```code
(. view :constraints) -> view
```

### :ctx_blit

```code
(. view :ctx_blit texture col x y width height [sx sy [sw sh]]) -> view
```

### :ctx_blit_nine

```code
(. view :ctx_blit_nine texture col x y width height corner middle) -> view

a texture of nine parts, four corners and what is between them, middle
long, stretched to the box. No corner is more than half of a side
```

### :ctx_box

```code
(. view :ctx_box x y width height) -> view
```

### :ctx_filled_box

```code
(. view :ctx_filled_box x y width height) -> view
```

### :ctx_filled_region

```code
(. view :ctx_filled_region region) -> view
```

### :ctx_panel

```code
(. view :ctx_panel col flags depth x y width height) -> view

a panel that stands up or is sunk, by its edges. They are a little
brighter and a little darker than its face, enough to be seen
and no more
With a :border_radius, the user's, it is a sheet, and
one with no paper at all is not drawn
```

### :ctx_set_color

```code
(. view :ctx_set_color col) -> view
```

### :ctx_skin

```code
(. view :ctx_skin style border radius col x y width height [location shadow dark plain]) -> view

a box in a colour, the nine sections of a sheet stretched to it,
lib/gui/skin.inc. style is the property that has its greys,
:border_skin_raised, or :flat. Its face is seen through as the colour is.
plain is filled with just that colour, but for its edge
```

### :ctx_trough

```code
(. view :ctx_trough col x y width height) -> view

a trough for something to move in, a slider's or a progress bar's:
a shade darker than col with a thin edge a shade darker again, and
no black line. Those of a group are one trough, round only outside
```

### :dirty

```code
(. view :dirty) -> view
```

### :dirty_all

```code
(. view :dirty_all) -> view
```

### :emit

```code
(. view :emit) -> view
```

### :find_id

```code
(. view :find_id target_id) -> :nil | target_view
```

### :find_owner

```code
(. view :find_owner) -> :nil | netid
```

### :flatten

```code
(. view :flatten) -> (child0 child1 ...)
```

### :get_bounds

```code
(. view :get_bounds) -> (x y width height)
```

### :get_constraint

```code
(. view :get_constraint) -> (width height)
```

### :get_flags

```code
(. view :get_flags) -> flags
```

### :get_id

```code
(. view :get_id) -> id
```

### :get_pos

```code
(. view :get_pos) -> (x y)
```

### :get_relative

```code
(. view :get_relative child) -> (x y w h)
```

### :get_size

```code
(. view :get_size) -> (width height)
```

### :groups

```code
(. view :groups) -> :t | :nil

is it one of a group with those of its like beside it
```

### :hide

```code
(. view :hide) -> view
```

### :hit_tree

```code
(. view :hit_tree x y) -> (hit_view | :nil rx ry)
```

### :layout

```code
(. view :layout) -> view
```

### :mark_solid

```code
(. view :mark_solid) -> view

what is solid of it told to the compositor, as it is laid out
```

### :mouse_inside

```code
(. view :mouse_inside event) -> :t | :nil

is the mouse of a mouse event in the view
```

### :move_dirty

```code
(. view :move_dirty x y) -> view

moved, and nothing else of it changed: it is drawn where it was
and where it now is, and what it drew is drawn again, the lists of
draws of it and the views in it kept, their :draw not run
```

### :pref_size

```code
(. view :pref_size) -> (width height)
```

### :set_bounds

```code
(. view :set_bounds x y width height) -> view
```

### :set_constraint

```code
(. view :set_constraint width height) -> view
```

### :set_flags

```code
(. view :set_flags value mask) -> view
```

### :set_owner

```code
(. view :set_owner netid) -> view
```

### :set_pos

```code
(. view :set_pos x y) -> view
```

### :set_size

```code
(. view :set_size width height) -> view
```

### :solid

```code
(. view :solid) -> :nil | :t | (x y width height radius location)

what of it nothing is seen through, as it is drawn in the theme
there is: none, all, or a box with the round corners of its place in
a group. A class that draws itself another way says so by its own.
A box with round corners is two regions to the compositor, and to
cut what is under by them is longer than to draw it for a thing as
small as a button, so only a window, most of it one plain middle,
gives one: any other with round corners is seen through.
What is under it is not drawn, which without a GPU is most of the
time a window takes: all that is solid is to be said, and no more
```

### :sub

```code
(. view :lisp_sub) -> view
```

### :sub_opaque

```code
(. view :sub_opaque x y width height) -> view
```

### :to_back

```code
(. view :to_back) -> view
```

### :to_front

```code
(. view :to_front) -> view
```

### :trans_dirty

```code
(. view :trans_dirty rx ry) -> view
```

### :want_size

```code
(. view :want_size) -> (width height)

the size it would like, those in it having said, :want_width and
:want_height, in what their :min_width is in. They are measured at that,
only for now, as :min_width and :min_height are the least a view may
be, what the window can be dragged down to, and they stay so
```

### :wheel_view

```code
(. view :wheel_view) -> :nil | view

what takes a turn of the wheel over it, it or the nearest it is in
that has a :mouse_wheel
```

