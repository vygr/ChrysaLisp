# The ChrysaLisp GUI Compositor: A Detailed Look

The ChrysaLisp GUI compositor is responsible for efficiently redrawing portions
of the screen that have changed. It uses a view tree, dirty regions, and opaque
regions to determine what needs to be drawn and where, ultimately interacting
with a host-specific graphics backend through an array of function pointers
(`host_gui_funcs`).

## Core Concepts

1. **View Tree:** UI elements (`View` objects and their derivatives) are
   arranged in a hierarchical tree. A parent view contains child views.
   Coordinates are typically relative to the parent.

2. **Dirty Regions (`view_dirty_region`):** Each view can have a
   `view_dirty_region`. This is a `:region` object (see below) representing
   the area *within that view's local coordinates* that needs to be redrawn.
   Changes to a view (e.g., text update, resize) will mark its region as
   dirty.

3. **Opaque Regions (`view_opaque_region`):** A view can also declare an
   `view_opaque_region`. This signifies areas within the view that are fully
   opaque, meaning nothing behind them will be visible. This is crucial for
   optimization.

4. **`view_flag_dirty_all`:** If this flag is set on a view, its entire area
   is considered dirty.

5. **`view_flag_opaque`:** If this flag is set, the view's entire bounding box
   is considered its opaque region.

   A class says what of it is solid by its `:solid`, `:nil`, `:t`, or a box and
   how round its corners are, `(x y width height radius location)`, and
   `:mark_solid`, called as it is laid out, tells the compositor. It is the
   partner of `:draw`: a class that draws itself another way has a `:solid` of
   its own. Too little costs time, most on a machine with no GPU; too much
   leaves what was there before showing. A thing with round corners is seen
   through, as to cut what is under it into the regions round them takes longer
   than to draw it, but for a window, most of it one plain middle.

6. **Clipping:** Drawing operations are clipped to specific rectangular areas
   to ensure views don't draw outside their designated visible portions.

7. **Backbuffer:** All drawing operations are first performed on an
   off-screen "backbuffer" (`SDL_Texture *backbuffer` in SDL, `pixel_t
   *backbuffer` in raw, or an equivalent concept). This backbuffer is then
   copied (flushed) to the screen in one go to prevent flickering.

8. **Host Abstraction:** The compositor interacts with the actual graphics
   hardware/library (SDL, framebuffer, raw blitter) through an array of
   function pointers: `host_gui_funcs`. This keeps the core compositing logic
   platform-agnostic.

## The `:region` Class (from `gui/region/class.vp`)

The `:region` class is fundamental to the compositor. It represents an
arbitrary 2D area as a collection of **non-overlapping rectangles**. This is
a key characteristic.

* **Representation:** A `:region` is internally a linked list of `rect`
  structures. Each `rect` has `x, y, x1, y1` coordinates.

* **Key Operations:**

    * `:region :copy_rect(heap, src_region, dst_region, x, y, x1, y1)`: Copies
      the portion of `src_region` that intersects with the rectangle `(x, y,
      x1, y1)` into `dst_region`.

    * `:region :paste_rect(heap, dst_region, x, y, x1, y1)`: Adds the
      rectangle `(x, y, x1, y1)` to `dst_region`. If the new rectangle
      overlaps with existing rectangles in `dst_region`, they are merged to
      maintain the non-overlapping property. This might involve splitting and
      combining existing rects.

    * `:region :remove_rect(heap, region, x, y, x1, y1)`: Subtracts the
      rectangle `(x, y, x1, y1)` from `region`. This can result in existing
      rectangles in `region` being split, resized, or removed.

    * `:region :cut_rect(heap, src_region, dst_region, x, y, x1, y1)`: Similar
      to `copy_rect` but *moves* the intersecting portion from `src_region`
      to `dst_region`, effectively removing it from `src_region`.

    * `:region :clip_rect(heap, region, x, y, x1, y1)`: Modifies `region` so
      that it only contains parts that are within the rectangle `(x, y, x1,
      y1)`.

    * `:region :translate(region, dx, dy)`: Moves all rectangles in `region`
      by `(dx, dy)`.

    * `:region :free(heap, region)`: Deallocates all rectangles within the
      `region` and clears it.

    * `:region :bounds(region)`: Returns the overall bounding box `(bx, by,
      bx1, by1)` that encompasses all rectangles in the `region`.

    * **Heap:** All region operations take a `heap` parameter, which is
      `statics_gui_rect_heap`. This heap is used for
      allocating/deallocating the `rect` nodes within the region lists.

## The Compositing Process

The compositing process is typically triggered by the `gui-update` Lisp
function, which calls the C++ `:host_gui :update` method.

```image
docs/diagrams/compositor_passes.cwb
```

**1. `:host_gui :update` (service/gui/class.vp)**

The whole frame is one `:sys_task :callback`, on the host's stack. While it runs no other task can change a view, so a frame is
worked out from one state of the tree. A view's Lisp `:draw` runs there, in
the GUI's Lisp, which `gui-init` puts in the kernel's tcb for it.

* If the GUI is not initialized (`statics_gui_init`), calls
  `:host_gui :init`; if `statics_gui_flags` say the host window changed
  size, `:host_gui :resize`.

* If the `statics_gui_dirty_flag` is set (meaning something needs
  redrawing):

    1. A frame list is made, `statics_gui_draws`.

    2. `:host_gui :composite(statics->statics_gui_screen, ...)`: the passes
       detailed below, which put each view to be drawn in the frame list,
       the view and its dirty region.

    3. `:host_gui :replay`: `begin_composite`, then for each view of the
       frame, for each rect of its dirty region, `set_clip` to it and the
       view's list of draws played where the view is; `end_composite`, and
       `flush` of the dirty bounds.

    4. `:host_gui :frame_free`: the frame's dirty regions freed, its views
       let go of, and the frame list freed.

    5. Clears `statics_gui_dirty_flag` and frees the temporary views in
       `statics_gui_temps`.

**Lists of draws, kept.** A view's `:draw`, Lisp or VP, does not call the
host. Its `ctx` calls (`:ctx_set_color`, `:ctx_box`, `:ctx_filled_box`,
`:ctx_blit`, gui/ctx/class.vp) add to the view's own list of draws,
`+view_draws`, in its own coordinates and not clipped: a colour, a box, a
filled box, or a blit, which holds a reference to its texture so it can not
go while the list has it. The list is kept from frame to frame. A view
uncovered, or moved, draws its list again, and its `:draw` is not run. It is
run again, the list let go of (`:view :forget_draws`), when:

* the view is marked dirty itself, `:add_dirty`, `:dirty`, or a
  `+view_flag_dirty_all` set (`+view_flag_redraw`);

* a view it is in is, the redraw flag passed down in the first pass;

* it is a new size from when it last drew;

* it keeps no list at all, `+view_flag_nocache`, as the vdu does, which
  draws only the lines that are dirty.

So the rule for a view: whatever changes what its `:draw` would draw marks
it dirty, `:add_dirty`, `:dirty` and the like. Nothing else tells the
compositor its list is old. And any change of a view's opaque region,
`:add_opaque`, `:sub_opaque`, `:clr_opaque`, or its `+view_flag_opaque`,
needs a dirty too: the region is also what the compositor draws nothing
behind. That is the application's to do, at the level it works at, not each
widget's at the level of its parts: one `:dirty` of a view marks all in it. Before the
lists were kept, a view that changed its look and said nothing still came
out right wherever something else was drawn again; now its old list is
played, and where it is opaque nothing behind it is drawn either, so what
was on the screen there stays. The Edit's masks were such: a `Mask` draws
its opaque region, and `:underlay` changed the regions with `:add_opaque`
and `:clr_opaque`, which mark nothing, so a selection drawn once stayed
drawn and the new one was left unpainted under the text. The apps that
call `:underlay`, Terminal, Editor, Viewer and Hexview, now mark the Edit
dirty after it.

A list is played once for each rectangle of the view that is to be drawn, and an
entry that has none of it in that rectangle is passed over: a page cut into many
by what is over it does not cost all of its words each time.

`:change_dirty` ends in `:dirty_all`, so the view and those in it draw
again. A move and nothing else is `:move_dirty`, which keeps their lists; a
window dragged by its title is moved so. `+view_flag_drawn` says a view has
drawn, so one that draws nothing has no list.

`:view :hide` puts a temporary view in the hidden view's place in its
parent's list, holding the hidden area as its dirty region. Its place in the
list matters: the compositor pastes it onto the parent after the views behind
it and before those in front, so the views behind draw that area again and
those in front still cover it. It is a plain `View` to Lisp, given the class
at the root of the hidden view's classes, so any walk of the tree that meets
it before the frame finds a `View`'s methods, an empty list of children and
no `:draw`. It is flagged `+view_flag_hidden`, so no layout places it and no
hit finds it, and `(screen-children)` in the GUI service leaves it out of the
windows.

**2. `:host_gui :composite(root_view, ...)` (service/gui/class.vp)**

This is the heart of the compositor and involves multiple passes over the
view tree.

* **Pass 1: Visibility and Opaque Region Calculation (Backward Tree
  Traversal)**

    * Uses `:view :backward_tree` to traverse the view tree from the rearmost
      children up to the root.

    * **`visible_down_callback`:**

        * Calculates the view's absolute screen coordinates (`view_ctx_x`,
          `view_ctx_y`).

        * If the current view is opaque (`view_flag_opaque` or has an
          `view_opaque_region`):

            * If `view_flag_opaque`, its entire bounding box is considered.
              Otherwise, its `view_opaque_region` (translated to parent
              coordinates) is used.

            * This opaque area is *removed* from the `view_dirty_region` of
              all its ancestors up to the root using `:region :remove_rect`
              or `:region :remove_region`. This is crucial: if a child is
              opaque, its ancestors don't need to redraw the area it covers.

    * **`visible_up_callback`:**

        * If `view_flag_dirty_all` is set for the current view, its entire
          area (0, 0, width, height) is `:region :paste_rect`'d into its
          *local* `view_dirty_region`.

        * The view's `view_dirty_region` is then clipped to its parent's
          bounds, in its own coordinates (`:region :clip_rect`).

        * This (now clipped) local `view_dirty_region` is then
          `:region :paste_region`'d into its parent's `view_dirty_region`,
          offset by the view's x, y.

        * The view's local `view_dirty_region` is then freed (`:region
          :free`).

    * **Result of Pass 1:** The `root_view` (screen) now has a
      `view_dirty_region` that represents all areas on the screen that need
      redrawing, *excluding* areas covered by opaque views that themselves
      are not dirty.

* **Pass 2: Distribute Visible Regions and Build Draw List (Forward Tree
  Traversal)**

    * Uses `:view :forward_tree` to traverse the view tree from the root down
      to the children.

    * **`distribute_down_callback`:**

        * The parent's `view_dirty_region` (which is the area *it* needs to
          draw) is copied (`:region :copy_rect`) into the current child's
          `view_dirty_region`, translated and clipped to the child's local
          bounds. This child's `view_dirty_region` now represents the
          *actual visible area* it is responsible for drawing.

        * If the child has a non-empty `view_dirty_region` after this
          clipping:

            * If the child is opaque: its `view_opaque_region` (translated
              and clipped to the parent's current dirty region) is
              *removed* (`:region :remove_rect` or `:region :remove_region`)
              from the parent's `view_dirty_region`. This prevents siblings
              drawn *after* (and behind) this opaque child from redrawing
              the area it will cover.

        * The callback returns a flag indicating whether to descend into this
          child's children (typically yes, unless the child's dirty region is
          empty).

    * **`distribute_up_callback`:** Adds the view to the draw list
      (`ctx_flist`, a slot of the composite's frame) if it has a
      non-empty `view_dirty_region`; no region operations here.

    * **Result of Pass 2:** A draw list (`ctx_flist`) is populated containing
      only the views that have a non-empty (visible and dirty) region to
      draw. Each view in this list has its `view_dirty_region` correctly set
      to the area it needs to render.

* **Pass 3: Lists of Draws**

    * The compositor iterates through the `ctx_flist` (draw list).

    * For each view in the list:

        * If it has not drawn, or is a new size, its list is let go of and
          its `:draw` method is run, which adds to a new list. Else its kept
          list is used.

        * The view, with a reference, and its `view_dirty_region` go in the
          frame list, and the view is left with no dirty region, so any
          marked on it now is for the next frame.

    * The frame is put on the host, each rect of a view's dirty region the
      clip of its list played where the view is, `view_ctx_x`,
      `view_ctx_y`, and then the regions are freed.

## Summary of Region Usage

* **`view_dirty_region`:**

    * Accumulates dirty areas from children upwards (Pass 1,
      `visible_up_callback`).

    * Gets reduced by opaque children below it (Pass 1,
      `visible_down_callback`).

    * Is distributed downwards to children, becoming their specific drawing
      area (Pass 2, `distribute_down_callback`).

    * Is handed to the frame, the clip region(s) for the view's list of
      draws as it is put on the host, then freed (Pass 3).

* **`view_opaque_region`:**

    * Used to subtract from ancestor's dirty regions (Pass 1,
      `visible_down_callback`).

    * Used to subtract from parent's dirty region before passing to
      subsequent siblings (Pass 2, `distribute_down_callback`).

* **`:region :paste_rect`:** Used to add areas to a `view_dirty_region` (e.g.,
  a view marking itself dirty, or a parent accumulating child dirty areas).

* **`:region :remove_rect` / `:region :remove_region`:** Used to subtract
  opaque areas from dirty regions.

* **`:region :copy_rect`:** Used when distributing a parent's dirty region
  to a child.

* **`:region :translate`:** Used to convert regions between parent and child
  coordinate systems.

* **`:region :clip_rect`:** Used to clip a view's dirty region to its
  parent's bounds, in the view's own coordinates.

## Conclusion

This compositor design is quite sophisticated. By distinguishing between a
view's self-declared dirty area, its opaque area, and the final clipped
visible region it needs to draw, it effectively minimizes redundant drawing
operations. The `:region` class, with its ability to manage complex
non-overlapping rectangular areas through CSG-like operations (union via
paste, subtraction via remove, intersection via clip), is the cornerstone of
this efficiency.

It correctly handles overlapping opaque and transparent views, ensuring that
only the truly visible and changed pixels are processed by the host graphics
backend.
