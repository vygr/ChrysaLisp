# UI Widgets and UI trees

A UI widget is an instance of a Lisp class that inherits from the Lisp View
class. The View class is the base class for all UI widgets and this class
itself inherits from the VP `:hmap` class.

Widgets can be added as children of other widgets. This uses exactly the same
parenting mechanism as when a Lisp function is allocated a new local
environment when invoked.

This means that a widget instance IS a Lisp environment, and can hold symbol
bindings and properties in the same way the Lisp execution environment does !

When you use `(get :paper this)` on a widget instance a search will be made
starting at this widget for the symbol binding, if not found at this level then
the search will proceed to the parent widget, all the way up to the root widget
if needed.

Although widgets inherit their methods from the parent class, they in effect
inherit their properties from the parent UI tree at run time.

```image
docs/diagrams/widget_tree.cwb
```

This is extremely useful and very powerful in a UI context. As we already
mentioned above we could have a single property `:paper` held at the root
widget and, if no descendant in the UI tree also defines that property, any
look up of the `:paper` property, at a leaf widget say, will find the root
definition. So the Window can set the colour scheme for the entire widget tree
!

In the same way that `(get :paper this)` will search the parent UI tree, using
`(def? :paper this)` will only check the current widget ! Some properties are
best not inherited from the parent UI tree. For example the `:min_width`
property would be a good candidate to be searched for with `(def?)`.

Use of `(set this :paper +argb_red)` and `(def this :paper +argb_black)`
likewise work exactly as they do in Lisp source programs. `(set)` will search
the tree, `(def)` will not. All the mechanisms described in the properties
section of the [`environment.md`](../lisp/environment.md) document apply to UI trees !

## View class

The View class is the base widget class. Its main function is to interface to
the VP level GUI compositor. It defines a rectangular region that will be
rendered by calling the widget `:draw` methods. The GUI task will make this
call when and if it calculates that this widget needs to redraw itself, when it
does so each widget subclass overrides the `:draw` method and uses VP drawing
methods to render that particular widget.

A simple example of a `:draw` method from the Backdrop class, in fact the
Backdrop class only consists of an overridden `:draw` method:

```file
gui/backdrop/lisp.inc
```

This class defines a `:style` and a `:spacing` property and these control what
pattern of lines, if any, will be drawn to form the widgets image.

The View class defines primitive methods to allow UI trees to be constructed
and examined, `:add_child, :sub, :children` etc. Plus defines ways to ask a
widget about its desired size and current position, `:pref_size, :get_pos,
:get_size` etc. Take a look at the `gui/view/lisp.inc` file for the full list.

Apart from its appearance a widget can also override methods that control its
interaction with the mouse or keyboard. `:mouse_down, :mouse_up, :mouse_move,
:mouse_enter, :mouse_exit, :mouse_wheel` for the mouse and `:key_down, :key_up`
for the keyboard.

These interaction methods are called from the Window class `:event` method. We
[already covered](event_dispatch.md) that this call is made by an application for any internal
widget events as the default `main` mailbox dispatch action.

## Layout classes

A layout widget is an instance of a class that's used to position its children
in a particular way. It normally has no `:draw` method and is a transparent
object. Its only effect is to control the child widgets.

Let's jump straight in and show the Grid class:

```file
gui/grid/lisp.inc
```

A Grid or a Flow given a `:filled`, a colour or the name of one the theme has,
`:filled :paper_page`, paints that under all that is in it, and only then has it
anything of its own to draw.

This class uses two properties `:grid_width` and `:grid_height` to control the
position of child widgets. It does not give a default value to these on
construction, these are normally set using the UI builder macros, more to come
on those later in this document.

Layout widgets override the `:layout` method to do the positioning, calling
`:change` on the child widgets as required. This Grid class gives each child an
equal width and height in a regular grid spacing.

These layout widgets also override the `:pref_size` method, they gather
information from their children in order to calculate what the preferred size
of this container should be.

For a more involved layout, take a look at the [Flow](../reference/classes/Flow.md) widget,
`gui/flow/lisp.inc`, this allows you to specify a direction of flow (or none),
as well as various options for stretching and alignment of the child widgets.

### Where a widget is in its group

As a Grid or a Flow lays out its children it tells each that is one of a group,
a button, which sides of it are on the outside, its `:location`:
`+flag_location_left`, `_right`, `_top` and `_bottom` of `lib/gui/skin.inc`, or
`+flag_location_all` for one alone. The widget's `:draw` goes by them, so the
left button of a bar has its left corners round and the right one its right, a
keypad is one shape with four round corners, and what belongs together is seen
to, with nothing said by the app.

A bar of several groups has a `(ui-buttons)` for each, given the event of its
first button:

```code
(ui-tool-bar *main_toolbar* ()
	(ui-buttons (+sym_undo +sym_redo) +event_undo)
	(ui-buttons (+sym_cut +sym_copy +sym_paste) +event_cut))
```

A radio bar has its buttons by its index of them, so it is one bar, and a button
that begins a group is told so, `(def button :group_start :t)`. A theme with no
round corners, Classic, shows no groups.

### A row with a slider in it

A row makes all in it as high as the highest. A slider keeps its own height in a
flow of its own, in the row:

```code
(ui-flow _ (:flow_flags +flow_right_fill)
	(ui-label _ (:text "size"))
	(ui-flow _ (:flow_flags (bit-mask +flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter))
		(ui-slider *size* (:value 0 :maximum 100 :portion 10))))
```

### Size a view where it is

The room round words, `:border_pad`, and a view's font are the theme's, found up
through what the view is in. So `(. view :pref_size)` is asked of a view that is
in its window already: one asked before it is added has none of them, and is
smaller than it will be.

## UI builder macros

While you could manually create each widget instance and construct the UI tree
manually, defining each property on every widget by hand. This would prove
quite tedious and error prone.

The UI builder macros take away much of the effort in doing this. They rely on
the nested macro expansion facility of ChrysaLisp to create a `(progn)` that
calls widget constructors, sets default properties, plus lets you override
those defaults and define your own, set up user event ids with `:connect` and
take care of building the tree with the `:add_child` methods.

These macros are defined in the `gui/lisp.inc` file. Two of these macros are
used to start a tree definition. `(ui-window)` and `(ui-root)`. Then follow
with the macros for further nested widgets.

Some of these macros will create multiple widgets and their containers. Macros
that define layouts, or widgets that can have child objects, take an optional
body form that allows nesting, these nested body macro sub trees will be added
to their parent using the `:add_child` method call.

So let's show a simple example before detailing each macro. In the details
section we will list the relevant properties for each widget, those that are
directly used by that widget subclass. Please look through sources in the
`gui/` folder to familiarise yourself with the most up to date properties and
options.

This from the `apps/fonts/app.lisp` demo:

```lisp
(enums +event +event_size
	(enum prev next))

(ui-window *window* ()
	(ui-title-bar *window_title* "Fonts" (+sym_close) +event_close)
	(ui-tool-bar *main_toolbar* ()
		(ui-buttons (+sym_prev +sym_next) +event_prev))
	(ui-scroll *symbol_scroll* +scroll_flag_vertical
			(:min_width 256 :min_height 128)))

(ui-tool-tips *main_toolbar* '("prev" "next"))

*window*
```

Here we define a Window that has a Title bar, Toolbar and Scroll region. The
Title bar has a single close Button that will send an action event of
`+event_close`. The Toolbar contains two Buttons who's action events will be
`+event_prev` and `+event_next`.

### (ui-window name [props] [body]) -> window

```file
gui/lisp.inc "macro ui-window" ""
```

```lisp
(ui-window *ui_window*
	(:min_width 192
	:min_height 192
	:font (get :font_window *env*)
	:ink (get :ink_window *env*)
	:paper (get :paper_window *env*)
	:ink_hint (get :ink_hint *env*)
	:ink_no_hint (get :ink_no_hint *env*)
	:border (get :border_window *env*)
	:shadow (get :shadow_window *env*)
	:zoom 1.0)
	(ui-button _
		(:text "Main Area"
		:border 0)))

*ui_window*
```

Creates a Window instance, with name (use _ if not required), optional property
list and nested forms.

This macro creates a Window with a `+flow_down_fill` Flow child, nested forms
are added to that Flow.

The `(ui-props)` function is used to merge default properties with user
supplied overrides. For the Window widget you can see root defaults set for
properties that are not used by the window directly but are defaults for the
other widgets in the tree.

A variant given for a plain property, `(:paper :paper_toolbar)`, is the user's
value of that variant, `(get :paper_toolbar *env*)`, as the view is made, and
which variant it was is kept in `:variants`, so a new theme can find it again.
A value given by hand after it, `(def view :paper +argb_white)`, is the view's
own: a new theme or user leaves it, and `(view-variant)` gives it its variant
back.
`*env*` is the user's environment, each app task its own: `usr/env.inc` has the
defaults of the system, and a user's own `usr/<user>/env.inc` gives only what
they have otherwise, `(def *env* :paper_window 0xff00c000 ...)`. The GUI puts
the properties of views from it on the screen, which every window is in.

#### Properties

`:paper :border :shadow :child :min_width :min_height :tip_mbox :zoom`

### (ui-grid name [props] [body]) -> grid

```file
gui/lisp.inc "macro ui-grid" ""
```

```lisp
(ui-window *ui_grid*
	(:min_width 128
	:min_height 0)
	(ui-grid _
		(:grid_width 3
		:grid_height 2)
		(ui-button _ (:text "Cell 1"))
		(ui-button _ (:text "Cell 2"))
		(ui-button _ (:text "Cell 3"))
		(ui-button _ (:text "Cell 4"))
		(ui-button _ (:text "Cell 5"))
		(ui-button _ (:text "Cell 6"))))

*ui_grid*
```

Creates a Grid instance, with name, optional property list and nested forms.

#### Properties

`:grid_width :grid_height`

If `:grid_width` or `:grid_height` equals 0 then that property will be
calculated based on the number of child views contained.

### (ui-flow name [props] [body]) -> flow

```file
gui/lisp.inc "macro ui-flow" ""
```

```lisp
(ui-window *ui_flow*
	(:min_width 128
	:min_height 0)
	(ui-flow _
		(:flow_flags +flow_right)
		(ui-button _ (:text "Cell 1"))
		(ui-button _ (:text "Cell 2"))
		(ui-button _ (:text "Cell 3"))
		(ui-button _ (:text "Cell 4"))
		(ui-button _ (:text "Cell 5"))
		(ui-button _ (:text "Cell 6"))))

*ui_flow*
```

Creates a Flow instance, with name, optional property list and nested forms.

#### Properties

`:flow_flags :min_width :min_height`

Flow flags defined in `gui/flow/class.inc`.

```
+flow_flag_left +flow_flag_right +flow_flag_up +flow_flag_down
+flow_flag_fillw +flow_flag_fillh +flow_flag_lastw +flow_flag_lasth
+flow_flag_align_hcenter +flow_flag_align_hleft +flow_flag_align_hright
+flow_flag_align_vcenter +flow_flag_align_vtop +flow_flag_align_vbottom
```

Useful flow combos:

```
+flow_down +flow_up +flow_right +flow_left
+flow_down_fill +flow_up_fill +flow_right_fill +flow_left_fill
+flow_stack_fill +flow_left_right +flow_up_down
```

### (ui-stack name tabs [props] [body]) -> stack

```file
gui/lisp.inc "macro ui-stack" ""
```

```lisp
(ui-window *ui_stack*
	(:min_width 192
	:min_height 192)
	(ui-stack _ '("Tab 1" "Tab 2" "Tab 3")
		(:paper +argb_white)
		(ui-button _ (:text "View 1"))
		(ui-button _ (:text "View 2"))
		(ui-button _ (:text "View 3"))))

*ui_stack*
```

Creates a Stack instance, with name, selection tabs from the given list,
optional property list and nested forms.

#### Properties

`:font`

### (ui-files name title event [props]) -> files

```file
gui/lisp.inc "macro ui-files" ""
```

```lisp
(enums +event +event_size
	(enum file_folder_action file_leaf_action))

(ui-window *ui_files*
	(:min_width 128
	:min_height 128)
	(ui-files view "Files" +event_file_folder_action
		(:min_width 0
		:paper 0
		:font (get :font_medium_terminal *env*))))

(. view :populate "docs/lisp/" ".md")
(bind '(w h) (. view :pref_size))
(. view :change 0 0 w h)

*ui_files*
```

Creates a Files instance, with name, base event id and optional property list.

#### Properties

`:action_event :font`

### (ui-spinner name [props]) -> spinner

```file
gui/lisp.inc "macro ui-spinner" ""
```

```lisp
(ui-window *ui_spinner*
	(:min_width 0
	:min_height 0)
	(ui-spinner _
		(:value 50
		:maximum 100
		:minimum 0)))

*ui_spinner*
```

Creates a value Spinner instance, with name and optional property list.

#### Properties

`:value :maximum :minimum`

### (ui-hchart name title marks [props]) -> hchart

```file
gui/lisp.inc "macro ui-hchart" ""
```

```lisp
(ui-window *ui_hchart*
	(:min_width 128
	:min_height 0)
	(ui-hchart view "My Chart" 10
		(:paper +argb_green
		:units 1024)))

(times 3 (. view :add_bar))

*ui_hchart*
```

Creates a hchart instance, with name, title, marks and optional property list.

#### Properties

`:units :maximum`

### (ui-title name [props]) -> title

```file
gui/lisp.inc "macro ui-title" ""
```

```lisp
(ui-window *ui_title*
	(:min_width 0
	:min_height 0)
	(ui-title _
		(:paper (get :paper_title *env*)
		:ink (get :ink_window *env*)
		:border (get :border_title *env*)
		:font (get :font_title *env*)
		:text "My Title")))

*ui_title*
```

Creates a Title instance, with name and optional property list.

#### Properties

`:border :font :text :paper :ink`

### (ui-title-bar name title symbols event [props]) -> flow

```file
gui/lisp.inc "macro ui-title-bar" ""
```

```lisp
(ui-window *ui_title_bar*
	(:min_width 256
	:min_height 0)
	(ui-title-bar _ "My Title Bar" (+sym_close +sym_max +sym_min) +event_close))

*ui_title_bar*
```

Creates a title bar, consisting of a Flow instance that contains Buttons and a
named Title instance.

The symbols list consists of unicode symbol values. You can use the Fonts
application to find a unicode symbol value.

### (ui-text name [props]) -> text

```file
gui/lisp.inc "macro ui-text" ""
```

```lisp
(ui-window *ui_text*
	(:min_width 0
	:min_height 0)
	(ui-text _
		(:offset 0
		:paper 0
		:ink (get :ink_window *env*)
		:font (get :font_window *env*)
		:text "Look At Me")))

*ui_text*
```

Creates a Text instance, with name and optional property list.

#### Properties

`:paper :ink :text :font :min_width :min_height :offset`

### (ui-label name [props] [body]) -> label

```file
gui/lisp.inc "macro ui-label" ""
```

```lisp
(ui-window *ui_label*
	(:min_width 0
	:min_height 0)
	(ui-label _
		(:paper (get :paper_window *env*)
		:ink (get :ink_window *env*)
		:border (get :border_label *env*)
		:font (get :font_window *env*)
		:text "Look At Me")))

*ui_label*
```

Creates a Label instance, with name, optional property list and nested forms.

Label allows `:flow_flags` that control position and alignment of the label
text, by default, set to `+flow_flag_right +flow_flag_align_vcenter`.

#### Properties

`:paper :ink :text :font :border :min_width :min_height`

### (ui-status name [props] [body]) -> status

```file
gui/lisp.inc "macro ui-status" ""
```

Creates a Status instance, a Label for words that change: it is as wide as its
`:min_width`, or the room it is given, never its words, which are cut off at its
edge. So what it says never moves the least size of its window.

### (ui-button name [props] [body]) -> button

```file
gui/lisp.inc "macro ui-button" ""
```

```lisp
(ui-window *ui_button*
	(:min_width 0
	:min_height 0)
	(ui-button _
		(:paper (get :paper_window *env*)
		:ink (get :ink_window *env*)
		:border (get :border_button *env*)
		:font (get :font_window *env*)
		:text "Click Me"
		:tip_text "a button")))

*ui_button*
```

Creates a Button instance, with name, optional property list and nested forms.

A button with `:highlighted` of `:t` is lit, as one that is on or chosen of several
is: `(def (. button :dirty) :highlighted :t)`. A bar of them does so by itself,
`ui-radio-bar` and `ui-toggle-bar`.

The `:paper` an app gives a button is what it is filled with, that very colour.
One with none has the theme's, with its light and shade.

Button allows `:flow_flags` that control position and alignment of the label
text, by default, set to `+flow_flag_down +flow_flag_align_hcenter
+flow_flag_align_vcenter`.

#### Properties

`:paper :ink :text :font :border :min_width :min_height :tip_text`

### (ui-buttons symbols event [props])

```file
gui/lisp.inc "macro ui-buttons" ""
```

```lisp
(enums +event +event_size
	(enum undo redo rewind))

(ui-window *ui_buttons*
	(:min_width 0
	:min_height 0
	:font (get :font_symbol *env*))
	(ui-buttons (+sym_undo +sym_redo +sym_rewind) +event_undo))

*ui_buttons*
```

Creates a set of Button instances, with symbols list, event base and optional
property list.

The symbols list consists of UTF8 encoded strings or unicode symbol values. You
can use the Fonts application to find a unicode symbol value.

#### Properties

`:paper :ink :text :font :border`

### (ui-tool-bar name [props] [body]) -> flow

```file
gui/lisp.inc "macro ui-tool-bar" ""
```

```lisp
(enums +event +event_size
	(enum undo redo rewind))

(ui-window *ui_toolbar*
	(:min_width 0
	:min_height 0)
	(ui-tool-bar view ()
		(ui-buttons (+sym_undo +sym_redo +sym_rewind) +event_undo)))

(ui-tool-tips view '("undo" "redo" "rewind"))

*ui_toolbar*
```

Creates a Toolbar instance, with name, optional property list and nested forms.

### (ui-radio-bar name symbols [props]) -> radiobar

```file
gui/lisp.inc "macro ui-radio-bar" ""
```

```lisp
(ui-window *ui_radiobar*
	(:min_width 0
	:min_height 0)
	(ui-radio-bar view (+sym_plain +sym_grid +sym_lines +sym_axis)
		(:paper (get :paper_toolbar2 *env*))))

(ui-tool-tips view '("plain" "grid" "lines" "axis"))
(. view :set_selected 0)

*ui_radiobar*
```

Creates a Radiobar instance running in radio mode, with name and optional
property list.

### (ui-toggle-bar name symbols [props]) -> radiobar

```file
gui/lisp.inc "macro ui-toggle-bar" ""
```

```lisp
(ui-window *ui_togglebar*
	(:min_width 0
	:min_height 0)
	(ui-toggle-bar view (+sym_plain +sym_grid +sym_lines +sym_axis)
		(:paper (get :paper_toolbar2 *env*))))

(ui-tool-tips view '("plain" "grid" "lines" "axis"))
(. view :set_states '(:nil :t :nil :t))

*ui_togglebar*
```

Creates a Radiobar instance running in toggle mode, with name and optional
property list.

### (ui-textfield name [props]) -> textfield

```file
gui/lisp.inc "macro ui-textfield" ""
```

```lisp
(ui-window *ui_textfield*
	(:min_width 256
	:min_height 0)
	(ui-textfield _
		(:offset 0
		:cursor 0
		:anchor 0
		:paper +argb_white
		:ink (get :ink_window *env*)
		:border (get :border_textfield *env*)
		:font (get :font_window *env*)
		:hint_text "type somthing"
		:ink_hint (get :ink_hint *env*)
		:ink_no_hint (get :ink_no_hint *env*)
		:text ""
		:clear_text "")))

*ui_textfield*
```

Creates a Textfield instance, with name and optional property list.

#### Properties

`:paper :ink :text :clear_text :font :border :ink_hint :ink_no_hint
:hint_text :mode :cursor :anchor :min_width :min_height`

### (ui-slider name [props]) -> slider

```file
gui/lisp.inc "macro ui-slider" ""
```

```lisp
(ui-window *ui_slider*
	(:min_width 256
	:min_height 0)
	(ui-slider _
		(:paper (get :paper_slider *env*)
		:value 50
		:maximum 100
		:portion 25)))

*ui_slider*
```

Creates a Slider instance, with name and optional property list.

#### Properties

`:paper :value :maximum :portion`

### (ui-scroll name flags [props] [body]) -> scroll

```file
gui/lisp.inc "macro ui-scroll" ""
```

```lisp
(ui-window *ui_scroll*
	(:min_width 192
	:min_height 192)
	(ui-scroll _ +scroll_flag_both
		(:paper (get :paper_slider *env*))
		(ui-button view
			(:paper +argb_orange
			:min_width 256
			:min_height 256
			:font (get :font_window *env*)
			:text "Scroll View"))))

(bind '(w h) (. view :pref_size))
(. view :change 0 0 w h)

*ui_scroll*
```

Creates a Scroll instance, with name, flags, optional property list and nested
forms.

#### Properties

`:vslider :hslider :child :min_width :min_height :child_fill :fit_width
:fit_height :fit_min :fit_most`

`:child_fill` is the scroll flags of the ways its child fills the view, at
least the view less a slider; else the child is its own `:pref_size`.
`:fit_width` and `:fit_height` are a percentage of the child the scroll is
to be: a minimum on a way it has no slider, a want on a way it has one, and
a minimum on both with `:fit_min`. `:fit_most` is the widest `:fit_width`
makes it, in pixels, however wide its child. Given any of them, the scroll
sizes its child as it is given it and each time it is laid out, `(. scroll
:fit)`.

Scroll flags defined in `gui/scroll/class.inc`.

```
+scroll_flag_vertical +scroll_flag_horizontal
```

Useful scroll combos:

```
+scroll_flag_both
```

### (ui-items name [props]) -> items

```file
gui/lisp.inc "macro ui-items" ""
```

```lisp
(ui-window *ui_items*
	(:min_width 0
	:min_height 0)
	(ui-scroll _ +scroll_flag_vertical
		(:min_width 192
		:min_height 192
		:child_fill +scroll_flag_both)
		(ui-items items
			(:paper +argb_white))))

(def items :item_fn (lambda (index)
	(def (defq button (Button)) :text (cat "Item " (str index)) :border 0
		:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	button))
(. items :set_count 10000)
(. (penv items) :layout)

*ui_items*
```

Creates an Items instance, a list of items one under another of which only
those seen are views, with name and optional property list. Put it in a
Scroll: it is the size of the whole list, and as the Scroll moves it the
views of the items that come into sight are asked for of `:item_fn`, and
those that leave are let go of. Every item is the height of the first, or
of `:item_h`. A list of 10000 is a screen of views.

`(. items :set_count count)` gives the length, then the Scroll is laid out.
`(. items :refresh)` asks again for the items seen. An item is the app's
own view, its events its own; the Scroll's `:visible` brings one in sight.

`:item_fn` runs in the app's task as the list is moved: it must not wait,
so the list is never drawn part made. Only its parent's moves are heard, so
an Items is the child of the Scroll, not inside another view in one.

#### Properties

`:item_fn :item_count :item_h :paper :min_width`

### (ui-backdrop name [props] [body]) -> backdrop

```file
gui/lisp.inc "macro ui-backdrop" ""
```

```lisp
(ui-window *ui_backdrop*
	(:min_width 192
	:min_height 192)
	(ui-backdrop _
		(:paper +argb_black
		:ink +argb_white
		:style :grid
		:spacing 8)))

*ui_backdrop*
```

Creates a Backdrop instance, with name, optional property list and nested
forms.

#### Properties

`:paper :ink :style :spacing`

Supported `:style` settings.

`:grid :axis :lines :plain`

### (ui-progress name [props]) -> progress

```file
gui/lisp.inc "macro ui-progress" ""
```

```lisp
(ui-window *ui_progress*
	(:min_width 256
	:min_height 0)
	(ui-progress _
		(:paper +argb_green
		:value 50
		:maximum 100)))

*ui_progress*
```

Creates a Progress instance, with name and optional property list.

#### Properties

`:paper :value :maximum`

### (ui-canvas name width height scale &optional p) -> canvas

```file
gui/lisp.inc "macro ui-canvas" ""
```

```lisp
(defq +width 192 +height 192)

(ui-window *ui_canvas*
	(:min_width 0
	:min_height 0)
	(ui-canvas canvas +width +height 1))

(times 25
	(defq x (random +width) y (random +height)
		x1 (random +width) y1 (random +height)
		col (elem-get
			(list +argb_red +argb_green +argb_blue +argb_cyan
				+argb_yellow +argb_magenta +argb_black +argb_white)
			 (random 8)))
	(if (> x x1) (defq s x x x1 x1 s))
	(if (> y y1) (defq s y y y1 y1 s))
	(.-> canvas
		(:set_color col)
		(:fbox x y (- x1 x) (- y1 y))))
(. canvas :swap +swap_write)

*ui_canvas*
```

Creates a Canvas instance, with name, width, height, scale and optional
property list.

### (ui-stroke name &optional p) -> stroke

```file
gui/lisp.inc "macro ui-stroke" ""
```

Creates a Stoke capture instance, with name and optional property list.

### (ui-vdu name [props]) -> vdu

```file
gui/lisp.inc "macro ui-vdu" ""
```

```lisp
(ui-window *ui_vdu*
	(:min_width 0
	:min_height 0)
	(ui-flow _
		(:flow_flags +flow_stack_fill)
		(ui-vdu view
			(:vdu_width 16
			:vdu_height 4
			:ink +argb_green
			:font (get :font_editor *env*)))
		(ui-backdrop _
			(:paper +argb_grey1
			:style :plain))))

(bind '(w h) (. view :pref_size))
(. view :change 0 0 w h)
(. view :load
	'("This is line 1."
	"This is line 2."
	"This is line 3."
	"This is line 4.")
	0 0 0 0)

*ui_vdu*
```

Creates a Vdu instance, with name and optional property list.

#### Properties

`:vdu_width :vdu_height :min_width :min_height`

### (ui-view name [props]) -> view

```file
gui/lisp.inc "macro ui-view" ""
```

Creates a raw View instance, with name and optional property list.

#### Properties

`:min_width :min_height`
