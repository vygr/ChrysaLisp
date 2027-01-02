# Macros

### #

```code
(# (< %9 %0 %3) ...) -> (lambda (%%0 %%3 %%9) (< %%9 %%0 %%3) ...)

the original template args are renamed for safety !
```

### ++

```code
(++ num [num]) -> num
```

### --

```code
(-- num [num]) -> num
```

### .->

```code
(.-> this form ...)
```

### .?

```code
(.? this method) -> :nil | lambda
```

### .super

```code
(.super this :method [arg ...])
```

### Normal

```code
a triangle with no area adds nothing to a smooth normal; of the class

of its corners, doubles or floats
```

### and

```code
(and [tst] ...) -> :t | :nil | tst
```

### ascii-char

```code
(ascii-char num) -> char
```

### ascii-code

```code
(ascii-code char) -> num
```

### bits

```code
(bits name base [(bit field ...)] ...)

each field its mask, name_field, and its position, name_field_bit;
one that starts at its name's name_size goes on with that set
```

### bits?

```code
(bits? val mask ...) -> :t | :nil
```

### button-bit

```code
(button-bit num) -> bit

the bit of a button from its number, 1 on, as the host tells of a press
```

### case

```code
(case key [(key|(key ...) body)] ...)
```

### comp-turn

```code
(comp-turn comp figure dt) -> :t | :nil
```

### const

```code
(const form)
```

### csr-sort-bot

```code
(csr-sort-bot csr) -> (ax ay)

sort cursor so (cx cy) <= (ax ay) return (ax ay)
```

### csr-sort-top

```code
(csr-sort-top csr) -> (cx cy)

sort cursor so (cx cy) <= (ax ay) return (cx cy)
```

### cube-cuts

```code
(cube-cuts cube grid level) -> (vertex | :nil ...)
```

### dec

```code
(dec num) -> num
```

### defabstractmethod

```code
(defabstractmethod name ([arg ...]) body)

Declare a method as abstract and will
throw an error if invoked. Concrete
classes deriving from a class with abstractions
should provide the concreate handler
```

### defaction

```code
(defaction :method [arg ...])

an action of an app whose text is *edit*, a method of that called, and
the app's own (refresh): (action-method arg ...), its _ as -
```

### defclass

```code
(defclass Name ([arg ...]) (super ...)|:nil body)
```

### deffimethod

```code
(deffimethod name ffi)
```

### defgetmethod

```code
(defgetmethod :field)
```

### defmethod

```code
(defmethod name ([arg ...]) body)

(. this :method [arg ...])
```

### defproxymethod

```code
(defproxymethod name args field [ret_flag])
```

### defsetmethod

```code
(defsetmethod :field)
```

### defun

```code
(defun name ([arg ...]) body)
```

### each

```code
(each lambda seq ...)
```

### enum-bind

```code
(enum-bind name seq field ...) -> val

the fields of a record of an (enums) bound from seq, each to a var of
its name, its slot its name_field, or one written (field pattern ...)
its slot taken apart by the pattern, as (bind) does: by whichever is
the least work of a read each, (first) (second) (third) or an
(elem-get), of no field taken apart, and of more than one only if seq
is a symbol, so read the once, and no field's name; a (bind) of seq,
those between skipped by & and those after not bound; or a (bind) of
the (slice) from the first to the last. Their costs, in tenths of a
ns, measured on the M4 2026-12-22 in a function with vars of its own:
a (first) 91, an elem-get 120; a bind 110, 36 a field, 11 a skip; a
slice 200 more, 17 a place of it. A (rest) is 100 less than a slice
from 1, and a (most) than one to the last, but a & or the &ignore is
less than either, so they are never the least.
(enum-bind +rock r vel radius) as (bind '(& vel & & radius &ignore) r)
```

### enums

```code
(enums name base [(enum field ...)] [(erange field count)]

	[(group name line ...)] ...)
one that starts where the set of its name ends, at its name_size, goes
on with it: a library's or the system's set, an app's after it
```

### erase

```code
(erase seq start end) -> seq
```

### every

```code
(every lambda seq ...) -> :nil | form
```

### exfat-checksum

```code
the checksum of the entries of a file, all but the checksum itself
```

### exfat-sum

```code
the checksum of the boot sectors and of the upper case table, 32 bit
```

### fat32-checksum

```code
the checksum of an 8 and 3 name, each part of a long name has it
```

### filter

```code
(filter lambda seq) -> list
```

### for

```code
(for start end [body])
```

### get-byte

```code
(get-byte str idx) -> num
```

### get-double

```code
(get-double str idx) -> double
```

### get-double-be

```code
(get-double-be str idx) -> double
```

### get-float

```code
(get-float str idx) -> float
```

### get-int

```code
(get-int str idx) -> num
```

### get-int-be

```code
(get-int-be str idx) -> num
```

### get-long

```code
(get-long str idx) -> num
```

### get-long-be

```code
(get-long-be str idx) -> num
```

### get-short

```code
(get-short str idx) -> num
```

### get-short-be

```code
(get-short-be str idx) -> num
```

### get-str

```code
(get-str str idx byte_count) -> str
```

### get-ubyte

```code
(get-ubyte str idx) -> num
```

### get-uint

```code
(get-uint str idx) -> num
```

### get-uint-be

```code
(get-uint-be str idx) -> num
```

### get-ushort

```code
(get-ushort str idx) -> num
```

### get-ushort-be

```code
(get-ushort-be str idx) -> num

a short of a file's or the net's bytes, the high byte first, at any
place of them, not only an aligned one
```

### getf

```code
(getf obj field [offset]) -> value
```

### getf->

```code
(getf-> obj field|(field offset) ...) -> (val ...)

the object is worked out the once, so it may be a (mail-read)
```

### gui-add-back-rpc

```code
(gui-add-back-rpc view) -> view
```

### gui-add-front-rpc

```code
(gui-add-front-rpc view) -> view
```

### gui-logout-rpc

```code
(gui-logout-rpc) -> :nil
```

### gui-quit-rpc

```code
(gui-quit-rpc) -> :nil
```

### gui-sub-rpc

```code
(gui-sub-rpc view) -> view
```

### import-cmd

```code
(import-cmd path)

what a pipe starts a command with, lib/task/pipe.inc, the import of
its file. If the load throws, the task has no main, and would go with
the pipe still waiting to hear it was up. So it is caught, here, in
the command's own task, which then takes its stdio from the pipe as
its main would have, says what went wrong on its stderr, and goes

The stdio is held, in a name, till the task goes. Not held, it was let
go of the moment it had been looked at, before a word was written: its
streams said they were stopping, and what was then written came after
that. A pipe on another node had now and then closed by then, on both
stopping, and the error was lost: once in a hundred or two
```

### inc

```code
(inc num) -> num
```

### insert

```code
(insert seq pos seq) -> seq
```

### let

```code
(let ([(sym val) ...]) body)
```

### let*

```code
(let* ([(sym val) ...]) body)
```

### lists

```code
(lists n) -> ((list0) ... (listn-1))
```

### lower

```code
(lower field | (field sym) ...) -> (set this field sym ...)
```

### macrobind

```code
(macrobind form) -> (prebind (macroexpand form))
```

### map

```code
(map lambda seq ...) -> list
```

### memoize

```code
(memoize key form [num_buckets]) -> (eval form)
```

### nand

```code
(nand [tst] ...) -> :t | :nil

(not (and ...)) as one (condn): :t at the first test that is not so,
:nil if all are
```

### nor

```code
(nor [tst] ...) -> :t | :nil

(not (or ...)) as one (cond): :nil at the first test that is so, :t
if none is
```

### not

```code
(not form) -> :t | :nil
```

### notany

```code
(notany lambda seq ...) -> :t | :nil
```

### notevery

```code
(notevery lambda seq ...) -> :t | :nil
```

### num-wrap

```code
(num-wrap k n) -> num

an index brought round into 0 to n less 1, one less than 0 too, n a
number or a var, read more than once
```

### or

```code
(or [tst] ...) -> :nil | tst
```

### pcase

```code
(pcase key symbols [(key|(key ...) body)] ...)
```

### raise

```code
(raise field | (sym val) ...) -> (defq sym (get field this) ...)
```

### reach

```code
(reach lambda seq ...)
```

### read-byte

```code
(read-byte stream) -> num
```

### read-int

```code
(read-int stream) -> num
```

### read-int-be

```code
(read-int-be stream) -> num
```

### read-long

```code
(read-long stream) -> num
```

### read-long-be

```code
(read-long-be stream) -> num
```

### read-short

```code
(read-short stream) -> num
```

### read-short-be

```code
(read-short-be stream) -> num
```

### read-ubyte

```code
(read-ubyte stream) -> num
```

### read-uint

```code
(read-uint stream) -> num
```

### read-uint-be

```code
(read-uint-be stream) -> num
```

### read-ushort

```code
(read-ushort stream) -> num
```

### read-ushort-be

```code
(read-ushort-be stream) -> num

the high byte first
```

### redefmacro

```code
(redefmacro name ([arg ...]) body)
```

### redefun

```code
(redefun name ([arg ...]) body)
```

### reduce

```code
(reduce lambda seq [init]) -> form
```

### replace

```code
(replace seq start end seq) -> seq
```

### reverse

```code
(reverse seq) -> seq
```

### rfilter

```code
(rfilter lambda seq) -> list
```

### rmap

```code
(rmap lambda seq ...) -> list
```

### rotate

```code
(rotate seq start mid end) -> seq
```

### rreduce

```code
(rreduce lambda seq [init]) -> form
```

### rsome

```code
(rsome lambda seq ...) -> :nil | form
```

### run-kernel

```code
(run-kernel name num ((param val) ...) [param val] ...)

a kernel over so many, and what it is told
```

### set-byte

```code
(set-byte str idx num) -> str
```

### set-double

```code
(set-double str idx num) -> str
```

### set-double-be

```code
(set-double-be str idx double) -> str
```

### set-float

```code
(set-float str idx float) -> str
```

### set-int

```code
(set-int str idx num) -> str
```

### set-int-be

```code
(set-int-be str idx num) -> str
```

### set-long

```code
(set-long str idx num) -> str
```

### set-long-be

```code
(set-long-be str idx num) -> str
```

### set-short

```code
(set-short str idx num) -> str
```

### set-short-be

```code
(set-short-be str idx num) -> str

the high byte first, at any place
```

### set-str

```code
(set-str str idx val) -> str
```

### setd

```code
(setd sym val [sym val] ...)
```

### setf

```code
(setf obj field value [offset]) -> obj
```

### setf->

```code
(setf-> obj (field val [offset]) ...) -> obj
```

### some

```code
(some lambda seq ...) -> :nil | form
```

### source-import

```code
(source-import sid svc [wp])

an import, in this environment, that reads from the system of the id
by its @Source, the mailbox in hex: as root's own, a module once, its
relative paths from the module that imports it, but by (source-stream).
And an ffi that has a native from there too, translated here, placed in
the task's own function server, named by the system id. wp the waypoint
that system is at, "" if none: at the same as this one, its files and
natives are this one's, and nothing is asked
```

### static-q

```code
(static-q form) -> 'form

static quoted
```

### static-qq

```code
(static-qq form) -> `form

static quasi-quoted
```

### static-qqp

```code
(static-qqp form) -> `form

static quasi-quoted, prebind only !
```

### structure

```code
(structure name base [(type field ...)] ...)

a function's frame, slot, says its fields as well,
slot_fields, ((field offset type) ...), for (vp-alloc) to note
```

### table-window

```code
(table-window name [:sites (form ...) | :none] [:tools (form ...)] [:picks (form ...)] [:small (w h)] [:many num])

the window of a game, and the buttons of where else it has games from, in the panel of games, :none if it has
no games of others to show, nor can be drawn. A game of one
has tools of its own where who plays each side and how hard the machine is would be, and no others' games. What
is picked by a number, a board say, goes by that of the set, at the end. The
least size of its picture, and how many sets it has, if they are its own
```

### time-add

```code
(time-add heading body) -> what the body gives

the time the body takes added to the heading's total, for what runs
too often to print each time, (time-report) prints them
```

### time-it

```code
(time-it heading body)

print the time for the body
```

### times

```code
(times num [body])
```

### tracker-porta

```code
(tracker-porta chan period fx)

a tick of a slide to a note: the period moved by the channel's :porta,
the way of its :pdir, to its :target and no further, and the slide
over once there. period and fx are the caller's own, and are set
```

### ui-app-bars

```code
(ui-app-bars [body])

the bars of tools of such an app, *bars*, side by side in one row, or in as many as it takes for them to be no
wider than its picture is to be, (app-bars-fold), so that they never hold that wider than its shape
```

### ui-app-day

```code
(ui-app-day [event])

the slider of a (Day)'s, *day*, lib/gpu/day.inc, with its event, +event_day if not said
```

### ui-app-music

```code
(ui-app-music [props event])

the buttons of the music of such an app, *music*: the song before, play or
pause, and the song after, connected to event and the two after it, +event_prev
if none is said. A grid of one row, each as wide as the widest, so
as play turns to pause nothing moves
```

### ui-app-view

```code
(ui-app-view small [body])

the last of the window of such an app, under its bars of tools: its
picture, small the least size of it, with what else is over that, and its
line of status under it, *backdrop*, *canvas* and *status*. The words
of the line never make the window wider, (Status), and it is as tall as
they are, so all the rest is the picture's
```

### ui-backdrop

```code
(ui-backdrop name [props] [body]) -> backdrop
```

### ui-bar

```code
(ui-bar name symbols mode [props])

a bar of buttons, one of them selected, or with mode each on or off
```

### ui-button

```code
(ui-button name [props] [body]) -> button
```

### ui-buttons

```code
(ui-buttons symbols event [props])

they are a group, drawn as one: a bar of several groups has one each
```

### ui-canvas

```code
(ui-canvas name width height scale [props]) -> canvas
```

### ui-element

```code
(ui-element name constructor [props] [body]) -> view
```

### ui-files

```code
(ui-files name title event [props]) -> files
```

### ui-flow

```code
(ui-flow name [props] [body]) -> flow
```

### ui-grid

```code
(ui-grid name [props] [body]) -> grid
```

### ui-hchart

```code
(ui-hchart name title num_marks [props]) -> hchart
```

### ui-items

```code
(ui-items name [props]) -> items

a list of items, of which only those seen are views, made as they
are by :item_fn, put in a ui-scroll
```

### ui-label

```code
(ui-label name [props] [body]) -> label
```

### ui-md

```code
(ui-md name [text_lines] [props] [body]) -> md
```

### ui-progress

```code
(ui-progress name [props]) -> progress
```

### ui-props

```code
(ui-props props [props]) -> props
```

### ui-radio-bar

```code
(ui-radio-bar name symbols [props])
```

### ui-root

```code
(ui-root name constructor [props] [body]) -> view
```

### ui-scroll

```code
(ui-scroll name flags [props] [body]) -> scroll
```

### ui-sheet

```code
(ui-sheet name [props] [body]) -> sheet
```

### ui-slider

```code
(ui-slider name [props]) -> slider
```

### ui-smooth-bar

```code
(ui-smooth-bar [event])

the buttons, *smooth*, connected to event, +event_smooth if none is said, and the one of how many rays, *rays*,
to the event after it
```

### ui-solve-bar

```code
(ui-solve-bar)

its button, *solve*, one of the tools of its window, (table-window)
```

### ui-spinner

```code
(ui-spinner name [props]) -> spinner
```

### ui-stack

```code
(ui-stack name tabs [props] [body]) -> stack
```

### ui-status

```code
(ui-status name [props] [body]) -> status
```

### ui-stroke

```code
(ui-stroke name [props]) -> stroke
```

### ui-text

```code
(ui-text name [props]) -> text
```

### ui-textfield

```code
(ui-textfield name [props]) -> textfield
```

### ui-title

```code
(ui-title name [props]) -> title
```

### ui-title-bar

```code
(ui-title-bar title_name title symbols event [props]) -> flow

the name is of its title, what an app changes, and it says what a
button is in it, the role its buttons name, :border_button
```

### ui-toggle-bar

```code
(ui-toggle-bar name symbols [props])
```

### ui-tool-bar

```code
(ui-tool-bar name [props] [body]) -> flow
```

### ui-vdu

```code
(ui-vdu name [props]) -> vdu
```

### ui-view

```code
(ui-view name [props] [body]) -> view
```

### ui-window

```code
(ui-window name [props] [body]) -> window

a window chooses its plain properties from the variants on the
screen, which draws itself by its own. Its border is of the window alone:
a button made by hand in it, a tab, finds a button's
```

### unless

```code
(unless tst body ...) -> :nil | 'form
```

### vec-cross-3d

```code
(vec-cross-3d p1 p2 [out]) -> vec3

p1 cross p2, a vector of their class
```

### vec-reflect

```code
twice the dot, added to itself, of the class of the vectors
```

### when

```code
(when tst body) -> :nil | 'form
```

### with-lock

```code
(with-lock key body ...)

(with-lock (key [mode timeout]) body ...)
an error in the body lets the lock go, then goes on up
```

### with-read-lock

```code
(with-read-lock key body ...)

(with-read-lock (key [timeout]) body ...)
```

### with-write-lock

```code
(with-write-lock key body ...)

(with-write-lock (key [timeout]) body ...)
```

### within

```code
(within num group) -> :t | :nil

(within num lo hi) -> :t | :nil
is num one of a group of an (enums), from its _first to its _last, or
of its run from lo to hi, both in, (<= lo num hi): its constants,
whole numbers, put in as it expands, not looked up each time it runs
```

### work-at

```code
(work-at name) -> num
```

### write-byte

```code
(write-byte stream list|num) -> bytes
```

### write-int

```code
(write-int stream list|num) -> bytes
```

### write-int-be

```code
(write-int-be stream list|num) -> bytes
```

### write-long

```code
(write-long stream list|num) -> bytes
```

### write-long-be

```code
(write-long-be stream list|num) -> bytes
```

### write-short

```code
(write-short stream list|num) -> bytes
```

### write-short-be

```code
(write-short-be stream list|num) -> bytes

the high byte first
```

