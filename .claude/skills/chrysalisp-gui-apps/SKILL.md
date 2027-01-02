---
name: chrysalisp-gui-apps
display-name: ChrysaLisp GUI Apps
description: Use when writing or modifying ChrysaLisp GUI applications — windows, widgets, toolbars, event loops, and action handlers.
---

# ChrysaLisp GUI App Skill

A ChrysaLisp GUI app is a long-running task that owns a window, renders
a widget tree, and dispatches events from a mailbox select loop. The
general ChrysaLisp disciplines (see the `chrysalisp` skill, `LLM.md`, and
`docs/ai_digest/`) apply on top of these app-specific patterns.

## Contents

This is a long skill. Find the task below and read that section in full before
acting, rather than skimming the whole file. Sections marked mandatory apply to
every task.

*	**[Canonical File Structure](#canonical-file-structure)**
	The files a GUI app is made of, starting from `apps/template/`.

*	**[app.lisp — The Event Loop](#applisp--the-event-loop)**
	The entry point: imports, mailbox select, and the main loop.

*	**[widgets.inc — The Widget Tree](#widgetsinc--the-widget-tree)**
	Event enums and the `ui-` tree that builds the window.

*	**[Two-Pass GUI Layout & Constraint Primitives](#two-pass-gui-layout--constraint-primitives)**
	How views are sized and placed. Read before writing a custom widget or
	fighting a layout.

*	**[actions.inc — The Switchboard](#actionsinc--the-switchboard)**
	Mapping events and keys to action handlers.

*	**[ui.inc — The Action Handlers](#uiinc--the-action-handlers)**
	The handler functions themselves.

*	**[Advanced Patterns](#advanced-patterns)**
	Single instance guard, services and RPC, zoom, and the other patterns the
	larger apps use.

*	**[Design Rules (Mandatory)](#design-rules-mandatory)**
	Objects that act by their own rules, the real thing first, components,
	text, video and downloads.

*	**[Running GUI Code & Inspecting View Trees](#running-gui-code--inspecting-view-trees)**
	How an agent checks GUI work: dump a View tree with `ui-save`, read a live
	window with `widgets` and `grab` on a Test desktop, open a live window for
	the user, and run on the GUI node of a multi-node boot.

*	**[GUI App Debugging & Validation Disciplines](#gui-app-debugging--validation-disciplines)**
	Debug prints, and what to verify before handing an app to the user.

## Canonical File Structure

Copy `apps/template/` as the starting point for a new app:

*	`app.lisp`: Entry point — imports, mailbox setup, the main event
	loop.

*	`widgets.inc`: Declarative UI definition — the widget tree, event
	enums, and tool tips.

*	`actions.inc`: The switchboard — maps event IDs to action functions
	and key codes to actions.

*	`ui.inc`: The action handler implementations (application logic).

*	`utils.inc`, `clipboard.inc`, `undo.inc`: Helper, clipboard, and
	undo/redo logic.

*	`config.inc`: What the app was showing when last closed, kept in the
	user's home, `(config-load)` and `(config-apply)` as `main` starts,
	`(config-save)` as it ends, as below.

Reference apps: `apps/desktop/docs/` (good but simple),
`apps/tools/edit/` (complex, with services and RPC), and
`apps/demos/boing/` (timer-driven animation).

## app.lisp — The Event Loop

	;debug options
	(case :nil
	(0 (import "lib/debug/frames.inc")))

	(import "usr/env.inc")
	(import "gui/lisp.inc")
	(import "service/clipboard/app.inc")

	;our UI widgets
	(import "./widgets.inc")

	(enums +select 0
		(enum main tip timer))

	(defq +rate (/ 1000000 1))

	;import actions and bindings
	(import "./actions.inc")

	(defun main ()
		(defq select (task-mboxes +select_size) *running* :t)
		(def *window* :tip_mbox (elem-get select +select_tip))
		(. *window* :open)
		(mail-timeout (elem-get select +select_timer) +rate 0)
		(while *running*
			(defq *msg* (mail-read (elem-get select (defq idx (mail-select select)))))
			(cond
				((= idx +select_tip)
					;tip event
					(. *window* :tip *msg*))
				((= idx +select_timer)
					;timer event, re-arm and do periodic work here
					(mail-timeout (elem-get select +select_timer) +rate 0))
				;must be +select_main
				((. *window* :dispatch *msg*))
				((. *window* :event *msg*))))
		(. *window* :close))

Key points:

*	The `+select` enum names the mailbox slots. Slot 0 (`main`) receives
	window events; add extra slots as needed (e.g., `timer`, `remote`)
	and handle them in the `cond` before dispatch.

*	The current message is held in the global `*msg*`, so action
	handlers can inspect it, e.g. `(getf *msg* +ev_msg_action_source_id)`.

*	A mouse event's `+ev_msg_mouse_buttons` is the buttons held, as bits,
	`+button_left`, `+button_middle` and `+button_right` of
	`lib/consts/buttons.inc`, which the GUI's own bindings import: at a
	press the one pressed among them, on a move those held, 0 when one is
	let go. `(bits? buttons +button_right)`. What has just been pressed is
	what was not held before, `(logand buttons (lognot pressed))`. The host
	gives a press as its button's number, and the GUI service alone makes
	that a bit, so no app has to.

*	A `Textfield` that is clicked, or touched, has the keys till there is a
	click on anything else or it is gone from the screen, wherever the mouse
	goes. With none clicked the keys are for the view the mouse is on.

*	`(. *window* :dispatch *msg*)` looks up the event's target widget
	and its `:connect` event in `*event_map*`, then calls the action. An
	app defines `dispatch-action` only to do more than that: without
	one, an error in an action is printed and the app goes on. The final
	clause, `(. *window* :event *msg*)`,
	handles everything else at the window level.

*	`tip_mbox` receives hover-timeout messages from the GUI; pass them
	to `(. *window* :tip *msg*)`, which shows that widget's tip.

*	The window goes on the screen by `:open` and comes off on exit by
	`:close`. A window that has placed itself opens with `:here`.

*	Window placement: `:open` and `:fit` do it for the size a window
	wants. For another size, `view-locate` centers a window at the mouse,
	and `view-fit` clamps an explicit position and size to the screen.

*	The debug header, `(case 0` in place of `(case :nil`, imports stack
	frames, so an error says which function and line was running. To time
	a part of an app, wrap it in `(time-it name ...)`, root.inc; for a part
	that runs too often to print each time, an inner loop, `(time-add name
	...)` adds up its time and `(time-report)` prints the totals. On a hidden
	desktop an app's prints reach no rack output: to time one there,
	write the totals, `*time_sums*`, to a file in `tests/scratch/` every
	so many frames, of a counter of its own, and read that.

*	What the loops of such apps do alike is `lib/gpu/app_view.inc`'s, by the
	app's own vars, never written again: `((app-common id +sizes))` in the
	`(cond)` of its events, `(app-key? msg)` with `(app-key-held msg)`, the key
	if it is one just pressed, `((defq handed (app-pointer msg)) (bind '(fresh
	buttons) handed) ...)` for a hand on the picture, `stick` and `pressed` kept,
	`(ui-app-day)` for the day's slider, `(const app-detail-set)` where the ladder
	moves the sub-frames and the shade alone,
	`(bind '(dt seconds) (app-frame-clock going))` at the head of a frame, and
	`(app-run-show *bar* going)`. A picture for a shader is `(shader-picture
	file)`. A name an app's `(cond)` made in one clause, `type` say, is seen
	by those after it: taking the clause out leaves them comparing nothing,
	and no check says so.

*	**The loop of a 3D app is the library's,** `lib/gpu/app_view.inc`, all of
	them on it since 2027-01-01: till then twelve had their own copy, and each
	rule found in one was missing in others, a new size never shown, a clock
	that ran on while loading, a button that lied. What is the app's is what it
	draws and what it says:

	```vdu
	(defun next-frame ()
		(app-frame (const making) going (const draw-frame)))
	...
	(app-loop-open (elem-get select +select_tip) (elem-get select +select_timer))
	(while id
		...
			((not idx) (if (app-frame-due?) (next-frame)))
		...
			(:t (defq start (pii-time))
				(next-frame)
				(when (defq rate (app-tick going ladder start "held" (const detail-set)))
					(if (. ladder :fit rate) (detail-set))
					(. *status* :set_text ...))))
	(config-save)
	(app-loop-close)
	```

	Held, the ladder stands at its best, `(:best)`, and `(detail-set)` is called for
	that and again after: so an app saves `(:kept)`, never `(:rung)`, which is 0
	then, and cuts nothing of its own while held, as Armour's `(smooth-fit)`.

	One that is to draw another thing, a level, a course, asks
	`(app-frame-whole?)` first and changes it then. `(draw)` is called with the
	library's names about it, `frame_making` `frame_going` `frame_draw`
	`frame_began`, so an app has none of those.

*	How long a frame took is kept in `frame_took`, and the ladder of detail is
	told that: the timer's tick is not it, a slow frame is given as the last
	comes back and the tick then does nothing. When the GPU draws, the next is
	given after as long as one took, as it draws one while the app makes the next:
	a fixed 4 times held Drive and Flight to 30 a second on the x64, and twice
	held Armour to 24 (2026-12-20). The nodes drawing, it is 4 times.

*	Find what holds a frame back by turns: play it ten minutes, hold the
	view, switch one part off or one change on for 3 seconds each, round
	and round, and read each one's median. A ladder's rungs so too: in
	Armour a sub-frame cost 0.2 ms and the light's maps 2.6, and both
	ladders cut the others first. And time it late, not at the start: what
	slowed it was all it had broken, at 2 minutes nothing to see.

*	A hidden run's errors are in the output of `(rack-fresh)`, printed
	before its `launch:` line; a filter or a `tail` of it hides them.

*	In a module, `(env-push)` `(env-pop)`, a function is defined above what
	calls it: one below is `symbol_not_bound` as it runs, and `forward`
	does not say so.

*	An app's `+config_version` is 100 or more: `(config-kept)`,
	`lib/files/config.inc`, reads back no file older than `+config_since`,
	100, `lib/collections/tree.inc`, so an app at 1 writes its `.tre`
	but never gets it back, and opens at its defaults every time.

*	A view the mouse goes through, its `+view_flag_solid` off, is not looked
	in: nothing in it is ever pressed, a slider there is seen and does not
	slide. Views to lie over another go beside it in one that holds both,
	the Agent's `Talk`, its `:solid` `:nil` and its `:draw` nothing, as a
	plain `View` says it hides all that is behind it (2027-01-02).

*	The name of a new `.tre` in the user's home is one no app has: look in
	`usr/Guest/` as well as the source, where a name may be put together.
	The Agent's `model.tre` was another app's, its `:model 5` laid over a
	model's name: the window failed as it opened, and only on a desktop
	whose user had run that app, never as Test (2027-01-02).

*	A demo looked at on a hidden desktop starts at the detail the Test
	user's `usr/Test/<app>.tre` keeps, and a file older than
	`+config_since` is not read, so it starts at its least: for a look at
	all of it, write that file at the app's `+config_version` with
	`:detail 0` first (`usr/*/*.tre` is not in git). Space's frame log,
	`+frame_log :t` for the run and back after, then says per second the
	detail held and the rocks drawn.

## widgets.inc — The Widget Tree

	(enums +event +event_size
		(enum undo redo rewind cut copy paste)
		(enum button_1 button_2))

	(ui-window *window* ()
		(ui-title-bar *title* "Template" (0xea19 0xea1b 0xea1a) +event_close)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (0xe9fe 0xe99d 0xe9ff 0xea08 0xe9ca 0xe9c9) +event_undo))
		(ui-stack *stack_flow* '("main" "settings") :nil
			(ui-grid *main_widget* (:grid_width 2 :paper +argb_orange)
				(. (ui-button *b1* (:text "1")) :connect +event_button_1)
				(. (ui-button *b2* (:text "2")) :connect +event_button_2))
			(ui-backdrop *settings_widget* (:min_width 512 :min_height 256
					:paper +argb_black :ink +argb_red :spacing 16
					:style :lines))))

	(ui-tool-tips *main_toolbar*
		'("undo" "redo" "rewind" "cut" "copy" "paste"))

Key points:

*	The `+event` enum groups related events. Every interactive widget
	gets a unique event symbol via its `:connect` property; that is the
	key used in `*event_map*`.

*	An app's events go on from the system's, `(enums +event +event_size
	...)`: `close`, `max`, `min`, `theme`, `layout`, `zoom_in` and
	`zoom_out` are the system's, `service/gui/lisp.inc`, and the app
	declares none of them again.

*	A run of events is named, and its handler asks `(within id
	+event_name)`, the bounds put in as it expands: a run of fields named
	each, `(group transport (enum play pause step start))`, Films; a run
	of so many, a row each, `(erange story +max_stories)`, its first
	`+event_story`, a row's `(+ +event_story idx)`, News. Never a gap of
	100 between runs, nor `(<= +event_x_0 id (+ +event_x_0 +max -1))` by
	hand, nor a `_last` worked out: an `erange`'s count is read as it
	expands, so is declared above it, and the rows made are no more than
	it, `(each! f (list rows) 0 (min (length rows) +max))`, or one past it
	is the next run's first. A run that ends at a list's length as the app
	runs is asked by hand.

*	`ui-buttons` connects its buttons to the event given and the ones
	after it, one each, or every button to the event if it is negative. A
	bar that shows the one picked is `ui-radio-bar`; `(. bar
	:set_states states)` lights those of any bar by a list. One by itself is lit by its
	`:highlighted`, `(def (. button :dirty) :highlighted on)`, never by a paper made
	for it.

*	Named widgets become globals (`*b1*`); anonymous ones use `_`.

*	Containers: `ui-flow` (with `:flow_flags`), `ui-grid`, `ui-stack`
	(tabbed views from a list of strings), and `ui-scroll`. Flow flags:
	`+flow_right_fill`, `+flow_left_fill`, `+flow_up_fill`,
	`+flow_down_fill`, `+flow_stack_fill`.

*	Other common widgets: `ui-textfield` (`:hint_text`,
	`:clear_text`), `ui-files` (file tree selector), `ui-slider`,
	`ui-label`, `ui-text`, `ui-backdrop`, `ui-canvas`, and `ui-vdu`.
	See `gui/lisp.inc` for the full set.

*	Use `(const ...)` for compile-time values and reference other
	widgets' properties directly, e.g. `(:paper (get :paper *other*))`.

*	**Groups in a bar.** A `(ui-buttons)` for each group, in the one
	`(ui-tool-bar)`, each with the event of its first button, so the tips and
	`:set_states` still go by position. `Flow` and `Grid` tell each button
	where it is, `:location`, and it draws its corners by that; an app says
	only where a group begins. In a radio bar, `(def button :group_start :t)`.
	One button with nothing to do with those beside it is a group of one.

*	**A dark theme and a light one** (Chris, 2026-12-31: Slate is the default,
	Classic is there). No colour of an app's own under words or as their ink
	but where both are its own: a page is `:filled :paper_page :paper :paper_page
	:ink :ink_page`, a line that says all went well is in `:ink :ink_link`, the
	theme's green, never a bar of `+argb_green`. A row of words that are one
	text is one view, a `Vdu` or an `Md` on a page, not a `Label` a line with
	a paper: each is drawn as a box of its own.

*	**A slider in a row** is in a flow of its own there, `(bit-mask
	+flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter)`, or the row
	makes it as high as the words beside it.

*	**A view is measured in its window.** `:border_pad`, `:border_gap` and the
	fonts are found up through its parents, so `(. view :pref_size)` of one
	not added yet is too small: add it, then ask. Minefield's board shrank at
	each click so.

*	A grid of small words, `:font_small`, has less room round them than the
	theme gives big ones, `:border_pad (min 2 (get :border_pad *env*))`.

*	A `ui-spinner` in a bar has a label before it that says what its number is,
	`(ui-label _ (:text "Level" :font :font_body))`. It has no tip: only a
	`Button` shows one, its own `:tip_text`, so one given to a spinner is never
	seen (2027-01-01).

*	**Text that may be more than ASCII goes to a `Vdu` by `(utf8-cells line)`,**
	`lib/text/utf8.inc`, a cell a character; a string as it is shows a dot for each byte
	of one. Where its places matter, text that is edited, they are of bytes. A `Vdu`
	draws its letters and no paper: what is black behind it is a filled flow or a
	`Backdrop` it is in. `apps/desktop/agent/page.inc` has folding, inks and code.

*	`ui-tool-tips` attaches a list of hover tips to a toolbar or stack. A
	tip is a hint of one or two words, `"play, Esc"`, never a sentence: what
	a button does in full is in the app's doc.

*	The user's look is variants of the plain `:font :paper :ink :border
	:shadow`, named, never copied: `(:font :font_small)` or `(:paper
	:paper_title)` in a `ui-` form; for a view made by hand, a button of a
	list built at run time, `(view-variant btn :font :font_button)` after
	its `(def)`. Either keeps which variant it was, `:variants`, so a theme
	or another user finds it again, `(view-resolve)`. Not `:font (get
	:font_button *env*)`: that is a copy, and nothing follows it. A
	colour of the app's own, `+argb_white`, is a value as before, and one
	given by hand over a variant is the view's own from then: a theme
	leaves it, `(view-variant)` hands it back to the theme.

## Two-Pass GUI Layout & Constraint Primitives

The GUI framework renders views using a strict, non-backtracking two-pass
cycle:

1.	**Constraint Pass (`:constraint`):** Traverses top-down to compute the
	minimum required dimensions (`w`, `h`) of each widget based on content
	(e.g., text bounds or child count).

2.	**Layout Pass (`:layout`):** Traverses bottom-up to assign final
	coordinates and bounds to each widget.

*	**Greedy Sizing & Space Absorption:** Flow flags such as `+flow_stack_fill`
	and `+flow_down_fill` use `lastw` and `lasth` properties to absorb
	remaining container space.

*	In custom layout containers, always ensure child bounds respect `lastw`
	and `lasth` to prevent clipping or improper overflow.

## actions.inc — The Switchboard

	;module
	(env-push)

	(import "./ui.inc")

	(defq
	*event_map* (scatter (Fmap)
		+event_close action-close
		+event_min action-minimise
		+event_max action-maximise
		+event_undo action-undo
		+event_button_1 action-button-1)

	*key_map* (scatter (Fmap)
		(ascii-code "1") action-button-1)

	*key_map_shift* (scatter (Fmap))

	*key_map_control* (scatter (Fmap)
		(ascii-code "z") action-undo))

	;module
	(export-symbols
		'(*event_map* *key_map* *key_map_shift* *key_map_control*))
	(env-pop)

Key points:

*	The module pattern — `env-push` ... `export-symbols` + `env-pop` —
	keeps the maps local to this file's environment. `(env-pop)` takes no
	arguments and returns the popped environment, which the module ignores.

*	Map values are action function *names*, not calls:
	the action is evaluated as a list.

*	Key maps split by modifier state: plain, shift, control. Use
	`(ascii-code "x")` for characters and `0x4000xxxx` hex codes for
	special keys (arrows, home/end).

## ui.inc — The Action Handlers

	(defun action-close ()
		(setq *running* :nil))

	(defun action-button-1 ()
		(def (. *b1* :dirty) :paper +argb_red))

	(defun action-minimise ()
		(. *window* :fit))

Key points:

*	`(def (. *widget* :dirty) :prop val)` — the `:dirty` marker tells
	the GUI to redraw that widget on the next frame.

*	`(. *window* :open [place])` puts a window on the screen, and
	`(. *window* :fit [flag])` gives it the size it wants where it is.

*	`:min_width` and `:min_height` are the least a view may be, what a
	drag is held to. `:want_width` and `:want_height` are what it would
	like, which `:open` and `:fit` use, in the units of its `:min_width`,
	characters on a Vdu. Do not set a minimum to measure and put it back.

*	A property a class gives itself, `(def this :maximum 0)`, hides that of
	what it is in: a `Progress` with a `:maximum` of its own drew nothing in
	an `Hchart`, whose bars are out of the chart's. One that may be said
	above it is asked for as it is used, `(ifn (get :maximum this) 0)`. And
	a change to a widget runs its own module alone, so run those of the
	widgets made of it too.

*	A Backdrop's size is its own `:min_width` and `:min_height`, not its
	children's: a canvas made anew the size of its place in one never holds
	the window big. A window is dragged no smaller than its `:pref_size`,
	so a size button that gives the least the window needs uses that same
	call, `(. window :pref_size)`, never a measure of its own, and the two
	cannot differ. For it to stay put, nothing in the window may size by
	words that change (below).

*	A `:layout` places only a view's own children: one whose size does not
	change never lays out what is in it. A view put into a flow at run
	time, a page into a tab, a button into a bar, is laid out with
	`(. parent :constrain :t)`, forced, all of its tree, then `:dirty_all`;
	else it sits at nought size, or draws nothing. `Stack`'s `:add_tab` and
	`:remove_tab` do it for their bar. The GUI loads these classes once, as
	the desktop starts: a change to `gui/` is seen only on a new desktop,
	not by launching an app again.

*	An app's environment must not hold itself: `(defq app_env (env))` at
	its top level is a ref of the env in the env, it is never freed, and a
	task that loads the app and does not run its main, tests/system/
	tests/system/apps.lisp's, never ends, so the suite hangs there. Hold it weak,
	`(weak-ref (env))`, and take it by `(obj-ref ...)` as it is used, as a
	tree's parent is held, or set it `:nil` before the main ends. Telemetry
	swaps a race's state in and out of its env so, `race-state`.

*	`(. view :hide)` takes a view out of what it is in: it has no parent from
	then, and its flags say nothing of it. Is it up is `(penv view)`, and
	`:add_front` or `:add_child` of its parent puts it back. A panel over a
	picture is put in its place first, `:change`, then told its list, as what
	is in it is measured there.

*	A Label is as wide as its words, so status words that change move the
	window's least. Words that change are a `ui-status`, `Status` of
	`gui/label/lisp.inc`: as wide as its `:min_width`, or the room it is
	given, the words cut off at its edge.

*	A board game of two sides is `lib/table/`, `docs/lisp/table.md`, with a class of
	its own rules and men, as Draughts has: no board, view, clock or loop of its own.
	One on a board of another shape, or for one player, is there too, as Solitaire is:
	its board a class of `(Table-desk)`, its `:sides` `:nil`.

*	The end of a 3D app's window is `(ui-app-view +small ...)` of
	`lib/gpu/app_view.inc`: its picture, what is over that, and its line of
	status under it, `*backdrop*`, `*canvas*` and `*status*`. An app writes
	its title and its bars of tools, no more, in `(ui-app-bars ...)`: they are
	one row, and fold into more only at a size they are wider than, so the
	picture keeps its shape, a label staying by what it is of. They break at
	a bar, or the label of one, that is `:row_start :t`, else evenly. The music's is
	`(ui-app-music)`, `*music*`, tips and all. `(app-size-set)` has the picture
	as wide as the bars hold the window, 2026-12-31.

*	A scroll sizes its child, and itself from it, when told how:
	`:child_fill` the flags of the ways the child fills the view, else it
	is its own `:pref_size`; `:fit_width` and `:fit_height` a percentage
	of the child the scroll is to be, a minimum on a way it has no slider,
	a want on a way it has one, and a minimum on both with `:fit_min :t`,
	for a scroll that is not what fills its flow (the Files column). It is
	done by `:add_child` and every `:layout`; `:place` only moves the
	child, as scrolling does, and `:view_size` is the view less the
	sliders. Add the child first, then change what it holds, then
	`(.-> scroll :layout :dirty_all)` or the window's `:fit`.

*	A long list is an `Items` in a scroll, `(ui-items name props)`,
	`gui/items/`: the size of all of it, the views only of what is seen,
	each asked for of its `:item_fn` by index as it comes into sight, let
	go of as it leaves, all the height of the first. Not a flow of a view
	an entry, nor rows relabelled by hand. `(:set_count n)` then the
	scroll's `:layout`; `(:refresh)` for a change of how the items seen
	look; an item is the app's own view with its own event and index, and
	the scroll's `:visible` brings one in sight that is a view now. The
	`:item_fn` must not wait, mail or sleep, so the list is never drawn
	part made, and it is heard of only through its own `:set_bounds`, so
	it is the scroll's child, not in a view in it. The Jukebox's list.

## Advanced Patterns

*	**Single instance per node.** Guard the import in `app.lisp` (see
	`apps/tools/edit/app.lisp`):

	(if (= 0 (length (mail-enquire "@Edit,")))
		(import "./app_impl.lisp"))

*	**Services and RPC.** Declare a service in `main` with
	`(mail-declare mbox "Name" "info")`, kept in a `defq` of `main`, add a
	`remote` select slot for its mailbox, and handle remote messages in the
	loop (see `apps/tools/edit/app_impl.lisp`). What `(mail-declare)` gives
	is an entry: the service is there as long as it is held, and goes when
	it is let go of, at the task's end, as an error goes up past it, or by
	`(setq entry :nil)`. There is no `mail-forget`. The name's first
	character sets its scope: `@Name` is seen across its system, the nodes
	of one session, by its system id, `*Name` across every system of the
	mesh, and a plain `Name` only on its own node. A session started on its
	own, a test's run_tui.sh say, is a system of its own, its id its own,
	even on the same computer as a desktop: it sees none of that desktop's
	`@` names, nor it its.

*	**Zoom.** Scale font sizes with
	`(n2i (* (n2q size) (n2q (get :zoom *window*))))`, set
	`(def *window* :zoom new_size)`, and rebuild the affected views
	(see `apps/desktop/docs/ui.inc` action-scale-up).

*	**State persistence (`config-load` / `config-save`):** App state is an `Emap` kept in a `.tre` file of `(get :home *env*)` by `lib/files/config.inc`, `config-kept` and `config-keep`. Never `tree-load` and `tree-save` under a lock by hand, nor a version test: it was in 28 apps, and each lost all a user had when a key was added.

	*	**Canonical `config-load` and `config-save`:**
		```lisp
		(defun config-load ()
			(setq *config* (config-kept +config_file +config_version (config-default))
				*selected_id* (. *config* :find :selected_id)
				*selected_cat* (. *config* :find :selected_cat)))

		(defun config-save ()
			(config-keep +config_file (scatter *config*
				:selected_id *selected_id* :selected_cat *selected_cat*)))
		```

	*	**Single `setq` Statement (Zero Type Checks):** Always extract all configuration fields in a single multi-pair `setq` statement. Never write separate individual `setq` statements per field, and never write `(str? ...)`, `(sym? ...)`, or `(num? ...)` tests on loaded fields!

	*	**`gather` with `bind` vs `setq`:**
		To extract multiple values from a map into local variables, you can use `(gather map :k1 :k2 ...)` direct into `(bind '(v1 v2 ...) (gather map :k1 :k2 ...))`.
		However, remember that **`(bind)` is doing `(def (env) ...)`, NOT `(set (env) ...)`**. It establishes *new* bindings in the local frame and will NOT update outer/global `*...*` variables. Thus, in `config-load` when updating global app variables, use a single multi-pair `setq`.

	*	**No Redundant Guarding:** Never write paranoid checks like `(if (not (str? *selected_cat*)) (setq *selected_cat* "All"))`. `(config-kept)` checks the version at the boundary and lays what was kept over `(config-default)`, so every key has a value. Do not waste performance guarding against states that cannot happen!

	*	**Lifecycle Placement:** Never call `(config-load)` at the top level of the file. `(config-load)` belongs strictly inside `(main)` at app startup, and `(config-save)` at app shutdown (and/or on user actions). Top-level execution runs prematurely before GUI initialization and can lead to duplicate loads or state corruption.

*	**Sensible Wrapping for `(def)` and `(set)` Widget Configuration:**
	When instantiating or configuring widgets with multiple properties, avoid the vertical ladder anti-pattern where every single property and value occupies its own indented line:
	```lisp
	;; ANTI-PATTERN: Excessive vertical sprawl (1 pair per line):
	(def (defq vdu (Vdu))
		:font +font_code
		:vdu_width 80
		:vdu_height h
		:paper 0
		:ink +argb_black)

	;; IDIOMATIC: Sensible wrapping (group 2-3 pairs per line within ~80-100 columns):
	(def (defq vdu (Vdu))
		:font +font_code :vdu_width 80 :vdu_height h
		:paper 0 :ink +argb_black)

	;; IDIOMATIC: Compact forms on a single line:
	(def (defq backdrop (Backdrop)) :paper +argb_grey1 :min_width (max pad_w page_w) :min_height rh)
	(def (defq scroll (Scroll +scroll_flag_horizontal)) :min_width page_w :fit_height 100)
	```

*	**Widget Borders (`:border`):**
	In ChrysaLisp, `:border` defines the 3D bevel/panel border thickness in pixels, *not* padding or margin!

	*	**Buttons & TextFields:** Leave `:border` as the default (or use `1`), unless specifically needing `:border 0` for a flat look (e.g., flat list row items or link-style clickable buttons).

	*	**Labels & Headers:** Labels default to `(get :border_label *env*)` (0 = flat text). Never assign arbitrary large values like `:border 4`, `:border 8`, or `:border 12` to labels or section headers—doing so draws an unsightly, heavy 3D beveled box and dark drop shadow around the text. Leave `:border` at default (or `:border 0`).

*	**Typography & Font Hierarchy (`*env_` and Parent Property Lookups):**
	Apps should **never** hardcode `(create-font "fonts/..." size)`. Instead, apps must respect user-configured environment fonts from `usr/env.inc` and leverage ChrysaLisp's dynamic parent property lookup:

	*	**Parent Property Lookup (`raise`):** When a child widget (Button, Label, Textfield) does not have an explicit `:font` property defined, ChrysaLisp's `(raise :font ...)` mechanism dynamically climbs up the widget tree to find the parent container's font. Therefore:

		- Containers (`ui-flow`, `ui-grid`, `ui-tool-bar`) establish the font context for their children. For example, `(ui-flow _ (:font :font_button) (ui-textfield ...) (ui-button ...))` allows text fields and buttons to inherit without individual font properties.

		- Avoid setting hardcoded properties on raw class constructors (`Button`, `Textfield`), as that blocks `raise` from looking up parent properties.

	*	**Standard Environment Font Definitions:**

		- `(get :font_window *env*)` (18 Regular): Default window font inherited by views.

		- `(get :font_title *env*)` (Bold, the theme's size): Window title bar text.

		- `(get :font_sub_title *env*)` (16 Bold): Section headers, hero title labels.

		- `(get :font_bold *env*)` (14 Bold): Emphasized labels, card badges.

		- `(get :font_body *env*)` (14 Regular): Primary text, markdown documents.

		- `(get :font_button *env*)` (Regular, the theme's size, 13 for the user Test): Interactive text buttons, inputs, category selectors.

		- `(get :font_small *env*)` (12 Regular): Secondary info, timestamps, status bars, metadata.

		- `(get :font_tiny *env*)` (10 Regular): Fine print, sub-labels, telemetry, attribution.

		- `(get :font_display *env*)` (32 Bold): Hero metrics (temperatures, asset prices).

		- `(get :font_terminal *env*)` / `(get :font_medium_terminal *env*)` / `(get :font_small_terminal *env*)`: Monospace code, terminals, hashes, hex values.

*	**Music behind an app.** `(Music select slot)` of
	`apps/media/jukebox/music.inc`, the Jukebox's player with no window:
	three slots of the app's `+select` from `slot`, `(enum main music
	music_song music_tick timer)`, and `((. music :mail idx msg))` first
	in the loop's `cond`, which is all of its mail. `(:start [songs])` the
	user's favourites or `((title path_or_url) ...)`, `:nil` if none;
	`(:move 1)`, `(:title)` what plays, `:nil` when off, `(:stop)` at the
	end. It keeps the player told the app is there, so the app has no
	tick of its own to send, and the player goes a few seconds after the
	app does. Flight has it.

*	**What is waited for has a child to itself.** A farm of long work,
	levels made ahead of need, that is asked a short question too, is there
	still a way through, keeps it waiting behind the long: one node, 17
	seconds, however high in the queue, as no child is free. Two `(Jobs)`,
	each with its own two mailboxes, as their keys are the same; the child
	says by the job which band it is in, `(task-band)`, `:background` for what
	is ahead of need. Pass a message to `(. jobs :answered msg)` before a field
	of the app's own is read: a child that says it has gone sends no more
	than a `+job_reply`. Worlds, 2026-12-25.

*	**A world of chunks made by a farm, Water's and Drive's.** Each chunk
	of its place and a seed alone, so any child makes it the same. The farm
	is a herd on this machine, `(Jobs path task reply (list n) :t)`, its
	children kept off the app's node, and they `(task-slice)` a row or a
	sample at a time: a node's tasks take turns, and a music player on
	the node goes dry under a child that does not. A new world, another
	circuit, is new answers, not new children: `(. jobs :reply_to mbox)`
	with a fresh `(mail-mbox)` in its slot of the select list, so nothing
	of the old comes in and the children keep what they made, meshes and
	kernels; `jobs-end` when they are not wanted at all,
	`docs/ai_digest/render_farm.md`. A cache of the meshes trimmed past a
	budget never lets go of one the view still wants, a cover as well as
	what is drawn: let go of, it is asked for again at once, over and
	over, the farm never done and a hole where it is. Drive's
	`chunks-trim` keeps every chunk of its land's tree.

	A thing made again at each change, a far tile without what was just
	broken, is asked for once at a time, what changes meanwhile all in
	the next: Armour asked for one a building broken, some forty in a
	battle of minutes, in the queue level with the building shot at and
	each kept in the cache for nothing. What the user waits on goes first
	in `(. jobs :order)`, by itself, `(tile-again)`, 2026-12-19.

	What a child sends is read on the app's task, so send it flat. A
	`tree-load` of the binary form reads a vector at the speed of memory
	but makes each list, number and small vector of the tree one at a
	time, some 9 microseconds a little list of six: Armour's tower of
	7,500 sections as lists was 66 ms of a 73 ms read, as columns, nums
	and doubles of so many numbers each, 2 ms, each section's list made
	the first time it is wanted, `wreck-node`, 2026-12-18.

*	**Work on the CPU or the GPU, a CPU/GPU button.** Read
	`docs/ai_digest/render_farm.md` first, it has the model and an app
	to start from: a `Jobs` farm of many children for the CPU and of
	one for the GPU, the same job and answer, `lib/gpu/tile.inc` and
	`lib/gpu/shade.inc` for a pixel shader. An app writes none of that: it holds a render of
	`lib/gpu/render_farm.inc`, section 5 of the doc, and has no farm,
	child mailbox or GPU call of its own: `:frame`, `:busy`, `:read`,
	`:tick`, `:mode`, `:how`, `:close`. `(Render-shade canvas file)` for a
	pixel shader over a frame, as Surface; `(Render-tris canvas vfile
	pfile)` for triangles, `:mesh` as Flight has it, a mesh's number
	never given to another, even after `:unmesh`: the children keep a mesh
	by its number, so one made again under its old number is drawn as it
	was, the two at once where it changed; Armour's far tiles made again
	take a new one, or `:mesh_fn` and
	`:here_fn` for a scene of `lib/math/scene.inc`, as Mesh;
	`(Render-work canvas child [gpu_child])` for children and jobs of the
	app's own, as Mandelbrot, and with no canvas for work that
	is not a picture, as Digits; `(Render-rows canvas child status frame_fn
	draw_fn what_fn)` for what is drawn with `Canvas`, a slice of the rows by
	each node, as Bubbles, Canvas and Opcodes. A function given to a render,
	`:reply_fn` and the like, runs inside its method: it must not `setq`
	a name the method has, `out` `jobs` `gpu` `fn` `mode` `farm`, so keep
	the answer and look at it after `(:read)`, as Digits does. What the
	library does, and what goes wrong when it is done by hand:

	*	The canvas is `(ifn (canvas-shared w h 1) (Canvas w h))`, its
		key in every job, and the children draw on it. Pixels sent back
		are the way back for a host with no shared memory, not the plan.
		A canvas that is only ever shown, every frame of it a render's,
		the app never drawing on it nor reading its pixels, is made with no
		pixmap at all: `(Canvas w h 1 +canvas_flag_free)`, the flags being
		the ones `:set_canvas_flags` takes, 0 when not given. The render
		then draws the nodes' frames on shared pixels of its own and gives
		the canvas each texture; it never frees a canvas's pixmap itself.
		Drive, Flight, Space and Water make theirs so. A canvas the app
		draws on or reads back (Mesh's own mode, Raymarch's film) keeps a
		pixmap. Traps met making it: `eql` on two `:constraint` lists is
		identity, so compare sizes by number, or the back canvas is made
		again each frame (Mesh's half frames while resizing, Motion's
		flicker); the frames are two textures, the one on show and the
		back's, exchanged each frame and kept, a new texture each frame
		cost Drive its 60 fps; a canvas with no pixmap takes its size
		from its view, `(canvas-target)` and `:constraint`.

	*	The app never calls the GPU. Its child does, on its own node's,
		`lib/gpu/compute.inc`, and both kinds of farm are made with
		`away`, off the app's node.

	*	The farm is let go of, `(jobs-end)`, at every change of mode,
		when the work stops, and at close. No test of whether an answer
		is stale. The render's `(:mode)`, `(:tick)`, `(:stop)`.

	*	The next frame is given when the last is whole, from the branch
		of `(:read)` that is the render's mail, `(not idx)`, as well as
		from the timer. The timer has `(. render :tick)`.

	*	A GPU child answers when the GPU is done with the frame. An app
		that draws now and then, Eyes, gives no frame while one is out,
		and waits a few times as long as the last took: it never has
		more than a share of a slow GPU.

	*	A mouse that halts is not always a task with no `(task-slice)`: the
		GUI's own flush waits in the host, `SDL_RenderPresent`, behind all
		the GPU has been given. Time the node by a pinned task that sleeps
		a millisecond, then `sample <pid>` the hidden desktop's process. The
		GPU's child gives a slow frame a piece at a time for it,
		`(given)` of `lib/gpu/tris_gpu_child.lisp`, 2027-01-01.

	*	Till the GPU has its shader ready the frames are the CPU's, by
		the render itself: its first frame out past `:gpu_warm`, a
		second, the GPU is set aside and goes on building, 20 s on the
		Pi the first time, and its first answer has it take over. An app
		does nothing for it; its line of status says how each was drawn.
		The other way, a `Render-tris` that switches to the CPU has its
		GPU go on drawing till the CPU's children are ready, so no frame
		is drawn in the app's own task meanwhile, `:standbys`. The frame
		that was out when the GPU is set aside is drawn again by the CPU
		at once: an app that draws now and then waits on that one.

	*	**A shader's function is there once for each place it is called from,**
		and so is all it calls: a driver puts it in, as a macro is, and two
		calls on each of four levels are sixteen. `lib/nest/lit.shader`, of
		74,000 words, was 6.9 million so, and NVIDIA's driver never built it
		and took all the memory there was, 2027-01-02. What is asked twice,
		of what stands still and of what moves, of the sun and of a lamp, is
		asked in one place, in a loop of two. `tests/system/shaders` adds it
		up for every shader and fails one of over a million words.

	*	**No vector picked by an `(if)` in an `(if)` from three
		constants**, `(if a one (if b two three))` of `(defconst)`s: Metal's own
		compiler makes it black, with nothing wrong in what it is given. Of two
		it is right, and so is a `(setq)` in each branch (2026-12-24, M4).

	*	**A draw names exactly the pictures its pixel shader declares,**
		in order. One more than its `deftexture`s and it is not drawn at
		all, with no error: the land vanished so in an A/B that gave old
		shaders a new picture list (2026-12-03).

	*	**Pictures for surface detail are `(deftexture name :mip)`,** read
		filtered by the GPU's mip copies, the CPU blending four pixels.
		Measured 2026-12-03 on Drive: a texture standing in for each noise
		call one for one costs what the noise did (a `noise2` is about one
		filtered read), and anisotropic filtering times a dozen reads a
		pixel cost the x64 7 ms; noise everywhere was 13 ms faster as a
		map without anisotropy. So a texture pays when it holds a finished
		result, all layers baked, colour and slope, read once or twice a
		pixel; per pixel noise as the demos use it, gated by distance,
		stays computed. At most 16 textures a pair.

	*	A draw of a `Render-tris` may name a shader pair of its own,
		`(id vvals pvals [pictures [vfile pfile]])`, and a mesh of
		another vertex shader is told with it, `(:mesh id verts vfile)`:
		a sky behind and the land, as Flight.

	*	**What is fired, its trail and its light are the library's:**
		`lib/gpu/bolts.inc`, `lib/gpu/lights.inc`, and specks of
		`lib/gpu/particles.inc`; a bolt, a motor and a blast light what is
		round them in every demo whose shader can (the user's rule,
		2026-12-19). A foe fires for show, across the view just in front
		of the eye and seldom at it, by `(bolt-mark)`. What an imported shader
		is to be told by the app is passed to its functions.

	*	**A flame is seen only at rest** (the user, 2026-12-19): falling it
		looks wrong, square footed; what burns in the air is a spark, its
		embers behind it, and catches where it lands, `lib/gpu/fires.inc`.
		A shader's look is tried first in a still: its function in a
		scratch shader over a frame, `Render-shade` with `:farm :nil`,
		`(canvas-save)` to a PNG, no window.

	*	**What is seen through is drawn after the sky:** a `(defseen)`
		pair, dust, fire, a trail, leaves no depth, so a sky drawn after
		it covers it wherever only sky is behind: Armour's trails were cut
		off hard at the edges of its buildings so, 2026-12-19. What hides
		things first, then the sky, then what is seen through.

	*	**Shaders are tried on the GPU with no window:** `(shader-msl-pair)`
		of each pair saved as text, and the host's own Metal given it,
		`newLibraryWithSource`, says what is wrong in it.

	*	**Every mesh is wound so it can be drawn culled** (the user's
		standing rule, 2026-12-02): each triangle's corners go round
		counter clockwise seen from the side its normal is out of, right
		handed, cross(b - a, c - a) . n > 0, as the makers of
		`lib/mesh/mesh.inc` and `lib/gpu/shapes.inc` give them, the GPU
		and the VP rasteriser both leaving out a clockwise one when they
		cull. Generate them the right way round: a maker's corners in the
		order that is right, a mirrored loop told which way it is by a
		flag of what it knows, its side's sign, a `back` as Drive's
		`quad`; never a check and swap of each triangle after. A closed
		mesh is only ever seen from outside and needs nothing more; a
		lone open face in it that is truly seen from both sides is
		emitted twice, each its own way round with its own normal; an
		open mesh whose every triangle is seen from either side, a sheet
		of water seen from over and under it, is drawn with culling off
		rather than doubled. Culling is one flag for a whole frame or
		pass, a draw's own only where it has a real need, as such an
		open mesh in a frame of solids: `Render-tris` culls unless told
		`:none`, a draw says `:none` for itself. A see through closed
		mesh shows what is behind it, not its own inside; if ever its
		inside is wanted, the technique is to draw it twice in its place,
		`:front` for its far side, then the default for its near side. A
		probe that counts each maker's triangles right and wrong against
		their normals finds a fault, Drive's `tests/scratch/car_wind.lisp`
		in the clone the pattern: a height field judged from above, a
		skirt by the way out of its chunk, as their normals do not say.

	*	A frame that is all a pixel shader's, a square over all of it, is a
		`Render-tris` of `:flat`: no depth and one sample a pixel. A render
		of triangles has four, and past some length a shader is run for each:
		Voxel's went from 4.3 ms to 17.4 on an M4 as it grew, and is 3.7
		flat (2026-12-30). So time a shader in the kind of draw its app has,
		and every scene of it, not only the one worked on. `(get :took
		render)` is how long the app waited, not the GPU's time: count the
		frames of the real app, its smoothing held.

	*	A 3D app is the GPU's alone (the user, 2027-01-01): `(hold-ready)` has
		its render `:gpu_only`: a frame the GPU gives none of is asked of it
		again, never drawn by the nodes, and with no GPU `(hold-on?)` says so and
		holds. One with a button for the nodes, Loom, puts it back to `:nil`. Till then one lost frame had the CPU
		draw every one after, at 3 a second, and Drive's rung kept in `drive.tre`
		had it start so the next time. `(. render :how)` in the line of status
		says if it is giving none. A picture or a pass may be named twice by a
		draw: that it could not be was so on 2026-12-02 and is no more.

	*	Sub-frames, the smoothing of all of a frame on the GPU, are
		`lib/gpu/sub_frames.inc`, shared: `(sub-frames-frame)` in place
		of `(. render :frame)`, a square mesh of `sky_vertex.shader` for
		the mean, three AA rungs on top of the app's GPU ladder,
		`(sub-frames-status)` in the line of status. The scene goes the
		once, the passes after the first `:same`, and the GPU moves each
		by its jitter, the viewport, so an app's own projection is left
		as it is and nothing of it is moved by the app. A pixel shader
		that reads a picture of the frame's own pixels reads it moved by
		`(jitter)`; a map of the shade, of the world, is read where the place
		is, as `shadow_slot.shader` does, the jitter having moved that already: moved
		again, a near shade's edge steps as the sub-frames turn. A pass is given the render's cull: one given `:nil`
		drew the backs of Mesh's see-through meshes, bands and a dot
		(2026-12-03). The ring is turned half a step every other frame, so
		what is finer than a pixel changes 30 times a second, seen as a
		shimmer. A line painted on a face is as wide as a pixel covers of
		that face, which is more the more it is seen slantwise: for a way
		`a` along it, `d` the way to the eye and `n` its normal, a pixel
		facing it times `(sqrt (+ 1.0 (* s s)))`, s `(/ (dot d a) (dot d
		n))`, and it fades as that nears how far apart the lines are.
		Robots' decks shimmered along the crests of hills until they had
		it, `joints` of `robot_lit.shader`, and it was taken for the
		shade's (2026-12-26). To measure a shimmer: shots of a still eye,
		nothing moving, the sun held or not, and the frame's oddness held,
		or two shots differ by chance; then odd against even.
		Every pixel shader's colour leaves multiplied by
		its alpha, so a picture a pass drew holds colour times alpha, and
		a shader that reads such pictures and writes what it read, the
		mean, divides its colour by its alpha first, else see-through is
		darker by its alpha; writing alpha 1 hides the app's backdrop.

	*	The GPU's targets take 4 samples a pixel where the driver has
		them, so any frame the GPU draws has smooth edges. A switch to
		the CPU has the GPU stand in till the CPU's children are ready:
		to see the CPU's frame in an app that is still, the render gives
		the last frame again once they are. On a hidden desktop a farm
		with no frame for 3 s is let go of, so to try the stand-in, keep
		frames coming up to the switch. Frames drawn in the app's own
		task, `scene :draw`, are what an app shows after a switch or a
		new size while the strips get ready: a mesh's vertices are
		singles, 4 bytes a number, and counting them as doubles drew half
		the triangles, unseen while the strips drew over it.

	*	A line of status that says how the frames are drawn, by how many
		nodes, and how long one took, as Flight and Mesh have: it is
		how the user, and a hidden desktop's `widgets`, see which way it
		went.

	*	A window that is sized says so many times a second. Keep the
		size that is wanted, make the canvas of it when the next frame
		is given, `(. render :canvas canvas)`, and put it on show when
		that frame is whole, the old one staying till then,
		`(app-canvas-new)` and `(app-canvas-show)` of `lib/gpu/app_view.inc`. A
		canvas made at each event, or shown before it has a frame,
		flickers or stalls.

	*	An app whose farm makes what it draws, its loop running, asks
		`(hold-on? (const making))` in `(next-frame)` in place of
		`(hold-done)`: `(making)` orders what the first frame wants and
		gives what is being made and how many are left, `(what left)`, of
		what is there from the start, not what comes and goes. No frame is
		given while it is held, `(hold-up?)`, so its count of frames, and the
		detail that goes by them, starts again after it. From there on its
		first frame waits for the GPU however long its shaders take to be
		built, `:parks` off: Armour's could not be made as native code,
		and it stopped, the once its shaders were not kept.

	*	Every pair of shaders a 3D app will ever draw with is listed the
		once, `(hold-ready pairs)`, after its render is made: they are
		built while the name is up. One left out halts the first frame
		that draws with it, tenths of a second in the middle of play. A
		pair is built for one cull, `(hold-culled :none files ...)` for
		what is drawn with its own, and a library's drawer may bring a
		pair with it, `Blasts` the fires': play the app and see that none
		is built after the name has gone.

	*	A big shader changed is a slow first start, not a hang: Metal's own
		compiler took 12 s at one `lit.shader` the M4 had not met, and the
		next start 1 s. The title counts the seconds, `(hold-wait)`. An app
		closed in the middle of it begins again (2027-01-01).

	*	An app that makes much before its first frame opens its window
		first, `(hold-open name by sizes at [spot])`, before its render, and says
		what it makes by `(hold-say what)`, in the function that makes
		it, so what is kept is not said; then `(hold-done)`, and the
		canvas has no pixmap from there. The GUI shows it only as the
		app sleeps, which `(hold-say)` does. Fleet took 6.7 s to a
		window with nothing kept. One that is to draw another thing, a
		new name typed, notes it at the event, and makes it in
		`(next-frame)`, the render not busy, between `(hold-again)` and
		`(hold-done)`: what is made is said, and if all was kept its
		last frame stays.

	*	An app that reads the keys itself, a game's held keys, asks
		`(. *window* :typing msg)` first: a key typed in a text field is
		the field's alone, and goes to `:event`. `:dispatch` and its key
		maps, the Editor's way, do so already.

	*	A text field clicked in has the keys till there is a click
		elsewhere. Enter does not let go of them: in the Editor's find
		field each Enter is the next match.

	*	Esc runs and holds an app that can be held: its loop takes a
		message's id by `(view-event msg +event_fly)`,
		`lib/gui/escape.inc`, the event of its button, not by `(getf msg +ev_msg_target_id)`.
		Its clock is `(app-frame-clock going)`, all that waits or is due in its
		world timed by that, never a clock of its own; and held it gives no frame
		once `(app-still? going)`, asked in `(next-frame)`, what changes the
		picture meanwhile calling `(app-wake)`, a mode picked that shows or
		hides something among it. The clock waits too while the app's name is
		up, `(hold-on?)`, so no app sets `frame_last` by hand. The render lets its farm go
		after 3 s of that, and the next frame makes it again, 15 ms on the
		M4: Flight, 2026-12-31.

	*	What the wheel does a pinch does too, for a phone. A loop that reads
		the mouse on its own view takes each message of its window through
		`(touch-event msg [pinched])` first, `lib/gui/touch.inc`, which
		`lib/gpu/app_view.inc` imports: one finger is the mouse, two call
		`pinched`, if there is a wheel for it to do the work of. Nine demos,
		Loom and the table games had none of it till 2027-01-01, as each
		loop is written out. Tried by `input`, all of it in the one command,
		`finger 1 down x y finger 1 to x y finger 1 up`: the next has
		forgotten where the finger was.

	*	The GPU never draws into a canvas that is on show. It draws into
		one that is not, `(canvas-target)`, and they `:exchange` when the
		frame is whole. The render does this.

	*	The CPU's frames are no proof of the GPU's. A drawing right on
		the CPU, a headless render, can be wrong on the GPU: Drive's
		start line, in `road_lit.shader`, had its squares' black as a
		`(defconst chequer_black (vec3 ...))`, and on Metal the whole band
		came out black, its white squares too, every circuit, while the
		CPU drew the chequer; the same vec3 written in place drew it,
		cause not found (2026-11-30). See it on the hidden desktop, its
		`grab`; to hold a moving app still for one, a temporary change.

	*	**The shade of the sun is `lib/gpu/shadows.inc`, all of it**
		(2027-01-01), "The shade of the light" of `render_farm.md`: an app
		never fits a map to the view, says a bias nor reads a map by a
		shader of its own. A thing whose shade crawls or is coarse is given a
		map of its own, `(. shadows :own key mid halves)`, its box and no more.
		What casts has a vertex shader of `shadow_cast.shader`; a pixel
		shader imports `shadows.shader` before its other imports, a name of
		a function read before it is otherwise "already in use", the error
		naming the function of the library it is met in, not the name. Every demo
		with a shade is on it, and there is no other.
		What was taken for a want of bias was the mean of four samples of a
		packed depth: a pixel shader whose colour is a number says
		`(defexact)`. A see through dark quad under each was tried and
		dropped, faint and hidden under the car it was of.

	*	One thing drawn two ways, whole and in its parts, looks the same
		only if both are of the same faces. A face not a rectangle once
		placed, a box bent round a ring, narrower further in, has its
		marks spread over its two triangles, so one as tall as two lays
		its paint a hair off theirs: Fleet's ring moved its ports a third
		of a pixel as it was first hit, till its boxes were joined only
		the way they stay rectangles, `(wreck-join)` (2026-12-22). Proved
		by grabs of a held frame before and after, their differing pixels
		counted: the sub-frames' jitter turns from frame to frame, so
		with it off, or the nearest pair of several grabs.

	*	A `.shader` that is imported has functions, consts, globals,
		textures and buffers, and an `(definput)` only where the library's
		own Lisp gives it, `shadow_slot.shader`: what the importer is given
		is passed to its functions, `section_bend.shader`.

	*	A flat quad laid by its corners on land sinks under the land
		where it rises between them, and is hidden there: pull each
		vertex towards the eye along the way it is seen, which moves it by
		depth alone, not on the screen. A lift of a few cm over the land
		is not enough (2026-11-30).

	*	A path things follow must be smooth where it is read. Drive's
		circuit spline was cut into 40 steps a segment whatever its
		length and its 2 m samples taken along the straights between
		them, a zigzag of centimetres in a hairpin; the eye rode it unseen,
		the car ahead shook in the view (2026-12-01). A shake of a near
		thing only, the view steady, is the two riding a ripple out of
		step: log both in the world on the user's desktop, as it happens,
		before guessing.

	*	A change to the shader compiler, `lib/gpu/shader.inc` or a back end,
		changes the names of what it keeps in `lib/gpu/jit/`, so each app
		compiles its CPU shaders again as it next starts. A desktop started
		before the change still holds the old compiler: its apps fail so,
		`(slice seq start end) not_valid_index ... lib/gpu/jit/....vp(23)`
		with `(lambda ...) not_a_function` inside it. Start the desktop again
		(2026-12-01, Water and Flight).

	*	A pointer that drives a thing in the world reads on a fixed scale of
		the picture, never against what the view shows: the view turns after
		the thing, what is under the pointer slides, and the thing chases it.
		Drive's pointer pulled into every corner so (2026-12-01).

	*	Help for a hand that is not the controls themselves, Drive's point,
		is a plan the app drives exactly: the hand says where to be and how
		fast, the app plans a path there from where the thing is, the near
		part committed, more of it the faster it goes, and its speed so it
		can take all of the path; never a hand on the wheel of a model that
		can slide. A model of the real thing, its handling, is for the hand
		that wants all of it.

*	**Overloading.** Import another app's `ui.inc` and `redefun` the
	actions you need to change (see `apps/desktop/docs/ui.inc`).

*	**Scroll Panes and Subtrees:** Children of `(Scroll)` widgets are marked with `+view_flag_subtree`. ChrysaLisp's view layout and flattening system does **not** recurse into subtrees, so the scroll sizes its child. Give it `:child_fill` or a `:fit_width`/`:fit_height` and it does so on every `:layout`:
	```lisp
	(ui-scroll list_scroll +scroll_flag_vertical (:min_height 128 :child_fill +scroll_flag_horizontal :fit_width 100)
		(ui-flow list_flow (:flow_flags +flow_down_fill)))
	...
	(. list_flow :add_child row)
	(.-> list_scroll :layout :dirty_all)
	```
	A scroll given none of them leaves its child the size it has, and a child that was never sized stays `(0 0)` and does not render.

*	**Bottom-Pinned Bars & Expanding Panes (`+flow_up_fill`):** In windows with fixed bottom bars (such as an input textfield or a footer status bar) and an expanding body/scroll area, wrap them in `(ui-flow _ (:flow_flags +flow_up_fill))` inside the window:
	```lisp
	(ui-flow _ (:flow_flags +flow_up_fill)
		; 1. Bottom-pinned bar listed FIRST (natural height, pinned to bottom):
		(ui-flow input_bar (:flow_flags +flow_right_fill ...) ...)
		; 2. Main stretchable pane listed LAST (receives +flow_flag_lasth to fill all remaining height):
		(ui-scroll main_scroll +scroll_flag_vertical ...))
	```
	Because standard `ui-window` flows downward (`+flow_down_fill`), placing an input bar at the bottom without `+flow_up_fill` causes the input bar to receive `lasth` and stretch vertically.

*	**A task of the app's own, a child, a farm, a GPU task, ends by
	inactivity.** The rule is in the `chrysalisp-net-testing` skill, "Rules
	Of Distributed Code": the ideal path is messages only, and when it is
	not, inactivity dissolves it on both sides. The child goes when it has
	been given nothing for its idle time, and never blocks on a mail read
	for ever; the app, with work out and no answer for its patience, takes
	the child to have gone and starts again. The app's quit message, and a
	child's word that it is going, are courtesies that shorten a wait,
	nothing may depend on them. `lib/task/jobs.inc` does it for a farm,
	`apps/science/digits/gpu.lisp` for a task that holds state.

*	**One Thing Done Away From The Window, `(task-away file form mbox)`:**
	`lib/task/away.inc`. A page from the web, or anything slow that gives a
	little back, is asked for by a form, evaluated by a task of its own with
	`file` imported, its value mailed to `mbox` and read by `(away-value msg)`,
	`:nil` if it threw. It returns at once: `open-child` waits for the kernel's
	answer, and a window that calls it as it runs stalls.
	```lisp
	(task-away "apps/desktop/news/fetch.inc" `(news-item ,item_id) (elem-get select +select_worker))
	...
	(+select_worker (if (defq res (away-value *msg*)) ...))
	```
	The work is functions of a file, `fetch.inc`, never code inside a string:
	`check` and `tca` do not see into one, and a test can not call it. JSON is
	had by `(json-get url)`, `lib/net/json_get.inc`.

*	**Idiomatic Conditionals & Implicit Progn in Else Clauses:**

	*	Never write `(if (not cond) ...)`. Always use `(ifn cond then [else ...])` or `(unless cond body ...)`.

	*	Both `(if test then else_1 else_2 ...)` and `(ifn test then else_1 else_2 ...)` evaluate all forms after `then` as an **implicit `progn`**.

	*	**NEVER wrap the `else` clause in `(progn ...)`** — it is completely redundant.

	*	For UI switching (e.g. empty/fallback state vs populated detail pane), use `ifn`:
		```lisp
		(ifn entry
			(progn
				(def (defq md (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
				(. *right_container* :add_child md)
				(. md :populate_lines '("# None" "" "*No item selected.*")))
			;; ELSE clause has implicit progn - no (progn ...) wrapper!
			(def (defq md_top (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
			(. *right_container* :add_child md_top)
			(. md_top :populate_lines (catalog-overview-markdown entry))
			(defq code_vdu (create-code-vdu (elem-get entry 7) page_w))
			(. *right_container* :add_child code_vdu))
		```

*	**Timer-driven animation.** Re-arm `(mail-timeout ...)` on each
	timer tick, use `+rate (/ 1000000 fps)` for the period, mark
	changed regions with `:add_dirty` and widgets with `:dirty` (see
	`apps/demos/boing/app.lisp`).

*	**Gradients.** `(. canvas :set_linear x y x1 y1 stops [spread])` and
	`(. canvas :set_radial cx cy r stops [spread])`, stops `((offset argb)
	...)`, spread `+spread_pad` `+spread_reflect` `+spread_repeat`, in the
	canvas's pixels as `:fpoly` has them. Every `:fpoly` and `:fbox` after
	is of it till `:set_color`. It is the canvas's, so a strip farm's child
	sets it on its own canvas; send a child the gradient's numbers, never
	a paint, its native's address is of its own process.

## Design Rules (Mandatory)

*	**No master program.** Each object acts by its own rules and the app's
	behaviour comes of them. When a behaviour is wanted, ask which object's
	rule it is and put it there, never in a place that knows the kinds of
	object. An object answers "is this contact mine" itself, then acts on
	what it holds. Shared facts, who a device is, what a slot holds, are
	maps any object reads, not code that decides for them. A new object
	needs no change anywhere else. The canvas of a drawing app is only the
	backmost object.

*	**Libraries do the hard work, the app scripts it.** What is heavy and
	the same in every app, each body or each frame, goes to a library made
	for it, and from there to VP natives where it pays: `lib/physics/` for
	what is near, what touches and how each thing moves, `lib/nav/` for
	routes and following and turning, `lib/math/quaternion.inc`, `lib/gpu/render_farm.inc` for the
	frame. The app is the script: what is made and where, how it moves and
	what a touch does, its assets, its sound and music. That is light work
	and Lisp is at home in it. An app with its own grid, steering or ray
	cast has a library missing, or one it is not using.

*	**Sounds are shared.** A sound effect goes in the tree's `media/sounds/`, in
	the folder of its kind, `impacts/`, `explosions/`, `engines/`,
	`alarms/`, `energy/`, `sonar/`, `animals/` or a new one, with its credit
	and how it was cut in that folder's `README.md`, and is loaded by its path from
	the root, so any app may use it. An app has all of its by one table,
	`(Sounds +recordings)`, rows `(:thud "impacts/thud")`, plays them by name,
	`(. sounds :play :thud :volume v)`, and lets them go by `(. sounds :close)`:
	never a variable and an `(sfx-free)` for each. Onslaught's `sfx/` is the game's own and stays with it.

*	**A recording is played, never fed.** `docs/lisp/audio.md`. All a sound
	is to be is said as it starts, `(sfx-play sound :offset :duration :delay
	:adsr :volume :pan :pitch)`, and the host does it to the sample: one
	message, no answer, no state kept in the app. What goes on, an engine, a
	tank's tracks, thrust, is `(sfx-hold voice sound ...)` said each frame,
	`(sfx-release voice)` as it stops; `Loop`, `lib/media/loop.inc`, for an
	engine. A stream is only for sound made as it goes, music, a film, a
	voice. Till 2026-12-20 five demos fed recordings to streams a frame at a
	time, each with its own eases, gaps and lead, and every late frame was a
	click: where an app is doing that, the host is missing something.

*	**A sound the user can't place is found by a log, not by a guess.** Each
	`(sfx-play)` written to a file with its time, the app run from the user's
	own save for 40 seconds: the clanking of Worlds' tank was no knock at
	all but its slosh, once a second, a splash at a pitch of 0.45. A sound
	slowed to half rings, and hits at once: one that is to be big and wet is
	made so, not slowed.

*	**A sound made by numbers that goes on is made of taps, never of noise.**
	Filtered noise held as a loop, however it is coloured, is heard as wind
	or running water, and more so as its pitch goes up with speed: Worlds'
	gravel, tiles and flags were each made so once and each was wrong. A
	roll is many small hits, no two as hard, each ringing what is under it,
	with gaps; rain is drops and bubbles, a creak grains let go in a run. How
	rough one is can be measured before anybody hears it, how much its
	loudness changes from one 6ms to the next, of its mean: noise is 0.13,
	what is heard as rolling 0.5 and up. A sound of joints is a loop without
	them and one tick played as each is gone over.

*	**A shot to be seen, not felt, misses in front.** An enemy's aim is at a
	place on the line straight out from the player's view, most of them near,
	and its barrel is turned to that very place before it fires: a shot off the
	line its barrel points along looks wrong at once. And what an enemy's misses
	do is bounded: Armour's broke buildings, and that was the frame rate, not
	their numbers.

*	**Shared pictures are `media/images/`, an app's own its `data/`.**
	(Chris, 2026-12-03.) A picture more than one thing uses, the gallery,
	the test pictures, the mouse pointer the GUI service loads, is in
	`media/images/`, loaded by its path from the root, the Images app's
	pictures and background among them: that app has no `data/`. What is
	an app's own, Boing's and Freeball's frames, Onslaught's images and
	sounds, stays with the app in its own folder, loaded by `(cat
	*app_root* "data/...")`. What a library's own code is made for, the
	Moon map `lib/gpu`'s `moon_lit.shader` draws, is the library's, in
	its `data/` with a `README.md` of its credit, `lib/gpu/data/`, though
	more than one app loads it: it is a part of that shader, not a
	picture to show.

*	**The real thing first.** Before a design, say what it is in the world,
	who holds what, what they do with it, what it remembers, the pens and
	inks of a whiteboard, people with notepads, and check that model with
	the user before building. Ask questions in it, "which pen does a tap
	refill?", not in data terms.

*	**Components** are the pushed env form, `apps/games/onslaught/sprite.inc`:
	an `(env 1)` of the constructor with a shared `:update`, run between
	`(env-push comp)` and `(env-pop)`, so its state is plain variables. It
	is measured faster than a class with `raise` and `def`. Read it before
	writing anything like a component. Its variables need no prefix, the
	parent's properties do, `:sp_`, `:fig_`, `:ros_`.

*	**Tooltips** are a word or two, "crop", "lock shape", never a sentence.
	More words go in comments or the app's doc.

*	**Text layout** is fixed where the text is laid out, never in the `.ctf`
	fonts, their format or `cmd/ctf.lisp`. A font keeps glyphs by their ink
	and one gap, the space is made by `gui/font/class.vp`; monospaced text
	is set in cells by the code that draws it, as `gui/vdu` does. The
	`fonts/Symbols*.ctf` are made by `symbols` from
	`lib/gui/symbol_set.inc` and `tests/lib/gui/symbol_set` holds them to it: a change
	that moves them is made again only on the user's word.

*	**Video** is decoded by the platform's hardware, VideoToolbox, VA-API,
	V4L2, Media Foundation. No software decoder, no FFmpeg: a codec with no
	hardware is not played there. A pull request that brings a dependency
	or a new way of doing a thing is asked about before it is recommended.

*	**Downloads** go in `downloads/<data>/` at the top of the tree, which git
	leaves out, a folder named for the data, not the app, so apps share it:
	MNIST in `downloads/mnist/`, the Jukebox's in `downloads/`, plain names
	only. A data set another app fetches is read from where that one keeps
	it.

*	**What an app makes at run time and keeps** goes in `cache/<app>/` at
	the top of the tree, which git leaves out, the app's name alone,
	`cache/space/` (Chris, 2026-12-08): `lib/files/cache.inc`,
	`(cache-made app what sources make)`, a file of the bytes named by the
	hash of what it is and the text of `sources`, the files whose code
	makes it, so a change to that code finds nothing and it is made again:
	never age, never cleared by hand. No bake script made offline: a thing
	is made the first time it is wanted and kept. The one exception is a
	finished asset made from a source outside the tree, Space's sky and
	nebula from Hubble's picture of the Pillars: it is kept in the app's
	`data/` as a file, with the script that made it as its record, as
	that source is not in the tree to make it from (Chris, 2026-12-08). A thing kept in a node's
	memory for all its apps, an object, Molecule's atoms, is
	`(cache-kept what sources make)`, or `(cache-find)` and `(cache-keep)`
	of one made by a farm, let go of by `(cache-flush)` once none holds it.
	A farm's child calls them about its job, so the app is the same either
	way: Space's rocks, Water's stones, Drive's circuit and its land and
	road chunks. The sources are `(cache-imports file)`, the child's own
	file and all it imports on through and the natives they bind, never a
	list kept by hand, which goes stale without a word. A thing is made
	with no lock, so a farm's children make side by side, and written under
	the lock of the app's folder, looked for again first; `keep_most`
	bytes the folder is trimmed to, the least lately used first (a file
	read is written again once it is ten minutes old, 2026-12-18: by the
	time made, what an app makes first, near where it starts, went first),
	or by the app's rule, `rank`, of what a file is, (cache-what), given at
	every call: Drive keeps 1 GB, a minute of driving some 180 MB. Every
	app that keeps files under `cache/` says how much, by `(cache-made)`
	or by `(cache-trim)` before it writes its own (Chris, 2026-12-16):
	without one, and with each node trimming only after an eighth of it,
	Water and Drive had come to 1.4 and 1.7 GB, and the make, then walking
	the whole tree, listed their 19,000 files. A change to any of a thing's
	sources makes it again, as `make` does: a change to a library every
	child imports remakes all of an app's at its next run, which is right,
	not a fault (Chris, 2026-12-08). `tests/lib/files/cache`.
	The key is of the sources as they are on disk when the thing is
	written, not as they were when the child loaded its code: a child
	still running old code, of an app open while its files are changed,
	writes what the old code made under the new code's key, and every run
	after reads it, wrong. Armour's objects so came in the old form after
	its files were copied in mid game (2026-12-18), and only emptying
	`cache/armour/` mended it. Change an app's files with the app closed,
	or empty its folder after.

### What An App Makes As It Starts Holds Up The Desktop

An app is on the GUI's node, so the mouse stands still for as long as it goes
without a wait. What is made at the first start, a cache's, is seen least by
who writes it: Fleet's ships took seven seconds, and stopped the mouse for up
to 0.7 of one, ten times. `(task-slice)` first in the body of each loop of such
work, the inner ones too, and in the library's it goes through; it costs
nothing that can be measured.

Measure it, do not guess: a child on the app's node, `+kn_call_pin`, that does
`(task-sleep 1000)` and notes each time it was kept over 25 ms, and a time
noted before each form of the app's `(main)`; once with `cache/<app>/` empty
and once with it full, one after the other.

## Running GUI Code & Inspecting View Trees

An agent can build a widget tree under the GUI boot image and get the
resulting View tree back as a file to inspect, and should, to check a
`widgets.inc` before asking the user to run the app. A live app is read on a
desktop of the agent's own:

*	**A Test desktop, `widgets` and `grab`:** from the tree root on the M4,
	`./rack.sh run 'rack -g -v -u Test -l arm64/Linux,x86_64/Darwin "launch
	desktop/docs ; lisp -r (task-sleep 2000000) ; widgets -t Docs -d 5 -k text
	; grab -t Docs /path/docs.png"'`, what it says shown by `rack.sh run`, from
	`/tmp/chrysalisp_rack_result_<tag>` as it comes. `-l` leaves those machines out, it does not
	pick them. The desktop of `rack -g` is hidden, the host given `-hidden`
	(SDL3 hosts): never shown, never raised, no Dock icon, so it never takes
	the input of whoever is at the machine, and `grab` reads the back buffer
	it still draws into. `grab -t Title -f key=value file` grabs only that
	view, the part of it that can be seen, `-f tip_text=eraser` or
	`-f type=Radiobar`: grab the bar that is the question, not the window,
	a picture costs far more than text. `widgets` leaves out each view's
	working state (caches, drag, pressed state, mailboxes) unless `-a`, and
	says a value of bytes that are not text as `<n bytes>`. The mouse is drawn into the back
	buffer, so `input move` it off what is grabbed first. A second or two is enough for a window to be drawn; `grab` of
	a window that is in the tree but not drawn yet gives what is behind it.
	`-t` matches a window by the Title nearest its top, a level at a time, so
	the Files of Docs, which has a title bar of its own, does not stand for
	the window. A picture costs far more to look at than a tree: use
	`widgets` first, `grab` small and seldom, and read the image with Read.

*	**A 3D view as the app draws it:** never a renderer of one's own of the
	triangles, flat shaded, which shows faces the app's lighting hides and
	is not what the user sees (Chris, 2026-12-04). Set the view in the Test
	user's settings of the tree run, Drive's `usr/Test/drive.tre`, `:circuit`
	and `:ride` metres round, `:riding :nil`, then a hidden desktop of that
	tree, `(rack-fresh (list (list "launch apps/demos/drive/app.lisp" "lisp
	-r (task-sleep 30000000)" "grab -w 5 -t Drive tests/scratch/x.png"))
	"Test" :t)` from a file run by `run_tui.sh` in the clone: the land loads
	in the 30 s. The user's own `drive.tre` keeps `:eye` `:look` and the
	rest of their last frame, to aim at what they saw.
	An app that does not come up is not reported by `launch`, which can not
	know: an error in its `main` is printed to the stderr of the node it
	runs on, for a rack desktop the member's log, `/tmp/chrysalisp_rack.log`.
	Look there first.
	To drive an app, `input -t title [-f key=value] action ...`: `move x
	y`, `click [x y]`, `rclick`, `dclick`, `drag x y x1 y1`, `wheel up|down|
	left|right n`, `key ctrl+s`, `type text`. A place is from the top left
	of the window or the view found, its visible middle if left out. The
	events go through the GUI as the host's do, so focus, modifiers and the
	wheel latch are as for a user. With `-t` the window is put in front of
	the others first, as a click on it would, and a place that is still not
	on it, outside it or under one kept in front, is refused and named:
	"input: 10 400 is on Terminal, not on Calculator". The Test user's
	desktop starts no app of its own, `:launcher_auto_apps '()` in
	`usr/Test/env.inc`, so what is launched is alone on the screen; a
	desktop of another user opens its own apps, the Eyes, a moment after
	it is up, in front of one launched early. A view scrolled out of sight is refused,
	"out of sight": turn the wheel over its Scroll first (a step is a line
	or so, a long tree wants 100). `-f type=Scroll` finds the first Scroll
	depth first, in Docs the Files tree. Drive with `input`, check with
	`widgets`, and `grab` only when the look itself is the question, a
	picture costs far more tokens than a tree. Do not patch a copy of an
	app to get it to a place, as I once did; `input` gets there.
	Pens and fingers too: `finger n down x y`, `finger n to x y`, `finger n
	up`, `pen down x y [barrel]`, `pen to`, `pen up`, `eraser ...`.

*	**Driving a desktop, what goes wrong.** A desktop of any user but Test
	opens its own Eyes a moment after it starts: an app launched at once
	can end up behind it. There, wait for it first, `widgets -w 15 -t Eyes
	-d 0`, then `launch`, so the
	app is the front window. `-t` finds a window to measure places from, but a click lands
	on whatever is in front at that point of the screen, as a user's does:
	with two windows of one title, or one window over another, act only
	where the one wanted is seen. `-f key=value` finds the first match only.
	An app that changes its title by its state (the Whiteboard says shared,
	joined, invited) can be told apart by it. Do not `rack.sh run` while a
	soak is going: a run waits its turn behind the soak's job, each run its
	own job file.

*	**Run under the GUI boot image:** `./run.sh -n 1 -f` gives a single GUI
	node with a TUI attached to the host, so piped `lisp -r` snippets can use
	GUI classes and libs. The TUI boot image (`./run_tui.sh`) cannot.

*	**Dump a View tree with `ui-save`:** `(ui-save stream view)`
	(`gui/lisp.inc`) walks a view and its children and writes a `tree-save`
	format file. Import `usr/env.inc` first, as the `ui-xxx` macros need the
	user's `*env*`:

	```sh
	echo 'lisp -r (import {usr/env.inc}) (import {gui/lisp.inc}) (import {apps/template/widgets.inc}) (ui-save (file-stream {tests/scratch/window.tre} +file_open_write) *window*)' | ./run.sh -n 1 -f
	```

	Use `{}` strings, as the command line parser strips double quotes. For
	anything longer put the code in a `tests/scratch/` script and run it
	with `lisp -r (import {tests/scratch/probe.lisp})`.

*	**What the dump contains:** One `Lmap` per view holding `:type` (the
	class, eg. `:Button`), the view's own properties, and a `:children` list
	of the child views in order. Only symbols, numbers, strings, and flat
	sequences of those are saved. A symbol that is not a plain `:keyword` is
	saved as a string, as the words of an `Md` are symbols with spaces and
	brackets in them, that a tree could not read back. Fonts are saved as
	`(name pixels)`. Views, vtables, and other objects are skipped. A subtree
	below the view saved, the child of a `Scroll` (`+view_flag_subtree`), the
	page of the Docs app say, has `:children_count` in place of its
	children, as a view at the depth limit has; pass that view as the root,
	`widgets -f`, to go into it. Inherited properties do not
	appear on a child, only on the ancestor that defines them.

	```
	((:Lmap 1)
		:type :Button
		:state 1
		:border 1
		:text "[Template]"
		:tip_text "[undo]"
		:children
		((:list 1)
			...
	```

*	**What to check:** The nesting matches the intended layout, each widget
	has the expected `:type`, and `:text`, `:tip_text`, `:flow_flags`,
	`:paper`, `:min_width` etc. hold the intended values. The file reads back
	with `(tree-load (file-stream path))` if it needs checking in code.

*	**Layout can be run too:** Sizes are not in the dump, but the layout
	passes work without a visible window:

	```lisp
	(bind '(w h) (. *window* :pref_size))
	(. *window* :change 0 0 w h)
	(print w " " h " " (. *b1* :get_bounds))
	```

*	Delete the dump and any probe script from `tests/scratch/` when done.

### Opening a Live Window for the User

A dump does not draw anything or handle events. To check those, open a double
window from a `lisp -r` script under `./run.sh -n 1 -f` and let the user
interact with it. A command's stdin stream has its own mailbox, so
`(task-mbox)` is free in the `lisp` command's task. The GUI service sends
events to the `(task-mbox)` of the task that opened it, by `gui-add-front-rpc`, so
a normal `(task-mboxes +select_size)` event loop works unchanged.

Anything the script prints comes back on the host stdout, so the agent sees
what the user did. `tests/scratch/gui_probe.lisp`:

```lisp
(import "usr/env.inc")
(import "gui/lisp.inc")

(enums +event +event_size
	(enum click))

(enums +select 0
	(enum main timer))

(ui-window *window* ()
	(ui-title-bar *title* "GUI Probe" (0xea19) +event_close)
	(. (ui-button *b1* (:text "Click me" :min_width 256 :min_height 64))
		:connect +event_click))

(defq select (task-mboxes +select_size) running :t)
(. *window* :open)
(mail-timeout (elem-get select +select_timer) 15000000 0)
(while running
	(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
	(cond
		((= idx +select_timer) (setq running :nil))
		((= (defq id (getf msg +ev_msg_target_id)) +event_close) (setq running :nil))
		(:t (when (= id +event_click)
				(print "button clicked")
				(stream-flush (io-stream 'stdout)))
			(. *window* :event msg))))
(. *window* :close)
```

```sh
echo 'lisp -r (import {tests/scratch/gui_probe.lisp})' | ./run.sh -n 1 -f
```

*	**Always give the loop a way to end.** The host command blocks until the
	script returns, so use a `mail-timeout` on a timer mailbox, as above, as
	well as the close button. Tell the user the window is coming and how long
	it stays open.

*	**Flush after each `print`** with `(stream-flush (io-stream 'stdout))` so
	output is not held until exit.

*	**Use `-n 1`, or a pinned child (see below).** The GUI service passes
	View pointers, so the code must run on the GUI node. `./run.sh -f` puts the GUI service and the TUI on
	node 0, but on a multi-node start a piped command is placed on another
	node, where the `Gui` service is not visible. Test with
	`(mail-enquire {Gui,})`: it returns `()` when the code is not on a GUI
	node, and `gui-rpc` then does nothing. After startup give the services
	time to declare, eg. `(task-sleep 1000000)`, before the enquiry.

*	**Never index an empty enquiry.** Check `(nempty? (mail-enquire {Gui,}))`
	before taking `first` of it.

*	**Guard the launch.** `-f` shuts the network down when the TUI exits, but
	a snippet that never returns leaves the GUI up for the user to quit by
	hand. Wrap the launch in a host timeout and follow it with `./stop.sh`:

	```sh
	echo 'lisp -r ...' | perl -e 'alarm 30; exec @ARGV' ./run.sh -n 1 -f; ./stop.sh
	```

*	**Always `:close` the window** before the script ends.

### Multi-Node: Run the GUI Code on the GUI Node

On a multi-node start (`./run.sh -f`) a command issued to the TUI can run on
any node, so do not open the window from the command itself. Find the GUI
node and launch a pinned child task there, as `cmd/cluster.lisp` does for
its probes. The child does the GUI work and reports to a reply mailbox.

The launcher, run with `lisp -r (import {tests/scratch/gui_remote.lisp})`:

```lisp
(defq nodes (net-quiet) probe_mbox (mail-mbox) reply_mbox (mail-mbox)
	launch_mbox (mail-mbox) gui_node :nil)
;ask every node if it has a GUI of its own
(each (lambda (node)
	(open-task (str `(mail-send (hex-decode ,(hex-encode probe_mbox))
			(str (list (hex-encode (task-nodeid)) (if (mail-here "@Gui") 1 0)))))
		node +kn_call_pin 0 launch_mbox)) nodes)
(times (length nodes)
	(when (defq msg (mail-read-timeout probe_mbox 2000000))
		(bind '(node_hex gui_count) (first (read (string-stream msg))))
		(if (> gui_count 0) (setq gui_node node_hex))))
;run the GUI child, pinned on the GUI node
(ifn gui_node (print "no GUI node found")
	(open-task (str `(progn
			(defq reply_mbox (hex-decode ,(hex-encode reply_mbox)))
			(import "tests/scratch/gui_child.lisp")))
		(hex-decode gui_node) +kn_call_pin 0 launch_mbox)
	(print (mail-read-timeout reply_mbox 20000000)))
```

*	`(net-quiet)` waits for the node list to settle and returns it. After
	startup it can take a little while for all the VP nodes to talk to each
	other and for the routing to sort itself out, so the list may still be
	short, eg. 4 of 10 nodes. If no GUI node is found, wait with
	`(task-sleep 1000000)` and probe again, rather than treat it as a
	failure.

*	The task given to `open-task` is a string of Lisp code. Build it with
	`(str `(...))` and pass mailboxes through it as `(hex-encode netid)`,
	decoded in the child with `hex-decode`.

*	`gui_child.lisp` is the live window script above, with its `print` calls
	replaced by a final `(mail-send reply_mbox (str (list ...)))`. A child
	task launched this way has no stdio, so it must report by mail.

*	Always read the reply with `mail-read-timeout`, so a child that fails
	cannot hang the launcher.

## GUI App Debugging & Validation Disciplines

*	**GUI App Debug Prints (`(print "xyz")(print)`):**
	A widget tree can be built and dumped, or a live window opened for the user, from an agent (see the section above). For a full GUI app launched from the desktop, pair with the user for execution. Use top-level trace checkpoints:
	```lisp
	(print "CHECKPOINT 1: before import")(print)
	```
	Note the trailing `(print)` to flush the output stream: without it the last lines before a crash are lost. The user runs the GUI app interactively to observe which checkpoint is reached before a crash or freeze, or an agent opens it on a hidden desktop and reads the console, `(prin "WP name " x)(print)` in the app and in its farm's children, whose output comes to the same console. It finds a node that segfaults, a native fault the host's crash report and the validate build say nothing of: the last checkpoint and the values it printed name the call. Clean up all debug prints before final commit.

*	**Mandatory Bracket Check:**
	Run `brackets file` (`cmd/brackets.lisp`) on every file edited, before testing or declaring an edit complete, and first on any odd error after an edit. It gives the line and column of a stray or missing bracket. An extra or missing paren moves a function's end and the reader then gives cryptic errors, or a child task fails silently.

*	**Memory after the apps close.** After GUI or app work, measure what a
	node holds once its apps are closed, not only that the tests pass: an
	idle GUI node is about 10MB, most of it the backdrop. The figure is
	`(elem-get (kernel-stats :t) +kernel_stat_mem_inuse)`, the cells in use, never total less
	available, which moves with the heap blocks. `tests/release/app_leaks.lisp`
	opens every app four times on a hidden desktop and fails three rises
	in a row, each over 4KB. To find one: open the app many times on one
	desktop, a leak climbs where a cache levels off; run it off the GUI
	node, a leak only there is in the shared root; cut it a call at a
	time. `(view-loops view)` finds a view that holds its own frame. GPU
	memory is the host's, `kernel-stats` does not see it: read the code.

*	**The desktop still boots.** After a change to `class/lisp/root.inc`, or
	to the imports of anything the GUI loads, `gui/`, `lib/text/syntax.inc`,
	`lib/image/`, `lib/media/`, start a hidden desktop with `rack -g -u
	Test` and read `/tmp/chrysalisp_rack.log` for `Error`, before asking
	the user to start theirs again. Never a desktop by `run.sh` for this:
	it is real on the user's screen and goes only by the Quit button of its
	logout. A name missing in a `(const)` as a file is read does not stop
	the load, it stops the first use. A change to `lib/media/reel.inc`,
	`flm.inc` or `mp4.inc` needs the user's desktop started again.


