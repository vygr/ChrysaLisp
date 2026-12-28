(report-header "Apps on a desktop: each opens its window and draws its words, and opened and closed, leaves its node as it was")

;A release test, tests -a. A desktop of its own is started, hidden and
;silent, and each app is opened on its node and closed as a user would,
;four times. The first time its window is looked at, as widgets gives it,
;not a picture: a window is to come, its words to be drawn, and no view of
;it to have a plain property found as nothing. What only a desktop shows:
;the chess game's default config broke its board and it had no window,
;every Text failed to draw, the words of a text field in a page of Docs
;had no ink, and no test of the suite could see any of those.
;
;What the node holds is read after each open, with what a task's end lets
;go of let go of first, (kernel-stats :t). The first time may leave what
;is kept once. After it, one that leaves more each of the three times, by
;more than a little, leaks each time it is used: a view that holds its own
;frame, a buffer never given back. On a slow machine what an app let go of
;is still being let go of as the node is read, and it reads more one time
;and less the next: that is not a leak, and it goes down as often as up.
;What tests -e finds of a module this finds of an app on a desktop

(import "usr/env.inc")
(import "lib/files/files.inc")
(import "service/gui/lisp.inc")

;not those that are the desktop's own, nor those that end it or log in.
;Not Raymarch: it makes its whole film, seconds of the GPU or every node,
;and its window draws only that. Not Benchmark: its work is a build of the
;whole system, as make test, which writes every native of the tree the
;tests are running in. Not Telemetry: it gives each driver of the roster
;the colour it races in as it opens, and writes apps/demos/drive/drivers.tre,
;a file of the tree, when one differs. Not Loom: on a machine that has no
;WAD kept it fetches Freedoom as it opens, 24MB from the net, into the
;tree's downloads/
(defq al_skip (cat (list "system/login" "system/logout" "system/launcher" "system/wallpaper" "demos/raymarch"
			"tools/benchmark" "science/telemetry" "games/loom")
		(get :launcher_auto_apps *env*))
	al_apps (sort (filter (lambda (app) (not (find app al_skip)))
			(map (# (slice %0 5 -10)) (filter (# (= (length (split %0 "/")) 4)) (files-all "apps" '("app.lisp"))))))
	al_before (lisp-nodes :t) al_pid (first (node-spawn 1 :gui_hidden "service/gui/app.lisp"))
	al_t0 (pii-time) al_began (pii-time) al_gui :nil al_node :nil al_probe :nil
	al_undrawn (list) al_nothing (list) al_keys (list :type :text :text_cache :paper :ink :font))

(defun al-screen (&optional depth keys)
	; (al-screen [depth keys]) -> :nil | tree
	;the screen and its windows, a level down if not said
	(and (str?? (defq text (gui-tree-rpc "" :nil :nil (ifn depth 1) (ifn keys (list :type)))))
		(starts-with "(" text)
		(tree-load (string-stream text))))

(defun al-nodes (tree)
	; (al-nodes tree) -> (node ...)
	;each view of a tree as widgets gives it, no function here calls itself
	(defq out (list) todo (list tree))
	(while (defq node (pop todo))
		(push out node)
		(each (# (push todo %0)) (ifn (. node :find :children) (list))))
	out)

(defun al-title (nodes)
	; (al-title nodes) -> str
	(ifn (some (# (if (eql (str (. %0 :find :type)) ":Title") (. %0 :find :text))) nodes) "?"))

(defun al-look ()
	;the window in front, the app's, as widgets gives it: its words drawn,
	;and no plain property found as nothing. A Text has a :text_cache once
	;drawn, its words are its label's, found up the tree
	(defq front (some (# (if (nql (al-title (al-nodes %0)) "?") %0))
			(ifn (. (ifn (al-screen 6 (list :type :text)) (Emap)) :find :children) (list)))
		title (if front (al-title (al-nodes front)) "?"))
	(when (and (nql title "?") (str?? (defq text (gui-tree-rpc title :nil :nil 100 al_keys)))
			(starts-with "(" text))
		(defq nodes (al-nodes (tree-load (string-stream text)))
			texts (filter (# (eql (str (. %0 :find :type)) ":Text")) nodes))
		(and (nempty? texts) (notany (# (. %0 :find :text_cache)) texts)
			(push al_undrawn title))
		(if (some (lambda (node) (some (# (and (. node :find %0) (eql (. node :find %0) :nil)))
						'(:paper :ink :font))) nodes)
			(push al_nothing title))))

(defun al-probe-start ()
	; (al-probe-start) -> :nil | mbox
	;a task on the desktop's node that stays, and answers what it is asked.
	;A task started to ask each time is a task more on the node while it is
	;read, one that has not yet ended a task more still, 6KB a task, more
	;one time and less the next. u what the node holds, once what a task's
	;end lets go of is, the cells in use: the total less what is free has
	;in it the ends of blocks, and moves by them as a heap takes a block or
	;gives one back; t how many tasks it has; a mailbox, is it there
	(defq reply (mail-mbox))
	(open-task (str `(progn
				(defq in (mail-mbox))
				(mail-send (hex-decode ,(hex-encode reply)) in)
				(while :t
					(defq msg (mail-read in) to (slice msg 0 +net_id_size) ask (slice msg +net_id_size -1))
					(mail-send to (str (cond
								((eql ask "u") (elem-get (kernel-stats :t) +kernel_stat_mem_inuse))
								((eql ask "t") (elem-get (kernel-stats) +kernel_stat_task_count))
								((mail-validate (hex-decode ask)) "t")
								("nil")))))))
		al_node +kn_call_pin 0 (mail-mbox))
	(mail-read reply))

(defun al-ask (ask)
	; (al-ask ask) -> :nil | str
	;what the probe on the desktop's node says to ask
	(defq reply (mail-mbox))
	(mail-send al_probe (cat reply ask))
	(mail-read reply))

(defun al-used ()
	; (al-used) -> num
	;what the desktop's node holds, once what a task's end lets go of is
	(if (defq text (al-ask "u")) (str-to-num text) 0))

(defun al-settled ()
	; (al-settled) -> num
	;what the node holds once it has stopped letting go of things: what an
	;app shared with tasks on other nodes, the moon's map of Flight, is let go
	;of as they end, later when the machine is busy
	(defq was (al-used) now (progn (task-sleep 300000) (al-used)))
	(while (< (- now was) -4096)
		(setq was now now (progn (task-sleep 300000) (al-used))))
	now)

(defun al-tasks ()
	; (al-tasks) -> num
	;how many tasks the desktop's node has, the one that asks among them
	(if (defq text (al-ask "t")) (str-to-num text) 0))

(defun al-alive (mbox)
	; (al-alive mbox) -> :t | :nil
	(eql (al-ask (hex-encode mbox)) "t"))

(defun al-windows ()
	; (al-windows) -> num
	(length (ifn (gui-owners-rpc) (list))))

(defun al-run (app desk &optional look)
	; (al-run app desk [look])
	;the app opened on the desktop's node, its window waited for, looked at
	;if asked, (al-look), closed as a user would, and waited for till its
	;task and its window have gone, and the tasks it started there: a child
	;that finishes what it was doing first, a build or a farm's part, still
	;holds what it uses
	(test-note (cat app " opened, " (str (/ (- (pii-time) al_began) +second)) "s in"))
	(defq tasks (al-tasks)
		mbox (open-remote (cat "apps/" app "/app.lisp") al_node +kn_call_pin))
	(while (<= (al-windows) desk) (task-sleep 50000))
	(test-note (cat app " up, closing, " (str (/ (- (pii-time) al_began) +second)) "s in"))
	(task-sleep 300000)
	(if look (al-look))
	(mail-send mbox (setf-> (str-alloc +ev_msg_action_size)
			(+ev_msg_type +ev_type_action)
			(+ev_msg_target_id +event_close)
			(+ev_msg_action_source_id 0)))
	;a close that does not end says which of those it waits for, its task,
	;a window, or a task more on the node, and how many
	(defq closing (pii-time) said :nil)
	(while (or (al-alive mbox) (> (al-windows) desk) (> (al-tasks) tasks))
		(when (and (not said) (> (- (pii-time) closing) (const (* 20 +second))))
			(setq said :t)
			(test-note (cat app " closing, waits for" (if (al-alive mbox) " its task" "")
				" windows " (str (al-windows)) "/" (str desk) " tasks " (str (al-tasks)) "/" (str tasks))))
		(task-sleep 100000))
	;the views of the frame being drawn as it went are let go of with that
	;frame, at the next
	(task-sleep 250000))

;its own desktop, of a node that was not there before it was started, not
;one of someone at the machine. A host with no display never has one:
;that ten seconds is how it is told
(while (and (empty? (setq al_gui (filter (# (not (find (slice (hex-decode (second (split %0 ","))) +long_size -1) al_before))) (mail-enquire "@Gui,")))) (< (- (pii-time) al_t0) (* 10 +second)))
	(task-sleep 50000))
(cond
	((starts-with "obj/vp64" (load-path))
		;what an app holds is the same however its VP is run, and the
		;emulator takes minutes to open each app five times
		(test-skip "apps on a desktop" "the emulator, leaks are measured by the native hosts"))
	((empty? al_gui)
		;a host with no display, an emulator say, can not make a desktop
		(test-skip "apps on a desktop" "no desktop could be started on this host"))
	((nand (setq al_node (slice (hex-decode (second (split (first al_gui) ","))) +long_size -1))
			(setq al_probe (al-probe-start)))
		(test-skip "apps on a desktop" "no probe could be started on the desktop's node"))
	(:t
		;the desktop's own windows first: the launcher's, and one of each app
		;the desktop opens by itself, which come a second or so later. The
		;desktop is this session's user's, whose apps they are
		(defq desk (inc (length (get :launcher_auto_apps *env*))))
		(while (< (al-windows) desk) (task-sleep 50000))
		(setq desk (al-windows))
		(defq al_grew (list))
		(each (lambda (app)
				(al-run app desk :t)
				(defq was (al-settled) grew (list))
				(times 3
					(al-run app desk)
					(push grew (- (defq now (al-settled)) was))
					(setq was now))
				(if (every (# (> %0 4096)) grew) (push al_grew (cat app " " (str grew)))))
			al_apps)
		(assert-true "there were apps to try" (> (length al_apps) 40))
		(assert-list-eq "every window draws its words" '() al_undrawn)
		(assert-list-eq "no view of a window has :paper :ink or :font as nothing" '() al_nothing)
		(assert-list-eq "no app leaves its node holding more each time it is opened and closed" '() al_grew)))

;the desktop goes, and the network is as it was
(when al_pid
	(when (defq al_new (some (# (unless (find %0 al_before) %0)) (lisp-nodes :t)))
		(open-task "(pii-exit)" al_new +kn_call_pin 0 (mail-mbox)))
	(setq al_t0 (pii-time))
	(while (and (pii-alive al_pid) (< (- (pii-time) al_t0) (* 5 +second)))
		(task-sleep 10000))
	(if (pii-alive al_pid) (pii-kill al_pid))
	;till no node it added is listed. Not till the count is as it was: the
	;node that kills one lets it go at once, every other at its purge,
	;some 4 seconds on, so a module before this one on another node can
	;leave its own in what this one saw at its start, and the count is
	;then never as it was again
	(while (some (# (not (find %0 al_before))) (lisp-nodes :t))
		(task-sleep 10000)))
