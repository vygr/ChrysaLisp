;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a desktop's apps share, one copy of each for the node
;
; The GUI service imports the GUI into the environment every task of the
; node stands on, *root_env*, and with it the libraries four or more of the
; 3D apps import. An app's own (import) of one finds it there, and is over
; at once: it costs an app neither the time to read it nor the memory to
; hold it. A file is named here if no other named here imports it, and all
; it imports comes with it.
;
; What may be here:
;
;	it keeps nothing of one task's, a variable that one app sets is set
;	for all
;
;	no app has a function or a constant of the same name as one it leaves
;	in the environment, tests/system/gui_shared.lisp
;
; A change to one of these is seen by a desktop when it is started again.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how many buckets the names of all of them are kept in
(defq +gui_shared_buckets 2039
	+gui_shared ''("sys/lisp.inc" "class/lisp.inc" "gui/lisp.inc"
		"apps/media/jukebox/music.inc" "lib/debug/frame_log.inc"
		"lib/gpu/app_view.inc" "lib/gpu/bolts.inc" "lib/gpu/charge.inc"
		"lib/gpu/day.inc" "lib/gpu/detail.inc" "lib/gpu/lights.inc"
		"lib/gpu/shadows.inc" "lib/gpu/sparks.inc" "lib/gui/escape.inc"
		"lib/math/scene.inc" "lib/math/view.inc" "lib/mesh/field.inc"
		"lib/nav/nav.inc" "lib/physics/world.inc" "service/audio/app.inc"))
