;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/gui/desktop.inc - the size of the window a desktop is in
;
; The host's window can be dragged to any size, or be given the whole
; screen. How it was left is kept in usr/<user>/desktop.tre, and it is opened
; so again. A desktop of a user who has never sized it is that of their
; env.inc, :window_width and :window_height. On the whole screen the size it
; had before is kept with it, what it goes back to.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././collections/tree.inc")

(defq +desktop_version 100 +desktop_file "desktop.tre"
	;the least it is opened at, one dragged to nothing could not be found
	+desktop_min_width 320 +desktop_min_height 240)

(defun desktop-size (home width height)
	; (desktop-size home width height) -> (width height full)
	;as it was left, or the size given. It is read before there is a lock
	;service to ask, so with no lock, and a file that does not read is one
	;never written
	(defq kept :nil full :nil)
	(if (pii-fstat (cat home +desktop_file))
		(catch (setq kept (tree-load (file-stream (cat home +desktop_file)))) :t))
	(when (Emap? kept)
		(bind '(w h f) (gather kept :width :height :full))
		(and (num? w) (num? h)
			(setq width (max w +desktop_min_width) height (max h +desktop_min_height) full (if f :t))))
	(list width height full))

(defun desktop-left (size width height full)
	; (desktop-left size width height full) -> (width height full)
	;what a window of that size is, now it is told to be this one
	(if full (list (first size) (second size) :t) (list width height :nil)))

(defun desktop-keep (home size)
	; (desktop-keep home size)
	;what it is opened at from now on
	(bind '(width height full) size)
	(tree-save (file-stream (cat home +desktop_file) +file_open_write)
		(scatter (Emap) :version +desktop_version :width width :height height :full full)))
