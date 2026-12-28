(import "gui/lisp.inc")
(import "lib/gpu/render_rows.inc")
(import "./scene.inc")

(defun main ()
	(rows-child +width +height (const scene-draw)))
