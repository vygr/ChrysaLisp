(import "gui/lisp.inc")
(import "lib/gpu/render_rows.inc")
(import "./scene.inc")

(defun main ()
	(rows-child +scene_width +scene_height (const scene-draw)))
