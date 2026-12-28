;the child of tests/lib/gpu/render_rows.lisp
(import "./rows_scene.inc")

(defun main ()
	(rows-child +rw_width +rw_height (const rw-draw)))
