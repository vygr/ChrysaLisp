;the SVG loader, lib/image/svg.inc: a picture read and drawn, each the
;whole of it, from its text held in memory. The tiger and Marilyn have no
;clip-path, the two cars clip-path groups and blur filters
(import "gui/lisp.inc")

(each (lambda (name)
		(defq text (load (cat "media/images/" name ".svg")))
		(bench (cat name ".svg, the picture") 1
			(SVG-load (string-stream text))))
	'("tiger" "monroe" "gallardo" "tommek"))
