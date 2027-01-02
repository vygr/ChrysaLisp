;the first lines of a text, as they are written, in cells as a terminal has
;them, cut to the width: any file with no 0 bytes in its start, so asked
;only after all those for a kind
(file-previewer
	(const name-size)
	(lambda (file most_w most_h)
		(when (defq lines (file-lines file 24))
			(def (defq vdu (Vdu)) :font (create-font "fonts/Hack-Regular.ctf" 10) :paper 0)
			;a letter's room on the left, and a tab as the editor has it, to the
			;next of each 4
			(defq width (/ most_w (first (. vdu :char_size)))
				lines (map (lambda (line)
					(slice (defq line (utf8-cells (cat " " (expand line 4 0)))) 0 (min (length line) width))) lines))
			(def vdu :vdu_width width :vdu_height (length lines))
			(defq page (preview-page vdu most_w))
			;it has a size before it is given what it shows, and no cursor
			(bind '(w h) (. vdu :pref_size))
			(.-> vdu (:change 0 0 w h) (:load lines 0 0 -1 -1))
			page))
	:t)
