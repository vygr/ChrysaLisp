;;;;;;;;;;;;;;;
; search object
;;;;;;;;;;;;;;;

(defclass Search () :nil
	; (Search) -> search
	(defabstractmethod :compile (pattern))
	; (. search :compile pattern) -> :nil | meta
	(defabstractmethod :search (text meta))
	; (. search :search text meta) -> matches
	(defabstractmethod :match? (text meta))
	; (. search :match? text meta) -> :t | :nil

	(defmethod :search_lines (lines meta)
		; (. search :search_lines lines meta) -> (matches ...)
		;the matches of each line, a :search each
		(map (# (. this :search %0 meta)) lines))
)
