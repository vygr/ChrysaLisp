;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The maps and the words, read out of the text of Anthony Green's
; game.lisp. It is Common Lisp, and is only ever read, as text: none of it
; is evaluated, nor given to our own reader. A sector is a form that
; starts on a line of its own, and is taken apart into lists, strings and
; numbers; all else of the file is passed over.
;
;	(sector-from-map "LABEL" "OBJECTIVE" "APPROACH" "PROMPT"
;		'("#####" ...)		the map, a row a string, a tile a letter
;		'(...) '(...)		its routes, which are not read
;		:theme n :ceilings '((column row columns rows height) ...)
;		:log '("..." ...))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/class/struct.inc")

;a sector as it is read: its name, what is to be done in it, before its
;gate is open and after, what its control says, its map, its theme, the
;ceilings that are not the usual, and the lines of its log
(enums +sector 0
	(enum label objective approach prompt rows theme ceilings log))

;module
(env-push)

(defq +source_opens "(sector-from-map" +source_theme 1
	+source_space (char-class " \t\r\n") +source_word (char-class " \t\r\n()'\q;")
	+source_line (char-class "\n") +source_text (char-class "\q\\") +source_digit (char-class "0-9"))

(defun source-str (text at)
	; (source-str text at) -> (str end)
	;a string from after its first quote, a \ before a letter that is itself
	(defq parts (list) done :nil end (length text))
	(while (and (not done) (< at end))
		(defq to (bskipn +source_text text at))
		(push parts (slice text at to))
		(cond
			((>= to end) (setq at end))
			((eql (elem-get text to) "\q") (setq done :t at (inc to)))
			(:t (push parts (slice text (inc to) (min end (+ to 2)))) (setq at (min end (+ to 2))))))
	(list (apply (const cat) (push parts "")) at))

(defun source-word (word)
	; (source-word word) -> str | double
	;a number as a double, any other word its text
	(defq digits (if (starts-with "-" word) (rest word) word))
	(if (and (nempty? digits) (bfind (first digits) +source_digit)) (str-to-double word) word))

(defun source-form (text at)
	; (source-form text at) -> :nil | list
	;the form whose ( is at at: lists, strings, and words as strings or
	;numbers, its quotes and remarks left out. :nil if it never ends
	(defq stack (list) out :nil end (length text))
	(while (and (not out) (< (setq at (bskip +source_space text at)) end))
		(defq c (elem-get text at))
		(cond
			((eql c "(") (push stack (list)) (++ at))
			((eql c ")")
				(defq form (pop stack))
				(++ at)
				(if (empty? stack) (setq out form) (push (last stack) form)))
			((eql c "'") (++ at))
			((eql c ";") (setq at (bskipn +source_line text at)))
			((eql c "\q")
				(bind '(val to) (source-str text (inc at)))
				(push (last stack) val)
				(setq at to))
			(:t (defq to (max (inc at) (bskipn +source_word text at)))
				(push (last stack) (source-word (slice text at to)))
				(setq at to))))
	out)

(defun source-key (form key default)
	; (source-key form key default) -> val
	;what comes after a key of a form, or the default
	(if (defq at (find key form)) (elem-get form (inc at)) default))

(defun source-sector (form)
	; (source-sector form) -> :nil | sector
	;a sector of its form, if it is one: its words, and a map whose rows are
	;all as long
	(and form (> (length form) 5) (some! (const str??) (list form) :t 1 5)
			(list?? (defq rows (elem-get form 5))) (nempty? rows) (every (const str??) rows)
			(every (# (= (length %0) (length (first rows)))) rows)
		(cat (slice form 1 6) (list (n2i (source-key form ":theme" (const (n2d +source_theme))))
			(source-key form ":ceilings" '()) (source-key form ":log" '())))))

(defun source-sectors (text)
	; (source-sectors text) -> (sector ...)
	;every sector of the file that is drawn as a map, in its order
	(defq out (list) at 0)
	(lines! (lambda (line)
			(defq from (bskip +source_space line 0))
			(and (starts-with +source_opens (slice line from -1))
				(defq sector (source-sector (source-form text (+ at from))))
				(push out sector))
			(setq at (+ at (length line) 1))
			:nil)
		(string-stream text))
	out)

(defun source-find (sectors label)
	; (source-find sectors label) -> :nil | sector
	(some (# (if (eql (elem-get %0 +sector_label) label) %0)) sectors))

;module
(export-symbols '(source-sectors source-find source-form))
(env-pop)
