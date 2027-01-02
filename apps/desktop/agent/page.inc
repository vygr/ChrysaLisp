;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What was said in a session, laid in the cells of a Vdu: a part for each thing
; said or done, (kind text), and the rows of each, folded at the words.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/text/syntax.inc")
(import "lib/text/utf8.inc")
(import "lib/net/json.inc")

;module
(env-push)

(defun ink-of (argb) (<< (pixmap-from-argb32 argb 15) 32))

(defq +ink_user (ink-of 0xff60d0ff) +ink_text (ink-of 0xffd8d8d8) +ink_strong (ink-of 0xffffffff) +ink_head (ink-of 0xffffd060)
	+ink_code (ink-of 0xff90e090) +ink_command (ink-of 0xff80a0e0) +ink_output (ink-of 0xff808890) +ink_why (ink-of 0xffff9060)
	;how much of what a command printed is shown
	+output_rows 6)

(defun cells-add (cells text ink)
	; (cells-add cells text ink) -> cells
	(each (# (push cells (+ (if (num? %0) %0 (code %0)) ink))) (utf8-cells text))
	cells)

(defun cells-row (cells from to margin)
	(apply (const nums) (cat (map (const code) (pad "" margin " ")) (slice cells from to))))

(defun cells-rows (cells width &optional inset)
	; (cells-rows cells width [inset]) -> (nums ...)
	;a line as rows of no more than so many, cut at a space if there is one, those after the first so far in
	(setd inset 0)
	(defq rows (list) from 0 end (length cells) margin 0)
	(until (<= (- end from) (- width margin))
		(defq to (+ from (- width margin)) at to)
		(until (or (<= at from) (= (logand (elem-get cells at) 0x7fffffff) 0x20)) (-- at))
		(if (<= at from) (setq at to))
		(push rows (cells-row cells from at margin))
		(setq from (if (= (logand (elem-get cells at) 0x7fffffff) 0x20) (inc at) at) margin (min inset (/ width 2))))
	(push rows (cells-row cells from end margin)))

(defun inline-cells (line ink)
	; (inline-cells line ink) -> cells
	;a line of words, what is in ` ` and in ** ** in inks of their own and the marks left out
	(defq cells (list))
	(each (lambda (part)
			(if (= (logand (!) 1) 1) (cells-add cells part +ink_code)
				(defq from 0 strong :nil)
				(each (lambda (((x x1)))
						(cells-add cells (slice part from x) (if strong +ink_strong ink))
						(setq from x1 strong (not strong)))
					(substr part "**"))
				(cells-add cells (slice part from -1) (if strong +ink_strong ink))))
		(split (cat line " ") "`"))
	(pop cells)
	cells)

(defun text-rows (text width)
	; (text-rows str width) -> (nums ...)
	;what it says, as it writes it: words, headings, lists, and code between lines of ```
	;a space after it, so that its last line is there if it is empty, and then is not
	(defq rows (list) syntax (Syntax) fenced :nil lines (split (cat text " ") "\n"))
	(push lines (most (pop lines)))
	(each (lambda (line)
			(defq line (expand line 4 0) bare (trim-start line))
			(cond
				((starts-with "```" bare)
					(setq fenced (not fenced))
					(. syntax :set_state :text))
				(fenced (setq rows (cat rows (cells-rows (map (const identity) (. syntax :colorise line :t)) width))))
				((and (starts-with "#" bare) (defq at (find " " bare)))
					(setq rows (cat rows (cells-rows (inline-cells (slice bare (inc at) -1) +ink_head) width))))
				((or (starts-with "* " bare) (starts-with "- " bare))
					(defq in (- (length line) (length bare)))
					(setq rows (cat rows (cells-rows (inline-cells (cat (pad "" in " ") "\xe2\x80\xa2 " (slice bare 2 -1)) +ink_text) width (+ in 2)))))
				((setq rows (cat rows (cells-rows (inline-cells line +ink_text) width))))))
		lines)
	rows)

(defun part-rows (kind text width)
	; (part-rows kind text width) -> (nums ...)
	;the rows of a part, and an empty one after it
	(defq none (nums))
	(case kind
		(:user (push (cells-rows (cells-add (list) text +ink_user) width) none))
		(:command (cells-rows (cells-add (list) (cat "> " text) +ink_command) width 2))
		(:output
			(defq lines (split text "\n") shown (slice lines 0 (min +output_rows (length lines)))
				rows (map (# (first (cells-rows (cells-add (list) (cat "  " (expand %0 4 0)) +ink_output) width))) shown))
			(if (> (length lines) +output_rows)
				(push rows (apply (const nums) (cells-add (list) (cat "  and " (str (- (length lines) +output_rows)) " lines more") +ink_output))))
			(push rows none))
		(:why (push (cells-rows (cells-add (list) text +ink_why) width) none))
		(:t (push (text-rows text width) none))))

(defun talk-parts (talk)
	; (talk-parts (message ...)) -> ((kind text) ...)
	;what there is to show of a talk
	(defq parts (list))
	(each (lambda (message)
			(defq text (ifn (pfind message :content) ""))
			(case (pfind message :role)
				("user" (push parts (list :user text)))
				("tool" (push parts (list :output text)))
				(:t (if (nempty? text) (push parts (list :text text)))
					(each (lambda (call)
							(defq line :nil)
							(catch (setq line (pfind (json-to-tre (pfind (pfind call :function) :arguments)) :command)) :t)
							(push parts (list :command (if (str? line) line "?"))))
						(ifn (pfind message :tool_calls) '())))))
		talk)
	parts)

;module
(export-symbols '(part-rows talk-parts))
(env-pop)
