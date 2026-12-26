;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what Worlds asks of its farm, ./child.lisp, and is answered: a level of a
; stack made, ./make.inc, as that is long work and the app's node has other
; tasks to run; and is there still a way through a level from a state of
; play, and which, ./solve.inc.
;
; A level is asked for by its stack's name and grade and which it is of it,
; as where each starts and ends is known before any is made, (stack-plan),
; so all of a stack are asked for at once. One to be solved goes whole, so a child
; keeps nothing. Both ways all of it is ints, a string of them, (ints-str).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "./make.inc")
(import "./rooms.inc")

(enums +want 0
	(enum level way))
;num is the app's own number for what it asked, given back, so an answer to
;a stack or a try that is over is not taken for one to the next
(structure +ask +job_size
	(uint want num grade index had)
	(offset name)
	(offset ints))
(structure +answer +job_reply_size
	(uint want num)
	(offset ints))

;module
(env-push)

(defun ints-str (ints)
	; (ints-str ints) -> str
	(apply (const cat) (cat (list "") (map (const (# (char %0 +int_size))) ints))))

(defun str-ints (msg at)
	; (str-ints msg at) -> nums
	;those of a message from there to its end
	(defq n (/ (- (length msg) at) +int_size) out (cap n (nums)))
	(each! (lambda () (push out (get-int msg (+ at (* (!) +int_size))))) '() 0 n)
	out)

(defun board-ints (board)
	; (board-ints board) -> nums
	(enum-bind +board board w h start hole walls items flips world exit_in)
	(cat (nums w h start hole flips world exit_in (length items)) walls (reduce (lambda (out item) (each (# (push out %0)) item) out) items (nums))))

(defun board-mark (board)
	; (board-mark board) -> num
	;a number that tells one level from another, for a place kept in one to be
	;gone back to in no other
	(hash (ints-str (board-ints board))))

(defun ints-board (ints at)
	; (ints-board ints at) -> board
	;one from there on
	(bind '(w h start hole flips world exit_in count) (slice ints at (setq at (+ at 8))))
	(defq walls (slice ints at (setq at (+ at (* w h +ways)))))
	(list w h start hole walls
		(map! (lambda () (defq from (+ at (* (!) +item_size))) (map! (const identity) (list ints) from (+ from +item_size))) '() 0 count) flips world exit_in))

(defun ask-level (num name grade index)
	; (ask-level num name grade index) -> job
	(cat (setf-> (str-alloc +ask_name)
			(+ask_want +want_level) (+ask_num num) (+ask_grade grade) (+ask_index index)) name))

(defun ask-solve (num board play &optional had)
	; (ask-solve num board play [had]) -> job
	;had if what is under the ball has been had, (board-left)
	(cat (setf-> (str-alloc +ask_ints)
			(+ask_want +want_way) (+ask_num num) (+ask_had (if had 1 0))) (ints-str play) (ints-str (board-ints board))))

(defun asked-level (name grade index)
	; (asked-level name grade index) -> str
	;a level of a stack made, or a training room, for a grade of +room_grade,
	;what there is of it in an answer: the same each
	;time, so a child may keep it
	(bind '(board (route states stuck against) switched) (if (= grade +room_grade) (room-made index) (board-level name grade index)))
	(cat (ints-str (list index switched states stuck against (length route))) (ints-str route) (ints-str (board-ints board))))

(defun asked-done (msg &optional level_of)
	; (asked-done msg [level_of]) -> answer
	;what is asked for made, by a child, a level by (level_of name grade
	;index), (asked-level) if not said
	(defq want (getf msg +ask_want))
	(cat (setf-> (str-alloc +answer_ints)
			(+job_reply_key (getf msg +job_key)) (+answer_want want) (+answer_num (getf msg +ask_num)))
		(cond
			((= want +want_level)
				((ifn level_of asked-level) (slice msg +ask_name -1) (getf msg +ask_grade) (getf msg +ask_index)))
			(:t (defq ints (str-ints msg +ask_ints) play (slice ints 0 +play_size) board (ints-board ints +play_size)
					had (= (getf msg +ask_had) 1) route (board-left board play had))
				;none that needs no enemy dodged, so is there one that does
				(cat (ints-str (list (if (and (not route) (board-lost? board play had)) 1 0))) (ints-str (ifn route '())))))))

(defun answer-level (msg)
	; (answer-level msg) -> (index made)
	(defq ints (str-ints msg +answer_ints))
	(bind '(index switched states stuck against steps) (slice ints 0 6))
	(list index (list (ints-board ints (+ 6 steps)) (list (slice ints 6 (+ 6 steps)) states stuck against) switched)))

(defun answer-way (msg)
	; (answer-way msg) -> (lost route)
	;the way :nil if there is none
	(defq ints (str-ints msg +answer_ints))
	(list (/= 0 (first ints)) (if (> (length ints) 1) (rest ints))))

;module
(export-symbols '(board-mark ask-level ask-solve asked-level asked-done answer-level answer-way))
(env-pop)
