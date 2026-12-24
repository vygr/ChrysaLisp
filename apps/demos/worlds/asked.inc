;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what Worlds asks of its farm, ./child.lisp, and is answered: a level of a
; stack made, ./make.inc, as that is long work and the app's node has other
; tasks to run; and is there still a way through a level from a state of
; play, and which, ./solve.inc.
;
; A level is asked for by its stack's name and grade, which it is of it, and
; the cell and the world it starts at, those of the hole of the one before
; as the way through that comes to it, so the next can be
; asked for only once that has come. One to be solved goes whole, so a child
; keeps nothing. Both ways all of it is ints, a string of them, (ints-str).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "./make.inc")

(enums +want 0
	(enum level way))
;num is the app's own number for what it asked, given back, so an answer to
;a stack or a try that is over is not taken for one to the next
(structure +ask +job_size
	(uint want num grade index world)
	(int start)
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
	(enum-bind +board board w h start hole walls items flips world)
	(cat (nums w h start hole flips world (length items)) walls (reduce (lambda (out item) (each (# (push out %0)) item) out) items (nums))))

(defun ints-board (ints at)
	; (ints-board ints at) -> board
	;one from there on
	(bind '(w h start hole flips world count) (slice ints at (setq at (+ at 7))))
	(defq walls (slice ints at (setq at (+ at (* w h +ways)))))
	(list w h start hole walls
		(map! (lambda () (defq from (+ at (* (!) +item_size))) (map! (const identity) (list ints) from (+ from +item_size))) '() 0 count) flips world))

(defun ask-level (num name grade index start world)
	; (ask-level num name grade index start world) -> job
	;start -1 for the first of a stack
	(cat (setf-> (str-alloc +ask_name)
			(+ask_want +want_level) (+ask_num num) (+ask_grade grade) (+ask_index index) (+ask_start start) (+ask_world world)) name))

(defun ask-solve (num board play &optional had)
	; (ask-solve num board play [had]) -> job
	;had if what is under the ball has been had, (board-left)
	(cat (setf-> (str-alloc +ask_ints)
			(+ask_want +want_way) (+ask_num num) (+ask_start (if had 1 0))) (ints-str play) (ints-str (board-ints board))))

(defun asked-done (msg)
	; (asked-done msg) -> answer
	;what is asked for made, by a child
	(defq want (getf msg +ask_want))
	(cat (setf-> (str-alloc +answer_ints)
			(+job_reply_key (getf msg +job_key)) (+answer_want want) (+answer_num (getf msg +ask_num)))
		(cond
			((= want +want_level)
				(bind '(board (route states stuck against) switched) (board-level (slice msg +ask_name -1) (getf msg +ask_grade) (getf msg +ask_index) (getf msg +ask_start) (getf msg +ask_world)))
				(cat (ints-str (list (getf msg +ask_index) switched states stuck against (length route))) (ints-str route) (ints-str (board-ints board))))
			(:t (defq ints (str-ints msg +ask_ints) play (slice ints 0 +play_size) board (ints-board ints +play_size)
					had (= (getf msg +ask_start) 1) route (board-left board play had))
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
(export-symbols '(ask-level ask-solve asked-done answer-level answer-way))
(env-pop)
