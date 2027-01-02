;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A command line run for what it prints, by a task that is to be told to stop
; while it goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/pipe.inc")

;module
(env-push)

;how often (line_wait) is asked while a command says nothing
(defq +line_tick (/ +second 10))

(defun line-run (line input line_wait patience &optional most_out)
	; (line-run line str lambda usec [num]) -> (str [why])
	;what a command line prints, given input to read and then its end: to its
	;end, and why not if it is left off: (line_wait) gave :stop, or it took too
	;long, or it has said more than most_out. :t of a pipe's (:read) is the tick
	;come, and is asked for first, as a symbol is a str
	;input of over some 30 KB is for a command that reads it all before it prints: nothing is read here till all is
	;written, and each stream waits for its reader every 32 blocks
	(defq tick (mail-mbox) pipe (Pipe line (list tick)) out (list) size 0 till (+ (pii-time) patience) why :nil)
	(cond
		((not pipe) (list "" "it could not be started"))
		(:t (if (nempty? input) (. pipe :write input))
			(. pipe :eof)
			(mail-timeout tick +line_tick 0)
			(while (and (not why) (defq said (. pipe :read)))
				(cond
					((eql said :t)
						(mail-read tick)
						(mail-timeout tick +line_tick 0)
						(cond
							((eql (line_wait) :stop) (setq why "stopped"))
							((> (pii-time) till) (setq why "it took too long, it was stopped"))))
					(:t (push out said)
						(and most_out (> (++ size (length said)) most_out) (setq why "there is more, it was stopped")))))
			(mail-timeout tick 0 0)
			(if why (. pipe :abort) (. pipe :close))
			(setq out (apply (const cat) (cat (list "") out)))
			(if why (list out why) (list out)))))

;module
(export-symbols '(line-run))
(env-pop)
