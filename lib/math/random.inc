;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; numbers at random of a seed: the same numbers of the same seed every time
; and on every node, so a node given a seed makes what another made of it,
; and only the seed need be sent. (random) is the system's, of no seed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")

;the range of (rnd-next), and the least a number from it is taken as for a
;log, so none is of 0
(defq +rnd_range (n2d 8388608) +rnd_least (/ +double_1 (n2d 8388608)))

(defun rnd-next (state)
	; (rnd-next state) -> (number state)
	;a number from 0 to 1 of a state, and the next state
	(setq state (logand (+ (* state 1103515245) 12345) 0x7fffffff))
	(list (/ (n2d (>> state 8)) +rnd_range) state))

(defun rnd-picks (seed n)
	; (rnd-picks seed n) -> (number ...)
	;n numbers from 0 to 1 of a seed, (rnd-next)
	(defq state seed)
	(map! (lambda () (bind '(r s) (rnd-next state)) (setq state s) r) '() 0 n))

(defun rnd-normals (seed n)
	; (rnd-normals seed n) -> doubles
	;n numbers of a seed spread as a bell is, the normal of mean 0 and
	;spread 1, two of each two from 0 to 1 by Box and Muller's way
	(defq state seed out (cap n (doubles)))
	(while (< (length out) n)
		(bind '(u s) (rnd-next state))
		(bind '(v s) (rnd-next s))
		(setq state s)
		(defq r (sqrt (* +double_-2 (log (max u +rnd_least)))) a (* +double_2pi v))
		(push out (* r (cos a)))
		(if (< (length out) n) (push out (* r (sin a)))))
	out)
