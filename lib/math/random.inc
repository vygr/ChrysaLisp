;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; numbers at random of a seed: the same numbers of the same seed every time
; and on every node, so a node given a seed makes what another made of it,
; and only the seed need be sent. (random) is the system's, of no seed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././crypto/sums.inc")

;the range of (rnd-next), and the least a number from it is taken as for a
;log, so none is of 0
(defq +rnd_range (n2d 8388608) +rnd_least (/ +double_1 (n2d 8388608)))

;the steps of (rnd-unit), and the range of a hash, (rnd-hash-unit)
(defq +rnd_unit_steps 1000000 +rnd_unit_range (n2d 1000000) +rnd_hash_range (n2d 16777216))

(defun rnd-unit ()
	; (rnd-unit) -> double
	;a number from 0 to 1 of (random), the system's, of no seed
	(/ (n2d (random +rnd_unit_steps)) +rnd_unit_range))

(defun rnd-between (lo hi)
	; (rnd-between lo hi) -> double
	;a number from lo to hi, (rnd-unit)
	(+ lo (* (- hi lo) (rnd-unit))))

(defun rnd-way ()
	; (rnd-way) -> doubles
	;a way at random, of length 1, as likely any way
	(defq y (- (* +double_2 (rnd-unit)) +double_1) c (sqrt (- +double_1 (* y y))) a (* +double_2pi (rnd-unit)))
	(doubles (* c (cos a)) y (* c (sin a))))

(defun rnd-hash-next (h)
	; (rnd-hash-next h) -> num
	;the next hash of a hash, 0 to 0x7fffffff: what a place of a world
	;that is made as it is wanted is made of, the same every time and on
	;every node
	(logand (+ (* (logand h 0x7fffffff) 1103515245) 12345) 0x7fffffff))

(defun rnd-hash (a b c)
	; (rnd-hash a b c) -> num
	;a hash of three whole numbers, a cell of a grid, 0 to 0x7fffffff
	(rnd-hash-next (logxor (* a 73856093) (* b 19349663) (* c 83492791))))

(defun rnd-hash-unit (h)
	; (rnd-hash-unit h) -> double
	;a hash as a number from 0 to 1
	(/ (n2d (>> h 7)) +rnd_hash_range))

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

(defun rnd-name-key (name)
	; (rnd-name-key name) -> str
	;a name as its seed is made of: in lower case, one space between words,
	;so a name typed with other spaces or capitals is the same
	(join (split (to-lower name) " ") " "))

(defun rnd-name-seed (name)
	; (rnd-name-seed name) -> num
	;the seed of a name, the CRC-32 of its key: a world made of a name, a
	;Drive circuit or a Trench, is the same for anyone given the name
	(crc32 (rnd-name-key name)))
