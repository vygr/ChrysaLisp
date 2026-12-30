;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the tests of Voxel's sets of loose things share: a world with nothing
; carved in it, that a set stands in on a floor of one box, and it moved on
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq +sk_dt (recip (n2d 60)) +sk_floor (n2d 400) +sk_deep (n2d 20))

(defun sk-at (x y z)
	; (sk-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun sk-tumble (shapes top)
	; (sk-tumble shapes top) -> tumble
	;nothing but a floor, its top so high
	(defq tumble (Tumble shapes))
	(. tumble :world (vox-world) '(:nil :nil :nil) :t)
	(. tumble :wall (sk-at 512 (- top 20) 512) (doubles +sk_floor +sk_deep +sk_floor))
	tumble)

(defun sk-on (set tumble frames &optional each_one)
	; (sk-on set tumble num [(lambda ())])
	;on by so many frames, and what is to be looked at after each
	(times frames
		(. set :step +sk_dt)
		(. tumble :step +sk_dt)
		(if each_one (each_one))))

(defun sk-out (set)
	; (sk-out set) -> num
	;how many of a set of things that stand are out of their places
	(enum-bind +stood set things homes)
	(length (filter (const identity) (map (# (> (vec-dist (elem-get %0 +tumbled_at) (first %1)) +set_moved)) things homes))))

(defun sk-back? (set tumble which frames)
	; (sk-back? set tumble which frames) -> (:t | :nil :t | :nil)
	;does one of its sets go down, and is all of it up again and in place, in so many frames
	(defq one (elem-get (get :sets set) which) fell :nil up :nil)
	(while (and (> (-- frames) 0) (not up))
		(sk-on set tumble 1)
		(if (= (elem-get one +stood_at) +set_down_at) (setq fell :t))
		(and fell (= (elem-get one +stood_at) +set_up) (setq up :t)))
	(list fell (and up (= (sk-out one) 0))))
