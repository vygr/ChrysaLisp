;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the tests of Voxel's sets of loose things share: a world that is a floor
; of one leaf, that a set stands on, and it moved on
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq +sk_dt (recip (n2d 60)) +sk_floor (n2d 400) +sk_deep (n2d 20))

(defun sk-at (x y z)
	; (sk-at num num num) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun sk-tumble (shapes &optional top)
	; (sk-tumble shapes [top]) -> tumble
	;nothing but a floor, its top so high, or at 0
	(defq tumble (Tumble shapes) scenery (. tumble :scenery) top (ifn top 0))
	(. scenery :put (. scenery :shape (nest-shape (nest-part +nest_kind_box 1 (list +sk_floor +sk_deep +sk_floor)))) (sk-at 0 (- top 20) 0))
	(. tumble :world scenery :t))

(defun sk-on (set tumble frames &optional each_one)
	; (sk-on set tumble num [(lambda ())])
	;on by so many frames, and what is to be looked at after each
	(times frames
		(. set :step +sk_dt)
		(. tumble :step +sk_dt)
		(if each_one (each_one))))

(defun sk-apart? (tumble)
	; (sk-apart? tumble) -> :t | :nil
	;is nothing loose in anything else that is: it would burst out as it is knocked
	(every (lambda (thing) (or (not (first thing))
			(notany (lambda ((other deep &ignore)) (and (/= other (first thing)) (> deep +double_1/20))) (. tumble :meets thing +double_0))))
		(get :things tumble)))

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
