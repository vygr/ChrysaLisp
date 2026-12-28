;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The charge packs on a course or a battle ground: one on each square made with one,
; (piece-pack), over the floor of it. One of the crew that is hurt and comes to it
; has a part of what it can take back, and the pack is gone, and there again after a
; while. One that is whole goes by it. This knows of no view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./rows.inc")
(import "./course.inc")

;a pack: where it is, how long it is yet gone, seconds, and the number of its square
(enums +pack 0
	(enum at left piece))

;module
(env-push)

;how long till another is there, seconds. The rest of it is ./rows.inc's, for they
;learn by it
(defq +pack_gone (n2d 20))
;module

(defclass Packs (pieces) :nil
	; (Packs pieces) -> packs
	(def this :all (list))
	(each (# (if (defq at (piece-pack %0)) (push (get :all this) (list at +double_0 (!))))) pieces)

	(defmethod :spots ()
		; (. packs :spots) -> (at ...)
		;where there is one now
		(map (const first) (filter (# (= (elem-get %0 +pack_left) +double_0)) (get :all this))))

	(defmethod :fresh ()
		; (. packs :fresh) -> packs
		;all of them there, as at the start
		(each (# (elem-set %0 +pack_left +double_0)) (get :all this))
		this)

	(defmethod :step (dt runners)
		; (. packs :step dt runners) -> (runner ...)
		;on by dt, and who has had one of them now
		(defq out (list))
		(each (lambda (pack)
				(bind '(at left &ignore) pack)
				(if (> left +double_0) (elem-set pack +pack_left (max +double_0 (- left dt)))
					(when (defq runner (some (# (and (> (. %0 :hurt) (const (n2d +pack_hurt))) (= (get :wreck %0) +double_0)
							(defq off (nums-sub (. %0 :place) at)) (< (+ (* (first off) (first off)) (* (third off) (third off))) (const (n2d (* +pack_near +pack_near)))) %0)) runners))
						(. runner :charge (const (n2d +pack_mends)))
						(elem-set pack +pack_left +pack_gone)
						(push out runner))))
			(get :all this))
		out)
)

;module
(export-symbols '())
(export-classes '(Packs))
(env-pop)
