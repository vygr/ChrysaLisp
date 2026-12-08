;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Touches, what a body is touching, for the sound of a bump: a set of
; things, each by a key of the app's own, a number or a symbol, and when
; each was last touched. A sound is made only as a new thing arrives in
; the set, never as one leaves it, nor as it comes to hold nothing. A thing
; is let go of once it has gone untouched for a while, its hold, so a
; graze is one touch, not many:
;
;	(defq touches (Touches))
;	(. touches :update now keys [ways]) -> (key ...)
;
; now the time, keys those touched now, and the keys come in of them. A
; surface that is one thing all over, as Water's sand and rock, may be
; given the way it faces, ways beside keys, :nil for one with none: it
; comes in again as it faces well round from where it did when it last
; came in, so a slide along it into a wall of it is heard.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")

;module
(env-push)

;how long a thing untouched is held, and how far round a surface must face
;to come in again, the cosine
(defq +touch_hold 300000 +touch_turn (n2d 0.7))

(defun touch-one (key way)
	; (touch-one key way)
	;a thing touched now, of :update, in its frame: come in if new, or a
	;surface facing well round from where it did when it last came in
	(cond
		((defq i (find key held))
			(elem-set whens i now)
			(when (and way (defq was (elem-get faced i)) (< (nums-dot way was) turn))
				(elem-set faced i way)
				(push come key)))
		(:t (push held key) (push whens now) (push faced way) (push come key))))

(defclass Touches (&optional hold turn) :nil
	; (Touches [hold turn]) -> touches
	(def this :hold (if hold hold +touch_hold) :turn (if turn turn +touch_turn)
		:keys (list) :whens (list) :ways (list))

	(defmethod :update (now keys &optional ways)
		; (. touches :update now keys [ways]) -> (key ...)
		;those touched now, the keys of them that came in: a new one, or a
		;surface facing well round from where it did when it last came in;
		;those untouched for the hold let go of first
		(defq held (get :keys this) whens (get :whens this) faced (get :ways this)
			turn (get :turn this) hold (get :hold this) come (list) i (length held))
		(while (>= (-- i) 0)
			(when (> (- now (elem-get whens i)) hold)
				(elem-set held i (last held))
				(elem-set whens i (last whens))
				(elem-set faced i (last faced))
				(pop held) (pop whens) (pop faced)))
		(if ways (each (const touch-one) keys ways) (each (# (touch-one %0 :nil)) keys))
		come)
	)

;module
(export-classes '(Touches))
(env-pop)
