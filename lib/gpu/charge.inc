;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the charge of a gun, what limits how fast it fires, and the gauges of
; a pair of them
;
; A gun's charge is 0 to 1: a shot takes so much of it, and it comes back
; only once the gun has been still a while, so held down it is soon
; spent, and shots aimed pay. A gun of bolts spends it in a few seconds
; and has it back in a few, one of missiles has a few and they are long
; in coming back.
;
;	(defq bolts (Charge (n2d 0.06) (n2d 0.14) (n2d 0.25) (n2d 0.35)))
;	(when (. bolts :ready? seconds) (. bolts :spend seconds) ...)
;	(. bolts :step seconds dt)
;
; (charge-bars) draws two, along the top of the view, one in from the
; left and one from the right, red to a quarter, amber to a half, green
; over, dark where it is spent. They are boxes, lib/gpu/bolts.inc's
; (bolt-verts), just in front of the eye, nearer than all else there is:
;
;	(. render :mesh +mesh_bar (bolt-verts) (first +bar_files))
;	(charge-bars (list (get :level bolts) (get :level missiles)) +mesh_bar
;		+bar_files lens eye right up forward pixel spread_x spread_y at)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/matrix.inc")

;module
(env-push)

(defq +bar_files ''("lib/gpu/shaders/part_vertex.shader" "lib/gpu/shaders/flat_lit.shader")
	+bar_reversed_files ''("lib/gpu/shaders/part_reversed_vertex.shader" "lib/gpu/shaders/flat_lit.shader")
	;how long a bar is of the view's width, so thick and so far in from its
	;edges, pixels, and its colours
	+bar_long (n2d 0.3) +bar_thick (n2d 7) +bar_in (n2d 18)
	+bar_red (doubles +double_1 (n2d 0.1) (n2d 0.05)) +bar_amber (doubles +double_1 (n2d 0.6) (n2d 0.05))
	+bar_green (doubles (n2d 0.15) +double_1 (n2d 0.25)) +bar_spent (doubles (n2d 0.07) (n2d 0.07) (n2d 0.09))
	;a gun not fired yet last was so long ago
	+charge_never (n2d -1000))

(defclass Charge (cost every pause back) :nil
	; (Charge cost every pause back) -> charge
	;a gun's, full: what a shot takes of it, how long at least from one to
	;the next, how long after the last it begins to come back and how fast
	;then, a second
	(def this :level +double_1 :fired +charge_never :cost cost :every every :pause pause :back back)

	(defmethod :ready? (seconds &optional shots)
		; (. charge :ready? seconds [shots]) -> :t | :nil
		;may it fire now, with enough for so many shots, 1 if not said
		(and (> (- seconds (get :fired this)) (get :every this))
			(>= (get :level this) (if shots (* shots (get :cost this)) (get :cost this)))))

	(defmethod :spend (seconds)
		; (. charge :spend seconds) -> charge
		;a shot of it fired
		(def this :fired seconds :level (max +double_0 (- (get :level this) (get :cost this))))
		this)

	(defmethod :step (seconds dt)
		; (. charge :step seconds dt) -> charge
		;it comes back by dt, if it has been still long enough
		(if (> (- seconds (get :fired this)) (get :pause this))
			(def this :level (min +double_1 (+ (get :level this) (* (get :back this) dt)))))
		this)
	)

(defun charge-bars (levels mesh files lens eye right up forward pixel spread_x spread_y at)
	; (charge-bars levels mesh files lens eye right up forward pixel spread_x spread_y at) -> draws
	;two charges, 0 to 1, as bars along the top of the view, the first
	;growing in from the left, the second from the right; pixel how big one
	;is at 1 from the eye, spread_x and spread_y half the view's width and
	;height there, and at how far in front of it they are, no nearer than
	;the view begins
	(defq wx (* at spread_x) wy (* at spread_y) px (* at pixel) h (* px +bar_thick +double_1/2)
		long (* +double_2 wx +bar_long) top (- wy (* px (+ +bar_in +bar_thick)))
		ahead (nums-add eye (nums-scale forward at)) out (list))
	(each (lambda (level s)
			;the edge the bar grows in from, and the way in
			(defq edge (* s (- wx (* px +bar_in))))
			(each (lambda ((from to colour))
					(defq a (* long from) b (* long (min to level)))
					(if (eql colour +bar_spent) (setq a (* long level) b long))
					(when (> b a)
						(defq along (nums-scale right (- b a)) mid (nums-add ahead (nums-add (nums-scale up top)
							(nums-scale right (- edge (* s (+ a (* (- b a) +double_1/2))))))))
						(push out (list mesh (list (list 'model (mat4x4-axes (nums-scale up h) (nums-scale forward (neg h)) along
									(nums-add mid (nums-scale along +double_1/2))))
								(list 'lens lens))
							(list (list 'colour colour)) '() files))))
				(list (list +double_0 +double_1/4 +bar_red) (list +double_1/4 +double_1/2 +bar_amber)
					(list +double_1/2 +double_1 +bar_green) (list +double_0 +double_1 +bar_spent))))
		levels (list +double_-1 +double_1))
	out)

;module
(export-symbols '(charge-bars +bar_files +bar_reversed_files))
(export-classes '(Charge))
(env-pop)
