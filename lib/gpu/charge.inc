;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the charge of a gun, what limits how fast it fires, the gauges of a
; pair of them, and the sight they are aimed by
;
; A gun's charge is 0 to 1: a shot takes so much of it, and it comes back
; only once the gun has been still a while, so held down it is soon
; spent, and shots aimed pay. A gun of bolts spends it in a few seconds
; and has it back in a few, one of missiles has a few and they are long
; in coming back. One given more than full, its :level over 1, keeps that
; till it is fired, and its :scale, what its whole bar stands for, goes
; with it, down to 1.
;
;	(defq bolts (Charge (n2d 0.06) (n2d 0.14) (n2d 0.25) (n2d 0.35)))
;	(when (. bolts :ready? seconds) (. bolts :spend seconds) ...)
;	(. bolts :step seconds dt)
;
; (charge-bars) draws two, along the top of the view, one in from the
; left and one from the right, red to a quarter, amber to a half, green
; over, dark where it is spent; and a third if it is given, what is
; gathered, not spent, in the middle, of a colour of its own. They are boxes, lib/gpu/bolts.inc's
; (bolt-verts), just in front of the eye, nearer than all else there is:
;
;	(. render :mesh +mesh_bar (bolt-verts) (first +bar_files))
;	(charge-bars (list (get :level bolts) (get :level missiles)) +mesh_bar
;		+bar_files lens eye right up forward pixel spread_x spread_y at)
;
; (count-bars) draws counts that go down to none, one under another below
; those: each as much of its bar as is left of what it was counted from,
; and all of it lit once there is none left.
;
; (gun-sight) is the mark on the view of where a shot goes, four arms
; round a gap, the same size in pixels wherever it is, of the same box;
; (shot-vel) the velocity of a shot from a gun off to one side to what is
; under it, fired on the move.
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
	+bar_green (doubles (n2d 0.15) +double_1 (n2d 0.25)) +bar_held (doubles (n2d 0.2) (n2d 0.9) +double_1) +bar_spent (doubles (n2d 0.07) (n2d 0.07) (n2d 0.09))
	;what of a bar each colour is, from and to, of a gun's, and of what is
	;gathered
	+bar_levels `'((,+double_0 ,+double_1/4 ,+bar_red) (,+double_1/4 ,+double_1/2 ,+bar_amber) (,+double_1/2 ,+double_1 ,+bar_green) (,+double_0 ,+double_1 ,+bar_spent))
	+bar_gathered `'((,+double_0 ,+double_1 ,+bar_held) (,+double_0 ,+double_1 ,+bar_spent))
	;how thick a count's bar is, and how far under the last, pixels
	+count_thick +double_5 +count_down (n2d 13)
	;a sight's arms, how far from its middle they begin, how long and how
	;thick, pixels, and its colour
	+sight_gap +double_10 +sight_arm (n2d 14) +sight_thick +double_2 +sight_colour (doubles (n2d 0.35) +double_1 (n2d 0.55))
	;a gun not fired yet last was so long ago
	+charge_never (n2d -1000)
	;the share a second of the way there a bar's scale goes
	+charge_ease +double_8)

(defclass Charge (cost every pause back) :nil
	; (Charge cost every pause back) -> charge
	;a gun's, full: what a shot takes of it, how long at least from one to
	;the next, how long after the last it begins to come back and how fast
	;then, a second
	(def this :level +double_1 :scale +double_1 :fired +charge_never :cost cost :every every :pause pause :back back)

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
		;it comes back by dt, if it has been still long enough and is not
		;full, or over it; and what its bar stands for eased to what it
		;has while over full, or to 1
		(and (< (get :level this) +double_1) (> (- seconds (get :fired this)) (get :pause this))
			(def this :level (min +double_1 (+ (get :level this) (* (get :back this) dt)))))
		(defq scale (get :scale this) to (max +double_1 (get :level this)))
		(def this :scale (if (< (abs (- to scale)) (const (n2d 0.01))) to (+ scale (* (- to scale) (min +double_1 (* dt +charge_ease))))))
		this)
	)

(defun charge-bars (levels mesh files lens eye right up forward pixel spread_x spread_y at &optional scales)
	; (charge-bars levels mesh files lens eye right up forward pixel spread_x spread_y at [scales]) -> draws
	;two charges, 0 to 1, as bars along the top of the view, the first
	;growing in from the left, the second from the right, and a third if
	;given in the middle, from its left, none drawn of one that is :nil;
	;pixel how big one
	;is at 1 from the eye, spread_x and spread_y half the view's width and
	;height there, and at how far in front of it they are, no nearer than
	;the view begins; scales what the whole of each stands for, 1 if not
	;said, its last colour on to that
	(defq wx (* at spread_x) wy (* at spread_y) px (* at pixel) h (* px +bar_thick +double_1/2)
		long (* +double_2 wx +bar_long) top (- wy (* px (+ +bar_in +bar_thick)))
		ahead (nums-add eye (nums-scale forward at)) out (list))
	(each (lambda (level s rows scale)
			;the edge the bar grows in from, and the way in
			(defq edge (if (= (!) 2) (* long +double_-1/2) (* s (- wx (* px +bar_in)))))
			(if level (each (lambda ((from to colour))
					(defq a (/ (* long from) scale) b (/ (* long (min (if (= to +double_1) scale to) level)) scale))
					(if (eql colour +bar_spent) (setq a (/ (* long level) scale) b long))
					(when (> b a)
						(defq along (nums-scale right (- b a)) mid (nums-add ahead (nums-add (nums-scale up top)
							(nums-scale right (- edge (* s (+ a (* (- b a) +double_1/2))))))))
						(push out (list mesh (list (list 'model (mat4x4-axes (nums-scale up h) (nums-scale forward (neg h)) along
									(nums-add mid (nums-scale along +double_1/2))))
								(list 'lens lens))
							(list (list 'colour colour)) '() files))))
				rows)))
		levels (list +double_-1 +double_1 +double_-1) (list +bar_levels +bar_levels +bar_gathered)
		(ifn scales (list +double_1 +double_1 +double_1)))
	out)

(defun count-bars (counts colours mesh files lens eye right up forward pixel spread_x spread_y at)
	; (count-bars counts colours mesh files lens eye right up forward pixel spread_x spread_y at) -> draws
	;counts going down, ((left from) ...), nums, as bars in the middle of
	;the view under what is gathered, (charge-bars), the first highest:
	;each from its left as far as what is left is of what it was counted
	;from, and past that; none left, all of it lit; colours, (left past
	;lit). The rest as (charge-bars) has it
	(defq px (* at pixel) h (* px +count_thick +double_1/2) long (* +double_2 at spread_x +bar_long)
		top (- (* at spread_y) (* px (+ +bar_in +bar_thick))) ahead (nums-add eye (nums-scale forward at)) out (list))
	(bind '(held past lit) colours)
	(each (lambda ((left from))
			(setq top (- top (* px +count_down)))
			(defq part (if (> left 0) (* long (min +double_1 (/ (n2d left) (n2d from)))) +double_0))
			(each (lambda ((a b colour))
					(when (> b a)
						(push out (list mesh (list (list 'model (mat4x4-axes (nums-scale up h) (nums-scale forward (neg h)) (nums-scale right (- b a))
									(nums-add ahead (nums-add (nums-scale up top) (nums-scale right (- b (* long +double_1/2)))))))
								(list 'lens lens))
							(list (list 'colour colour)) '() files))))
				(list (list +double_0 part held) (list part long (if (> left 0) past lit)))))
		counts)
	out)

(defun shot-vel (from to own speed)
	; (shot-vel from to own speed) -> doubles
	;the velocity of a shot from a gun at from, its host going at own, that
	;leaves it at speed and passes through to: its host's speed is in it, so
	;what of that is across the way is aimed off, as far as speed can
	(defq way (vec-norm (nums-sub to from)) along (nums-dot way own))
	(nums-scale way (+ along (sqrt (max +double_0 (+ (- (* along along) (nums-dot own own)) (* speed speed)))))))

(defun gun-sight (way mesh files lens eye right up forward pixel at)
	; (gun-sight way mesh files lens eye right up forward pixel at) -> draws
	;a sight on the view where a way from the eye goes, at times the way in
	;front of it, so a way one long ahead, not of length one, keeps it as
	;far ahead at the view's edges; pixel how big one is at 1 from the eye;
	;files lib/gpu/bolts.inc's, and the mesh its box
	(defq out (list) mid (nums-add eye (nums-scale way at)) k (* at pixel)
		len (* k +sight_arm) th (* k +sight_thick +double_1/2) from (* k (+ +sight_gap +sight_arm)))
	(each (lambda ((ax side))
			(defq z (nums-scale ax (* side len)) start (nums-add mid (nums-scale ax (* side from)))
				x (if (eql ax right) (nums-scale up th) (nums-scale right th))
				y (nums-scale forward (if (eql ax right) (neg th) th)))
			(if (< side +double_0) (setq y (nums-scale y +double_-1)))
			(push out (list mesh (list (list 'model (mat4x4-axes x y z start)) (list 'lens lens))
				(list (list 'colour +sight_colour) (list 'eye eye)) '() files)))
		(list (list right +double_1) (list right +double_-1) (list up +double_1) (list up +double_-1)))
	out)

;module
(export-symbols '(charge-bars count-bars shot-vel gun-sight +bar_files +bar_reversed_files +sight_thick))
(export-classes '(Charge))
(env-pop)
