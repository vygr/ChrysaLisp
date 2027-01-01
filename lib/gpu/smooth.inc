;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; How smooth a picture that is traced is, what a (Lit) draws, lib/nest/lit.inc:
; nothing of it, its edges or all of it, as the three buttons of (ui-smooth-bar)
; have it, and by how many rays, as the one after them has that. It hunts for as
; many of four as leave it up with the display as it moves, or it is told so many
; and keeps to them however long they take. Held still it is the best there is
; either way: all four, everywhere, and then more on top of those till nothing
; is to be gained.
;
; An app gives its frames by (:draw), says how long they take by (:frame), which
; (app-tick) does of it, and once a second how many there were, (:fit).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./sub_frames.inc")
(import "./detail.inc")
(import "././nest/lit_names.inc")

;what of a frame is smoothed: none of it, its edges, or all of it
(enums +smooth 0
	(enum off edges all))

;module
(env-push)

(defq
	;how many frames a second are too few, and how many leave room for more rays
	+smooth_least 50 +smooth_most 58
	;held still, a ray more to every pixel each frame, on the picture so far, till it has so many
	+smooth_still +lit_still_most)

(defmacro ui-smooth-bar (&optional e)
	; (ui-smooth-bar [event])
	;the buttons, *smooth*, connected to event, +event_smooth if none is said, and the one of how many rays, *rays*,
	;to the event after it
	(setq e (ifn e '+event_smooth))
	(static-qqp (progn
		(. (ui-radio-bar *smooth* (+sym_rect +sym_group +sym_filled_rect) (:paper :paper_toolbar2)) :connect ,e)
		(ui-tool-tips *smooth* '("no smoothing" "edges" "all"))
		(ui-tool-bar *rays* (:paper :paper_toolbar2 :font :font_bold)
			(ui-buttons ("A") (const (inc ,e))))
		(ui-tool-tips *rays* '("rays, auto")))))

(defclass Smooth (lit bars &optional kept) :nil
	; (Smooth lit (bar bar) [(+smooth rung rays)]) -> smooth
	;by its buttons, *smooth* and *rays*, set to what was kept of the last one, (:kept), or to its edges and a hunt for
	;how many rays
	(bind '(kind rung rays) (ifn kept (list +smooth_edges 0 0)))
	(bind '(bar rays_bar) bars)
	(. bar :set_selected kind)
	(def this :lit lit :bar bar :button (first (. rays_bar :children)) :kind kind :ladder (Details 0 +sub_frames_rungs 0 rung +smooth_least +smooth_most) :still 0 :moved_from (pii-time))
	(. this :force rays)

	(defmethod :kept ()
		; (. smooth :kept) -> (+smooth rung rays)
		;to be kept by an app, and given the next (Smooth)
		(list (get :kind this) (. (. (get :ladder this) :gpu) :rung) (get :forced this)))

	(defmethod :force (rays)
		; (. smooth :force num) -> smooth
		;so many rays from here as it moves, 0 for it to hunt for how many
		(def this :forced rays)
		(def (. (get :button this) :dirty) :text (if (= rays 0) "A" (str rays)))
		this)

	(defmethod :next ()
		; (. smooth :next) -> smooth
		;its button of how many rays pressed: a hunt, then two, as one is none of it smoothed, and on to all there are
		(. this :force (if (= (get :forced this) +sub_frames_most) 0 (max 2 (inc (get :forced this))))))

	(defmethod :kind ()
		; (. smooth :kind) -> +smooth
		(get :kind this))

	(defmethod :rays ()
		; (. smooth :rays) -> num
		;how many rays what is smoothed has as it moves
		(raise :kind :forced)
		(cond
			((= kind +smooth_off) 1)
			((> forced 0) forced)
			((sub-frames-rung (. (. (get :ladder this) :gpu) :rung)))))

	(defmethod :pick ()
		; (. smooth :pick) -> smooth
		;what its buttons have now, one of them pressed
		(def this :kind (. (get :bar this) :get_selected))
		(. this :anew))

	(defmethod :anew ()
		; (. smooth :anew) -> smooth
		;what is seen is to be another, so nothing of the picture so far is of use
		(def this :still 0)
		this)

	(defmethod :done? ()
		; (. smooth :done?) -> :t | :nil
		;held still, would one more frame be no better
		(>= (get :still this) +smooth_still))

	(defmethod :draw (vals reads moving &optional space)
		; (. smooth :draw vals reads moving [pictures]) -> smooth
		;a frame, (. lit :draw), of what moves or is still
		(raise :lit :kind :still)
		;what is still is looked into as deep as can be, its glass
		(def lit :moving moving)
		(if moving :nil (def this :moved_from (pii-time)))
		(def this :still (cond
			((or moving (= kind +smooth_off))
				(. lit :draw vals reads (. this :rays) kind space)
				(if moving 0 +smooth_still))
			((. lit :draw_still vals reads (= still 0) space))))
		this)

	(defmethod :frame (cpu gpu)
		; (. smooth :frame cpu gpu) -> smooth
		;how long a frame took of each side
		(. (get :ladder this) :frame cpu gpu)
		this)

	(defmethod :fit (rate)
		; (. smooth :fit rate) -> :t | :nil
		;the last second's rate, by which there are more or fewer rays from here if it hunts for how many, but if it was
		;still for some of that, as then it says nothing, nor if it is, and may be given no more frames at all
		(when (and (= (get :still this) 0) (> (- (pii-time) (get :moved_from this)) +second))
			(if (= (get :forced this) 0) (. (get :ladder this) :fit rate))
			:t))

	(defmethod :status ()
		; (. smooth :status) -> str
		;of its rays as it moves, for a line of status
		(cond
			((= (get :kind this) +smooth_off) ", AA off")
			((cat (if (= (get :forced this) 0) ", AA auto " ", AA ") (str (. this :rays))))))

	(defmethod :best (on)
		; (. smooth :best :t | :nil) -> :nil
		;held, it comes to its best a frame at a time, by itself, (:draw)
		:nil)

	(defmethod :best? ()
		; (. smooth :best?) -> :t | :nil
		;is it held still and as good as it gets
		(and (/= (get :kind this) +smooth_off) (. this :done?)))
	)

;module
(export-classes '(Smooth))
(export-symbols '(ui-smooth-bar +smooth_still))
(env-pop)
