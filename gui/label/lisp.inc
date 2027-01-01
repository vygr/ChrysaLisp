;;;;;;;;;;;;;;;
; label widget
;;;;;;;;;;;;;;;

(import "././flow/lisp.inc")
(import "././text/lisp.inc")

(defun label-measure (label)
	; (label-measure label)
	;its words are others than were measured. In a forced (:constrain) they
	;are laid out by that as they were measured, so they are measured again,
	;else the label's own :layout does
	(if (get :in_pass label) (. (get :label_flow label) :constraints)))

(defun label-place (label x y w h)
	; (label-place label x y w h)
	;where in it its words go, and they laid out there, unless a forced
	;(:constrain) it is in is about to
	(defq flow (. (get :label_flow label) :set_bounds x y w h))
	(unless (get :in_pass label) (. flow :constrain :t)))

(defclass Label () (View)
	; (Label) -> label
	(defq label_flow (Flow) label_text (Text))
	(def this :label_flow label_flow :label_text label_text)
	(.-> label_flow (:set_flags 0 -1) (:add_child label_text))
	(. this :add_back label_flow)

	(defmethod :draw ()
		; (. label :draw) -> label
		(bind '(w h) (. this :get_size))
		(. this :ctx_panel (get :paper this) 1 (get :border this) 0 0 w h))

	(defmethod :set_text (text)
		; (. label :set_text text) -> label
		;a label lays its text out once, so lay it out again for a new one
		(unless (eql (def? :text this) text)
			(def this :text text)
			(label-measure this)
			(.-> this :layout :dirty))
		this)

	(defmethod :add_child (child)
		; (. label :add_child child) -> label
		(. (get :label_flow this) :add_child child)
		this)

	(defmethod :constraint ()
		; (. label :constraint) -> (width height)
		(defq border (abs (get :border this)) pad (ifn (get :border_pad this) 0)
			pad (if (or (/= border 0) (= (logand (>>> (get :paper this) 24) 0xff) 0)) pad 0))
		(bind '(w h) (. (get :label_flow this) :get_constraint))
		(list (+ (* border 2) (* pad 2) (max w (ifn (def? :min_width this) 0)))
			(+ (* border 2) pad (max h (ifn (def? :min_height this) 0)))))

	(defmethod :layout ()
		; (. label :layout) -> label
		(defq border (abs (get :border this)) pad (ifn (get :border_pad this) 0))
		(if (or (/= border 0) (= (logand (>>> (get :paper this) 24) 0xff) 0)) (setq pad (max border pad)) (setq pad border))
		(bind '(w h) (. this :get_size))
		(label-place this pad border (- w (* pad 2)) (- h (* border 2)))
		(.super this :layout))

	(defmethod :solid ()
		; (. label :solid) -> :t | :nil
		;as (:ctx_panel) draws it: with round corners in the theme and no
		;border it is still a square, but words on the window's own paper have
		;none drawn
		(defq paper (get :paper this))
		(and (view-solid? paper)
			(or (<= (ifn (get :border_radius this) 0) 0)
				(and (= (get :border this) 0) (/= paper (ifn (get :paper_window this) 0)))))))

(defclass Status () (Label)
	; (Status) -> status
	;a label as wide as its :min_width, or the room it is given, never its
	;words: what it says changes, the window's least never does, words too
	;long for it cut off at its edge
	(defmethod :constraint ()
		; (. status :constraint) -> (width height)
		(bind '(& h) (.super this :constraint))
		(list (+ (* (abs (get :border this)) 2) (ifn (def? :min_width this) 0)) h)))
