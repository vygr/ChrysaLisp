;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A nest of boxes put in, moved and let go of one at a time, each by a
; number of its own, its rows fitted to them as they are asked for:
;
;	(defq nest (Nest) id (. nest :put lo hi))
;	(defq rows (. nest :rows) row 0)
;	(while (setq row (nest-met rows row from way far))
;		...what (nest-leaf rows row) is, far less if it is met...
;		(++ row))
;
; What each is, and how it is met, is its author's: a hull, a thing, or
; more of them in a nest of their own, lib/physics/hull.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./nest.inc")

;module
(env-push)

;the box of none; and how many moves of each till they are put in order again
(defq +boxes_far (n2d 1000000000) +boxes_none_lo (doubles +boxes_far +boxes_far +boxes_far)
	+boxes_none_hi (nums-scale +boxes_none_lo +double_-1) +boxes_moves 64)

(defclass Nest () :nil
	; (Nest) -> nest
	(def this :boxes (floats) :spans (list) :free (list) :rows (nest-rows '() '()) :old :nil :moves 0)

	(defmethod :put (lo hi)
		; (. nest :put lo hi) -> id
		;a box, from its low corner to its high
		(defq id (pop (get :free this)) spans (get :spans this))
		(unless id
			(setq id (length spans))
			(push spans :nil)
			(times +nest_box_size (push (get :boxes this) +float_0)))
		(def this :old :order)
		(. this :move id lo hi)
		id)

	(defmethod :move (id lo hi)
		; (. nest :move id lo hi) -> nest
		;one where it is now
		(defq boxes (get :boxes this) at (* id +nest_box_size) moves (inc (get :moves this)))
		(elem-set (get :spans this) id (list lo hi))
		(each (# (elem-set boxes (+ at (!)) %0)) (nest-singles (cat lo hi)))
		(def this :moves moves :old (if (or (eql (get :old this) :order) (> moves (* +boxes_moves (length (get :spans this))))) :order :fit))
		this)

	(defmethod :drop (id)
		; (. nest :drop id) -> nest
		;one let go of, its number another's from then on
		(. this :move id +boxes_none_lo +boxes_none_hi)
		(elem-set (get :spans this) id :nil)
		(push (get :free this) id)
		this)

	(defmethod :span (id)
		; (. nest :span id) -> :nil | (lo hi)
		(elem-get (get :spans this) id))

	(defmethod :ids ()
		; (. nest :ids) -> (id ...)
		(filter (const identity) (map (# (if %0 (!))) (get :spans this))))

	(defmethod :box ()
		; (. nest :box) -> :nil | (lo hi)
		;the box round them all as they are now
		(defq spans (filter (const identity) (get :spans this)))
		(if (nempty? spans)
			(reduce (lambda ((lo hi) (low high)) (list (nums-min lo low) (nums-max hi high))) spans)))

	(defmethod :rows ()
		; (. nest :rows) -> rows
		;what is gone through, (nest-met) (nest-touch), as they are now
		(when (defq old (get :old this))
			(if (eql old :order) (def this :rows (apply (const nest-rows) (nest-cut (get :boxes this))) :moves 0))
			(nest-fit (get :rows this) (get :boxes this))
			(def this :old :nil))
		(get :rows this))
	)

;module
(export-classes '(Nest))
(env-pop)
