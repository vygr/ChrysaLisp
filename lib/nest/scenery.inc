;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What stands still of a world made of leaves: shapes, ./shape.inc, put
; here and there, and its lamps, as the two runs a shader goes through of
; them, ./nest.shader, laid out the once, and what a physics meets of it.
;
;	(defq scenery (Scenery) stone (. scenery :shape (nest-shape ...)))
;	(. scenery :put stone at :turn turn :stuff marble)
;	(. scenery :lamp at stuff size)
;	(. scenery :sent)
;
; What moves is its author's, a run of its own after these, (nest-run),
; whose shapes are before these: (Scenery) is told how many floats those are.
; And how far round the world goes, if it does, about 0: it is then all of it
; within half of that either way, and what is over a side comes in by the other.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/vector.inc")
(import "./lit_names.inc")
(import "./solids.inc")

;how far a world goes on, either way, that goes round
(defq +scenery_endless 1000000000d)

;a shape that is put: itself, where it begins, and what is met of it, once that is asked
(enums +scenery_kind 0
	(enum shape from solids))
;and one that is there: its shape's number, its place, its turn and how big
(enums +scenery_put 0
	(enum kind at turn big))

;module
(env-push)

(defun scenery-run (spans things)
	; (scenery-run (lo hi ...) (thing ...)) -> (rows links things)
	(defq rows (if (empty? things) (floats) (nest-of (apply (const cat) spans))))
	(list rows (nest-links rows) (apply (const cat) (cat (list (doubles)) things))))

(defun scenery-images (round lo hi)
	; (scenery-images round lo hi) -> (doubles ...)
	;how far on a box is to be put as well as where it is, itself first: a round for
	;each side of the world it is over
	(defq ways (map (lambda (r low high)
			(filter (# (or (= %0 0d) (and (< (+ low %0) (* r 0.5d)) (> (+ high %0) (* r (const (neg 0.5d)))))))
				(if (> r 0d) (list 0d r (neg r)) (list 0d)))) round lo hi) out (list))
	(each (lambda (x) (each (lambda (y) (each (# (push out (doubles x y %0))) (third ways))) (second ways))) (first ways))
	out)

(defclass Scenery (&optional base round) :nil
	; (Scenery [num (x y z)]) -> scenery
	;nothing there yet, its shapes to be so many floats on among those that are sent, of a
	;world that goes round so far each way, 0 one it does not
	(def this :base (ifn base 0) :round (ifn round (doubles 0d 0d 0d)) :shapes (floats) :kinds (list) :puts (list) :spans (list) :things (list) :lamp_spans (list) :lamps (list))

	(defmethod :shape (shape)
		; (. scenery :shape shape) -> id
		;one that may be put, as often as is wanted, kept the once if there is one the same
		(or (some (# (if (eql (first %0) shape) (!))) (get :kinds this)) (. this :shape_new shape)))

	(defmethod :shape_new (shape)
		; (. scenery :shape_new shape) -> id
		(push (get :kinds this) (list shape (+ (get :base this) (length (get :shapes this))) :nil))
		(def this :shapes (cat (get :shapes this) shape))
		(dec (length (get :kinds this))))

	(defmethod :put (id at &rest props)
		; (. scenery :put id at [:turn q :big num :stuff num :own num :also num]) -> scenery
		;one of a shape at a place, turned, so big, all of it of a stuff if not what
		;its shape says, with the app's own two numbers, the first how many are there
		;if not said
		(defq turn (quat-unity) big 1d stuff :nil own (length (get :things this)) also :nil)
		(each (lambda ((key val))
				(case key
					(:turn (setq turn val))
					(:big (setq big (n2d val)))
					(:stuff (setq stuff val))
					(:own (setq own val))
					(:also (setq also val))))
			(partition props 2))
		(defq kind (elem-get (get :kinds this) id))
		(enum-bind +scenery_kind kind shape from)
		(bind '(mid half) (nest-shape-box shape))
		(defq mid (nums-add at (nums-scale (quat-vec3-rot turn mid) big)) half (nums-scale (nest-turned-half turn half) big))
		(. this :among (get :spans this) (get :things this) (nums-sub mid half) (nums-add mid half) at (# (nest-thing %0 turn from big own also stuff)))
		(push (get :puts this) (list id at turn big))
		this)

	(defmethod :among (spans things lo hi at made)
		; (. scenery :among spans things lo hi at (lambda (at))) -> scenery
		;a thing put in a run, and again for each side of the world its box is over
		(each (# (push spans (nums-add lo %0) (nums-add hi %0)) (push things (made (nums-add at %0))))
			(scenery-images (get :round this) lo hi))
		this)

	(defmethod :lamp (at stuff size &optional own)
		; (. scenery :lamp at stuff size [own]) -> scenery
		;a lamp of a stuff, so big round, that lights as far as they all do, +vox_lamp_reach. What is seen of it is put
		;by its author
		(defq reach (const (vec3-of +vox_lamp_reach +vox_lamp_reach +vox_lamp_reach)) own (ifn own (length (get :lamps this))))
		(. this :among (get :lamp_spans this) (get :lamps this) (nums-sub at reach) (nums-add at reach) at (# (nest-thing %0 (quat-unity) stuff size own))))

	(defmethod :box ()
		; (. scenery :box) -> :nil | (lo hi)
		;the box round all of it, with no end a way that it goes round
		(when (nempty? (defq spans (get :spans this)))
			(defq far (nums-min (nums-scale (get :round this) +scenery_endless) (const (doubles +scenery_endless +scenery_endless +scenery_endless))))
			(bind '(lo hi) (reduce (lambda ((lo hi) (low high)) (list (nums-min lo low) (nums-max hi high))) (partition spans 2)))
			(list (nums-sub lo far) (nums-add hi far))))

	(defmethod :sent ()
		; (. scenery :sent) -> floats
		;all a shader goes through, (nest-sent), nothing in the run of what moves, to be
		;put after it
		(nest-sent (list (scenery-run (get :spans this) (get :things this)) (scenery-run (get :lamp_spans this) (get :lamps this))) (get :round this)))

	(defmethod :solids (step fnc)
		; (. scenery :solids step (lambda (region at turn))) -> scenery
		;each box and ball a physics may meet of it, (nest-solids), where it is, once each
		(defq caller (penv))
		(each (lambda ((id at turn big))
				(defq kind (elem-get (get :kinds this) id))
				(unless (elem-get kind +scenery_kind_solids)
					(elem-set kind +scenery_kind_solids (nest-solids (first kind) step)))
				(each (lambda ((region mid by))
						(defq met (cat (list (first region)) (map! (# (* %0 big)) (list region) 1 -1)) place (nums-add at (nums-scale (quat-vec3-rot turn mid) big)) turned (quat-mul turn by))
						(callback fnc caller met place turned))
					(elem-get kind +scenery_kind_solids)))
			(get :puts this))
		this)
	)

;module
(export-classes '(Scenery))
(export-symbols '(scenery-run))
(env-pop)
