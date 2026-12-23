;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city as what a shot may meet, however far off: each thing in
; what it is part of, lib/physics/hull.inc's (Hulls), the city of its
; blocks, a block of its buildings, a building of its boxes, (. wreck
; :whole_boxes). A shot asks a block nothing till it goes through its
; bound, nor a building till it goes through that, and a block's buildings
; are made the first time one is asked for, (:open). A building broken is
; its wreck's from then on, and out of here, (:gone).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/hull.inc")
(import "lib/math/matrix.inc")
(import "./buildings.inc")

;module
(env-push)

;the cells of the grid of a block, its buildings', metres; and how far out
;of its block a building may go
(defq +solids_cell (n2d 32) +solids_out +double_10)

(defclass City-block (b buildings_of) (Hulls +solids_cell)
	; (City-block b (lambda (b) ...)) -> block
	;block b, its buildings, (buildings_of b) -> ((n id boxes) ...), asked
	;for the first time it is
	(def this :b b :buildings_of buildings_of :buildings :nil)

	(defmethod :shape ()
		; (. block :shape) -> (centre :nil bound)
		;all of the block up to the tallest there is, whatever is on it
		(bind '(x z) (city-block-at (% (get :b this) +blocks) (/ (get :b this) +blocks)))
		(defq half (const (* +block +double_1/2)) wide (const (+ (* +block +double_1/2) +solids_out)) high (const (* (+ +tallest +wave_high +solids_out) +double_1/2)))
		(list (doubles (+ x half) (const (- (* (+ +tallest +wave_high +solids_out) +double_1/2) +wave_high +solids_out)) (+ z half)) :nil (list :box wide high wide)))

	(defmethod :open ()
		; (. block :open) -> block
		;its buildings, each a hull of its boxes, made the once
		(unless (get :buildings this)
			(def this :buildings (list))
			(each (lambda ((n id boxes))
					(defq at (. this :put (Hull :nil :nil (hull-boxes boxes)) (const (mat4x4-unity))) all (get :buildings this))
					(while (<= (length all) at) (push all :nil))
					(elem-set all at (list n id)))
				((get :buildings_of this) (get :b this))))
		this)

	(defmethod :meet (from way)
		; (. block :meet from way) -> :nil | (t at)
		(. this :open)
		(.super this :meet from way))

	(defmethod :gone (id)
		; (. block :gone id) -> block
		;building id broken, if it has any yet
		(when (defq at (some (# (and %0 (= (second %0) id) (!))) (ifn (get :buildings this) '())))
			(. this :drop at)
			(elem-set (get :buildings this) at :nil))
		this)
	)

(defclass City-solids (buildings_of) :nil
	; (City-solids (lambda (b) ...)) -> solids
	;every block of the city, (City-block)
	(defq world (Hulls +block) blocks (list))
	(times (* +blocks +blocks) (push blocks (defq block (City-block (!) buildings_of))) (. world :put block (const (mat4x4-unity))))
	(def this :world world :blocks blocks)

	(defmethod :meet (from way far)
		; (. solids :meet from way far) -> :nil | (along (b n id))
		;the first building not broken a way of length 1 meets, no further than
		;far: how far along, its block, its place in it, and its number
		(when (defq got (. (get :world this) :meet from (nums-scale way far)))
			(bind '(t b at) got)
			(list (* t far) (cat (list b) (elem-get (get :buildings (elem-get (get :blocks this) b)) at)))))

	(defmethod :gone (b id)
		; (. solids :gone b id) -> solids
		;building id of block b broken
		(. (elem-get (get :blocks this) b) :gone id)
		this)
	)

;module
(export-classes '(City-block City-solids))
(env-pop)
