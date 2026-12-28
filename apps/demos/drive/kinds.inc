;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The kinds that Drive's Lisp gives its vertices and its shaders ask for, by
; the one name each: ./car.inc, ./chunk.inc and ./trees.inc give them, and
; ./car_lit.shader, ./road_lit.shader and ./tree_lit.shader import them too and
; ask by lib/gpu/shaders/kind.shader. Names only.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the parts of a car, each of its own look: its paint, its second colour,
;carbon, the rubber of the tyres, the alloy of the wheels, a dark inside, the
;lights at the back, the canopy's glass and the band round a tyre
(enums +part 0
	(enum paint accent carbon rubber alloy dark lamp glass band))

;what a face of a piece of the road is of: the road itself, its lines and its
;kerbs; past it concrete, or a parapet's painted blocks; a trap's gravel; the
;crowd on a stand's steps; and the rubber of an aisle's treads
(enums +road_kind 0
	(enum tarmac concrete painted gravel crowd rubber))
;in a tunnel a face's kind is its own and this more, so past them all
(defq +road_inside 8)

;the kinds of tree
(enums +tree 0
	(enum conifer broadleaf poplar bush pine birch))
