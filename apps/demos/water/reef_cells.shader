;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, the reef's cells, functions for a shader to import: the
; numbers of the reef, its bed, and what is of a cell of the lattice
; of its caves and of nothing else, the same for every place in it:
; where its junction is, which ways it has a tunnel and how each
; bends, and whether it has a chamber and how big. field.shader is
; made of this, reef_hash.shader and reef_body.shader.
; No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how far round the world is, and how big a cell of the lattice is, how
;many go round, and how far apart its levels are
(defconst world 18496.0 cell 68.0 cells 272.0 level 36.0)
;how high the junctions of the open water are over the bed, where the
;surface of the water is, and how near it the diver comes at most
(defconst over_bed 6.0 surface 30.0 under_surface 5.0)
;the chance of a tunnel along a level of the caves, and of a shaft up
;from each
(defconst cave_link 0.68 shaft_link 0.4)
;the sizes of noise too fine to write in 4 places, each a whole number of
;times round the world: the bed's, the rock's and the warp's
(defconst bed_size "0.015625" rock_size "0.03125" warp_size "0.09375")
;how far round the lip of a tunnel where it opens out of the rock is
;rounded, as the sea wears it
(defconst lip_round 2.5)
;how far across a spike stands from the side of a tunnel out of its
;chamber at least, so none blocks one, and the chance of one in a square
;of a chamber where one may stand
(defconst spike_clear 1.5 spike_chance 0.9)
;how far a spike reaches into the roof or floor it grows from, past where
;the chamber would have it, as the warp moves them
(defconst spike_root 6.0)

;the hash of a cell, a number from 0 to 1, and k another of the same cell
(defun cell_hash :float (:vec3 c :float k)
	(lattice3 (+ (vec3 (mod (:x c) cells) (+ (:y c) 8.0) (mod (:z c) cells)) (* k 17.0))))

;how much a big part of the world is lifted, 0 to 1, smooth across
;squares of four cells, of the hash of their corners: the shallows
(defun region :float (:vec2 p)
	(defq g (/ p (* 4.0 cell)) i (floor g) f (fract g) n (* 0.25 cells))
	(setq f (* f f (- 3.0 (* 2.0 f))))
	(defq a (lattice3 (vec3 (mod (:x i) n) 5.0 (mod (:y i) n)))
		b (lattice3 (vec3 (mod (+ (:x i) 1.0) n) 5.0 (mod (:y i) n)))
		c (lattice3 (vec3 (mod (:x i) n) 5.0 (mod (+ (:y i) 1.0) n)))
		d (lattice3 (vec3 (mod (+ (:x i) 1.0) n) 5.0 (mod (+ (:y i) 1.0) n))))
	(mix (mix a b (:x f)) (mix c d (:x f)) (:y f)))

;how high the seabed is: rolling, and dunes on it, lifted in the shallows
;up to the surface and through it
(defun bed :float (:vec2 p)
	(defq q (* p bed_size))
	(+ -6.0 (* 10.0 (noise2 q)) (* 4.0 (noise2 (* q 2.0))) (* 1.5 (noise2 (* q 4.0)))
		(* 34.0 (ease 0.5 0.95 (region p)))))

;where the junction of a cell is: anywhere in the middle of the cell, and
;over the bed on the level of the open water
(defun junction :vec3 (:vec3 c)
	(defq x (* (+ (:x c) 0.3 (* 0.4 (cell_hash c 0.0))) cell)
		z (* (+ (:z c) 0.3 (* 0.4 (cell_hash c 1.0))) cell)
		y (* (:y c) level))
	(if (< (:y c) 0.0)
		(setq y (+ y (* 8.0 (- (cell_hash c 2.0) 0.5))))
		(setq y (min (+ (bed (vec2 x z)) over_bed (* 3.0 (cell_hash c 2.0))) (- surface under_surface))))
	(vec3 x y z))

;is there a tunnel from cell c the way of k, 3 to 6: across, along, and
;the two diagonals, and 7 up. It is of the pair, the cell it starts from
;and the way, so both ends agree. All are there over the bed
(defun linked :bool (:vec3 c :float k)
	(defq h (cell_hash c k) chance cave_link)
	(if (> k 6.5) (setq chance shaft_link))
	(if (> (:y c) -0.5) (setq chance 1.1))
	(< h chance))

;how far a place is from the curve of a tunnel from a to b, bent through
;a point the hash of the pair moves it to, a curve of two halves
(defun along :float (:vec3 p a b bend)
	(defq m (+ (* 0.5 (+ a b)) bend)
		ab (- m a) bm (- b m)
		t (clamp (/ (dot (- p a) ab) (dot ab ab)) 0.0 1.0)
		u (clamp (/ (dot (- p m) bm) (dot bm bm)) 0.0 1.0))
	(min (length (- p (+ a (* ab t)))) (length (- p (+ m (* bm u))))))

;how far the middle of the tunnel of the pair, c the way of k, is moved
;off the straight, so it bends
(defun bend :vec3 (:vec3 c :float k)
	(* (- (vec3 (cell_hash c (+ k 5.0)) (cell_hash c (+ k 9.0)) (cell_hash c (+ k 13.0))) 0.5)
		(vec3 22.0 6.0 22.0)))

;1 if the pair has a tunnel, 0 if not, for Lisp
(defun link_open :float (:vec3 c :float k)
	(if (linked c k) 1.0 0.0))

;1 if a cell of the caves has a chamber at its junction, some have none,
;0 if not; and how big it is each way, of the hash
(defun chamber_there :float (:vec3 c)
	(if (and (< (:y c) -0.5) (< (cell_hash c 20.0) 0.6)) 1.0 0.0))

(defun chamber_size :vec3 (:vec3 c)
	(vec3 (+ 9.0 (* 5.0 (cell_hash c 21.0))) (+ 5.0 (* 3.0 (cell_hash c 22.0)))
		(+ 9.0 (* 5.0 (cell_hash c 23.0)))))
