;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, the reef's field: how much water there is at a place, more
; than 0 in the water and less in the rock, near enough its distance
; to the rock: the seabed, outcrops of rock on it, and caves under
; it, with their spikes; and how much light reaches a place. What its
; caves ask of a cell, cell_junction and the rest, is not here: it is
; reef_hash.shader's, the cell's hash, or reef_table.shader's, a
; table of the cells near a chunk, the same numbers. Text after one
; of those, which are after reef_cells.shader. No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far into the open the tunnel of the pair is at p, c the way of k
;from junction a to b, its radius less how far p is from it, less than 0
;outside it, or far below 0 if the pair has none
(defun tunnel :float (:vec3 p c :float k :vec3 a b :float r)
	(defq o -100.0)
	(when (cell_linked c k)
		(setq o (- r (along p a b (cell_bend c k)))))
	o)

;a chamber at a junction of the caves, its size of the hash, none at some:
;how far into it p is, less than 0 outside it, near enough a distance
(defun chamber :float (:vec3 p c j)
	(defq o -100.0)
	(when (> (cell_chamber_there c) 0.5)
		(defq size (cell_chamber_size c))
		(setq o (* (:y size) (- 1.0 (length (/ (- p j) size))))))
	o)

;how far into the open of the caves p is, of each level of the caves
;near it: the chamber of its cell, the tunnels of its cell and those that
;come to it, and the diagonals of the cells beside it that cross its
;corners, the nine junctions round it worked out the once; and the shafts,
;up to the junctions of the open water, which are their mouths. The ways
;of the open water carve nothing, through an outcrop they would leave a
;shell of it floating: they are only the auto pilot's
(defun caves :float (:vec3 p :float r)
	(defq cx (floor (/ (:x p) cell)) cz (floor (/ (:z p) cell)) o -100.0)
	(for (l 0 2)
		(defq c (vec3 cx (- (float l) 2.0) cz) j11 (cell_junction c))
		;a level is only looked at near it, a tunnel keeps near its level
		(when (< (abs (- (:y p) (:y j11))) 30.0)
			(defq j00 (cell_junction (+ c (vec3 -1.0 0.0 -1.0))) j01 (cell_junction (+ c (vec3 -1.0 0.0 0.0)))
				j02 (cell_junction (+ c (vec3 -1.0 0.0 1.0))) j10 (cell_junction (+ c (vec3 0.0 0.0 -1.0)))
				j12 (cell_junction (+ c (vec3 0.0 0.0 1.0))) j20 (cell_junction (+ c (vec3 1.0 0.0 -1.0)))
				j21 (cell_junction (+ c (vec3 1.0 0.0 0.0))) j22 (cell_junction (+ c (vec3 1.0 0.0 1.0)))
				cxm (+ c (vec3 -1.0 0.0 0.0)) czm (+ c (vec3 0.0 0.0 -1.0)))
			(setq o (max o (chamber p c j11)))
			(setq o (max o (tunnel p c 3.0 j11 j21 r)))
			(setq o (max o (tunnel p c 4.0 j11 j12 r)))
			(setq o (max o (tunnel p c 5.0 j11 j22 r)))
			(setq o (max o (tunnel p c 6.0 j11 j20 r)))
			(setq o (max o (tunnel p cxm 3.0 j01 j11 r)))
			(setq o (max o (tunnel p czm 4.0 j10 j11 r)))
			(setq o (max o (tunnel p (+ c (vec3 -1.0 0.0 -1.0)) 5.0 j00 j11 r)))
			(setq o (max o (tunnel p (+ c (vec3 -1.0 0.0 1.0)) 6.0 j02 j11 r)))
			(setq o (max o (tunnel p (+ c (vec3 0.0 0.0 1.0)) 6.0 j12 j21 r)))
			(setq o (max o (tunnel p cxm 5.0 j01 j12 r)))
			(setq o (max o (tunnel p cxm 6.0 j01 j10 r)))
			(setq o (max o (tunnel p czm 5.0 j10 j21 r)))))
	;the shafts up from the two levels of the caves
	(defq c0 (vec3 cx -2.0 cz) c1 (vec3 cx -1.0 cz) c2 (vec3 cx 0.0 cz) a0 (cell_junction c0) a1 (cell_junction c1))
	(max (max o (tunnel p c0 7.0 a0 a1 r)) (tunnel p c1 7.0 a1 (cell_junction c2) r)))

;the reef's rock over the bed: outcrops, arches and overhangs of noise,
;fewer the higher, quickly enough that none floats free of the bed, and
;the seabed under them
(defun rock :float (:vec3 p)
	(defq q (* p rock_size)
		n (+ (* 0.6 (noise3 q)) (* 0.3 (noise3 (* q 2.0))) (* 0.1 (noise3 (* q 4.0))))
		h (- (:y p) (bed (:xz p))))
	(min h (* 18.0 (- (+ 0.6 (* h 0.032)) n))))

;how wide the caves are at p, of noise
(defun cave_width :float (:vec3 p)
	(+ 2.8 (* 2.4 (noise3 (* p 0.0625)))))

;how far a point is moved before the caves are worked out, so they wind:
;a tunnel is open where a point moved so is near its curve, so the middle
;of it near a point of the curve is near that point less this
(defun warp :vec3 (:vec3 p)
	(defq q (* p warp_size))
	(* (- (vec3 (noise3 q) (noise3 (+ q 31.0)) (noise3 (+ q 63.0))) 0.5) 7.0))

;how far across at is from a line from a to b
(defun from_line :float (:vec2 at a b)
	(defq d (- b a) t (clamp (/ (dot (- at a) d) (max (dot d d) 0.0001)) 0.0 1.0))
	(length (- at (+ a (* d t)))))

;how far across at is from a tunnel, the tunnel of the pair, pc the way of
;k, from a to b, bent through its middle; far if the pair has none
(defun from_way :float (:vec2 at :vec3 pc :float k :vec3 a b)
	(defq o 100.0)
	(when (linked pc k)
		(defq m (:xz (+ (* 0.5 (+ a b)) (bend pc k))))
		(setq o (min (from_line at (:xz a) m) (from_line at m (:xz b)))))
	o)

;how far across at is from the tunnels through the cell c of a chamber,
;its junction j: the eight ways out of it, the shafts up and down, and the
;diagonals of the cells beside it that cross its corners
(defun from_ways :float (:vec2 at :vec3 c j)
	(defq cup (+ c (vec3 0.0 1.0 0.0)) cdn (+ c (vec3 0.0 -1.0 0.0))
		cxm (+ c (vec3 -1.0 0.0 0.0)) czm (+ c (vec3 0.0 0.0 -1.0))
		cxp (+ c (vec3 1.0 0.0 0.0)) czp (+ c (vec3 0.0 0.0 1.0))
		cmm (+ c (vec3 -1.0 0.0 -1.0)) cmp (+ c (vec3 -1.0 0.0 1.0))
		cpp (+ c (vec3 1.0 0.0 1.0)) cpm (+ c (vec3 1.0 0.0 -1.0))
		jxm (junction cxm) jzm (junction czm) jxp (junction cxp) jzp (junction czp))
	(min (min (min (min (from_way at c 3.0 j jxp) (from_way at c 4.0 j jzp))
				(min (from_way at c 5.0 j (junction cpp)) (from_way at c 6.0 j (junction cpm))))
			(min (min (from_way at cxm 3.0 jxm j) (from_way at czm 4.0 jzm j))
				(min (from_way at cmm 5.0 (junction cmm) j) (from_way at cmp 6.0 (junction cmp) j))))
		(min (min (from_way at c 7.0 j (junction cup)) (from_way at cdn 7.0 (junction cdn) j))
			(min (min (from_way at czp 6.0 jzp jxp) (from_way at cxm 5.0 jxm jzp))
				(min (from_way at cxm 6.0 jxm jzm) (from_way at czm 5.0 jzm jxp))))))

;stalactites down from the roof of a chamber and stalagmites up from its
;floor, on a grid of 4.5 across, a spike where the hash says so: the least
;distance to one, of the chamber of p's own cell on a level.
;A spike is never so far from the middle of its square of the grid, nor so
;fat, that it reaches the next square, where it would be cut off flat.
;None stands in the middle of a chamber, where its tunnels meet, nor in a
;tunnel out of it, so the way through is open, and few are long enough to
;meet as a column
(defun spikes_of :float (:vec3 place :float ly)
	(defq c (vec3 (floor (/ (:x place) cell)) ly (floor (/ (:z place) cell))) o 100.0)
	(when (< (cell_hash c 20.0) 0.6)
		;the place moved as the warp moves the middle of the chamber, the
		;once for all of it, so its spikes are where the warp carved it and
		;hang straight
		(defq j (junction c) p (+ place (warp (- j (warp j))))
			g (floor (/ (:xz p) 4.5)) s (vec3 (:x g) ly (:y g))
			at (* (+ g 0.35 (* 0.3 (vec2 (cell_hash s 30.0) (cell_hash s 31.0)))) 4.5)
			size (vec3 (+ 9.0 (* 5.0 (cell_hash c 21.0))) (+ 5.0 (* 3.0 (cell_hash c 22.0)))
				(+ 9.0 (* 5.0 (cell_hash c 23.0))))
			e (/ (- at (:xz j)) (:xz size))
			rr (dot e e))
		(when (and (> rr 0.11) (< rr 0.8) (< (cell_hash s 32.0) spike_chance) (> (from_ways at c j) (+ (cave_width (vec3 (:x at) (:y j) (:y at))) spike_clear)))
			(defq half (* (:y size) (sqrt (- 1.0 rr)))
				top (+ (:y j) half) floor_at (- (:y j) half)
				hd (length (- (:xz p) at))
				;lumpy and ringed, as if built up drip by drip: the radius
				;of a spike swells and narrows along it, never to nothing, and never
				;past the margin of its square
				lumpy (+ 0.7 (* 0.4 (noise3 (+ (* p 0.9) (* s 7.0))))
					(* 0.1 (sin (+ (* (:y p) 2.7) (* 6.0 (noise3 (* p 0.45)))))))
				;down from the roof, long and thin, to its tip
				lt (* 2.0 half (+ 0.15 (* 0.45 (cell_hash s 33.0))))
				bt (+ 0.45 (* 0.5 (cell_hash s 34.0)))
				tt (clamp (/ (- (:y p) (- top lt)) lt) 0.0 1.0)
				down (max (max (- hd (* bt (sqrt tt) lumpy)) (- (- top lt) (:y p))) (- (:y p) (+ top spike_root)))
				;up from the floor, short and broad
				lm (* 2.0 half (+ 0.1 (* 0.3 (cell_hash s 35.0))))
				bm (+ 0.6 (* 0.6 (cell_hash s 36.0)))
				tm (clamp (/ (- (+ floor_at lm) (:y p)) lm) 0.0 1.0)
				up (max (max (- hd (* bm (sqrt tm) lumpy)) (- (:y p) (+ floor_at lm))) (- (- floor_at spike_root) (:y p))))
			(setq o (min down up))))
	o)

;the spikes of both levels of the caves, as those of one may reach past
;halfway to the other
(defun spikes :float (:vec3 place)
	(min (spikes_of place -1.0) (spikes_of place -2.0)))

;the more of a and b, rounded where they are near the same over k, so
;where a tunnel opens out of the rock its lip is worn round, not sharp
(defun soft_max :float (:float a b k)
	(defq h (/ (max (- k (abs (- a b))) 0.0) k))
	(+ (max a b) (* h h k 0.25)))

;how much open water there is at p: the rock, and the caves taken out of
;it, of the point moved, the lips where they open out of it rounded
(defun open_water :float (:vec3 p)
	(soft_max (rock p) (caves (+ p (warp p)) (cave_width p)) lip_round))

;how much water there is at p: the open water, and the spikes of the
;chambers put back, each chamber's moved as the warp moves its middle
(defun water :float (:vec3 p)
	(min (open_water p) (spikes p)))

;how near the caves are, more than 0 in them, for nothing to block their
;ways in and out
(defun cave_near :float (:vec3 p)
	(caves (+ p (warp p)) (cave_width p)))

;the way to the sun, high and a little to one side
(defconst sun_way (vec3 0.35 0.88 0.32))

;how much of the light from a way reaches p, 0 to 1: a place in the rock
;first goes out of it that way, a little, so a place just under a face
;has the light of the face; then a march toward the light to over the
;surface of the water, as far as rock that breaks it, a soft shadow of
;how near the rock comes to the way, k the softness
(defun lit_by :float (:vec3 p way :float k)
	(defq t 0.0 lit 1.0)
	(for (i 0 12)
		(when (> (water (+ p (* way t))) 0.0) (break))
		(setq t (+ t 0.5)))
	(defq top (/ (- (+ surface 20.0) (:y p)) (:y way)) start t)
	(setq t (+ t 0.3))
	(for (i 0 14)
		(when (> t top) (break))
		(defq h (water (+ p (* way t))))
		(when (< h 0.02) (return 0.0))
		(setq lit (min lit (/ (* k h) (- t start)))
			t (+ t (clamp h 0.5 5.0))))
	lit)
