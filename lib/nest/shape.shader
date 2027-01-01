;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shapes built of parts, how far off one a place is and what it is of
; there: a box, a ball, a rod, put together, cut out of each other, run
; into each other or made hollow, ./names.inc says how one is written.
;
; Each is a list and no code of its own, so a new one is a few numbers
; more, and a cut may be made in one as it goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/quat.shader")
(import "./names.inc")

(defbuffer nest_shapes :float :read)

(defun shape-four :vec4 (:int at)
	(vec4 (elem-get nest_shapes at) (elem-get nest_shapes (+ at 1)) (elem-get nest_shapes (+ at 2)) (elem-get nest_shapes (+ at 3))))

;how far a place is off a gear laid flat, by the tooth it is nearest to: that is
;the sides of one, its top, and the round of it they are on
(defun gear :float (:vec3 p :float radius thick teeth)
	(defq step (/ "6.28318531" teeth) a (atan2 (:z p) (:x p)) near (- a (* step (floor (+ (/ a step) 0.5)))) out (length (:xz p))
		size (/ (* 2.0 radius) teeth) on (vec2 (* out (cos near)) (abs (* out (sin near))))
		side (* 0.94 (- (:y on) (* size +nest_tooth_wide) (* +nest_tooth_lean (- radius (:x on))))))
	(max (min (max side (- (:x on) radius (* size +nest_tooth_out))) (- out radius (* -1.0 size +nest_tooth_in))) (- (abs (:y p)) thick)))

;how far a place on the flat is off a box there, half its size each way
(defun flat-box :float (:vec2 p b)
	(defq d (- (abs p) b))
	(+ (min (max (:x d) (:y d)) 0.0) (length (max d (vec2 0.0)))))

;how far a place is off a wedge: a box cut by the slope from its top at its low z to
;its foot at its high
(defun wedge :float (:vec3 p b)
	(max (box p b) (/ (+ (* (:y p) (:z b)) (* (:z p) (:y b))) (length (:yz b)))))

;a place by the line of a ring laid flat, what is on it turned so many times in the once
;round: how far out and how far up it is as that is turned there, and how much of a way
;there is a way off it, as it winds. What winds is given how round it is, that is taken off it
;after, (part-off): it is off that far out that it is made less, or it is fatter than it was said,
;and than what it is all in
(defun wound :vec3 (:vec3 p :float radius turns)
	(defq out (max (length (:xz p)) 0.001) a (* turns (atan2 (:z p) (:x p))) c (cos a) s (sin a) flat (vec2 (- out radius) (:y p)) steep (/ (* turns (length flat)) out))
	(vec3 (+ (* (:x flat) c) (* (:y flat) s)) (- (* (:y flat) c) (* (:x flat) s)) (/ 1.0 (sqrt (+ 1.0 (* steep steep))))))

;how far a place is off what lies wound round a ring, two strands or a band: by the ring
;all of it is in while that is far off, as by the line in the middle it winds too fast
(defun strands :float (:vec3 p :float radius wide thick turns round)
	(defq all (flat_ring p radius (+ wide thick)))
	(if (> all thick) (return all))
	(defq at (wound p radius turns))
	(+ (* (:z at) (- (length (vec2 (- (abs (:x at)) wide) (:y at))) thick round)) round))

(defun band :float (:vec3 p :float radius wide thick turns round)
	(defq all (flat_ring p radius (+ wide thick)))
	(if (> all thick) (return all))
	(defq at (wound p radius turns))
	(+ (* (:z at) (- (flat-box (:xy at) (vec2 wide thick)) round)) round))

;how far off a square post with so many turns in it, by the rod all of it is in while far off
(defun twist :float (:vec3 p :float wide high turns round)
	(defq all (rod p (* 1.4143 wide) high))
	(if (> all wide) (return all))
	(defq rate (/ (* turns "3.14159265") high) a (* rate (:y p)) c (cos a) s (sin a) steep (* rate (length (:xz p))))
	(max (+ (/ (- (flat-box (vec2 (+ (* (:x p) c) (* (:z p) s)) (- (* (:z p) c) (* (:x p) s))) (vec2 wide)) round) (sqrt (+ 1.0 (* steep steep)))) round) (- (abs (:y p)) high)))

;how far out of the side of a sheet that is so far out of its middle, at the least, as it is
;nowhere steeper than by where it is flat
(defun sheet :float (:vec3 p :float wave out)
	(defq rate (/ "6.28318531" wave) a (* p rate))
	(- (/ (+ (* (sin (:x a)) (cos (:y a))) (* (sin (:y a)) (cos (:z a))) (* (sin (:z a)) (cos (:x a)))) (* 1.7320508f rate)) out))

;how far off a cube with a ninth of each side let through it, so many times over
(defun sponge :float (:vec3 p :float half times)
	(defq off (box p (vec3 half)) side (* 2.0 half))
	(for (n 0 +nest_sponge_most)
		(if (>= (float n) times) (break))
		(defq e (- (abs (- (mod (+ p half) side) (* 0.5 side))) (/ side 6.0)))
		(setq off (max off (- (min (max (:x e) (:y e)) (min (max (:y e) (:z e)) (max (:z e) (:x e)))))) side (/ side 3.0)))
	off)

;how far a place is off where it is in both, the edge between them so soft, sharp for 0
(defun both-off :float (:float a b soft)
	(if (> soft 0.0) (neg (smin (neg a) (neg b) soft)) (max a b)))

;how far a place is out of one plane
(defun plane-off :float (:vec3 p :int at)
	(defq plane (shape-four at))
	(- (dot (:xyz plane) p) (:w plane)))

;how far a place is off what +nest_planes_most planes leave, by the one it is furthest out of. One after the other and not
;in a loop, as a loop in that of the parts is three times as long in the building of every shader that has this
(defun planes-off :float (:vec3 p :int at :float soft)
	(defq off (both-off (plane-off p at) (plane-off p (+ at +nest_plane_size)) soft))
	(setq off (both-off off (plane-off p (+ at (* 2 +nest_plane_size))) soft))
	(setq off (both-off off (plane-off p (+ at (* 3 +nest_plane_size))) soft))
	(setq off (both-off off (plane-off p (+ at (* 4 +nest_plane_size))) soft))
	(setq off (both-off off (plane-off p (+ at (* 5 +nest_plane_size))) soft))
	(setq off (both-off off (plane-off p (+ at (* 6 +nest_plane_size))) soft))
	(both-off off (plane-off p (+ at (* 7 +nest_plane_size))) soft))

;how far a place is off a part that is at so far on in the shapes, below 0 in it
(defun part-off :float (:vec3 p :int at)
	(defq on (shape-four (+ at +nest_part_x)) sizes (shape-four (+ at +nest_part_size_x)) size (:xyz sizes) kind (int (elem-get nest_shapes at)))
	(if (= kind +nest_kind_planes) (return (planes-off p (+ at (int (:x size))) (:y size))))
	(defq q (quatw-back (shape-four (+ at +nest_part_turn_w)) (- p (:xyz on))) out 0.0)
	(cond
		((= kind +nest_kind_ball) (setq out (- (length q) (:x size))))
		((= kind +nest_kind_ellipsoid) (setq out (ellipsoid q size)))
		((= kind +nest_kind_rod) (setq out (rod q (:x size) (:y size))))
		((= kind +nest_kind_cone) (setq out (stood_cone q (:x size) (:z size) (:y size))))
		((= kind +nest_kind_ring) (setq out (flat_ring q (:x size) (:y size))))
		((= kind +nest_kind_gear) (setq out (gear q (:x size) (:y size) (:z size))))
		((= kind +nest_kind_wedge) (setq out (wedge q size)))
		((= kind +nest_kind_strands) (setq out (strands q (:x size) (:y size) (:z size) (:w sizes) (:w on))))
		((= kind +nest_kind_band) (setq out (band q (:x size) (:y size) (:z size) (:w sizes) (:w on))))
		((= kind +nest_kind_twist) (setq out (twist q (:x size) (:y size) (:z size) (:w on))))
		((= kind +nest_kind_sheet) (setq out (sheet q (:x size) (:y size))))
		((= kind +nest_kind_sponge) (setq out (sponge q (:x size) (:y size))))
		(:t (setq out (box q size))))
	(- out (:w on)))

;how far a place is off a shape of parts, and what that is of there
(defun parts-at :vec2 (:vec3 p :int at)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))) off 100000.0 of 0.0 from (+ at +nest_shape_size))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq how (shape-four from) join (int (:y how)) d (part-off p from))
		(cond
			((= join +nest_join_cut)
				(if (and (> (- d) off) (> (:w how) 0.0)) (setq of (:w how)))
				(setq off (both-off off (- d) (:z how))))
			((= join +nest_join_both)
				(if (> d off) (setq of (:w how)))
				(setq off (both-off off d (:z how))))
			((= join +nest_join_shell)
				(if (> (- (+ off (:z how))) off) (setq off (- (+ off (:z how))) of (if (> (:w how) 0.0) (:w how) of))))
			((= join +nest_join_melt)
				(if (< d off) (setq of (:w how)))
				(setq off (smin off d (:z how))))
			((< d off) (setq off d of (:w how))))
		(setq from (+ from +nest_part_size)))
	(vec2 off of))

;how far a place is off a box, 0 in it, by its low corner and its high
(defun box-off :float (:vec3 p lo hi)
	(length (max (max (- lo p) (- p hi)) (vec3 0.0))))

;how far a place is off a solid, and what that is of there: the nearest of those put
;together, then what is cut out of that. One is left out only if the place is out of its
;box, and that is so far off that it changes nothing: as far as what is had, and as much
;more as they are soft, or for a cut as deep as the place is in what it is cut from
(defun solid-at :vec2 (:vec3 p :int at)
	(defq head (shape-four (+ at +nest_shape_size)) adds (int (:x head)) rows (+ adds (int (:y head))) soft (:z head) cut_soft (:w head) row 0 off 100000.0 of 0.0
		begin (+ at +nest_shape_size +nest_solid_size))
	(for (n 0 +nest_solid_looks)
		(if (>= row adds) (break))
		(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)) away (box-off p (:xyz lo) (:xyz hi)))
		(cond
			((and (> away 0.0) (>= away (+ off soft))) (setq row (int (:w lo))))
			(:t (setq row (+ row 1))
				(when (> (:w hi) 0.5)
					(defq got (parts-at p (+ at (int (:w hi)) -1)))
					(if (< (:x got) off) (setq of (:y got)))
					(setq off (if (> soft 0.0) (smin off (:x got) soft) (min off (:x got))))))))
	(setq row adds)
	(for (n 0 +nest_solid_looks)
		(if (>= row rows) (break))
		(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)) away (box-off p (:xyz lo) (:xyz hi)))
		(cond
			((and (> away 0.0) (>= away (- cut_soft off))) (setq row (+ adds (int (:w lo)))))
			(:t (setq row (+ row 1))
				(when (> (:w hi) 0.5)
					(defq got (parts-at p (+ at (int (:w hi)) -1)))
					(if (and (> (- (:x got)) off) (> (:y got) 0.0)) (setq of (:y got)))
					(setq off (both-off off (- (:x got)) cut_soft))))))
	(vec2 off of))

;how far a place is off one that is turned, and what that is of there: near enough by it,
;and never further than it is. In it, what is flat over it or under it, where the next band is
;not so far out, may be the nearest
(defun turned-at :vec2 (:vec3 p :int at)
	(defq bands (int (elem-get nest_shapes (+ at +nest_shape_parts))) from (+ at +nest_shape_size) flat_off (dot (:xz p) (:xz p)) round (sqrt flat_off) off 100000.0 of 0.0 below -1.0)
	(for (n 0 +nest_bands_most)
		(if (>= n bands) (break))
		(defq lo (shape-four from) hi (shape-four (+ from +nest_band_curve)) up (- (clamp (:y p) (:x lo) (:y lo)) (:x lo)) all (- (:y lo) (:x lo))
			out (sqrt (max 0.0 (+ (:z lo) (* up (+ (:w lo) (* up (:x hi))))))) lean (+ (:w lo) (* 2.0 up (:x hi)))
			beside (/ (* (- round out) (+ round out)) (sqrt (+ (* (+ round out) (+ round out)) (* lean lean) 1e-6f)))
			over (- (:y p) (+ up (:x lo))) d (if (= over 0.0) beside (length (vec2 (max 0.0 (- round out)) over))))
		(when (< d 0.0)
			(if (> flat_off below) (setq d (max d (- (:x lo) (:y p)))))
			(if (or (= (+ n 1) bands) (> flat_off (elem-get nest_shapes (+ from +nest_band_size +nest_band_square)))) (setq d (max d (- (:y p) (:y lo))))))
		(if (< d off) (setq off d of (:y hi)))
		(setq below (+ (:z lo) (* all (+ (:w lo) (* all (:x hi))))) from (+ from +nest_band_size)))
	(vec2 off of))

;how far a place is off a shape, of parts, a solid or one that is turned, and what that is of there
(defun shape-at :vec2 (:vec3 p :int at)
	(if (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_turned) (return (turned-at p at)))
	(if (< (elem-get nest_shapes (+ at +nest_shape_parts)) 0.5) (return (solid-at p at)))
	(parts-at p at))
