;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a section of the ring as what can be wrecked, lib/wreck/: a
; building of its own, in a frame of its own laid out flat, x the way
; round the ring at its outer face, metres, y up toward the hub from its
; outer face, z along the axis, its middle at x 0 z 0. Its vertex shader,
; ./section_vertex.shader, bends the frame back round onto the ring as
; it turns, so each of its pieces is drawn on the curve, standing or
; thrown, and down in the frame is out from the axis, as the turn pulls.
;
; A thin storey at the bottom, its floor the outer hull, then the decks,
; the last one's floor the inner hull; the walls round each storey the
; hull's sides, a port in each panel, and its ends, the bulkheads to the
; next sections. Each bay of a wall one leaf, each bay square of a floor
; one, boxes of the one mesh, (section-leaf-mesh), lit as the station's
; hull is, ./station_lit.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "apps/demos/fleet/station.inc")
(import "lib/wreck/tree.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

;its outer face's radius, its length round there, half its width along
;the axis, its height; the bays round it and across it, how long and
;wide each is; how thick a wall and a floor; how many storeys and how
;high a deck is, (section-y)
(defq +section_out (+ +ring_radius +ring_half_deep)
	+section_long (/ (* +double_2pi +section_out) (n2d +ring_sections))
	+section_half_wide +ring_half_wide +section_high (* +double_2 +ring_half_deep)
	+section_ni 18 +section_nj 8 +section_bay_x (/ +section_long (n2d +section_ni))
	+section_bay_z (/ (* +double_2 +section_half_wide) (n2d +section_nj)) +section_thick (n2d 0.6)
	+section_x0 (* +section_long +double_-1/2) +section_z0 (neg +section_half_wide)
	+section_floors 4 +section_perim (* 2 (+ +section_ni +section_nj)) +section_n (* +section_ni +section_nj)
	+section_deck (/ (- +section_high +section_thick) (n2d (dec +section_floors)))
	;the building's number, its kind, and what its leaves are of; how far
	;out under its outer face a thing goes before it is let go of, how long
	;a piece a missile flies past, and the turn's pull at its outer face
	+section_id +double_1 +section_kind +double_1 +section_key "panel"
	+section_lost (n2d 600) +section_small +double_3
	+section_gravity (doubles +double_0 (neg (* +ring_turn +ring_turn +section_out)) +double_0))

(defun section-y (j)
	; (section-y j) -> double
	;the bottom of storey j, the last the top: the first as thin as a floor,
	;its floor the outer hull, the rest decks
	(if (= j 0) +double_0 (+ +section_thick (* (n2d (dec j)) +section_deck))))

(defun section-leaf-mesh ()
	; (section-leaf-mesh) -> floats
	;a box a unit across from its corner, ./section_vertex.shader's: each
	;corner where it is, 1, and its face's normal
	(defq out (list) corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			;the face's middle, half out along n from the box's
			(defq mid (nums-add (const (doubles +double_1/2 +double_1/2 +double_1/2)) (nums-scale n +double_1/2))
				ps (map (lambda ((a b))
					(cat (nums-add mid (nums-add (nums-scale u (- a +double_1/2)) (nums-scale v (- b +double_1/2))))
						(const (doubles +double_1)) n)) corners))
			(each (lambda (i) (push out (elem-get ps i)))
				(if (> (vec-dot (vec-cross-3d u v) n) +double_0) '(0 1 2 0 2 3) '(0 2 1 0 3 2))))
		(list (list +station_z +station_x +station_y) (list (nums-scale +station_z +double_-1) +station_x +station_y)
			(list +station_x +station_z +station_y) (list (nums-scale +station_x +double_-1) +station_z +station_y)
			(list +station_y +station_x +station_z) (list (nums-scale +station_y +double_-1) +station_x +station_z)))
	(nums-convert (apply (const cat) out) (floats)))

(defun section-leaf (name lo hi kind)
	; (section-leaf name lo hi kind) -> node
	;a leaf of the tree, a box from lo to hi of the one shape, of a kind of
	;the station's pixel shader's
	(list name '() 0 lo hi '() '() (list +section_key (wreck-inst lo (quat-unity) (nums-sub hi lo) kind +section_id lo
		+double_0 +double_0 +double_0 +double_0))))

(defun section-node (name leaf)
	; (section-node name leaf) -> node
	;a section of the tree of one leaf, nothing hiding a face of it
	(list name '() 0 (elem-get leaf +built_lo) (elem-get leaf +built_hi) (list leaf) '() (list (nums -1 -1 -1 -1 -1 -1))))

(defun section-walls (j)
	; (section-walls j) -> (node ...)
	;storey j's bays of wall, round it as the library has them: along the
	;far side from x0, down the far end, back along the near side and up
	;the near end; the sides with their ports, the ends the bulkheads
	(defq y0 (section-y j) y1 (section-y (inc j))
		x1 (neg +section_x0) z1 +section_half_wide)
	(map! (lambda ()
			(defq c (!))
			(cond
				((< c +section_ni)
					(defq a (+ +section_x0 (* (n2d c) +section_bay_x)))
					(section-node :wall (section-leaf :side (doubles a y0 (- z1 +section_thick)) (doubles (+ a +section_bay_x) y1 z1) +kind_windows)))
				((< c (const (+ +section_ni +section_nj)))
					(defq b (- z1 (* (n2d (- c +section_ni)) +section_bay_z)))
					(section-node :wall (section-leaf :end (doubles (- x1 +section_thick) y0 (- b +section_bay_z)) (doubles x1 y1 b) +kind_hull)))
				((< c (const (+ +section_ni +section_ni +section_nj)))
					(defq a (- x1 (* (n2d (- c +section_ni +section_nj)) +section_bay_x)))
					(section-node :wall (section-leaf :side (doubles (- a +section_bay_x) y0 +section_z0) (doubles a y1 (+ +section_z0 +section_thick)) +kind_windows)))
				(:t (defq b (+ +section_z0 (* (n2d (- c +section_ni +section_ni +section_nj)) +section_bay_z)))
					(section-node :wall (section-leaf :end (doubles +section_x0 y0 b) (doubles (+ +section_x0 +section_thick) y1 (+ b +section_bay_z)) +kind_hull)))))
		'() 0 +section_perim))

(defun section-bays (j)
	; (section-bays j) -> (node ...)
	;storey j's floor over it, a bay square each, x the faster
	(defq y1 (section-y (inc j)) y0 (- y1 +section_thick))
	(map! (lambda ()
			(defq a (+ +section_x0 (* (n2d (% (!) +section_ni)) +section_bay_x)) b (+ +section_z0 (* (n2d (/ (!) +section_ni)) +section_bay_z)))
			(section-node :floor (section-leaf :deck (doubles a y0 b) (doubles (+ a +section_bay_x) y1 (+ b +section_bay_z)) +kind_hull)))
		'() 0 +section_n))

(defun section-tree ()
	; (section-tree) -> (mass (keys names sheets masses snames))
	;the section's mass and its tree made flat, (wreck-tree), how it is
	;cut into storeys and bays, nothing of it seen far off as its own
	(bind '(keys names masses snames) (wreck-tree
		(list (list :mass '() 0 :nil :nil (map! (# (list :storey '() 0 :nil :nil (cat (section-walls (!)) (section-bays (!)))))
			'() 0 +section_floors)))
		(list (list +section_floors +section_perim
			(map! (lambda ()
					(defq c (% (!) +section_n) j (/ (!) +section_n)
						a (+ +section_x0 (* (n2d (% c +section_ni)) +section_bay_x)) b (+ +section_z0 (* (n2d (/ c +section_ni)) +section_bay_z)))
					(list (doubles (+ a (* +section_bay_x +double_1/2)) (- (section-y (inc j)) (* +section_thick +double_1/2))
							(+ b (* +section_bay_z +double_1/2)))
						(doubles +section_bay_x +section_thick +section_bay_z) (doubles a b)))
				'() 0 (* +section_floors +section_n))
			+section_ni +section_nj))))
	(each (# (push %0 (floats))) masses)
	(list (list +section_x0 +section_z0 (neg +section_x0) +section_half_wide +double_0 +section_high +section_kind +section_id)
		(list keys names '() masses snames)))

(defun section-pull (p v)
	; (section-pull p v) -> acceleration
	;what the ring's turn pulls a thing in the frame with: out from the
	;axis, the turn's speed squared and as far out, and across the way it
	;moves, Coriolis, twice the turn's speed; the frame's x round with the
	;turn, y in toward the axis
	(doubles (* (const (* +double_2 +ring_turn)) (second v))
		(neg (+ (* (const (* +ring_turn +ring_turn)) (- +section_out (second p))) (* (const (* +double_2 +ring_turn)) (first v))))
		+double_0))

(defclass Section-wreck (render files ids mesh) (Wreck render ids (first files) (exec `(lambda (key) ,mesh)))
	; (Section-wreck render files ids mesh) -> wreck
	;a section of the ring, its leaves all of the one mesh, made live by
	;(:build)

	(defmethod :land (x0 z0 x1 z1 &optional most) :nil)

	(defmethod :aim_small () +section_small)

	(defmethod :build ()
		; (. section :build) -> section
		;its tree made live, (section-tree): no floor, its ground its outer
		;face, nothing made of it, each thing let go of +section_lost out
		;past it, pulled as the turn pulls, (section-pull)
		(. this :floor :nil +section_lost)
		(. this :gravity +section_gravity (const section-pull))
		(bind '(mass tree) (section-tree))
		(. this :make-tree (list mass) tree))
	)

(defun section-world (at frame angle)
	; (section-world at frame angle) -> doubles
	;a place in a section's frame in the world, frame the station's, (x y
	;z), angle where the section's middle is round now
	(bind '(x y z) frame)
	(defq a (+ angle (/ (first at) +section_out)) r (- +section_out (second at)))
	(nums-add (nums-add (nums-scale x (* r (cos a))) (nums-scale y (* r (sin a)))) (nums-scale z (third at))))

(defun section-frame (at frame angle)
	; (section-frame at frame angle) -> doubles
	;a place in the world in a section's frame, (section-world) undone,
	;round it no more than half the ring either way
	(bind '(x y z) frame)
	(defq px (nums-dot at x) py (nums-dot at y) a (- (atan2 py px) angle))
	(while (> a +double_pi) (setq a (- a +double_2pi)))
	(while (< a (neg +double_pi)) (setq a (+ a +double_2pi)))
	(doubles (* a +section_out) (- +section_out (sqrt (+ (* px px) (* py py)))) (nums-dot at z)))

;module
(export-symbols '(section-leaf-mesh section-world section-frame +section_out +section_long))
(export-classes '(Section-wreck))
(env-pop)
