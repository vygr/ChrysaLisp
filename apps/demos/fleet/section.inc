;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the sections of the ring as what can be wrecked, lib/wreck/:
; each a building of its own, all in the one frame, the ring laid out
; flat, x the way round it at its outer face, metres, from where the
; first section starts, y up toward the hub from its outer face, z along
; the axis, its middle at z 0; section k from x k (section-long) to the
; next. Their vertex shader, ./section_vertex.shader, bends the frame
; back round onto the ring as it turns, so each piece is drawn on the
; curve, standing or thrown, and down in the frame is out from the axis,
; as the turn pulls.
;
; The ring is made of these and nothing else: whole or broken, seen, in
; the sun's maps or met, all is of its leaves' instances, so a section
; hit looks as it did but where it is gone. Whole it is drawn by fewer,
; (section-look), those that could be seen, joined where they are in line
; along the axis; and it is met by a hull of
; the same, (section-solids).
;
; It is a block of hull, ./block.inc, as the ships are built of, its
; storeys: the outer face, its chamfers the walls, then four decks, ports
; down their side walls, then the inner face, its chamfers the walls; lit
; as the station's hull is, ./station_lit.shader, its panels laid as there.
; People stand on it feet out: a hall on the outer face, the decks over it,
; each a passage round the ring with compartments either side,
; ./fittings.inc, blast doors at its ends. A section is of one use, homes,
; gardens, stores, works or control, +section_uses, its tree made once for
; each, (section-bases), and moved round to where each section is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/quaternion.inc")
(import "apps/demos/fleet/station.inc")
(import "./fittings.inc")
(import "lib/wreck/tree.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

;its outer face's radius, its length round there and the ring's, its
;height; the bays round it and across it, how long and wide each is, a
;chamfer as wide as a bay across; how many storeys; and what it is of, a
;block of hull, ./block.inc, laid flat, (section-block): its decks a port panel high each, its collar the
;station's at the ring's middle as long round the outer face, and how
;many panels a bay of a wall of ports and of the outer and inner faces
;is cut into each way, the station's paint's, a port panel half a storey
;high, a hull's +hull_round across
(defq +section_out (+ +ring_radius +ring_half_deep)
	+section_long (/ (* +double_2pi +section_out) (n2d +ring_sections)) +section_high (* +double_2 +ring_half_deep)
	+section_ni 18 +section_nj 10 +section_bay_x (/ +section_long (n2d +section_ni))
	+section_bay_z (/ (* +double_2 +ring_half_wide) (n2d +section_nj))
	+section_round (* +double_2pi +section_out) +section_z0 (neg +ring_half_wide)
	+section_floors 6 +section_perim (* 2 (+ +section_ni +section_nj)) +section_n (* +section_ni +section_nj)
	+section_deck (/ (- +ring_half_deep +ring_chamfer) +double_2)
	;what the compartments of a section are, by its use, and the shapes of
	;all its leaves by their keys
	+section_uses ''((:bridge :quarters :lounge) (:quarters :galley :lounge) (:garden :lounge :galley) (:stores :stores :engine) (:engine :weapons :stores) (:quarters :lounge :garden))
	+section_keys `',(cat (list +block_key) (fit-keys))
	;how far round what is near a place may be laid out from it, one near
	;the start of the ring's frame, one near its end, any other
	+section_ahead `'(,+double_0 ,+section_round) +section_behind `'(,+double_0 ,(neg +section_round)) +section_here `'(,+double_0)
	;its kind; how far out under its outer face a thing goes before it is let go of, how long a piece a missile flies
	;past, and the turn's pull at its outer face
	+section_kind +double_1
	;how much of it round is one solid of its hull, two bays, 9 cm off its
	;curve
	+section_solid (* +section_bay_x +double_2)
	+section_lost (n2d 600) +section_small +double_3
	+section_gravity (doubles +double_0 (neg (* +ring_turn +ring_turn +section_out)) +double_0))

(defun section-block (&optional rooms seed)
	; (section-block [rooms seed]) -> block
	;a section's block of hull, furnished with compartments of the kinds
	;rooms by a seed, or bare, its skin the same either way
	(block-make +section_ni +section_nj +ring_half_wide +ring_half_deep +section_long
		(const (n2d 0.6)) (map! (# (+ +ring_half_deep (* (n2d (- (!) 1)) +section_deck))) '() 0 3) (const (* +collar_long (/ +section_out +ring_radius))) +collar_more
		+kind_windows '(3 1 1) '(2 1 2) (if rooms (fit-rooms rooms seed)) (if rooms (const fit-strip)) (if rooms (const fit-deck))))

;the bays of a section's inner face under its spoke, numbered as its
;cells are, (:anchors): those its width round, at the inner face, and its
;depth along the axis cover
(defun section-spoke-cells ()
	; (section-spoke-cells) -> (p ...)
	(defq half (/ (* +spoke_wide +double_1/2 +section_out) (- +section_out +section_high)) mid (* +section_long +double_1/2)
		deep (* +spoke_deep +double_1/2) base (+ (* +section_perim +section_floors) (* (dec +section_floors) +section_n))
		i0 (n2i (floor (/ (- mid half) +section_bay_x))) i1 (n2i (floor (/ (+ mid half) +section_bay_x)))
		l0 (n2i (floor (/ (- (neg deep) +section_z0) +section_bay_z))) l1 (n2i (floor (/ (- deep +section_z0) +section_bay_z)))
		out (list))
	(times (- (inc l1) l0)
		(defq l (+ l0 (!)))
		(times (- (inc i1) i0) (push out (+ base (* l +section_ni) i0 (!)))))
	out)
(defq +section_spoke `',(section-spoke-cells))

(defun section-world (at frame angle)
	; (section-world at frame angle) -> doubles
	;a place in the ring's frame in the world, frame the station's, (x y
	;z), angle how far the ring has turned now
	(bind '(x y z) frame)
	(defq a (+ angle (/ (first at) +section_out)) r (- +section_out (second at)))
	(nums-add (nums-add (nums-scale x (* r (cos a))) (nums-scale y (* r (sin a)))) (nums-scale z (third at))))

(defun section-look ()
	; (section-look) -> ((key (inst ...)) ...)
	;the first section of the ring as it is drawn while it is whole: its
	;leaves that are seen then, joined, (wreck-join), along the axis alone:
	;round it they bend, and up it a wall's narrow as they go in, so one as
	;tall as two would have its paint laid a hair off theirs
	(block-look (block-storeys (section-block) +double_0 +double_1) '(2)))

(defun section-solids (look)
	; (section-solids look) -> (doubles ...)
	;the first section as what may be met, for a hull, lib/physics/hull.inc:
	;the triangles of the panels of its look, (section-look), bent round as they are
	;drawn, in the station's frame with the ring not turned, those of each
	;+section_solid round together, and its collar's
	(defq solids (map! (const list) '() 0 (const (+ 1 (n2i (ceil (/ +section_long +section_solid)))))))
	(each (lambda (inst)
			(defq at (slice inst +inst_at_first (const (inc +inst_at_last))) dims (slice inst +inst_dims_first (const (inc +inst_dims_last))) spin (wreck-inst-turn inst)
				corners (map! (lambda ()
					(section-world (nums-add at (quat-vec3-rot spin (nums-mul dims (doubles (n2d (logand (!) 1)) (n2d (logand (>> (!) 1) 1)) (n2d (>> (!) 2))))))
						(const `'(,+station_x ,+station_y ,+station_z)) +double_0)) '() 0 8)
				k (if (> (elem-get inst +inst_u0) +ring_half_wide) 0
					(inc (n2i (floor (/ (+ (first at) (* (first dims) +double_1/2)) +section_solid))))))
			(each (# (push (elem-get solids k) (elem-get corners %0)))
				'(0 2 6 0 6 4 1 3 7 1 7 5 0 1 5 0 5 4 2 3 7 2 7 6 0 1 3 0 3 2 4 5 7 4 7 6)))
		(some (# (if (eql (first %0) +block_key) (second %0))) look))
	(map (# (apply (const cat) %0)) (filter (const nempty?) solids)))

(defun section-bases (look)
	; (section-bases look) -> (tree ...)
	;the tree of the first section, made flat, (wreck-tree), for each use of
	;one, +section_uses, how it is cut into storeys and bays, nothing of it
	;seen far off as its own, and as it is drawn while whole, look
	(map (lambda (rooms)
			(defq block (section-block rooms (!)))
			(bind '(keys names masses snames) (wreck-tree
				(list (list :mass '() 0 :nil :nil (block-storeys block +double_0 +double_1)))
				(list (block-cuts block +double_0))))
			(task-slice)
			(each (# (push %0 (floats) (look-floats look))) masses)
			(list keys names '() masses snames))
		+section_uses))

(defun section-tree (k bases)
	; (section-tree k bases) -> (mass tree)
	;section k's mass and its tree, that of the base of its use moved so far
	;round
	(defq x0 (* (n2d k) +section_long))
	(bind '(keys names sheets (flat) snames) (elem-get bases (% k (length bases))))
	(list (list x0 +section_z0 (+ x0 +section_long) +ring_half_wide +double_0 +section_high +section_kind (n2d (inc k)))
		(list keys names sheets (list (wreck-tree-moved flat (doubles x0 +double_0 +double_0) (n2d k))) snames)))

(defun section-pull (p v)
	; (section-pull p v) -> acceleration
	;what the ring's turn pulls a thing in the frame with: out from the
	;axis, as far out as it is by how fast it goes round squared, the turn
	;and its own, and across the way it moves, Coriolis, twice that: just
	;so, so what nothing holds goes straight in the world; the frame's x
	;round with the turn, at the outer face, y in toward the axis
	(defq r (max +double_1 (- +section_out (second p))) round (+ +ring_turn (/ (first v) +section_out)))
	(doubles (/ (* +double_2 round (second v) +section_out) r) (neg (* r round round)) +double_0))

(defclass Section-wreck (render files ids mesh bases) (Wreck render ids (first files) (exec `(lambda (key) (+ ,mesh (ifn (find key ,+section_keys) 0)))))
	; (Section-wreck render files ids mesh bases) -> wreck
	;the sections of the ring, their leaves' shapes the meshes from mesh on,
	;as (hull-meshes), made live by (:build), each of its use's base,
	;(section-bases)
	(def this :bases bases :loosed (list))

	(defmethod :aim_small () +section_small)

	(defmethod :anchors (mass)
		; (. ring :anchors mass) -> (p ...)
		;the cells of a section held from outside it, by the joined rule as
		;in space: its inner face's bays under its spoke, +section_spoke,
		;and each wall cell of its ends whose fellow across the joint, the
		;next section's the same way round, stands; none once it is let go
		;of, (:let_go)
		(enum-bind +mass mass perim floors ni nj)
		(defq d (elem-get mass +mass_det) masses (get :masses this) out (if (find d (get :loosed this)) (list) (cat +section_spoke))
			prev (elem-get (elem-get masses (% (+ d +ring_sections -1) +ring_sections)) +mass_wcells)
			next (elem-get (elem-get masses (% (inc d) +ring_sections)) +mass_wcells))
		(unless (find d (get :loosed this)) (times floors
			(defq row (* (!) perim))
			(times nj
				;the far end's column col from z1 down, the near end's up
				(defq far (+ row ni nj -1 (neg (!))) near (+ row ni ni nj (!)))
				(if (/= (elem-get prev far) -1) (push out near))
				(if (/= (elem-get next near) -1) (push out far)))))
		out)

	(defmethod :foot? (k)
		; (. ring :foot? k) -> :t | :nil
		;does anything of section k that its spoke stands on stand yet
		(enum-bind +mass (elem-get (get :masses this) k) wcells bcells)
		(some (# (/= (elem-get bcells (- %0 (length wcells))) -1)) +section_spoke))

	(defmethod :let_go (k)
		; (. ring :let_go k) -> ring
		;section k held no longer, its spoke broken: what is left of it goes
		;as the turn throws it, whole if it is, in the next step
		(push (get :loosed this) k)
		(enum-bind +mass (elem-get (get :masses this) k) wcells bcells)
		(each (# (if (/= %0 -1) (push (get :fresh this) %0))) (cat wcells bcells))
		this)

	(defmethod :stands (p r hit)
		; (. ring :stands p r hit) -> ((depth way loose) ...)
		;what is there of the sections hit, by their numbers, within r of a
		;place in the ring's frame, how deep and which way from the place,
		;and is it loose, both ways round the ring: their parts standing, and
		;wherever they are the pieces broken off, but one flying
		(defq world (get :world this) recs (get :recs this) x (first p) out (list))
		(each (lambda (dx)
				(each (lambda ((thing depth way))
						(cond
							((defq mass (elem-get (elem-get recs thing) +rec_mass))
								(if (find (elem-get mass +mass_det) hit) (push out (list depth way :nil))))
							((. world :asleep? thing) (push out (list depth way :t)))))
					(. world :near (nums-add p (doubles dx +double_0 +double_0)) r (get :loose_types this))))
			(cond
				((< x r) +section_ahead)
				((> x (- +section_round r)) +section_behind)
				(+section_here)))
		out)

	(defmethod :meets (from way far in)
		; (. ring :meets from way far in) -> :nil | along
		;how far along a way in the ring's frame a shot first meets a piece
		;broken off, or a part standing, but one of those only from in on,
		;where it comes into what was the hull of a section hit, :nil if it
		;does not: a part is met as its box, fuller at a chamfer than it is
		(defq world (get :world this) types (get :loose_types this) hit (. world :cast from way far +double_0 types))
		(cond
			((not hit) :nil)
			((not (elem-get (elem-get (get :recs this) (first hit)) +rec_mass)) (second hit))
			((not in) :nil)
			((>= (second hit) in) (second hit))
			((defq hit (. world :cast (nums-add from (nums-scale way in)) way (- far in) +double_0 types)) (+ in (second hit)))))

	(defmethod :build ()
		; (. ring :build) -> ring
		;each section's tree made live, (section-tree): no floor, its ground
		;its outer face, nothing made of it, each thing let go of
		;+section_lost out past it, pulled as the turn pulls, (section-pull)
		(. this :floor :nil +section_lost)
		(. this :gravity +section_gravity (const section-pull))
		(times +ring_sections
			(bind '(mass tree) (section-tree (!) (get :bases this)))
			(. this :make-tree (list mass) tree))
		;to be drawn before the first step
		(. this :batches))
	)

(defun section-way (way at frame angle)
	; (section-way way at frame angle) -> doubles
	;a way in the ring's frame, at a place in it, in the world: round, in
	;toward the axis and along it there, (section-world)
	(bind '(x y z) frame)
	(bind '(wx wy wz) way)
	(defq a (+ angle (/ (first at) +section_out)) c (cos a) s (sin a))
	(nums-add (nums-add (nums-scale x (neg (+ (* wx s) (* wy c)))) (nums-scale y (- (* wx c) (* wy s)))) (nums-scale z wz)))

(defun section-going (p v frame angle)
	; (section-going p v frame angle) -> (at turn vel round)
	;a thing at a place in the ring's frame, going so there, in the world,
	;(section-world): where it is, how the frame's ways are turned there,
	;how fast it goes, and how fast it turns with the ring and round it
	(defq r (- +section_out (second p)) turns (+ +ring_turn (/ (first v) +section_out)) ways (map (# (section-way %0 p frame angle)) (const `'(,+station_x ,+station_y ,+station_z))))
	(list (section-world p frame angle) (apply (const quat-axes-turn) ways)
		(section-way (doubles (* r turns) (second v) (third v)) p frame angle) (nums-scale (third frame) turns)))

(defun section-clear? (p turn dims)
	; (section-clear? p turn dims) -> :t | :nil
	;is a thing, a box so big turned so at a place in the ring's frame, all
	;of it out past the ring's outer face or off its sides, never to come
	;back to it
	(bind '(x y z) p)
	(when (or (< y +double_0) (> (abs z) +ring_half_wide))
		(bind '(ex ey ez) (reduce (const nums-add) (map (# (nums-abs (nums-scale %0 (* %1 +double_1/2)))) (quat-axes turn) dims)))
		(or (< (+ y ey) +double_0) (> (- (abs z) ez) +ring_half_wide))))

(defun section-frame (at frame angle &optional near)
	; (section-frame at frame angle [near]) -> doubles
	;a place in the world in the ring's frame, (section-world) undone, its
	;x once round from 0, or if near is given the x nearest it
	(bind '(x y z) frame)
	(defq px (nums-dot at x) py (nums-dot at y) a (- (atan2 py px) angle))
	(while (< a +double_0) (setq a (+ a +double_2pi)))
	(while (>= a +double_2pi) (setq a (- a +double_2pi)))
	(defq round (* a +section_out))
	(when near
		(while (> (- round near) (* +section_round +double_1/2)) (setq round (- round +section_round)))
		(while (< (- round near) (* +section_round +double_-1/2)) (setq round (+ round +section_round))))
	(doubles round (- +section_out (sqrt (+ (* px px) (* py py)))) (nums-dot at z)))

;module
(export-symbols '(+section_keys section-block section-look section-bases section-solids section-world section-way section-going section-clear? section-frame +section_out +section_long +section_round +section_high))
(export-classes '(Section-wreck))
(env-pop)
