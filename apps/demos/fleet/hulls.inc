;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station, its stalk and the ships docked at it as what may
; be met, by a shot or by you: each part a hull baked of the mesh it is
; drawn by, lib/physics/hull.inc, so what is seen is what is hit. All of
; it in the station's frame, its axis z, in two worlds: what is held
; still, the solar wings of it moved as the sun does, and what turns with
; the ring, as it is with the ring not turned, asked of a place turned
; back as far, so nothing in it ever moves.
;
; A section of the ring is a hull of its leaves, ./section.inc. One that
; is hit is met no more, (:hit): what is left of it is the wreck's from
; then on, by its parts' boxes, but none of it further out than its hull
; as it was, (:shell).
;
; What has come loose meets the same parts as walls, boxes fixed in the
; world of what it came off, (:walls), as those have no hulls in them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/hull.inc")
(import "apps/demos/fleet/ships.inc")
(import "apps/demos/fleet/frame.inc")
(import "lib/gpu/bolts.inc")

;module
(env-push)

;the numbers of a corner of the station's meshes and of the stalk's; how
;deep a hollow of one is filled, and of a section, all of it; the cells
;of the worlds; which parts turn with the ring
(defq +hulls_vert (+ +station_vert_size 3) +hulls_stalk_vert 7 +hulls_deep +double_1/2 +hulls_full (n2d 1000) +hulls_cell (n2d 100) +hulls_stalk (n2d 300)
	+hulls_turning `'(,+part_hub ,+part_spoke ,+part_armed)
	;which are drums about the station's axis, and how square to it a face
	;of one that is a side is
	+hulls_drums `'(,+part_spindle ,+part_hub ,+part_port) +hulls_side +double_1/2
	+hulls_frame `'(,+station_x ,+station_y ,+station_z))

(defun ring-turned (p turn)
	; (ring-turned p turn) -> doubles
	;a place, or a way, in the station's frame turned about its axis
	(bind '(x y z) p)
	(defq c (cos turn) s (sin turn))
	(doubles (- (* x c) (* y s)) (+ (* x s) (* y c)) z))

(defun drum-walls (solid)
	; (drum-walls solid) -> ((centre turn bound) ...)
	;a solid many sided about its z as boxes, one in from each of its side
	;faces to its axis, as wide as the face, so all of them are the drum
	;and nothing stands out past it, as the corners of one box round it do
	(bind '(lo hi) (vec-bounds-box solid 3))
	(bind '(mx my mz) (nums-scale (nums-add lo hi) +double_1/2))
	(defq faces (list) high (* (- (third hi) (third lo)) +double_1/2))
	(each (lambda (tri)
			(bind '(a b c) (partition tri 3))
			(bind '(nx ny nz) (vec-norm (vec-cross-3d (nums-sub b a) (nums-sub c a))))
			(when (< (abs nz) +hulls_side)
				(defq out (vec-norm (doubles nx ny +double_0)) far (nums-dot out (nums-sub a (doubles mx my mz))))
				(if (< far +double_0) (setq out (nums-scale out +double_-1) far (neg far)))
				;a face's two triangles are of the one way out
				(unless (some (# (> (nums-dot (first %0) out) (const (n2d 0.999)))) faces)
					(bind '(ox oy &ignore) out)
					(defq across (map (# (abs (+ (* (- mx (first %0)) oy) (* (- (second %0) my) ox)))) (list a b c)))
					(push faces (list out far (reduce (const max) across))))))
		(partition solid 9))
	(map (lambda ((out far wide))
			(defq half (* far +double_1/2))
			(list (nums-add (doubles mx my mz) (nums-scale out half))
				(quat-axis-angle +station_z (atan2 (second out) (first out))) (list :box half wide high)))
		faces))

(defun walls-in (frame walls)
	; (walls-in frame walls) -> ((shape (at turn)) ...)
	;walls, each some shapes and the frame they are in, in another frame
	(defq back (frame-back frame) out (list))
	(each (lambda ((shapes on))
			(defq place (frame-on back on))
			(each (# (push out (list %0 place))) shapes))
		walls)
	out)

(defclass Station-hulls (meshes solids ship_mesh skin_mesh wide long) :nil
	; (Station-hulls meshes solids ship_mesh skin_mesh wide long) -> hulls
	;the station of its parts' meshes, (station-meshes), the ring's sections
	;of the first's solids, (section-solids), a ship of its mesh
	;and of the skin of its blocks, that may be shot apart, at each berth,
	;(corvette-berths), and the stalk so wide, from the
	;spindle's top so long down
	(defq still (Hulls +hulls_cell) turning (Hulls +hulls_cell) gone (Hulls +hulls_cell) sections (list) wings (list) skins (list)
		hulls (map (# (Hull (mesh-solids %0 +hulls_vert) +hulls_deep)) meshes) ship (Hull (mesh-solids ship_mesh +hulls_vert) +hulls_deep)
		section (Hull solids +hulls_full) skin (Hull (mesh-solids skin_mesh +hulls_vert) +hulls_deep)
		stalk (nums-convert (bolt-verts 6) (doubles)) round (* wide +double_1/2)
		;the walls of what is still and of what turns, those of each ship
		;but its skin, and of its skin and of a section, whole
		shapes (map (lambda (mesh hull)
				(if (find (!) +hulls_drums) (apply (const cat) (map (const drum-walls) (mesh-solids mesh +hulls_vert))) (. hull :shapes)))
			meshes hulls)
		walls (list) walls_turning (list) berths (list))
	(each (lambda ((mesh model))
			(defq turns (find mesh +hulls_turning) world (if turns turning still) id (. world :put (elem-get hulls mesh) model))
			(if (= mesh +part_solar) (push wings id)
				(push (if turns walls_turning walls) (list (elem-get shapes mesh) (. world :frame id)))))
		(station-parts +hulls_frame +double_0))
	(times +ring_sections
		(defq model (station-turned +hulls_frame (* +double_2pi (/ (n2d (!)) (n2d +ring_sections)))))
		(push sections (list (. turning :put section model) :nil model)))
	(each (lambda (berth)
			(defq model (corvette-model berth))
			(push berths (. still :frame (. still :put ship model)))
			(push skins (list (. still :put skin model) model)))
		(corvette-berths +hulls_frame))
	(setq stalk (nums-mul stalk (apply (const cat) (map (const (lambda (&ignore)
		(doubles round round long +double_1 +double_1 +double_1 +double_1))) (partition stalk +hulls_stalk_vert)))))
	(. still :put (Hull (mesh-solids stalk +hulls_stalk_vert)) (mat4x4-axes +station_x +station_y +station_z (nums-scale +station_z +spindle_half)))
	;the stalk as far down as a piece is let go of
	(push walls (list (list (list (nums-scale +station_z (neg +hulls_stalk)) :nil (list :box round round +hulls_stalk)))
		(list (nums-scale +station_z +spindle_half) (quat-unity))))
	(def this :walls walls :walls_turning walls_turning :berths berths :ship_shapes (. ship :shapes) :skin_shapes (. skin :shapes)
		:section_shapes (list (. section :shape)) :still still :turning turning :gone gone :section section :sections sections :wings wings :skin skin :skins skins)

	(defmethod :walls (frame turns)
		; (. hulls :walls frame turns) -> ((shape (at turn)) ...)
		;all that is always there of the station, and of the ships behind
		;their skins, if not turns, or of what turns with the ring, as walls,
		;(. world :fix), in a frame that is in the station's, or in the
		;ring's not turned; but its solar wings, which move
		(walls-in frame (if turns (get :walls_turning this)
			(cat (get :walls this) (map (# (list (get :ship_shapes this) %0)) (get :berths this))))))

	(defmethod :skin_walls (n frame)
		; (. hulls :skin_walls n frame) -> ((shape (at turn)) ...)
		;the skin of ship n's blocks, whole, as walls in a frame, (:walls)
		(walls-in frame (list (list (get :skin_shapes this) (elem-get (get :berths this) n)))))

	(defmethod :sun (way)
		; (. hulls :sun way) -> hulls
		;the solar wings turned to the sun, its way in the station's frame
		(each (# (. (get :still this) :place %0 (station-wing +hulls_frame (* +double_pi (n2d (!))) way))) (get :wings this))
		this)

	(defmethod :hit (k)
		; (. hulls :hit k) -> hulls
		;section k of the ring met no more, but as what was, (:shell)
		(bind '(id & model) (defq section (elem-get (get :sections this) k)))
		(. (get :turning this) :drop id)
		(elem-set section 0 :nil)
		(elem-set section 1 (. (get :gone this) :put (get :section this) model))
		this)

	(defmethod :hit_ship (n)
		; (. hulls :hit_ship n) -> hulls
		;the skin of ship n's blocks met no more: what is left of them is its
		;wreck's, ./hull_wreck.inc
		(bind '(id &ignore) (defq skin (elem-get (get :skins this) n)))
		(when id
			(. (get :still this) :drop id)
			(elem-set skin 0 :nil))
		this)

	(defmethod :whole ()
		; (. hulls :whole) -> hulls
		;every section of the ring that was hit there again, and every skin
		(each (lambda (skin)
				(unless (first skin) (elem-set skin 0 (. (get :still this) :put (get :skin this) (second skin)))))
			(get :skins this))
		(each (lambda (section)
				(bind '(id was model) section)
				(when was
					(. (get :gone this) :drop was)
					(elem-set section 0 (. (get :turning this) :put (get :section this) model))
					(elem-set section 1 :nil)))
			(get :sections this))
		this)

	(defmethod :meet (from way turn)
		; (. hulls :meet from way turn) -> :nil | t
		;how far of its way, 0 to 1, a line from a place first meets any of
		;it, in the station's frame, the ring turned so far
		(defq a (. (get :still this) :meet from way) b (. (get :turning this) :meet (ring-turned from (neg turn)) (ring-turned way (neg turn))))
		(cond ((not b) (first a)) ((not a) (first b)) ((min (first a) (first b)))))

	(defmethod :near (at r turn)
		; (. hulls :near at r turn) -> :nil | (depth out)
		;how far in r of any of it a place is, of what it is most in, and the
		;way out of that, in the station's frame, the ring turned so far
		(defq a (. (get :still this) :near at r) b (. (get :turning this) :near (ring-turned at (neg turn)) r))
		(cond
			((and b (or (not a) (> (first b) (first a)))) (list (first b) (ring-turned (second b) turn)))
			(a (slice a 0 2))))

	(defmethod :shell (at r turn)
		; (. hulls :shell at r turn) -> :nil | (depth out)
		;how far in r of the sections hit, as they were, a place is, as
		;(:near)
		(if (defq got (. (get :gone this) :near (ring-turned at (neg turn)) r))
			(list (first got) (ring-turned (second got) turn))))

	(defmethod :shell-meet (from way turn)
		; (. hulls :shell-meet from way turn) -> :nil | t
		;how far of its way, 0 to 1, a line from a place first meets the
		;sections hit, as they were, as (:meet)
		(if (defq got (. (get :gone this) :meet (ring-turned from (neg turn)) (ring-turned way (neg turn)))) (first got)))
	)

;module
(export-symbols '(ring-turned +hulls_frame))
(export-classes '(Station-hulls))
(env-pop)
