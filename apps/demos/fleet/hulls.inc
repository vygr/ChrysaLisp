;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station, its stalk and the ships docked at it as what may
; be met, by a shot or by you: each part a hull baked of the mesh it is
; drawn by, lib/physics/hull.inc, so what is seen is what is hit. All of
; it in the station's frame, its axis z, each thing in what it is part of,
; (Hulls): the world of the station, the stalk and each ship; the station
; of its parts, its docks, its solar wings, moved as the sun does, and its
; ring, which turns; the ring of its hub, its sections and its spokes; and
; each vessel of its sections. So a shot nowhere near the station, or a
; ship, asks one bound of all of it, and what moves is placed the once,
; (:moved).
;
; A section of a vessel is a hull of its own, ./vessel.inc, till it is hit,
; (:hit_ship). A section of the ring is a hull of its leaves, ./section.inc. One that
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

;a vessel's section as it is met: its number in its world, :nil if hit,
;its hull, that but for its extras, the frame it is in, does it turn with
;the ring, and its model
(enums +skin 0
	(enum id hull shapes))
;a vessel as it is met: its sections in a space of their own, what that
;is in and its number there, the path of it, as a string, and the frame
;it is in
(enums +home 0
	(enum own in id path frame))
;a section of the ring as it is met: its number in the ring's world, :nil
;if hit, what is left of it then, its number among those gone, and its
;model
(enums +ring_section 0
	(enum id gone model))

;module
(env-push)

;the numbers of a corner of the station's meshes and of the stalk's; how
;deep a hollow of one is filled, and of a section, all of it; the cells
;of the worlds
(defq +hulls_vert (+ +station_vert_size 3) +hulls_stalk_vert 7 +hulls_deep +double_1/2 +hulls_full (n2d 1000) +hulls_cell (n2d 100) +hulls_stalk (n2d 300)
	;how square to the station's axis a face of a drum that is a side is
	+hulls_side +double_1/2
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

(defclass Station-hulls (meshes solids ships wide long &optional hulls_bake) :nil
	; (Station-hulls meshes solids ships wide long [bake]) -> hulls
	;the station of its parts' meshes, (station-meshes), or no station if
	;none, the ring's sections
	;of the first's solids, (section-solids), the vessels, each its
	;design's sections, (vessel-skins), its place, (at turn), does it turn
	;with the ring, and is it part of the station, and the stalk so wide, none if 0, from the spindle's
	;top so long down. (bake solids deep) is asked for each hull's bake,
	;(hull-bake), the same ones in the same order each time, so they can be
	;kept
	(defq hull_of (lambda (solids &optional deep) (Hull solids deep (if hulls_bake (hulls_bake solids deep))))
		world (Hulls +hulls_cell) station (Hulls +hulls_cell) ring (Hulls +hulls_cell) gone (Hulls +hulls_cell)
		station_id :nil ring_id :nil sections (list) skins (list) homes (list) made (list) unturned (station-turned +hulls_frame +double_0)
		hulls (map (# (hull_of (mesh-solids %0 +hulls_vert) +hulls_deep)) meshes)
		section (hull_of solids +hulls_full)
		stalk (nums-convert (bolt-verts 6) (doubles)) round (* wide +double_1/2)
		;the walls of what is still and of what turns
		shapes (map (# (if (= (!) +part_bay) (bay-walls) (apply (const cat) (map (const drum-walls) (mesh-solids %0 +hulls_vert))))) meshes)
		walls (list) walls_turning (list))
	(when (nempty? meshes)
		(each (lambda ((mesh model))
				(defq turns (= mesh +part_hub) in (if turns ring station) id (. in :put (elem-get hulls mesh) model))
				(push (if turns walls_turning walls) (list (elem-get shapes mesh) (. in :frame id))))
			(station-parts +hulls_frame +double_0 (> wide +double_0)))
		(times +ring_sections
			(defq model (station-turned +hulls_frame (* +double_2pi (/ (n2d (!)) (n2d +ring_sections)))))
			(push sections (list (. ring :put section model) :nil model)))
		(setq station_id (. world :put station unturned) ring_id (. station :put ring unturned :round)))
	;each design's hulls made the once
	(each (lambda ((sections place turns &optional part))
			(unless (defq of (some (# (if (eql (first %0) sections) (second %0))) made))
				(push made (list sections (setq of (map (lambda ((runs extras walls))
					(list (hull_of (cat runs extras) +hulls_deep) walls)) sections)))))
			(defq frame (vessel-frame place) own (Hulls +hulls_cell)
				in (cond (turns ring) (part station) (world)))
			(push skins (map (lambda ((hull shapes)) (list (. own :put hull unturned) hull shapes)) of))
			(defq id (. in :put own (frame-model frame)))
			(push homes (list own in id (str (cat (cond (turns (list station_id ring_id)) (part (list station_id)) ('())) (list id))) frame)))
		ships)
	;the station's bounds, of all that has come to be in it
	(when station_id
		(. station :refit ring_id)
		(. world :refit station_id))
	(when (> wide +double_0)
		(setq stalk (nums-mul stalk (apply (const cat) (map (const (lambda (&ignore)
			(doubles round round long +double_1 +double_1 +double_1 +double_1))) (partition stalk +hulls_stalk_vert)))))
		(. world :put (hull_of (mesh-solids stalk +hulls_stalk_vert)) (mat4x4-axes +station_x +station_y +station_z (nums-scale +station_z +spindle_half)))
		;the stalk as far down as a piece is let go of
		(push walls (list (list (list (nums-scale +station_z (neg +hulls_stalk)) :nil (list :box round round +hulls_stalk)))
			(list (nums-scale +station_z +spindle_half) (quat-unity)))))
	(def this :walls walls :walls_turning walls_turning
		:section_shapes (. section :shapes) :world world :station station :ring ring :station_id station_id :ring_id ring_id :turned +double_0
		:gone gone :section section :sections sections :skins skins :homes homes)

	(defmethod :turned (turn)
		; (. hulls :turned turn) -> world
		;all of it, the ring turned so far
		(when (and (get :ring_id this) (/= turn (get :turned this)))
			(. (get :station this) :place (get :ring_id this) (station-turned +hulls_frame turn))
			(def this :turned turn))
		(get :world this))

	(defmethod :walls (frame turns)
		; (. hulls :walls frame turns) -> ((shape (at turn)) ...)
		;all that is always there of the station, if not turns, or of what
		;turns with the ring, as walls,
		;(. world :fix), in a frame that is in the station's, or in the
		;ring's not turned
		(walls-in frame (get (if turns :walls_turning :walls) this)))

	(defmethod :ship_walls (n k frame)
		; (. hulls :ship_walls n k frame) -> ((shape (at turn)) ...)
		;the hull of section k of vessel n, but for its extras, as walls in
		;a frame, (:walls), none if it has been hit
		(enum-bind +skin (elem-get (elem-get (get :skins this) n) k) id shapes)
		(if id (walls-in frame (list (list shapes (elem-get (elem-get (get :homes this) n) +home_frame)))) '()))

	(defmethod :ring_walls (k frame)
		; (. hulls :ring_walls k frame) -> ((shape (at turn)) ...)
		;section k of the ring as walls in a frame in the ring's not turned,
		;(:walls), none if it has been hit
		(if (elem-get (elem-get (get :sections this) k) +ring_section_id)
			(walls-in frame (list (list (get :section_shapes this) (list (const (doubles +double_0 +double_0 +double_0))
				(quat-axis-angle +station_z (* +double_2pi (/ (n2d k) (n2d +ring_sections))))))))
			'()))

	(defmethod :skin_at (at r turn)
		; (. hulls :skin_at at r turn) -> :nil | (n k out)
		;the vessel and its section, met yet, (:hit_ship), or -1 and the
		;ring's, a place is most in of all there is within r of it, and the
		;way out of that, in the station's frame, the ring turned so far; :nil
		;if that is none, or the rest of the station's own
		(when (defq got (. (. this :turned turn) :near at r))
			(bind '(& out &rest path) got)
			(defq in (str (most path)) id (last path))
			(if (eql in (str (list (get :station_id this) (get :ring_id this))))
				(if (defq k (some (# (if (eql (elem-get %0 +ring_section_id) id) (!))) (get :sections this))) (list -1 k out))
				(if (defq n (some (# (if (eql (elem-get %0 +home_path) in) (!))) (get :homes this)))
					(list n (some (# (if (eql (elem-get %0 +skin_id) id) (!))) (elem-get (get :skins this) n)) out)))))

	(defmethod :moved (n place)
		; (. hulls :moved n place) -> hulls
		;vessel n where it is now, (at turn), in the station's frame
		(enum-bind +home (defq home (elem-get (get :homes this) n)) in id)
		(elem-set home +home_frame (defq frame (vessel-frame place)))
		(. in :place id (frame-model frame))
		;the station's bound too, if it is of it
		(unless (eql in (get :world this)) (. (get :world this) :refit (get :station_id this)))
		this)

	(defmethod :hit (k)
		; (. hulls :hit k) -> hulls
		;section k of the ring met no more, but as what was, (:shell)
		(enum-bind +ring_section (defq section (elem-get (get :sections this) k)) id model)
		(. (get :ring this) :drop id)
		(elem-set section +ring_section_id :nil)
		(elem-set section +ring_section_gone (. (get :gone this) :put (get :section this) model))
		this)

	(defmethod :hit_ship (n k)
		; (. hulls :hit_ship n k) -> hulls
		;section k of vessel n met no more: what is left of it is its
		;wreck's, ./hull_wreck.inc
		(defq skin (elem-get (elem-get (get :skins this) n) k) id (elem-get skin +skin_id))
		(when id
			(defq home (elem-get (get :homes this) n))
			(. (elem-get home +home_own) :drop id)
			(. (elem-get home +home_in) :refit (elem-get home +home_id))
			(elem-set skin +skin_id :nil))
		this)

	(defmethod :whole_ship (n)
		; (. hulls :whole_ship n) -> hulls
		;every section of vessel n that was hit there again
		(enum-bind +home (elem-get (get :homes this) n) own in id)
		(each (# (unless (elem-get %0 +skin_id) (elem-set %0 +skin_id (. own :put (elem-get %0 +skin_hull) (station-turned +hulls_frame +double_0))))) (elem-get (get :skins this) n))
		(. in :refit id)
		this)

	(defmethod :whole ()
		; (. hulls :whole) -> hulls
		;every section of the ring that was hit there again, and of each vessel
		(times (length (get :skins this)) (. this :whole_ship (!)))
		(each (lambda (section)
				(enum-bind +ring_section section gone model)
				(when gone
					(. (get :gone this) :drop gone)
					(elem-set section +ring_section_id (. (get :ring this) :put (get :section this) model))
					(elem-set section +ring_section_gone :nil)))
			(get :sections this))
		this)

	(defmethod :meet (from way turn)
		; (. hulls :meet from way turn) -> :nil | t
		;how far of its way, 0 to 1, a line from a place first meets any of
		;it, in the station's frame, the ring turned so far
		(if (defq got (. (. this :turned turn) :meet from way)) (first got)))

	(defmethod :near (at r turn)
		; (. hulls :near at r turn) -> :nil | (depth out)
		;how far in r of any of it a place is, of what it is most in, and the
		;way out of that, in the station's frame, the ring turned so far
		(if (defq got (. (. this :turned turn) :near at r)) (slice got 0 2)))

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
