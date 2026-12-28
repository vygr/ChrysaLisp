;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a ship's hull as what can be wrecked, lib/wreck/: its sections,
; ./vessel.inc, each a mass of its own, in one frame, each held to those
; it touches by the parts that touch, and to nothing else but, a part of the
; station, what that stands on. Nothing pulls on a ship and it has no
; floor: what comes loose drifts off as it was thrown; off what turns with
; the ring, as the turn pulls it. The turrets on it,
; ./turret.inc, or on the station, which has no sections, are no part of it
; till one is shot at or its bay has gone: then it is a mass of its own that
; comes loose, whole, as it is turned then, (:turret_loose).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vessel.inc")
(import "./craft.inc")
(import "./turret.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

;the station and the ships docked at it, as what is loose meets them
(bits +type +type_size
	(bit station))

(defun hull-keys ()
	; (hull-keys) -> (key ...)
	(cat (list +block_key) (fit-keys) +turret_leaves))

;the shapes of its leaves by their keys, in the order of their meshes,
;the kind of a turret come off, how far off a thing is let go of, and how long a piece a
;missile flies past; and the energy cells, that no blast makes dust of, and
;how near one is flown through
(defq +hull_keys `',(hull-keys) +hull_kind +double_1 +hull_lost (n2d 600) +spoke_lost (n2d 1000) +hull_small +double_3 +turret_ids 1000 +turret_out +double_2 +turret_part +double_4 +cell_keys ''(:cell) +pod_keys ''(:craft_pod) +spare_keys ''(:cell :craft_pod) +cell_near +double_8 +scoop_ease +double_4 +scoop_least (n2d 0.05)
	;what comes off a fighter, its number
	+craft_id (n2d 900)
	;one pulled, a spoke, whose frame is at the axis, loses what goes
	;+spoke_lost out from there, further than the ring is;
	;how far off what it takes of others is lost, never: it is let go of
	;by how far from the eye it is; and the most things of a hull
	+taken_lost (n2d 1000000000) +hull_things 0x1000000
	;how much of how fast it met a piece a craft is thrown off it, and 1
	+hull_bounce (n2d 1.3)
	;of what two sections touch by, how many are asked after, and one in
	;how many of those holds them yet
	+links_most 64 +links_hold 8
	;the pull at the foot of a spoke, as built
	+hull_gravity (doubles +double_0 (n2d -9.8) +double_0))

(defun hull-meshes ()
	; (hull-meshes) -> (floats ...)
	;the shapes its leaves are of, in the order of +hull_keys, but its
	;turrets', whose own come after them, *turret_meshes*
	(cat (list (block-leaf-mesh)) (map (const second) (fit-meshes))))

(defun hull-feet (tree ats &optional on_part)
	; (hull-feet tree ats [on_part]) -> ((d p) ...)
	;the part of a vessel nearest each of some places, its section and
	;which wall or bay of that: what stands there stands on it. (on_part) as it
	;goes, the other tasks given a turn by default
	(setd on_part (const task-slice))
	(defq best (map (lambda (&ignore) (list :nil :nil)) ats) least (map (const (lambda (&ignore) (n2d 1000000))) ats))
	(each (lambda (mass)
			(enum-bind +wreck_mass mass secs lohi)
			(defq d (!))
			(times (/ (length secs) +sec_size)
				(on_part)
				(defq p (!) o (* p +lohi_size))
				(when (/= (elem-get secs (+ (* p +sec_size) +sec_leaves)) 0)
					(defq lo (slice lohi o (+ o +lohi_hi_first)) hi (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size)))
					(each (lambda (at far)
							(defq now (vec-dist at (nums-max lo (nums-min hi at))))
							(when (< now far)
								(elem-set least (!) now)
								(elem-set best (!) (list d p))))
						ats least))))
		(elem-get (elem-get tree +vessel_tree_tree) +wreck_tree_masses))
	best)

(defclass Hull-wreck (render files ids mesh) (Wreck render ids (first files) (exec `(lambda (key) (+ ,mesh (ifn (find key ,+hull_keys) 0)))))
	; (Hull-wreck render files ids mesh) -> wreck
	;a ship's hull, its leaves' shapes the meshes from mesh on, what the
	;library asks for far off, of which it has none, the first; made live
	;by (:build)

	;the turrets come off it, each (id up), up the way out from its hull
	(def this :joints '() :held '() :cut (Fset 11) :standing (nums) :were_lost 0 :firm '() :firm_were :nil :to_ask (Fset 11) :turret_ups (list) :opening (list) :turret_mesh (+ mesh (- (length +hull_keys) (length +turret_leaves))))

	(. this :spare +spare_keys)

	(defmethod :aim_small () +hull_small)

	(defmethod :collect (p &optional pods)
		; (. hull :collect p [pods]) -> num
		;the energy cells adrift that are flown through, at a place in its
		;frame, taken, or the fighters' pods: how many
		(. this :take p +cell_near (if pods +pod_keys +cell_keys)))

	(defmethod :scoop (p going far speed dt &optional pods)
		; (. hull :scoop p going far speed dt [pods]) -> hull
		;the energy cells adrift within far of a place in its frame, or the
		;fighters' pods, come to it, to be taken, (:collect): each brought
		;to going, how fast what takes them goes, and toward it, the faster
		;and the harder the nearer it is, speed right by it and hardly at
		;all at far, so many of them thin out as they come, no chain
		(defq recs (get :recs this) mover (. (get :world this) :mover) keys (if pods +pod_keys +cell_keys) ease (min +double_1 (* dt +scoop_ease)))
		(each (lambda (thing)
				(defq rec (elem-get recs thing))
				(and (= (first rec) +rung_leaf) (< (defq off (vec-length (defq way (nums-sub p (. mover :place thing))))) far)
						(> off +double_1) (find (first (first (wreck-groups this rec))) keys)
					(defq near (- +double_1 (/ off far)))
					(. mover :push thing (nums-scale (nums-sub (nums-add going (nums-scale way (/ (* speed (+ +scoop_least (* near near))) off))) (. mover :vel thing))
						(* ease (min +double_1 (+ +double_1/4 near)))))))
			(get :moving this))
		this)

	(defmethod :swallow (p size far k dt &optional torn)
		; (. hull :swallow p size far k dt [torn]) -> num
		;what is loose drawn in to a hole at a place in its frame,
		;(:draw_in), but the energy cells and the fighters' pods, which it
		;can not eat: they stay about it, and fly as it ends. How many it ate
		(. this :draw_in p size far k dt +spare_keys torn))

	(defmethod :leaf_verts (key)
		(if (defq k (find key +turret_leaves)) (elem-get *turret_mesh_corners* k)))

	(defmethod :left? (d)
		; (. hull :left? d) -> :t | :nil
		;does any of section d stand yet: no count of it all, (:standing)
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(or (some (# (/= %0 -1)) wcells) (some (# (/= %0 -1)) bcells)))

	(defmethod :left_boxes (d)
		; (. hull :left_boxes d) -> (:nil | box ...)
		;the boxes, in its frame, of what stands yet of section d, as its
		;world has them, (:aabb); none if it is whole
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(defq world (get :world this) recs (get :recs this) seen (Fset 101) out (list))
		(each (lambda (cells)
				(each (# (unless (or (= %0 -1) (. seen :find %0)) (. seen :insert %0) (push out %0))) cells))
			(list wcells bcells))
		(if (and (nempty? out) (/= (first (elem-get recs (first out))) +rung_mass))
			(map (# (. world :aabb %0)) out)
			'()))

	(defmethod :there? (d p)
		; (. hull :there? d p) -> :t | :nil
		;does part p of section d, (hull-feet), stand yet
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(defq walls (length wcells))
		(/= (if (< p walls) (elem-get wcells p) (elem-get bcells (- p walls))) -1))

	(defmethod :through? ()
		; (. hull :through?) -> :t | :nil
		;is it whole from end to end yet, as a spoke is: has every storey of
		;each of its sections a wall standing, all that joins one to the next
		(not (some! (lambda (mass)
				(enum-bind +mass mass perim floors wcells)
				(some! (lambda ()
						(defq from (* (!) perim))
						(not (some! (# (/= %0 -1)) (list wcells) :nil from (+ from perim))))
					'() :nil 0 floors))
			(list (get :masses this)) :nil 0 (length (get :joints this)))))

	(defmethod :firm? (d p)
		; (. hull :firm? d p) -> :t | :nil
		;does part p of section d stand, and where the ring's turn pulls,
		;is there a way from it, by what stands, to what is no part of it,
		;(:firm_up)
		(and (. this :there? d p) (or (empty? (get :firm this)) (/= (elem-get (elem-get (get :firm this) d) p) 0))))

	(defmethod :firm_up ()
		; (. hull :firm_up) -> hull
		;of a hull the ring's turn pulls, which parts of each section are
		;held by what is no part of it, (:build), or by those of another that
		;are, from there on as far as it goes: so a length of it cut at both
		;ends is held by none, though its sections have each other. Those of
		;which more or fewer are than were are to be asked again
		(when (get :pull this)
			(defq masses (get :masses this) firm (map (const (lambda (&ignore) :nil)) (get :joints this)) counts (map (const (lambda (&ignore) 0)) firm)
				joints (map (# (. %0 :tolist)) (get :joints this)) more :t)
			(while more
				(setq more :nil)
				(each (lambda (js)
						(defq d (!) anchors (list))
						(enum-bind +mass (elem-get masses d) perim floors wcells bcells ni nj)
						(each (# (each (# (push anchors %0)) (elem-get %0 d))) (get :held this))
						(each (lambda ((p on))
								(if (some (lambda ((e q)) (and (defq got (elem-get firm e)) (/= (elem-get got q) 0))) on) (push anchors p)))
							js)
						(defq got (wreck-joined-cells perim floors wcells bcells ni nj anchors) n (reduce (const +) got 0))
						(when (or (not (elem-get firm d)) (> n (elem-get counts d)))
							(if (> n (elem-get counts d)) (setq more :t))
							(elem-set firm d got)
							(elem-set counts d n)))
					joints))
			(each (# (unless (eql %0 %1) (. (get :to_ask this) :insert (!)))) counts (ifn (get :firm_were this) (map (const (lambda (&ignore) -1)) counts)))
			(def this :firm firm :firm_were counts))
		this)

	(defmethod :anchors (mass)
		; (. hull :anchors mass) -> (p ...)
		;the parts of a section held from outside it: each that touches a
		;part of another section, (section-joints), while one it touches
		;stands, and what is held by what is no part of it, (:build); if
		;none does, it is cut off, all that is left of it, and of a ship
		;what is left stands as it is, adrift, but where the ring's turn
		;pulls it, it goes; and none of a turret's, which is loose. So is
		;one of a ship with less than half of it held yet by those, an
		;engine all but a stub of its pylon, kept in :cut, (:cut_off): it
		;goes whole, never in pieces
		(enum-bind +mass mass perim floors wcells bcells ni nj det)
		(defq joints (get :joints this) out (list))
		(when (< det (length joints))
			(each (lambda ((p on))
					(and (. this :there? det p) (some (lambda ((d q)) (. this :firm? d q)) on) (push out p)))
				(. (elem-get joints det) :tolist))
			(each (# (setq out (cat out (elem-get %0 det)))) (get :held this))
			(when (and (nempty? out) (empty? (get :held this)) (not (get :pull this))
					(< (* 2 (reduce (const +) (wreck-joined-cells perim floors wcells bcells ni nj out) 0)) (. this :standing det)))
				(. (get :cut this) :insert det)
				(clear out))
			(and (empty? out) (not (get :pull this)) (times (+ (length wcells) (length bcells)) (push out (!)))))
		out)

	(defmethod :reached (p far)
		; (. hull :reached p far) -> (d ...)
		;its sections a blast at a place in its frame, reaching so far, may
		;touch, by their boxes
		(defq out (list) details (get :details this))
		(times (length (get :joints this))
			(bind '(&optional lo hi) (ifn (elem-get (elem-get details (!)) +det_box) '()))
			;none of one gone its own way, (:part)
			(and lo (< (vec-dist p (nums-max lo (nums-min hi p))) far) (push out (!))))
		out)

	(defmethod :stands (p r)
		; (. hull :stands p r) -> :nil | (depth out)
		;how far in r of what is left of it a place in its frame is, of what
		;it is most in, and the way out: its parts standing and the pieces
		;at rest, none that flies
		(defq world (get :world this) recs (get :recs this) most +double_0 out :nil)
		(each (lambda ((thing depth way))
				(and (> depth most) (or (elem-get (elem-get recs thing) +rec_mass) (. world :asleep? thing))
					(setq most depth out way)))
			(. world :near p r (get :loose_types this)))
		(if out (list most (nums-scale out +double_-1))))

	(defmethod :adrift (p r least)
		; (. hull :adrift p r least) -> :nil | (thing depth out)
		;the piece on the move, least long at the least, a ball of r at a
		;place in its frame is most in, how far, and the way out
		(defq recs (get :recs this) moving (get :moving this) got :nil)
		(each (lambda ((thing depth way))
				(and (or (not got) (> depth (second got))) (>= (reduce (const max) (elem-get (elem-get recs thing) +rec_dims)) least) (find thing moving)
					(setq got (list thing depth (nums-scale way +double_-1)))))
			(. (get :world this) :near p r (get :loose_types this)))
		got)

	(defmethod :bumped (thing at out vel mass)
		; (. hull :bumped thing at out vel mass) -> :nil | (vel closing)
		;a piece, (:adrift), met at a place by what goes so and is so heavy,
		;out the way off it: how that goes then, thrown off it a little, and
		;how fast they closed, the piece knocked and turned as much; :nil if
		;they part as it is
		(defq mover (. (get :world this) :mover) dims (elem-get (elem-get (get :recs this) thing) +rec_dims) heavy (. mover :mass thing)
			arm (nums-sub at (. mover :place thing)) round (slice (elem-get (get :spins mover) thing) +whirl_rate_first +whirl_turn_first) across (vec-cross-3d arm out)
			;how far out its mass is, squared, as the box it is
			gyre (* (nums-dot dims dims) (const (/ +double_1 (n2d 18))))
			closing (nums-dot out (nums-sub (nums-add (. mover :vel thing) (vec-cross-3d round arm)) vel)))
		(when (and (> closing +double_0) (> heavy +double_0))
			(defq knock (/ (* closing +hull_bounce) (+ (/ +double_1 mass) (/ (+ +double_1 (/ (nums-dot across across) gyre)) heavy))))
			(. mover :push thing (nums-scale out (/ (neg knock) heavy)))
			(. mover :spin thing (nums-scale across (/ (neg knock) (* heavy gyre))))
			(list (nums-add vel (nums-scale out (/ knock mass))) closing)))

	(defmethod :let_go (n)
		; (. hull :let_go n) -> hull
		;the n'th of what holds it, (:build), gone, and what that held asked
		;again if it is held yet, (:stepping)
		(each (# (if (nempty? %0) (. (get :to_ask this) :insert (!)))) (elem-get (get :held this) n))
		(elem-set (get :held this) n (map (const (lambda (&ignore) '())) (get :joints this)))
		(def this :were_lost -1)
		this)

	(defmethod :build (tree &optional pull boxes)
		; (. hull :build tree [pull boxes]) -> hull
		;its sections made live, (vessel-tree), if it has any, pulled as
		;pull says, (. wreck :gravity), if at all, and held by what is no
		;part of it wherever a part of it is in one of some boxes,
		;(vessel-held)
		(. this :floor :nil (if pull +spoke_lost +hull_lost))
		(. this :gravity (if pull +hull_gravity (const (doubles +double_0 +double_0 +double_0))) pull)
		(when (and tree (nempty? (first tree)))
			(defq joints (third tree))
			(def this :joints joints :held (map (# (vessel-held tree %0)) (ifn boxes '())) :standing (apply (const nums) (map (# (length (. %0 :tolist))) joints)))
			(. this :make-tree (first tree) (second tree))
			;none stands on another, all are held by their joints
			(each (# (elem-set %0 +mass_low :nil)) (get :masses this)))
		(. this :batches))

	(defmethod :turret_loose (row type places vel spin &optional from)
		; (. hull :turret_loose row type places vel spin [from]) -> hull
		;the turret of a row of its host's table come off it, whole, its
		;base, its house and its guns at places, (at turn) each, as they are
		;now, so fast and turning so; drawn with what came from from, if it
		;did, (. wreck :take_loose), row then one no other host's has
		(defq id (n2d (+ +turret_ids row)))
		(bind '(ms tree) (turret-tree type places id +hull_kind))
		(push (get :turret_ups this) (list id (quat-vec3-rot (second (first places)) +battery_y)))
		(defq d (length (get :masses this)) froms (get :froms this))
		(when from
			(while (< (length froms) d) (push froms :nil))
			(push froms from))
		(. this :make-tree ms tree)
		(defq thing (first (elem-get (elem-get (get :masses this) d) +mass_wcells)))
		(wreck-wake this thing (elem-get (get :recs this) thing) vel spin)
		this)

	(defmethod :craft_loose (parts)
		; (. hull :craft_loose parts) -> hull
		;what came off a fighter, ((leaf vel) ...), (. fighter :shed), in its
		;frame, each loose, a leaf from the start, tumbling
		(each (lambda ((leaf vel))
				(defq d (length (get :masses this)))
				(bind '(ms tree) (loose-tree (list leaf) +craft_id +hull_kind))
				(. this :make-tree ms tree)
				(defq thing (first (elem-get (elem-get (get :masses this) d) +mass_wcells)) rec (elem-get (get :recs this) thing))
				(wreck-wake this thing rec vel)
				(wreck-tree-break this thing rec :nil))
			parts)
		this)

	(defmethod :takes ()
		; (. hull :takes) -> hull
		;it takes what comes loose of all the others, (:joins), in the
		;world's frame, wherever that goes
		(. this :floor :nil +taken_lost))

	(defmethod :joins (loose n frame &optional whole moves of)
		; (. hull :joins loose n frame [whole moves of]) -> hull
		;number n, in a frame of the world's, one of that world: what comes
		;loose of it is to be given to loose, (:takes), by (. wreck
		;:take_loose), and what stands of it is a wall to all of that, a
		;section whole, whose hull is one already, only if whole; and moves,
		;is it one that moves, and of the thing in there it is, that what
		;meets it knocks, (. wreck :stand_in)
		(. this :beside loose)
		(. this :stand_in (get :world loose) (* n +hull_things) frame +type_station whole moves of))

	(defmethod :vessel (at)
		; (. hull :vessel at) -> thing
		;a thing of its world of no body of its own, moved by the app, that
		;walls may be of, (:walls) (:joins): a ship, knocked by what meets
		;those
		(. (get :world this) :add :vessel (cat at) :nil :type +type_station
			:spin (doubles +double_0 +double_0 +double_0 +double_1 +double_0 +double_0 +double_0) :kinematic :t))

	(defmethod :walls (key walls &optional held)
		; (. hull :walls key walls [held]) -> hull
		;what stands round it, ((shape (at turn)) ...), in its frame, for
		;what comes loose to be knocked off, met by nothing else of it, let
		;go of by its key, (:unwall); or of a thing in there, a ship, that
		;what meets them knocks, (at spin thing moves), held, all of them in
		;that one frame, moved as those are changed if it moves, (:walls_move)
		(bind '(&optional at_held spin of moves &ignore) (ifn held '()))
		(each (lambda ((shape (at turn)))
				(. (get :world this) :fix key :ground (ifn at_held at) shape :turn (if spin :nil turn) :spin spin :still (not moves)
					:type +type_station :mask (get :loose_types this) :of of))
			walls)
		this)

	(defmethod :at_wall? (at r)
		; (. hull :at_wall? at r) -> :t | :nil
		;is a ball in any of the walls there are, (:walls)
		(nempty? (. (get :world this) :near at r +type_station)))

	(defmethod :walls_move (key moves)
		; (. hull :walls_move key moves) -> hull
		;walls held, (:walls), are to move from now on, or not
		(defq world (get :world this) collide (. world :collide))
		(each (# (. collide :still %0 (not moves))) (ifn (. (get :fixed world) :find key) '()))
		this)

	(defmethod :unwall (key)
		; (. hull :unwall key) -> hull
		;walls gone, (:walls)
		(. (get :world this) :unfix key)
		this)

	(defmethod :links ()
		; (. hull :links) -> ((d e ((p q) ...)) ...)
		;each two of its sections that touch, and the parts they do by, of
		;its joints, no more than +links_most of them, from all along it,
		;made the first time they are asked for
		(unless (get :linked this)
			(defq links (list))
			(each (lambda (joints)
					(defq d (!) on_to (Fmap 11))
					(each (lambda ((p on))
							(each (lambda ((e q))
									(when (< d e)
										(unless (defq pairs (. on_to :find e)) (. on_to :insert e (setq pairs (list))) (push links (list d e pairs)))
										(push pairs (list p q))))
								on))
						(. joints :tolist)))
				(get :joints this))
			(def this :linked (map (lambda ((d e pairs))
					(defq step (/ (+ (length pairs) (dec +links_most)) +links_most))
					(list d e (filter (lambda (&) (= (% (!) step) 0)) pairs)))
				links)))
		(get :linked this))

	(defmethod :cut_off ()
		; (. hull :cut_off) -> ((d ...) ...)
		;the sections with nothing standing between them and the most of it,
		;those yet joined to each other together: the biggest, of the most
		;parts standing, is the ship yet, and not of them; or of what is held
		;by what is no part of it, (:build), those with one that is yet, if
		;any. Any two hold by no less than one in +links_hold of what they
		;touched by, less snaps
		(defq group (map! (const !) '() 0 (length (get :joints this))) counts (map (# (. this :standing %0)) group))
		(each (lambda ((d e pairs))
				(defq a (elem-get group d) b (elem-get group e))
				(defq need (inc (/ (length pairs) +links_hold)))
				(and (/= a b) (not (. (get :cut this) :find d)) (not (. (get :cut this) :find e)) (some (lambda ((p q)) (and (. this :there? d p) (. this :there? e q) (= (-- need) 0))) pairs)
					(setq group (map (# (if (= %0 b) a %0)) group))))
			(. this :links))
		(defq out (list) sums (list) names (list))
		(each (lambda (g n)
				(when (> n 0)
					(unless (defq i (find g names)) (setq i (length names)) (push names g) (push out (list)) (push sums 0))
					(push (elem-get out i) (!)) (elem-set sums i (+ (elem-get sums i) n))))
			group counts)
		(cond
			((empty? out) out)
			((nempty? (get :held this))
				(filter (lambda (ds) (notany (# (. this :held? %0)) ds)) out))
			(:t (defq big (find (reduce (const max) sums) sums))
				(filter (lambda (&) (/= (!) big)) out))))

	(defmethod :held? (d)
		; (. hull :held? d) -> :t | :nil
		;is a section held yet by what is no part of it, (:build)
		(some (lambda (held)
				(defq parts (elem-get held d))
				(and (nempty? parts) (>= (length (filter (# (. this :there? d %0)) parts)) (inc (/ (length parts) +links_hold)))))
			(get :held this)))

	(defmethod :part (ds other)
		; (. hull :part ds other) -> other
		;those of its sections made another hull's, (. wreck :give), new,
		;built of nothing, joined as they were, and held by nothing else
		(. this :give ds other)
		(def other :joints (get :joints this) :linked (. this :links) :held '()
			:standing (cat (get :standing this)))
		other)

	(defmethod :stepping ()
		; (. hull :stepping) -> hull
		;a section that has lost a part another was held by, that one's
		;parts looked at again, those held no longer let go of; and
		;the parts of each turret come apart, (:turret_opened), meet all
		;there is again once none of them is in another
		(when (/= (defq lost (get :losses this)) (get :were_lost this))
			(def this :were_lost lost)
			(each (lambda (mass joints was)
					(defq d (!) now (reduce (lambda (n (p &ignore)) (if (. this :there? d p) (inc n) n)) (. joints :tolist) 0))
					(when (/= now was)
						(elem-set (get :standing this) d now)
						(each (lambda ((p on)) (each (lambda ((e q)) (. (get :to_ask this) :insert e)) on)) (. joints :tolist))))
				(get :masses this) (get :joints this) (get :standing this))
			(. this :firm_up)
			(each (lambda (e)
					(defq mass (elem-get (get :masses this) e) held (wreck-joined this mass :t))
					(enum-bind +mass mass wcells bcells)
					(each (lambda (cells at)
							(each (lambda (c) (and (/= c -1) (= (elem-get held (+ at (!))) 0) (push (get :fresh this) c))) cells))
						(list wcells bcells) (list 0 (length wcells))))
				(. (get :to_ask this) :tolist))
			(. (get :to_ask this) :empty))
		(when (nempty? (get :opening this))
			(defq world (get :world this) mover (. world :mover) moving (get :moving this))
			(def this :opening (filter (lambda (parts)
					(defq here (filter (# (find %0 moving)) parts)
						in (some (lambda (a)
							(some (lambda ((b &ignore)) (and (/= a b) (find b here)))
								(. world :within (. world :bound a) (. mover :place a) +type_part :nil (. mover :turned a)))) here))
					(unless in (each (# (. world :mask %0 +collide_all)) here))
					in)
				(get :opening this))))
		this)

	(defmethod :turret_opened (parts up)
		; (. hull :turret_opened parts up) -> hull
		;the parts of a turret just come apart, up the way up it had as it
		;stood, sent along its own axis as it is now turned: its base, faster
		;its house, and faster still a gun over it, or two as fast as the
		;house and out either side of it, all as fast across the axis; and
		;meeting nothing loose till each is clear of the others, (:stepping),
		;so none goes through another
		(defq world (get :world this) mover (. world :mover) recs (get :recs this) lead (first parts)
			q (. mover :turned lead))
		(enum-bind +rec (elem-get recs lead) lay)
		(defq axis (quat-vec3-rot (if lay (quat-mul q (quat-conj (second lay))) q) up)
			mean (nums-scale (reduce (# (nums-add %0 (. mover :vel %1))) parts (const (doubles +double_0 +double_0 +double_0))) (/ +double_1 (n2d (length parts))))
			mean (nums-sub mean (nums-scale axis (nums-dot mean axis)))
			;which storey each is of, and the guns if two, and the way from the
			;one to the other
			storeys (map (# (turret-leaf-storey (elem-get (elem-get (elem-get recs %0) +rec_slot) +slot_name))) parts)
			guns (filter (# (= (elem-get storeys (find %0 parts)) +storey_guns)) parts) side :nil)
		(when (= (length guns) 2)
			(setq side (nums-sub (. mover :place (first guns)) (. mover :place (second guns)))
				side (nums-scale (vec-norm (nums-sub side (nums-scale axis (nums-dot side axis)))) +turret_part)))
		(each (lambda (thing storey)
				(defq rung (if side (min storey +storey_house) storey)
					want (nums-add mean (nums-scale axis (+ +turret_out (* (n2d rung) +turret_part)))))
				(and side (= storey +storey_guns)
					(setq want ((if (= thing (first guns)) nums-add nums-sub) want side)))
				(. mover :push thing (nums-sub want (. mover :vel thing)))
				(. world :mask thing (bit-mask +type_ground +type_whole +type_station)))
			parts storeys)
		(push (get :opening this) parts)
		this)

	(defmethod :blast (at &optional far)
		; (. hull :blast at [far]) -> broke
		;as the library's; but a turret it opens comes apart so none of it
		;goes through another, (:turret_opened); and what of a turret it
		;throws goes out from what the turret stood on, +turret_out at least,
		;never into it, where it would be seen no more nor shot
		(defq recs (get :recs this) mover (. (get :world this) :mover)
			;by their records, as a part may take the number of what it was of
			was (map (# (elem-get recs %0)) (get :moving this)) broke (.super this :blast at far))
		(each (lambda ((id up))
				(defq parts (filter (# (= (elem-get (elem-get recs %0) +rec_id) id)) (get :moving this))
					opened (filter (# (and (= (elem-get (defq rec (elem-get recs %0)) +rec_rung) +rung_leaf) (not (find rec was)))) parts))
				(if (nempty? opened) (. this :turret_opened opened up))
				(when (nempty? parts)
					(defq out (reduce (# (min %0 (nums-dot (. mover :vel %1) up))) parts +turret_out))
					(if (< out +turret_out) (each (# (. mover :push %0 (nums-scale up (- +turret_out out)))) parts))))
			(get :turret_ups this))
		broke)

	(defmethod :hull_draws (vals pvals pics files turret_files &optional seen from)
		; (. hull :hull_draws vals pvals pics files turret_files [seen from]) -> (draws turret_draws)
		;this frame's draws of it, (:draws), its turrets' by shaders of
		;their own, as their shapes are the station's; of what stands only
		;what (seen lo hi) says is seen, a box in its own frame. Apart, so an
		;app can have all it draws by the one pair of shaders together: each
		;change of pair is its inputs packed again
		(defq turrets_from (get :turret_mesh this))
		(defq hulls (list) turrets (list))
		(each (# (if (>= (first (first %0)) turrets_from) (push turrets (push (most %0) turret_files)) (push hulls %0)))
			(. this :draws vals pvals pics files files seen :nil from))
		(list hulls turrets))
	)

;module
(export-symbols '(+hull_keys +cell_keys hull-meshes hull-feet))
(export-classes '(Hull-wreck))
(env-pop)
