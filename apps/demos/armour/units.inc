;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the mechs and tanks about its city, each a machine of its own
; on bones, mech.inc and tank.inc: where it is, how it faces, where it
; looks, moved on each frame and drawn.
;
; Units are drawn all together, an instance of its mesh for each bone,
; mech_vertex.shader, so each mesh is one draw however many have it, and
; one shot off a machine is an instance less. Each is a thing of a small
; world of theirs, lib/physics, on the flat, with the walker in it, so
; none goes through another, and a squad schools, (. world :flock). Where
; each goes is its pilot's, pilot.inc.
;
; A shot meets the boxes of a unit's bones, (. units :aim). Each has so
; many hit points, one a bolt of the walker's, *unit_tough*, scorched the
; more the fewer are left, and with none left it flies apart, (. units
; :burst), each bone a piece flung up, tumbling, bouncing and coming to
; rest, there for a while.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/rig/gait.inc")
(import "lib/physics/world.inc")
(import "./mech.inc")
(import "./tank.inc")

;module
(env-push)

;what is in their world: the squads' mechs, the others, and the walker
(bits +unit_type 0 (bit squad machine walker))

;a make of a machine, (. units :add): its kind, its key, what (mech-make)
;or (tank-make) gave, mech.inc, its first mesh's id and each mesh's box;
;a piece of one blown up, (. units :burst): its mesh's id, where it is,
;its turn, its velocity, the axis it spins on and how fast, its hash, its
;paint, (tail-tone), when it was blown off and its box, (lo hi)
(enums +make 0
	(enum kind key made id boxes))
(enums +piece 0
	(enum id at turn vel axis rate hash tail born box))

;how high a mech lifts its feet, and how near one ahead a unit waits; how
;far round a mech's body turns from its legs; how fast a mech's beacon
;turns, a second, how far down its beam looks, and where its lamp is on it
(defq +unit_lift (n2d 1.1) +unit_room (n2d 17) +unit_twist +double_2
	;how big each design of a mech, a tank and the walker are to each other,
	;and how heavy, and what they are; how far one of a squad sees the rest
	*unit_wide* (map (const n2d) '(2.2 3.5 4.2 4.5)) *unit_heavy* (list +double_1 +double_3 +double_5 +double_8)
	+walker_wide (n2d 4.2) +unit_mates (n2d 70) +unit_shove +double_8 +unit_eye +double_7
	+unit_spin (n2d 7.5) +unit_beam (doubles +double_0 (n2d -0.25) +double_-1) +unit_lamp (doubles +double_0 (n2d 0.3) +double_0)
	;how many bolts of the walker's each takes: 30 for each missile of its
	;that does the same, so a full charge of the guns, 33 of them, is one
	;missile, a few going wide; one a small mech, three a middling, six a
	;big; and a tank by its paint, +tank_paints, a black one five, a white
	;one three
	*unit_tough* (map (const n2d) '(30 90 180)) *tank_tough* (map (const n2d) '(150 90))
	;how high a unit's middle is, about, and how near it a shot may be to
	;hit it, and to a piece of one; how far aside each stands from the
	;last; how much bigger its bones' boxes are than they are
	+unit_middle +double_5 +unit_reach (n2d 8.5) +unit_bit +double_6 +unit_aside (n2d 0.02) +unit_margin (n2d 0.25)
	;one blown up: how fast its pieces fly out, and up at least and how
	;much more, how fast they tumble, what pulls them down, how much of it
	;one keeps as it bounces and how slow it rests, how high its middle is
	;over what it lies on, and how long it is there
	+bit_out (n2d 11) +bit_up +double_6 +bit_more (n2d 12) +bit_turn +double_5 +bit_fall (doubles +double_0 (n2d -20) +double_0)
	+bit_keeps (n2d 0.35) +bit_slow +double_2 +bit_high (n2d 0.75) +bit_life (n2d 45)
	;the paints, first and second, one pair a machine by its seed, or by
	;its squad, till there are teams: a mech red, green, yellow,
	;cyan, blue or magenta, a tank black or white
	+mech_paints ''((0.78 0.03 0.02 0.07 0.07 0.08) (0.03 0.55 0.06 0.07 0.07 0.08) (0.88 0.66 0.02 0.07 0.07 0.08)
		(0.02 0.62 0.70 0.07 0.07 0.08) (0.03 0.10 0.78 0.07 0.07 0.08) (0.72 0.03 0.55 0.07 0.07 0.08))
	+tank_paints ''((0.025 0.025 0.03 0.16 0.16 0.17) (0.84 0.84 0.85 0.05 0.05 0.06)))

(defun unit-near (a)
	; (unit-near a) -> double
	;an angle, half a turn either way at most
	(- a (* +double_2pi (floor (+ (/ a +double_2pi) +double_1/2)))))

(defun unit-toward (from to most)
	; (unit-toward from to most) -> double
	;an angle turned toward another by no more than most
	(defq off (unit-near (- to from)))
	(unit-near (+ from (max (neg most) (min most off)))))

(defun ray-box (o d lo hi most)
	; (ray-box o d lo hi most) -> :nil | along
	;how far along a way d from o it meets the box lo to hi, if it does
	;before most
	(defq near +double_0 far most)
	(each (lambda (a)
			(defq oa (elem-get o a) da (elem-get d a) la (elem-get lo a) ha (elem-get hi a))
			(cond
				((< (abs da) (const (/ +double_1 (n2d 1000000)))) (if (or (< oa la) (> oa ha)) (setq far +double_-1)))
				(:t (defq s0 (/ (- la oa) da) s1 (/ (- ha oa) da))
					(setq near (max near (min s0 s1)) far (min far (max s0 s1))))))
		'(0 1 2))
	(if (<= near far) near))

(defun mesh-box (mesh)
	; (mesh-box mesh) -> (lo hi)
	;the box a bone's mesh is in, eight floats a vertex, a little bigger
	(defq at (partition mesh 8) grown (lambda (v by) (nums-add (slice (nums-convert v (doubles)) 0 3) (doubles by by by))))
	(list (grown (reduce (const nums-min) at) (neg +unit_margin)) (grown (reduce (const nums-max) at) +unit_margin)))

(defun unit-instance (meshes id at turn hash tail)
	;an instance put in meshes, an Fmap, by its mesh: a floats of where it
	;is, its turn and its paints
	(bind '(x y z) at)
	(bind '(qw qx qy qz) turn)
	(defq inst (cat (nums-convert (doubles x y z (n2d hash) qx qy qz qw) (floats)) tail))
	(. meshes :update id (# (if %0 (cat %0 inst) inst))))

(defun tail-tone (tail)
	; (tail-tone tail) -> doubles
	;the colour of a machine's body, its first paint, of (. unit :tail)
	(nums-convert (slice tail 0 3) (doubles)))

(defun bit-middle (bit)
	; (bit-middle bit) -> doubles
	;where the middle of a piece of one blown up is, its joint not always
	;in it
	(enum-bind +piece (at turn box) bit)
	(bind '(lo hi) box)
	(nums-add at (quat-vec3-rot turn (nums-scale (nums-add lo hi) +double_1/2))))

(defclass Unit (kind made x z yaw seed design world squad) :nil
	; (Unit kind made x z yaw seed design world squad) -> unit
	;a machine, :mech or :tank, of what (mech-make) or (tank-make) gave,
	;stood at x z facing yaw, 0 minus z, a turn to the right more, a thing
	;of the machines' world; of a squad, a number, if one
	(bind '(a b &ignore) (rnd-picks seed 3))
	(defq paints (if (eql kind :tank) +tank_paints +mech_paints) coat (% (n2i (* a (const (n2d 997)))) (length paints))
		paint (map (const n2f) (elem-get paints coat)) tough (if (eql kind :tank) (elem-get *tank_tough* coat) (elem-get *unit_tough* design)))
	(def this :kind kind :made made :x x :z z :yaw yaw :aim yaw :pitch +double_0 :speed +double_0 :gone +double_0 :round +double_0
		:rig (Rig (elem-get made +made_bones))
		:gait (when (eql kind :mech) (enum-bind +made_mech (apart high stride) made) (Gait apart stride +unit_lift high))
		:hash (n2f b) :paint paint :life tough :tough tough :hurt +float_0 :from :nil :to :nil :lit +float_0
		:spin (* b +double_2pi) :hidden :t :y +double_0 :design design :squad squad :world world
		:thing (defq thing (. world :add :unit (doubles x +double_0 z)
			(list (doubles +double_0 +double_0 +double_0) :nil (list :sphere (elem-get *unit_wide* design)))
			:type (if squad +unit_type_squad +unit_type_machine) :mask -1 :mass (elem-get *unit_heavy* design) :rate +unit_shove :bounce +double_0))
		:kept (if squad (. world :keep (. world :sense thing :mates +unit_mates +unit_type_squad))))

	(defmethod :eye ()
		; (. unit :eye) -> doubles
		;where it sees from, a mech's beacon or a tank's turret, or over where
		;it is if it is hidden, not posed
		(if (get :hidden this) (doubles (get :x this) (+ (get :y this) +unit_eye) (get :z this)) (if (get :gait this) (. (get :rig this) :place :lamp +unit_lamp)
			(. (get :rig this) :place :turret (const (doubles +double_0 +double_1 +double_0))))))

	(defmethod :step (dt want to_yaw to_aim to_pitch ground &optional hidden)
		; (. unit :step dt want to_yaw to_aim to_pitch ground [hidden]) -> :nil | (side at)
		;it goes on by dt as its pilot says: how fast, a share of its most,
		;which way it would go and which way and how high it would aim, each
		;no quicker than a machine of its kind can, a mech's body no further
		;round than it turns on its legs, its beacon always turning; a foot of
		;a mech's that came down, (. gait :step). It is
		;posed where its world has it, and its velocity is that world's, which
		;moves it, (. units :meet). One hidden, far off or out of the view, is
		;not posed nor drawn, its feet set down afresh as it is seen again
		(raise :yaw :aim :pitch :speed :gone :round :rig :gait :made :spin :world :thing)
		(defq was yaw)
		(bind '(fast quick turn swing) (last made))
		(defq off (unit-near (- to_yaw yaw)) want (* want fast (max +double_0 (cos (min +double_hpi (abs (* off +double_2)))))))
		;held on the flat, whatever pushed it: one over the rest would meet
		;none of them, nor a shot
		(defq at (. (. world :mover) :place thing) x (first at) z (third at)
			;how far its body is round from its legs and how far it would be, a
			;mech's never the way round its back, a tank's turret the nearer way
			twist (unit-near (- aim yaw)) to_twist (unit-near (- to_aim yaw)))
		(elem-set at 1 +double_0)
		;how far it has gone, where it is and not where it would be, and how
		;far round: a tank's tracks go by them, so never slide
		(setq gone (+ gone (- (* (- x (get :x this)) (sin yaw)) (* (- z (get :z this)) (cos yaw)))))
		(if gait (setq to_twist (max (neg +unit_twist) (min +unit_twist to_twist))) (setq to_twist (+ twist (unit-near (- to_twist twist)))))
		(setq twist (+ twist (max (neg (* swing dt)) (min (* swing dt) (- to_twist twist))))
			yaw (unit-toward yaw to_yaw (* turn dt)) aim (unit-near (+ yaw twist))
			pitch (+ pitch (max (neg (* swing dt)) (min (* swing dt) (- to_pitch pitch))))
			speed (if (> want speed) (min want (+ speed (* quick dt))) (max want (- speed (* quick +double_2 dt))))
			round (+ round (unit-near (- yaw was)))
			spin (unit-near (- spin (* +unit_spin dt))))
		(nums-scale (doubles (sin yaw) +double_0 (neg (cos yaw))) speed (. (. world :mover) :velocity thing))
		(def this :x x :z z :y (ground x z))
		(lower :spin :yaw :aim :pitch :speed :gone :round)
		(def this :hidden hidden)
		(cond
			(hidden (if gait (def gait :feet :nil :swing :nil)) :nil)
			(gait
				(defq landed (. gait :step x z yaw speed dt ground))
				(mech-pose rig gait made x z yaw aim pitch spin)
				landed)
			(:t (tank-pose rig x z yaw aim pitch ground) :nil)))

	(defmethod :going ()
		; (. unit :going) -> doubles
		;how fast it goes, and which way, for a shot to be sent ahead of it
		(. (. (get :world this) :mover) :velocity (get :thing this)))

	(defmethod :beacon ()
		; (. unit :beacon) -> :nil | (at beam)
		;where its beacon's lamp is, if it has one still, and the way its beam
		;is, down a little
		(raise :rig)
		(when (and (get :gait this) (not (get :hidden this)) (. rig :on? :lamp))
			(defq at (. rig :place :lamp +unit_lamp))
			(list at (nums-sub (. rig :place :lamp (nums-add +unit_lamp +unit_beam)) at))))

	(defmethod :hit (power)
		; (. unit :hit power) -> :t | :nil
		;so many bolts' worth taken off it, :t if that was the last of it
		(raise :life)
		(defq was life life (max +double_0 (- life power)))
		(def this :life life :hurt (n2f (- +double_1 (/ life (get :tough this)))))
		(and (> was +double_0) (= life +double_0)))

	(defmethod :aim (from way far)
		; (. unit :aim from way far) -> :nil | along
		;how far along a way the nearest of its bones is met, before far; one
		;not posed, anywhere near its middle
		(defq to (nums-sub (doubles (get :x this) (+ (get :y this) +unit_middle) (get :z this)) from) along (nums-dot to way)
			off (- (nums-dot to to) (* along along)) best :nil)
		(and (< off (const (* +unit_reach +unit_reach))) (< (neg +unit_reach) along (+ far +unit_reach))
			(cond
				((get :hidden this) (and (< +double_0 along far) (< off (const (* +double_3 +double_3))) along))
				(:t (defq boxes (get :boxes this) unit_of (elem-get (get :made this) +made_meshes))
					(. (get :rig this) :each (lambda (name at turn)
						(defq back (quat-conj turn) k (some (lambda ((names &ignore)) (if (find name names) (!))) unit_of) box (elem-get boxes k))
						(and (defq s (ray-box (quat-vec3-rot back (nums-sub from at)) (quat-vec3-rot back way) (first box) (second box) far))
							(or (not best) (< s best)) (setq best s))))
					best))))

	(defmethod :parts ()
		; (. unit :parts) -> ((id at turn) ...)
		;each bone still on, the mesh it is drawn of, where it is and its turn
		(raise :rig :made :gone :round :first_id)
		(defq unit_of (elem-get made +made_meshes) out (list))
		(. rig :each (lambda (name at turn)
			(defq k (some (lambda ((names mesh)) (if (find name names) (!))) unit_of))
			(push out (list (+ first_id (* k +tank_phases) (if (list? (second (elem-get unit_of k))) (tank-phase (tank-gone name gone round) (elem-get made +made_tank_link)) 0)) at turn))))
		out)

	(defmethod :tail ()
		; (. unit :tail) -> floats
		;the rest of each of its instances, its paints, how hurt it is, and is
		;its beacon red
		(bind '(r0 g0 b0 r1 g1 b1) (get :paint this))
		(floats r0 g0 b0 (get :hurt this) r1 g1 b1 (get :lit this)))

	(defmethod :instances (meshes)
		; (. unit :instances meshes)
		;each bone still on put in meshes, an Fmap of the instances by the
		;mesh, (unit-instance)
		(defq hash (get :hash this) tail (. this :tail))
		(each (lambda ((id at turn)) (unit-instance meshes id at turn hash tail)) (. this :parts)))
	)

(defclass Units (render first_id vertex) :nil
	; (Units render first_id vertex) -> units
	;the machines of a city, their meshes the render's from first_id on
	(def this :render render :next first_id :vertex vertex :all (list) :makes (list) :bits (list) :count 0 :instances (Fmap 31)
		;which colour its squads begin at
		:hue (random (length +mech_paints)))
	;their world, on the flat, over twice as wide as the city, as what is
	;more than half of it off is met the other way round, and the walker
	;in it, as heavy as can be
	(defq world (Physics (const (doubles (n2d 3072) +double_0 (n2d 3072))) (const (n2d 24)) 1 :t))
	(def this :world world :walker (. world :add :walker (doubles +double_0 +double_0 +double_0)
		(list (doubles +double_0 +double_0 +double_0) :nil (list :sphere +walker_wide)) :type +unit_type_walker :mask -1 :mass +double_0))

	(defmethod :add (kind seed x z yaw &optional design squad)
		; (. units :add kind seed x z yaw [design squad]) -> unit
		;one stood there, of a seed, and a mech's design, its meshes made if
		;none has that kind and seed yet, a tank's the same for all; of a
		;squad, a number, its first the first added
		(raise :render :makes :next :vertex :all :world)
		(setd design 1)
		(defq key (if (eql kind :tank) 0 (+ (* seed 4) design)) got (some (# (and (eql (elem-get %0 +make_kind) kind) (= (elem-get %0 +make_key) key) %0)) makes))
		(unless got
			(defq made (if (eql kind :tank) (tank-make) (mech-make seed design)))
			(setq got (list kind key made next
				;the box of each mesh, for (. unit :aim)
				(map (lambda ((& mesh)) (mesh-box (if (list? mesh) (first mesh) mesh))) (elem-get made +made_meshes))))
			(push makes got)
			(each (lambda ((& mesh))
					(defq id (+ next (* (!) +tank_phases)))
					(each (# (. render :mesh (+ id (!)) %0 vertex)) (if (list? mesh) mesh (list mesh))))
				(elem-get made +made_meshes))
			(def this :next (+ next (* (length (elem-get made +made_meshes)) +tank_phases))))
		(def this :count (inc (get :count this)))
		;its paints and how its beacon stands its own, whatever its seed;
		;its :leader its squad's first, the first's own :nil, as of one of no
		;squad: one that held itself would never be let go of
		;never just where another is, two such have no way on the flat to be
		;pushed apart
		(defq aside (* (n2d (% (get :count this) 64)) +unit_aside)
			unit (Unit kind (elem-get got +make_made) (+ x aside) (+ z aside) yaw (+ (* seed 1000) (get :count this)) (if (eql kind :tank) 3 design) world squad))
		(def unit :first_id (elem-get got +make_id) :boxes (elem-get got +make_boxes) :leader (if squad (first (defq mates (filter (# (eql (get :squad %0) squad)) all))))
			;which of its squad it is, the first number none has
			:slot (if squad (some (lambda (n) (unless (some (# (if (eql (get :slot %0) n) :t)) mates) n)) '(0 1 2 3 4))))
		;a squad's all the one colour, the next squad's the next
		(if squad (def unit :paint (map (const n2f) (elem-get +mech_paints (% (+ squad (get :hue this)) (length +mech_paints))))))
		(push all unit)
		unit)

	(defmethod :each (fnc)
		; (. units :each (lambda (unit) ...)) -> units
		(each fnc (get :all this))
		this)

	(defmethod :remove (unit)
		; (. units :remove unit) -> units
		;one gone, the first left of its squad its squad's first now
		(raise :all :world)
		(. world :remove (get :thing unit))
		(def this :all (setq all (filter (# (nql %0 unit)) all)))
		(when (defq squad (get :squad unit))
			(defq mates (filter (# (eql (get :squad %0) squad)) all) first_of (first mates))
			(each (# (if (eql (get :leader %0) unit) (def %0 :leader (if (nql %0 first_of) first_of)))) mates))
		this)

	(defmethod :aim (from way far &optional but)
		; (. units :aim from way far [but]) -> :nil | (along unit)
		;the first of them a way meets before far, (. unit :aim), but one:
		;tried only if it comes near any in their world, on the flat
		(defq wx (first way) wz (third way) flat (sqrt (+ (* wx wx) (* wz wz))) best :nil)
		(when (or (< flat +double_1/10) (. (get :world this) :cast (doubles (first from) +double_0 (third from))
				(doubles (/ wx flat) +double_0 (/ wz flat)) (* far flat) +double_2 (const (bit-mask +unit_type_squad +unit_type_machine))))
			(each (# (and (nql %0 but) (defq s (. %0 :aim from way (if best (first best) far))) (setq best (list s %0)))) (get :all this)))
		best)

	(defmethod :near (at reach)
		; (. units :near at reach) -> ((share unit) ...)
		;those a blast at a place reaches, and how much of it each takes, all
		;of it at its side, a third at its edge
		(reduce (lambda (out unit)
				(defq wide (elem-get *unit_wide* (get :design unit)) far (max +double_0 (- (vec-dist at (doubles (get :x unit)
					(max (get :y unit) (min (+ (get :y unit) (* +double_2 wide)) (second at))) (get :z unit))) wide)))
				(if (< far reach) (push out (list (- +double_1 (* (const (n2d 0.67)) (/ far reach))) unit)))
				out)
			(get :all this) (list)))

	(defmethod :burst (unit now)
		; (. units :burst unit now) -> units
		;one blown up: what was left of it in pieces, scorched, flung out of
		;its middle, and it is gone
		(unless (get :hidden unit)
			(defq mid (. unit :eye) hash (get :hash unit) bits (get :bits this))
			(def unit :hurt +float_1 :lit +float_0)
			(defq tail (. unit :tail))
			(each (lambda ((id at turn))
					(defq a (* +double_2pi (rnd-unit)) out (* +bit_out (rnd-between +double_1/4 +double_1)))
					(push bits (list id at turn (doubles (* out (cos a)) (+ +bit_up (* +bit_more (rnd-unit))) (* out (sin a)))
						(rnd-way) (* +bit_turn (rnd-between +double_1/4 +double_1)) hash tail now
						;its box, for a shot
						(elem-get (get :boxes unit) (/ (- id (get :first_id unit)) +tank_phases)))))
				(. unit :parts)))
		(. this :remove unit))

	(defmethod :aim_bit (from way far)
		; (. units :aim_bit from way far) -> :nil | (along bit)
		;the first of the pieces of those blown up that a way meets before
		;far, as (:aim)
		(defq best :nil)
		(each (lambda (bit)
				(enum-bind +piece (at turn box) bit)
				(bind '(lo hi) box)
				(defq to (nums-sub from at) along (neg (nums-dot to way)))
				(when (and (< (- (nums-dot to to) (* along along)) (const (* +unit_bit +unit_bit))) (< (neg +unit_bit) along (+ far +unit_bit)))
					(defq back (quat-conj turn) s (ray-box (quat-vec3-rot back to) (quat-vec3-rot back way) lo hi (if best (first best) far)))
					(if s (setq best (list s bit)))))
			(get :bits this))
		best)

	(defmethod :shatter (at reach)
		; (. units :shatter at reach) -> ((at tone) ...)
		;the pieces of those blown up, their middles within reach of a place,
		;gone, to shards: where each was, and its paint, (tail-tone)
		(defq gone (list))
		(def this :bits (filter (lambda (bit) (defq p (bit-middle bit)) (if (< (vec-dist at p) reach) (progn (push gone (list p (tail-tone (elem-get bit +piece_tail)))) :nil) :t)) (get :bits this)))
		gone)

	(defmethod :fall (dt now ground)
		; (. units :fall dt now ground) -> ats
		;the pieces of those blown up moved on, each till it rests, (ground x
		;z) how high that is; where those whose time is up were
		(defq ended (list))
		(def this :bits (filter (lambda (bit)
				(enum-bind +piece (at turn vel axis rate born box) bit)
				(bind '(lo hi) box)
				(when (> rate +double_0)
					(nums-add vel (nums-scale +bit_fall dt) vel)
					(setq at (nums-add at (nums-scale vel dt)) turn (quat-mul (quat-axis-angle axis (* rate dt)) turn))
					;it lies on its own box, as it is turned, a little into the
					;ground, as what it stands on is dug
					(defq middle (quat-vec3-rot turn (nums-scale (nums-add lo hi) +double_1/2))
						tall (nums-dot (nums-abs (quat-vec3-rot (quat-conj turn) (const (doubles +double_0 +double_1 +double_0)))) (nums-scale (nums-sub hi lo) +double_1/2))
						low (- (+ (ground (+ (first at) (first middle)) (+ (third at) (third middle))) (* tall +bit_high)) (second middle)))
					(when (< (second at) low)
						(elem-set at 1 low)
						(bind '(vx vy vz) vel)
						(setq vel (nums-scale (doubles vx (abs vy) vz) +bit_keeps) rate (* rate (const (n2d 0.6))))
						(if (< (second vel) +bit_slow) (setq rate +double_0)))
					(elem-set bit +piece_at at) (elem-set bit +piece_turn turn) (elem-set bit +piece_vel vel) (elem-set bit +piece_rate rate))
				(cond
					((< (- now born) +bit_life))
					((push ended at) :nil)))
			(get :bits this)))
		ended)

	(defmethod :ahead? (unit x z)
		; (. units :ahead? unit x z) -> :t | :nil
		;is another, or the walker at x z, in a unit's way: of two that cross
		;or meet the one that came first goes on, and all wait for one ahead
		;that goes their way, or comes the other way, down the middle of the
		;one road as they all are: whichever tires of it first turns back
		(defq me unit first_up :t ux (get :x unit) uz (get :z unit) fx (sin (get :yaw unit)) fz (neg (cos (get :yaw unit)))
			in_way (lambda (ox oz)
				(defq dx (- ox ux) dz (- oz uz) on (+ (* dx fx) (* dz fz)) side (abs (- (* dx fz) (* dz fx))))
				(and (< +double_0 on +unit_room) (< side +double_6))))
		(or (in_way x z) (some (# (and (if (eql %0 me) (setq first_up :nil) :t)
					(or first_up (> (abs (cos (- (get :yaw %0) (get :yaw me)))) +double_1/2)) (in_way (get :x %0) (get :z %0)))) (get :all this))))

	(defmethod :meet (dt x z)
		; (. units :meet dt x z) -> units
		;all moved on by dt as they go, and kept from each other and from the
		;walker, at x z
		(raise :world :walker)
		(nums-add (doubles x +double_0 z) (const (doubles +double_0 +double_0 +double_0)) (. (. world :mover) :place walker))
		(. world :step dt)
		this)

	(defmethod :school (unit near)
		; (. units :school unit near) -> :nil | (n middle velocity push)
		;what one of a squad steers by, (. world :flock), the others near it
		(. (get :world this) :flock (get :thing unit) (get :kept unit) near))

	(defmethod :place ()
		; (. units :place) -> units
		;this frame's instances, of them as they are now and of the pieces of
		;those blown up
		(defq meshes (Fmap 31))
		(each (# (unless (get :hidden %0) (. %0 :instances meshes))) (get :all this))
		(each (lambda (bit) (enum-bind +piece (id at turn hash tail) bit) (unit-instance meshes id at turn hash tail)) (get :bits this))
		(def this :instances meshes)
		this)

	(defmethod :draws (vals pvals pics files)
		; (. units :draws vals pvals pics files) -> draws
		;this frame's, (:place), with those shaders
		(defq out (list))
		(. (get :instances this) :each (lambda (id inst) (push out (list (list id inst) vals pvals pics files))))
		out)

	(defmethod :empty ()
		; (. units :empty) -> units
		;all gone, and their meshes let go of
		(raise :render)
		(each (lambda (make)
				(enum-bind +make (made id) make)
				(each (lambda ((& mesh))
						(defq i (+ id (* (!) +tank_phases)))
						(each (lambda (&ignore) (. render :unmesh (+ i (!)))) (if (list? mesh) mesh (list mesh))))
					(elem-get made +made_meshes)))
			(get :makes this))
		(raise :world)
		(each (# (. world :remove (get :thing %0))) (get :all this))
		(def this :all (list) :makes (list) :bits (list) :instances (Fmap 31))
		this)
	)

;module
(export-symbols '(*unit_tough* *tank_tough* ray-box bit-middle tail-tone unit-near unit-toward *unit_wide* *unit_heavy*))
(export-classes '(Unit Units))
(env-pop)
