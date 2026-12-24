;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the fighters in flight: your squadron and the enemy's, which fly
; by the one code. Each is a Nav, lib/nav/, turned toward where it would
; go, and a thing of a world of their own, lib/physics/, which moves it,
; keeps it from going through another and has what its squadron flies by.
;
; One attacks: it flies at where its target will be as its bolts get
; there, and fires as it has it in its sights; too near, or too long at it,
; it breaks away to somewhere off to the side, and comes round again at
; whatever is then its target. Its squadron keeps together, (. world
; :flock), and all of them clear of what stands, which the app is asked of,
; a little ahead of each.
;
; It is seen as the parts it is made of, ./craft.inc, those it still has.
; One hit where it has a shield loses some of that; else it loses the part
; that was hit, and with it what that did: a gun, half of its thrust, how
; fast it turns. A pod is hit only once the engine it feeds has gone, and
; is never broken. Hit enough, or with no engine left, it blows up, all
; that it had left thrown out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/craft.inc")
(import "apps/demos/fleet/vessel.inc")
(import "lib/physics/world.inc")
(import "lib/nav/nav.inc")
(import "lib/math/random.inc")

;the sides, and the squadrons, each its kind of craft, +craft, its colour,
;+squad, its side, how many fly at once and how many hits their shields
;take
(enums +side 0
	(enum ours theirs))
(enums +wing 0
	(enum kind squad side count shield))
(defq +wings `'((,+craft_friend ,+squad_white ,+side_ours 5 0) (,+craft_foe ,+squad_black ,+side_theirs 4 4)
	(,+craft_foe ,+squad_red ,+side_theirs 5 0) (,+craft_foe ,+squad_blue ,+side_theirs 5 0)))

;what each is in their world: you, or one of a squadron, a type each, in
;the order of the squadrons, so a squadron knows its own
(bits +flies 0
	(bit player white black red blue))
(defq +wing_flies `'(,+flies_white ,+flies_black ,+flies_red ,+flies_blue)
	;what a shot of each side may hit, and of either
	+side_hits `'(,(bit-mask +flies_black +flies_red +flies_blue) ,(bit-mask +flies_white))
	+flies_all (bit-mask +flies_white +flies_black +flies_red +flies_blue))

;what a hit did, (. fighters :hit): its shield took it, it lost a part, or
;it blew up
(enums +struck 0
	(enum shield part whole))

;module
(env-push)

;what each is doing
(enums +flying 0
	(enum launch attack break))

;how fast it cruises, and breaks away, metres a second, with one engine
;the share of that, and how fast it comes to it, a share a second; its
;turn's spring and the most it turns, radians a second, and the share of
;that for each wing it has lost
(defq +fighter_cruise (n2d 110) +fighter_run (n2d 140) +fighter_limp (n2d 0.6) +fighter_grip +double_3 +fighter_k (n2d 2.5) +fighter_turn (n2d 1.3)
	+fighter_lame (n2d 0.8) +fighter_lean +double_2 +fighter_lean_most (n2d 1.2) +fighter_wide +double_6
	;how long it flies straight as it comes out of its bay; how near its
	;target it breaks away, or after how long, and then how far off, and
	;for how long at most; how near that is there
	+launch_time (n2d 2.5) +launch_speed (n2d 45) +break_near (n2d 90) +attack_least +double_8 +attack_most (n2d 16) +break_far (n2d 380)
	+break_least +double_2 +break_most +double_5 +break_there (n2d 60)
	;its squadron: how far off it sees them, how near is too near, and how
	;much it goes by their way, their middle and the push apart
	+mates_far (n2d 180) +mates_near (n2d 35) +mates_same +double_1/4 +mates_middle +double_1/10 +mates_apart +double_1
	;what stands: asked of every so many frames, so far ahead, seconds,
	;within how far of there, metres, and gone round for so long; and how
	;near it itself may be; and how far from the middle the battle goes
	+look_every 4 +look_ahead (n2d 1.6) +look_wide (n2d 75) +look_time +double_1/2 +look_body +double_10 +battle_far (n2d 2500)
	;its guns: how far off it fires, how near its sights, the cosine, how
	;long between shots, so many at a time, and between those; how fast
	;the bolts go and how far they may go wide, of 1
	+shot_far (n2d 700) +shot_near (n2d 0.97) +shot_apart (n2d 0.16) +shot_burst 6 +shot_rest (n2d 1.3) +shot_fast (n2d 600) +shot_wide (n2d 0.012)
	;how many hits one takes, and how many of its body, before it blows up;
	;how fast what is thrown out of it goes; and how long till another
	;comes in its place
	+hits_most 5 +body_most 2 +thrown (n2d 7) +again_least +double_6 +again_most (n2d 14)
	+flies_none (doubles +double_0 +double_0 +double_0) +inst_long 20)

;the parts of each kind as it flies, minus z ahead; its guns, the tip of
;each wing, by the part it is of; and its shapes' keys, in the order of
;(. fighters :insts)
(defq *flown_parts* (map (lambda (parts) (map (lambda ((key at turn size)) (cat (list key) (frame-on *vessel_own* (list at turn)) (list size))) parts)) *craft_parts*)
	*flown_guns* (map (lambda (parts)
		(filter (const identity) (map (lambda ((key at turn size))
			(if (eql key :craft_wing) (list (!) (nums-add at (quat-vec3-rot turn (nums-mul size (const (doubles +double_0 +double_1/2 (n2d 0.95))))))))) parts))) *flown_parts*)
	+craft_keys ''(:craft_body :craft_wing :craft_engine :craft_pod))

(defun part-far ((& at turn size) p)
	; (part-far part p) -> double
	;how far a place in a craft's frame is from a part's box, 0 in it
	(defq q (quat-vec3-rot (quat-conj turn) (nums-sub p at)))
	(vec-dist q (nums-max +flies_none (nums-min size q))))

(defun away-from (way)
	; (away-from way) -> way
	;somewhere off to the side of a way, and on
	(vec-norm (nums-add (nums-scale way +double_1/2) (vec-norm (nums-add (nums-scale (rnd-way) (const (n2d 1.01))) (nums-scale way +double_-1))))))

(defclass Fighter (wing at way up speed world seconds) :nil
	; (Fighter wing at way up speed world seconds) -> fighter
	;one of a squadron, +wings, come out at a place, flying a way
	(enum-bind +wing (elem-get +wings wing) kind squad side shield)
	(defq nav (Nav at way up) flies (elem-get +wing_flies wing) parts (elem-get *flown_parts* kind))
	(def nav :k +fighter_k :zeta +double_1 :turn_most +fighter_turn :lean +fighter_lean :lean_most +fighter_lean_most :world_up up)
	(defq thing (. world :add :fighter (cat at) (list :sphere +fighter_wide) :type flies :mask +collide_all :vel (nums-scale (get :way nav) speed) :mass +double_1))
	(def this :world world :wing wing :kind kind :squad squad :side side :shield shield :nav nav :thing thing :speed speed
		:kept (. world :keep (. world :sense thing :mates +mates_far flies)) :parts parts :standing (map (const (lambda (&ignore) :t)) parts)
		:own :nil :hits 0 :body_hits 0 :state +flying_launch :since seconds :until (+ seconds +launch_time) :target :nil :goal :nil
		:around :nil :around_till +double_0 :fire_at seconds :fired 0 :gun 0)

	(defmethod :at ()
		; (. fighter :at) -> doubles
		(get :at (get :nav this)))

	(defmethod :frame ()
		; (. fighter :frame) -> (at turn)
		(list (get :at (get :nav this)) (get :turn (get :nav this))))

	(defmethod :has (key)
		; (. fighter :has key) -> num
		;how many parts of a shape it has yet
		(defq n 0)
		(each (# (and %1 (eql (first %0) key) (++ n))) (get :parts this) (get :standing this))
		n)

	(defmethod :own ()
		; (. fighter :own) -> (:nil | insts ...)
		;its parts as instances in its own frame, a floats for each of
		;+craft_keys, made again as it loses one
		(unless (get :own this)
			(defq leaves (craft-leaves (get :kind this) (get :squad this) *vessel_own* +double_0) out (map (lambda (&ignore) (list)) +craft_keys))
			(each (lambda (leaf stands)
					(bind '(key inst) (elem-get leaf +built_leaf_link))
					(if stands (push (elem-get out (find key +craft_keys)) inst)))
				leaves (get :standing this))
			(def this :own (map (# (if (nempty? %0) (nums-convert (apply (const cat) %0) (floats)))) out)))
		(get :own this))

	(defmethod :guns ()
		; (. fighter :guns) -> (doubles ...)
		;the guns it has yet, in its own frame
		(defq standing (get :standing this))
		(map (const second) (filter (# (elem-get standing (first %0))) (elem-get *flown_guns* (get :kind this)))))

	(defmethod :steer (dt seconds target_at solid_at look)
		; (. fighter :steer dt seconds target_at solid_at look) -> :nil | (from vel)
		;turned toward where it would go and its velocity with it, for its
		;world to move; the bolt it fires, if it does. (target_at target)
		;where what it attacks is and how fast it goes, :nil if it is no
		;more; (solid_at p r), asked if look, how far in r of what stands a
		;place is, and the way out, or :nil
		(raise :nav :state :until :since :target :goal :world :thing :speed :around :around_till :kept)
		(defq at (get :at nav) way (get :way nav) up (get :up nav) mover (. world :mover) shot :nil want way
			engines (. this :has :craft_engine) wings (. this :has :craft_wing) most (if (> engines 1) +double_1 +fighter_limp)
			fast +fighter_cruise there (if target (target_at target)))
		;what it does next
		(cond
			((= state +flying_launch)
				(setq fast +fighter_run)
				(if (>= seconds until) (setq state +flying_attack since seconds until (+ seconds (rnd-between +attack_least +attack_most)))))
			((= state +flying_break)
				(setq fast +fighter_run want (nums-sub goal at))
				(if (or (>= seconds until) (< (vec-length want) +break_there))
					(setq state +flying_attack since seconds until (+ seconds (rnd-between +attack_least +attack_most)) target :nil)))
			(there
				(bind '(to vel) there)
				(defq far (vec-dist to at) lead (nums-add to (nums-scale vel (/ far +shot_fast))) sights (vec-norm (nums-sub lead at)))
				(setq want sights)
				(cond
					((or (< far +break_near) (>= seconds until))
						(setq state +flying_break since seconds until (+ seconds (rnd-between +break_least +break_most))
							goal (nums-add at (nums-scale (away-from way) +break_far))))
					((and (< far +shot_far) (> (nums-dot sights way) +shot_near) (>= seconds (get :fire_at this)))
						(when (nempty? (defq guns (. this :guns)))
							(defq gun (% (get :gun this) (length guns)) fired (inc (get :fired this))
								from (nums-add at (quat-vec3-rot (get :turn nav) (elem-get guns gun))))
							(def this :gun (inc gun) :fired fired :fire_at (+ seconds (if (= (% fired +shot_burst) 0) +shot_rest +shot_apart)))
							(setq shot (list from (nums-scale (vec-norm (nums-add (vec-norm (nums-sub lead from)) (nums-scale (rnd-way) (* +shot_wide (rnd-unit))))) +shot_fast))))))))
		(when (/= state +flying_launch)
			(if (> (vec-length want) +double_0) (setq want (vec-norm want)))
			;with its squadron
			(when (defq flock (. world :flock thing kept +mates_near))
				(bind '(n middle velocity away) flock)
				(setq want (nums-add (nums-add want (nums-scale away +mates_apart))
					(nums-add (nums-scale velocity (const (/ +mates_same +fighter_cruise))) (nums-scale (nums-sub middle at) (const (/ +mates_middle +mates_far)))))))
			;where the battle is
			(if (> (vec-length at) +battle_far) (setq want (nums-scale at (/ +double_-1 (vec-length at)))))
			;and round what stands
			(when look
				(when (defq near (solid_at (nums-add at (nums-scale way (* speed +look_ahead))) +look_wide))
					(bind '(depth out) near)
					(setq around_till (+ seconds +look_time)
						around (nums-add (nums-scale out (+ +double_1/2 (/ (* +double_2 depth) +look_wide))) (nums-scale (nums-sub way (nums-scale out (nums-dot way out))) +double_1))))
				(when (defq near (solid_at at +look_body))
					(bind '(depth out) near)
					(setq around_till (+ seconds +look_time) around out)
					(. mover :push thing (nums-scale out (* depth +double_2)))))
			(if (< seconds around_till) (setq want around)))
		(if (= state +flying_launch) (setq want way))
		(setq want (if (> (vec-length want) +double_1/10) (vec-norm want) way))
		(def nav :turn_most (* +fighter_turn (pow +fighter_lame (n2d (- 4 (min 4 wings))))))
		(nav-turn-to nav (quat-frame want (nav-up-lean nav want dt)) dt)
		(setq speed (+ speed (* (- (* fast most) speed) (min +double_1 dt))))
		(. mover :push thing (nums-scale (nums-sub (nums-scale (get :way nav) speed) (. mover :vel thing)) (min +double_1 (* +fighter_grip dt))))
		(def this :state state :until until :since since :target target :goal goal :speed speed :around around :around_till around_till)
		shot)

	(defmethod :knocked (at vel)
		; (. fighter :knocked at vel) -> fighter
		;put somewhere, going so from now, by what it met
		(raise :world :thing :nav)
		(defq mover (. world :mover))
		(nums-add at +flies_none (. mover :place thing))
		(. mover :push thing (nums-sub vel (. mover :vel thing)))
		(def nav :at (cat at))
		this)

	(defmethod :struck (p)
		; (. fighter :struck p) -> :nil | n
		;the part of it a place in the world is nearest, of those it has: a
		;pod still fed to its engine, that engine
		(defq q (frame-in p (. this :frame)) standing (get :standing this) parts (get :parts this) best :nil far :nil)
		(each (lambda (part stands)
				(when stands
					(defq d (part-far part q))
					(if (or (not far) (< d far)) (setq far d best (!)))))
			parts standing)
		;the pods are after the engines, in their order
		(when (and best (eql (first (elem-get parts best)) :craft_pod))
			(defq engine (- best (length (filter (# (eql (first %0) :craft_engine)) parts))))
			(if (elem-get standing engine) (setq best engine)))
		best)

	(defmethod :shed (ns from)
		; (. fighter :shed ns from) -> ((leaf vel) ...)
		;parts of it by their numbers, no longer its own: each a leaf of a
		;tree where it is, and how fast it goes, as the fighter did and out
		;from a place
		(defq leaves (craft-leaves (get :kind this) (get :squad this) (frame-on (. this :frame) *vessel_own*) +double_0)
			vel (cat (. (. (get :world this) :mover) :vel (get :thing this))) standing (cat (get :standing this)))
		(def this :own :nil :standing standing)
		(map (lambda (n)
				(elem-set standing n :nil)
				(defq leaf (elem-get leaves n) out (nums-sub (nums-scale (nums-add (elem-get leaf +built_lo) (elem-get leaf +built_hi)) +double_1/2) from))
				(list leaf (nums-add vel (nums-scale (if (> (vec-length out) +double_1/10) (vec-norm out) (rnd-way)) +thrown))))
			ns))

	(defmethod :hit (p)
		; (. fighter :hit p) -> (struck parts)
		;hit at a place: what that did, +struck, and what came off it
		(cond
			((> (get :shield this) 0) (def this :shield (dec (get :shield this))) (list +struck_shield '()))
			(:t (defq n (. this :struck p) body (eql (first (elem-get (get :parts this) n)) :craft_body))
				(def this :hits (inc (get :hits this)) :body_hits (+ (get :body_hits this) (if body 1 0)))
				(defq off (if body '() (. this :shed (list n) (. this :at))))
				(if (or (>= (get :hits this) +hits_most) (>= (get :body_hits this) +body_most) (= (. this :has :craft_engine) 0))
					(list +struck_whole (cat off (. this :burst)))
					(list +struck_part off)))))

	(defmethod :burst ()
		; (. fighter :burst) -> ((leaf vel) ...)
		;all it has left, (:shed)
		(defq ns (list))
		(each (# (if %0 (push ns (!)))) (get :standing this))
		(. this :shed ns (. this :at)))
	)

(defclass Fighters () :nil
	; (Fighters) -> fighters
	;all of them, none yet, and you among them
	(defq world (Physics (const (doubles +double_0 +double_0 +double_0)) (const (n2d 100)) 1 :t))
	(def this :world world :all (list) :tick 0 :due (list)
		:player (. world :add :player (cat +flies_none) (list :sphere +fighter_wide) :type +flies_player :mask +collide_all :mass (const (n2d 1000))))
	(. (. world :mover) :set (get :player this) :kinematic :t)

	(defmethod :launch (wing at way up speed seconds)
		; (. fighters :launch wing at way up speed seconds) -> fighter
		;one more of a squadron, from a place, flying a way
		(defq fighter (Fighter wing at way up speed (get :world this) seconds))
		(push (get :all this) fighter)
		fighter)

	(defmethod :squadrons (seconds launch_from)
		; (. fighters :squadrons seconds launch_from)
		;each squadron as many as it flies: another comes in place of one
		;lost, a while after, from where (launch_from wing) says, (at way up
		;speed), or not till it does
		(raise :due :all)
		(each (lambda (wing)
				(defq n (!) out (+ (length (filter (# (= (get :wing %0) n)) all)) (length (filter (# (= (first %0) n)) due))))
				(times (- (elem-get wing +wing_count) out) (push due (list n (+ seconds (rnd-between +again_least +again_most))))))
			+wings)
		(def this :due (filter (lambda ((wing when_due))
				(cond
					((< seconds when_due))
					((defq from (launch_from wing))
						(bind '(at way up speed) from)
						(. this :launch wing at way up speed seconds) :nil)
					(:t)))
			due)))

	(defmethod :targets (eye)
		; (. fighters :targets eye)
		;a target for each that has none: of the enemy's, you, no more than
		;three at a time, or one of yours; of yours, the nearest of theirs
		(raise :all)
		(defq ours (filter (# (= (get :side %0) +side_ours)) all) theirs (filter (# (= (get :side %0) +side_theirs)) all)
			on_you (length (filter (# (eql (get :target %0) :player)) theirs)))
		(each (lambda (fighter)
				(unless (get :target fighter)
					(def fighter :target (cond
						((= (get :side fighter) +side_ours)
							(defq at (. fighter :at))
							(second (reduce (lambda (best other)
									(defq far (vec-dist at (. other :at)))
									(if (< far (first best)) (list far other) best))
								theirs (const `'(,(n2d 1000000) :nil)))))
						((or (empty? ours) (and (< on_you 3) (< (rnd-unit) +double_1/2))) (++ on_you) :player)
						((elem-get ours (min (dec (length ours)) (n2i (* (rnd-unit) (n2d (length ours)))))))))))
			all))

	(defmethod :step (dt seconds eye vel solid_at)
		; (. fighters :step dt seconds eye vel solid_at) -> ((from vel fighter) ...)
		;all flown on by dt, you at eye, going so fast; the bolts they fire;
		;(solid_at p r) as (. fighter :steer) asks it
		(raise :all :world :player :tick)
		(defq mover (. world :mover) shots (list) target_at (lambda (target)
			(cond
				((eql target :player) (list eye vel))
				((find target all) (list (. target :at) (. mover :vel (get :thing target)))))))
		(. this :targets eye)
		(nums-add eye (const (doubles +double_0 +double_0 +double_0)) (. mover :place player))
		(each (lambda (fighter)
				(unless (and (get :target fighter) (target_at (get :target fighter))) (def fighter :target :nil))
				(if (defq shot (. fighter :steer dt seconds target_at solid_at (= (% (+ tick (!)) +look_every) 0)))
					(push shots (cat shot (list fighter)))))
			all)
		(. world :step dt)
		(each (# (def (get :nav %0) :at (cat (. mover :place (get :thing %0))))) all)
		(def this :tick (inc tick))
		shots)

	(defmethod :aim (from way far &optional side)
		; (. fighters :aim from way far [side]) -> :nil | (along fighter)
		;the first a way meets no further than far, of those a shot of a side
		;may hit, any if not said
		(if (defq hit (. (get :world this) :cast from way far :nil (if side (elem-get +side_hits side) +flies_all)))
			(list (second hit) (some (# (if (= (get :thing %0) (first hit)) %0)) (get :all this)))))

	(defmethod :near (p r)
		; (. fighters :near p r) -> (fighter ...)
		;those within r of a place
		(filter (# (< (vec-dist p (. %0 :at)) r)) (get :all this)))

	(defmethod :gone (fighter)
		; (. fighters :gone fighter) -> fighters
		;one no more
		(. (get :world this) :remove (get :thing fighter))
		(def this :all (filter (# (nql %0 fighter)) (get :all this)))
		this)

	(defmethod :insts ()
		; (. fighters :insts) -> ((key insts) ...)
		;all of them as they are now, the instances of each shape, one floats
		(defq out (map (lambda (&ignore) (list)) +craft_keys))
		(each (lambda (fighter)
				(bind '(at turn) (. fighter :frame))
				(each (# (if %1 (push %0 (quat-place (cat %1) +inst_long at turn)))) out (. fighter :own)))
			(get :all this))
		(filter (const identity) (map (# (if (nempty? %1) (list %0 (apply (const cat) %1)))) +craft_keys out)))
	)

;module
(export-symbols '(*flown_parts* *flown_guns* +craft_keys))
(export-classes '(Fighter Fighters))
(env-pop)
