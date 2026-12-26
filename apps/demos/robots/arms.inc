;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Arms: what the crew and the drones shoot with. A weapon is a row of numbers,
; +weapons; who has which, and where on it, +crew_arms and +drone_arm. Each is a
; battery of lib/rig/battery.inc's, that turns and lifts over what of its own
; it stands on is in the way, by a table of that one's own meshes.
;
; A Gunner has one, and shoots it at what it is told of: the nearest it can turn
; to and see, led by how fast that goes, once its gun is on it, till its charge is
; spent, and then waits for that to come back. It is
; the rule its trained mind is to be better than.
;
; Shots are what has been fired, all sides': each flies till it meets something of
; the other side, or of the course, and says so.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "lib/rig/battery.inc")
(import "lib/gpu/bolts.inc")
(import "lib/gpu/charge.inc")
(import "lib/gpu/lights.inc")
(import "./looks.inc")

;the weapons: one light gun, two together, two heavy together, a box of missiles, and a
;drone's, small and slow to load, so that they do best as a pack
(enums +weapon 0
	(enum light twin cannon missiles sting))
;of each: how high its guns tilt over what it stands on, how far their ends are
;ahead of that, how round one is, how far each is to the side, and over the middle, all
;where ./looks.inc's barrels are; how fast it turns
;and tilts, radians a second, the least it tilts and the most; its charge,
;(Charge) of lib/gpu/charge.inc: what a shot takes of that, how long between two,
;seconds, how long after the last it begins to come back, and how fast; does it fire all its guns at once, or one after another;
;how fast a shot goes, metres a second, how far, how wide and how long it is, a bolt a hair narrower than its barrel, and what
;it takes off what it hits is by that, (gun-harm); how hard it knocks that, newton
;seconds, how hard its own kicks, and how far off its aim it may go, radians
(enums +gun 0
	(enum high reach radius lines tiers rate low top cost every pause back salvo pace far wide long knock kick stray))
(defun weapon-rows ()
	; (weapon-rows) -> ((num | list ...) ...)
	(map (lambda (row) (map (# (if (num? %0) (n2d %0) %0)) row)) '(
		(0.066 0.185 0.022 (0.0) (0.0) 5.0 -0.6 1.4 0.12 0.25 0.4 0.3 :t 30.0 45.0 0.021 0.55 1.5 1.0 0.012)
		(0.062 0.2 0.024 (-0.034 0.034) (0.0) 4.0 -0.6 1.4 0.16 0.3 0.4 0.3 :t 30.0 45.0 0.021 0.55 1.5 1.2 0.014)
		(0.08 0.4 0.036 (-0.043 0.043) (0.0) 2.4 -0.35 1.2 0.33 0.9 0.8 0.2 :t 36.0 60.0 0.033 0.9 6.0 8.0 0.006)
		(0.1 0.135 0.03 (-0.068 0.0 0.068) (0.036 -0.03) 2.2 -0.3 1.35 0.17 0.35 0.5 0.1 :nil 11.0 40.0 0.05 0.24 12.0 4.0 0.0)
		(0.062 0.185 0.022 (0.0) (0.0) 2.6 -0.15 1.45 0.33 0.45 0.5 0.3 :t 22.0 35.0 0.021 0.5 2.5 0.4 0.03))))
(defq +weapons `',(weapon-rows)
	;which each of the crew has, and where it stands on it
	+crew_arms `'((,+weapon_light (0.0 0.122 0.13)) (,+weapon_light (0.0 0.087 0.02)) (,+weapon_twin (0.0 0.133 -0.24)) (,+weapon_missiles (0.0 0.212 0.1)) (,+weapon_light (0.0 0.262 -0.03)) (,+weapon_cannon (0.05 0.152 -0.11)))
	;what each can take, 1 a light gun's shot, and how big it blows up, 1 a drone
	+crew_armour (doubles +double_10 +double_8 (n2d 12) (n2d 20) +double_10 (n2d 18)) +crew_blast (doubles (n2d 1.2) (n2d 1.1) (n2d 1.3) (n2d 1.8) (n2d 1.2) (n2d 1.6))
	;the drones', and the colour of a shot of each side's, and of a missile's motor
	+drone_arm `'(,+weapon_sting (0.0 -0.082 -0.03)) +shot_colours `',(list (doubles (n2d 0.25) (n2d 0.6) +double_1) (doubles +double_1 (n2d 0.16) (n2d 0.08))) +motor_colour (doubles +double_1 (n2d 0.55) (n2d 0.2))
	;the fields of fire made so far, of the crew's and the drones'
	*arm_ways* (list))

;a shot in the air: where it is, the way it goes, how far it has yet to go,
;whose, a +side, of which +weapon, and what it follows, the number of one of the
;other side's, or :nil
(enums +shot 0
	(enum at way far side weapon mark))

;module
(env-push)

;how near its aim a gun is to be to fire, radians; how often a gunner thinks
;again of what to shoot at, seconds, how far off one it favours seems, of how far
;it is, and how much of its charge it is to have back, once spent, to fire again; how far clear of what it is on a gun is;
;how many numbers a corner of a mesh of ./looks.inc is
(defq +aim_near (n2d 0.035) +think_every (n2d 0.4) +gun_favours (n2d 0.7) +gun_again (n2d 0.95) +arm_clear (n2d 0.012) +arm_near (n2d 0.03) +look_stride 12
	;how fast a missile turns to what it follows, a second; how bright a bolt is
	;to what is round it, and a missile's motor
	+missile_turns (n2d 4) +bolt_shines (n2d 1.3) +motor_shines (n2d 1.8) +arm_rest (n2d 0.12)
	;how it is turned on what it is on, that all have ahead along z: about y, and
	;one that hangs, about x
	+mount_up (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_pi) +mount_down (quat-axis-angle (doubles +double_1 +double_0 +double_0) +double_pi))

(defun gun-harm (weapon)
	; (gun-harm weapon) -> double
	;what one shot of a weapon takes off what it hits: as big round as it is, 1 a
	;light gun's, so one twice as wide is four of those
	(defq wide (/ (elem-get (elem-get +weapons weapon) +gun_wide) (elem-get (elem-get +weapons +weapon_light) +gun_wide)))
	(* wide wide))

(defun arm-make (weapon)
	; (arm-make weapon) -> make
	;a weapon as lib/rig/battery.inc has one, a +make
	(enum-bind +gun (elem-get +weapons weapon) high reach radius lines rate low top)
	(list weapon +double_0 (doubles +double_0 high +double_0) rate +double_0 high reach (+ radius +arm_clear) (map (const n2d) lines) +arm_near low top))

(defun arm-ways (key make at mount meshes)
	; (arm-ways key make at mount meshes) -> (clear fire)
	;its field of fire, made the once: of the meshes of what it is on, (mesh at)
	;each, and how far one of its shots may go by that
	(defq got (some (# (if (eql (first %0) key) (rest %0))) *arm_ways*))
	(unless got
		;of a mesh that is off from it, its arm is off the other way
		(defq up (quat-vec3-rot mount +battery_y) hosts (map (# (battery-host (nums-convert (first %0) (doubles)) +look_stride)) meshes)
			ways (lambda (out) (battery-between (reduce (const nums-max) (map (lambda (host (& off)) (battery-clear make (nums-sub at off) up host out mount)) hosts meshes))))
			got (list (ways :nil) (ways +double_1)))
		(push *arm_ways* (cat (list key) got)))
	got)

(defun arm-battery (key arm mount meshes)
	; (arm-battery key arm mount meshes) -> battery
	;an arm, (weapon at), on what its meshes are of
	(bind '(weapon at) arm)
	(defq make (arm-make weapon) at (doubles-of at))
	(bind '(clear fire) (arm-ways key make at mount meshes))
	(battery-new make at mount clear fire))
;module

(defun crew-battery (kind)
	; (crew-battery kind) -> battery
	;what one of the crew has, on its body, its head before it
	(defq meshes (look-meshes kind))
	(arm-battery kind (elem-get +crew_arms kind) +mount_up (list (list (elem-get meshes +droid_body) (doubles +double_0 +double_0 +double_0))
		(list (elem-get meshes +droid_head) (doubles-of (elem-get (elem-get +crew_looks kind) +look_neck))))))

(defun drone-battery ()
	; (drone-battery) -> battery
	;a drone's, hung under it
	(arm-battery :drone +drone_arm +mount_down (list (list (first (drone-meshes)) (doubles +double_0 +double_0 +double_0)))))

(defun battery-turns (b)
	; (battery-turns b) -> (house gun)
	;how its house is turned on what it is on, and its gun in that, as meshes
	;made looking along z are
	(enum-bind +battery b mount yaw lift)
	(defq back (quat-conj mount))
	(list (quat-mul (quat-mul mount (quat-axis-angle +battery_y yaw)) back) (quat-mul (quat-mul mount (quat-axis-angle +battery_x lift)) back)))

(defclass Gunner (battery) :nil
	; (Gunner battery) -> gunner
	;its charge at any of its cycle, so that no two are in step
	(defq weapon (elem-get (elem-get battery +battery_make) +make_kind))
	(enum-bind +gun (elem-get +weapons weapon) cost every pause back)
	(def this :battery battery :weapon weapon :charge (Charge cost every pause back) :clock +double_0 :spent :t :think +double_0 :mark :nil :barrel 0)
	(def (get :charge this) :level (rnd-unit))

	(defmethod :pick (at turn targets world &optional favoured)
		; (. gunner :pick at turn targets world [favoured]) -> :nil | num
		;the nearest of the targets, (at vel radius) or :nil each, that its gun turns to,
		;clear of what it is on, with nothing of the world's in the way; one of
		;them, the favoured, taken to be a little nearer than it is
		(defq battery (get :battery this) best :nil least (elem-get (elem-get +weapons (get :weapon this)) +gun_far))
		(enum-bind +battery battery make fire)
		(defq from (nums-add at (quat-vec3-rot turn (elem-get battery +battery_at))) top (elem-get make +make_top) low (elem-get make +make_low))
		(each (lambda (target)
				(when target
					(defq way (nums-sub (first target) from) far (vec-length way) seems (if (eql (!) favoured) (* far +gun_favours) far))
					(when (and (> far +double_1/4) (< seems least))
						(bind '(yaw lift) (battery-aim battery at turn (first target)))
						(and (<= low lift top) (>= lift (battery-least fire yaw)) (not (. world :cast from (nums-scale way (recip far)) far))
							(setq best (!) least seems)))))
			targets)
		best)

	(defmethod :step (dt at turn targets world &optional favoured)
		; (. gunner :step dt at turn targets world [favoured]) -> ((at way mark) ...)
		;its gun on by dt, on what is there and turned so, toward what it means to
		;hit, and the shots it fires now, if any
		(raise :battery :weapon :charge :clock :spent :think :mark :barrel)
		(enum-bind +gun (elem-get +weapons weapon) lines tiers rate low top cost every pause back salvo pace stray)
		(setq think (- think dt) clock (+ clock dt))
		(. charge :step clock dt)
		(defq level (get :level charge))
		(setq spent (cond ((< level cost) :t) ((>= level +gun_again) :nil) (spent)))
		(when (or (<= think +double_0) (not mark) (>= mark (length targets)) (not (elem-get targets mark)))
			(setq mark (when (<= think +double_0) (setq think +think_every) (. this :pick at turn targets world favoured))))
		(defq out (list) aim (list +double_0 +arm_rest))
		(when mark
			(bind '(to vel &ignore) (elem-get targets mark))
			(setq aim (battery-aim battery at turn (nums-add to (nums-scale vel (/ (vec-dist to at) pace))))))
		(bind '(yaw lift) aim)
		(battery-turn battery yaw lift dt)
		(when (and mark (not spent) (. charge :ready? clock))
			(defq has_yaw (elem-get battery +battery_yaw) has_lift (elem-get battery +battery_lift))
			(when (and (< (abs (- (rig-slew has_yaw yaw +double_pi) has_yaw)) +aim_near) (< (abs (- lift has_lift)) +aim_near) (>= has_lift (battery-least (elem-get battery +battery_fire) has_yaw)))
				;a barrel each, a row of them over another, and those that go
				;together go side by side, however far off their aim
				(defq muzzles (battery-muzzles battery at turn) up (second (quat-axes (quat-mul turn (third (battery-pose battery))))) off (nums-scale (rnd-way) (* stray (rnd-unit)))
					muzzles (apply (const cat) (map (lambda (tier) (map (lambda ((from way)) (list (nums-add from (nums-scale up tier)) way)) muzzles)) (map (const n2d) tiers))))
				(setq barrel (% (inc barrel) (length muzzles)))
				(. charge :spend clock)
				(each (lambda ((from way)) (push out (list from (vec-norm (nums-add way off)) mark)))
					(if salvo muzzles (list (elem-get muzzles barrel))))))
		(lower :clock :spent :think :mark :barrel)
		out)
)

(defclass Shots () :nil
	; (Shots) -> shots
	(def this :all (list))

	(defmethod :fire (at way side weapon mark)
		; (. shots :fire at way side weapon mark) -> shots
		(push (get :all this) (list at way (elem-get (elem-get +weapons weapon) +gun_far) side weapon (if (= weapon +weapon_missiles) mark)))
		this)

	(defmethod :step (dt targets world)
		; (. shots :step dt targets world) -> ((side weapon at way which) ...)
		;all of them on by dt, and what they met: whose shot, of which weapon, where
		;and going which way, and which of the targets of that side, :nil the
		;world's; targets of each +side are what it shoots at, (at vel radius) or
		;:nil each
		(defq met (list))
		(def this :all (filter (lambda (shot)
				(enum-bind +shot shot at way far side weapon mark)
				(defq pace (elem-get (elem-get +weapons weapon) +gun_pace) long (* pace dt) theirs (elem-get targets side) which :nil
					;a missile turns to what it follows, if that is still there
					followed (and mark (< mark (length theirs)) (elem-get theirs mark)))
				(if followed (setq way (vec-norm (vec-lerp way (vec-norm (nums-sub (first followed) at)) (min +double_1 (* dt +missile_turns))))))
				(defq stop (if (defq hit (. world :cast at way long)) (second hit)))
				(each (lambda (target)
						(when target
							(bind '(to & radius) target)
							(defq off (nums-sub to at) along (max +double_0 (min long (vec-dot off way))))
							(and (< (vec-dist off (nums-scale way along)) radius) (or (not stop) (< along stop)) (setq stop along which (!)))))
					theirs)
				(if stop (push met (list side weapon (nums-add at (nums-scale way stop)) way which)))
				(elem-set shot +shot_at (nums-add at (nums-scale way long)))
				(elem-set shot +shot_way way)
				(elem-set shot +shot_far (- far long))
				(and (not stop) (> far long))) (get :all this)))
		met)

	(defmethod :lights (eye)
		; (. shots :lights eye) -> lights
		;each as a light, (light-of), of its colour, a bolt's in its middle and a
		;missile's at its tail
		(map (lambda (shot)
				(enum-bind +shot shot at way far side weapon)
				(defq long (elem-get (elem-get +weapons weapon) +gun_long) tail? (= weapon +weapon_missiles))
				(light-of eye (nums-sub at (nums-scale way (if tail? long (* long +double_1/2)))) (if tail? +motor_shines +bolt_shines) (if tail? +motor_colour (elem-get +shot_colours side))))
			(get :all this)))

	(defmethod :draws (mesh lens eye)
		; (. shots :draws mesh lens eye) -> (draws glows)
		;each as it is seen, a bolt or a missile, meshes mesh and the next, and the
		;glow of it, mesh the one after
		(defq draws (list) glows (list))
		(each (lambda (shot)
				(enum-bind +shot shot at way far side weapon)
				(enum-bind +gun (elem-get +weapons weapon) wide long)
				(defq tail? (= weapon +weapon_missiles) colour (if tail? +motor_colour (elem-get +shot_colours side)))
				(push draws (bolt-draw (if tail? (inc mesh) mesh) lens eye at way wide long colour +bolt_files (* far +double_2) (if tail? +double_-1 +double_1)))
				(push glows (bolt-glow (+ mesh 2) lens eye at way wide long colour +glow_files)))
			(get :all this))
		(list draws glows))
)

;module
(export-symbols '(gun-harm crew-battery drone-battery battery-turns))
(export-classes '(Gunner Shots))
(env-pop)
