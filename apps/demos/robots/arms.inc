;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Arms: what the crew and the drones shoot with. A weapon is a row of numbers,
; +weapons; where each of the crew may have one, +crew_mounts, and what it has there
; if nothing else is said, +crew_fits: any goes anywhere. Each is a
; battery of lib/physics/battery.inc's, that turns and lifts over what of its own
; it stands on is in the way, by a table of that one's own meshes. One may have
; two, out from its sides as arms are, or side by side on its back.
;
; A Gunner has one, and shoots it at what it is told of: the nearest it can turn
; to and see, led by how fast that goes, once its gun is on it, till its charge is
; spent, and then waits for that to come back.
;
; Shots are what has been fired, all sides': each flies till it meets something of
; the other side, or of the course, and says so.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "lib/physics/battery.inc")
(import "lib/gpu/bolts.inc")
(import "lib/gpu/charge.inc")
(import "lib/gpu/lights.inc")
(import "lib/gpu/trails.inc")
(import "./looks.inc")

;a gun on one: its weapon, how it stands there, and where: on top, hung under, or
;out from a side
(enums +fitted 0
	(enum weapon stand at))
(enums +stand 0
	(enum top under left right))
;of each +weapon: how high its guns tilt over what it stands on, how far their ends are
;ahead of that, how round one is, how far each is to the side, and over the middle, all
;where ./looks.inc's barrels are; how fast it turns
;and tilts, radians a second, the least it tilts and the most; its charge,
;(Charge) of lib/gpu/charge.inc: what a shot takes of that, how long between two,
;seconds, how long after the last it begins to come back, and how fast; does it fire all its guns at once, or one after another;
;how fast a shot goes, metres a second, how far, how wide and how long it is, a bolt a hair narrower than its barrel, and what
;it takes off what it hits is by that, (gun-harm); how hard it knocks that, newton
;seconds, how hard its own kicks, and how far off its aim it may go, radians; how
;heavy it is, a +class; and is it a missile, that follows what it is shot at
(enums +gun 0
	(enum high reach radius lines tiers rate low top cost every pause back salvo pace far wide long knock kick stray class homes))
;how heavy a gun is, and one of the crew, that has none heavier than it is itself
(enums +class 0
	(enum light medium heavy))
(defun weapon-rows ()
	; (weapon-rows) -> ((num | list ...) ...)
	(map (lambda (row) (map (# (if (num? %0) (n2d %0) %0)) row)) `(
		(0.066 0.185 0.022 (0.0) (0.0) 5.0 -0.6 1.4 0.12 0.25 0.4 0.3 :t 30.0 45.0 0.021 0.55 1.5 1.0 0.012 ,+class_light :nil)
		(0.062 0.2 0.024 (-0.034 0.034) (0.0) 4.0 -0.6 1.4 0.16 0.3 0.4 0.3 :t 30.0 45.0 0.021 0.55 1.5 1.2 0.014 ,+class_light :nil)
		(0.09 0.135 0.03 (-0.034 0.034) (0.036 -0.03) 3.0 -0.3 1.35 0.24 0.4 0.5 0.1 :nil 12.0 36.0 0.04 0.16 8.0 2.0 0.0 ,+class_light :t)
		(0.08 0.4 0.036 (0.0) (0.0) 3.0 -0.35 1.2 0.22 0.6 0.6 0.25 :t 36.0 60.0 0.033 0.9 6.0 4.0 0.006 ,+class_medium :nil)
		(0.08 0.4 0.036 (-0.043 0.043) (0.0) 2.4 -0.35 1.2 0.33 0.9 0.8 0.2 :t 36.0 60.0 0.033 0.9 6.0 8.0 0.006 ,+class_heavy :nil)
		(0.1 0.135 0.03 (-0.068 0.0 0.068) (0.036 -0.03) 2.2 -0.3 1.35 0.17 0.35 0.5 0.1 :nil 11.0 40.0 0.05 0.2 12.0 4.0 0.0 ,+class_heavy :t)
		(0.062 0.185 0.022 (0.0) (0.0) 2.6 -0.15 1.45 0.33 0.45 0.5 0.3 :t 22.0 35.0 0.021 0.5 2.5 0.4 0.03 ,+class_light :nil))))
(defq +weapons `',(weapon-rows)
	;the places each of the crew has for a gun, how it stands there and where, any
	;+weapon in any of them, and what is in them if nothing is said
	+crew_mounts `'(((,+stand_top (0.0 0.122 0.13))) ((,+stand_top (0.0 0.087 0.02))) ((,+stand_top (0.0 0.133 -0.24))) ((,+stand_top (0.0 0.212 0.1))) ((,+stand_top (0.0 0.262 -0.03))) ((,+stand_top (0.05 0.152 -0.103)))
		((,+stand_top (0.14 0.107 -0.02)) (,+stand_top (-0.14 0.107 -0.02))) ((,+stand_top (0.18 0.147 -0.1)) (,+stand_top (-0.18 0.147 -0.1))) ((,+stand_top (0.0 0.272 -0.05))) ((,+stand_top (0.0 0.238 -0.23)))
		((,+stand_top (0.0 0.1 -0.04))) ((,+stand_left (0.255 0.065 0.065)) (,+stand_right (-0.255 0.065 0.065))))
	+crew_fits `'((,+weapon_light) (,+weapon_light) (,+weapon_twin) (,+weapon_missiles) (,+weapon_light) (,+weapon_cannon) (,+weapon_twin ,+weapon_pod) (,+weapon_missiles ,+weapon_missiles) (,+weapon_lance) (,+weapon_pod) (,+weapon_pod) (,+weapon_cannon ,+weapon_missiles))
	;how heavy each is, a +class: four of each
	+crew_class (nums +class_light +class_light +class_medium +class_heavy +class_medium +class_heavy +class_light +class_heavy +class_medium +class_medium +class_light +class_heavy)
	;a squad, each a (kind [weapons]): one of each of the crew, a dozen
	+squad_first `'((,+crew_worker) (,+crew_stilts) (,+crew_hound) (,+crew_trike) (,+crew_crab) (,+crew_roller) (,+crew_buggy) (,+crew_half) (,+crew_bruiser) (,+crew_tracker) (,+crew_launcher) (,+crew_brawler))
	;what each can take, 1 a light gun's shot, and how big it blows up, 1 a drone
	+crew_armour (doubles (n2d 12) (n2d 9.6) (n2d 14.4) (n2d 24) (n2d 12) (n2d 21.6) (n2d 10.8) (n2d 19.2) (n2d 15.6) (n2d 18) (n2d 9.6) (n2d 24)) +crew_blast (doubles (n2d 1.2) (n2d 1.1) (n2d 1.3) (n2d 1.8) (n2d 1.2) (n2d 1.6) (n2d 1.2) (n2d 1.8) (n2d 1.4) (n2d 1.5) (n2d 1.1) (n2d 1.8))
	;the drones', and the colour of a shot of each side's
	+drone_arm `'(,+weapon_sting ,+stand_under (0.0 -0.082 -0.03)) +shot_colours `',(list (doubles (n2d 0.25) (n2d 0.6) +double_1) (doubles +double_1 (n2d 0.16) (n2d 0.08)) (doubles +double_1 (n2d 0.75) (n2d 0.1)))
	;and in a battle, bolts and missiles: blue's yellow, red's green, the drones' red
	+bout_colours `',(list (doubles +double_1 (n2d 0.8) (n2d 0.08)) (doubles (n2d 0.12) +double_1 (n2d 0.2)) (doubles +double_1 (n2d 0.16) (n2d 0.08)))
	;the fields of fire made so far, of the crew's and the drones', (clear fire) by its key
	*arm_ways* (pmap))

;a shot in the air: where it is, the way it goes, how far it has yet to go,
;whose, a +side, of which +weapon, what it follows, the number of one of the
;other side's, or :nil, and what a missile's trail goes on from, (. trails :lay)
(enums +shot 0
	(enum at way far side weapon mark trail by))
;the meshes of shots, one after another: a bolt, a missile, and the glow of either
(enums +shot_mesh 0
	(enum bolt missile glow))
;where a part of a robot or a drone is, as droid_vertex.shader has it: its place, how long it
;is made, and its turn; what is after it is the same for all of a robot
(enums +part_at 0
	(enum x y z long turn_x turn_y turn_z turn_w))

(defmacro part-push (to at long turn)
	; (part-push to at long turn) -> to
	;a +part_at put on the end of a doubles: at and turn are names, and a shader has a
	;turn x y z w, lib/gpu/shaders/quat.shader
	(static-qq (push ,to (first ,at) (second ,at) (third ,at) ,long (second ,turn) (third ,turn) (last ,turn) (first ,turn))))

;module
(env-push)

;how near its aim a gun is to be to fire, radians; how often a gunner thinks
;again of what to shoot at, seconds, how far off one it favours seems, of how far
;it is, and how much of its charge it is to have back, once spent, to fire again; how far clear of what it is on a gun is;
;how many numbers a corner of a mesh of ./looks.inc is
(defq +aim_near (n2d 0.035) +think_every (n2d 0.4) +gun_favours (n2d 0.7) +gun_again (n2d 0.95) +arm_clear (n2d 0.012) +arm_near (n2d 0.03) +look_stride 12
	;how fast a missile turns to what it follows, a second; how bright a bolt is
	;to what is round it, and a missile's motor
	+missile_turns (n2d 4) +bolt_shines (n2d 1.3) +motor_shines (n2d 1.8) +arm_rest (n2d 0.12) +drone_key "drone"
	;how it is turned on what it is on, that all have ahead along z: about y, and
	;one that hangs, about x
	+mount_up (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_pi) +mount_down (quat-axis-angle (doubles +double_1 +double_0 +double_0) +double_pi)
	;and over on to its left side, and its right
	+mount_over (doubles +double_0 +double_0 +double_1))

(defun stand-mount (stand)
	; (stand-mount stand) -> (mount made)
	;how a gun that stands so is turned on what has it, and how the meshes of one
	;are made to be
	(case stand
		(+stand_top (list +mount_up +mount_up))
		(+stand_under (list +mount_down +mount_down))
		(:t (list (quat-mul (quat-axis-angle +mount_over (if (= stand +stand_left) (const (neg +double_hpi)) +double_hpi)) +mount_up) +mount_up))))

(defun gun-homes? (weapon)
	; (gun-homes? weapon) -> :t | :nil
	(elem-get (elem-get +weapons weapon) +gun_homes))

(defun gun-harm (weapon)
	; (gun-harm weapon) -> double
	;what one shot of a weapon takes off what it hits: as big round as it is, 1 a
	;light gun's, so one twice as wide is four of those
	(defq wide (/ (elem-get (elem-get +weapons weapon) +gun_wide) (elem-get (elem-get +weapons +weapon_light) +gun_wide)))
	(* wide wide))

(defun arm-make (weapon)
	; (arm-make weapon) -> make
	;a weapon as lib/physics/battery.inc has one, a +make
	(enum-bind +gun (elem-get +weapons weapon) high reach radius lines rate low top)
	(list weapon +double_0 (doubles +double_0 high +double_0) rate +double_0 high reach (+ radius +arm_clear) (map (const n2d) lines) +arm_near low top))

(defun arm-ways (key make at mount meshes)
	; (arm-ways key make at mount meshes) -> (clear fire)
	;its field of fire, made the once: of the meshes of what it is on, (meshes) ->
	;((mesh at) ...), not asked for if it is made, and how far one of its shots may go by that
	(defq got (pfind *arm_ways* key))
	(unless got
		;of a mesh that is off from it, its arm is off the other way
		(defq meshes (meshes) up (quat-vec3-rot mount +battery_y) hosts (map (# (battery-host (nums-convert (first %0) (doubles)) +look_stride)) meshes)
			ways (lambda (out) (battery-between (reduce (const nums-max) (map (lambda (host (& off)) (battery-clear make (nums-sub at off) up host out mount)) hosts meshes))))
			got (list (ways :nil) (ways +double_1)))
		(pinsert *arm_ways* key got))
	got)

(defun arm-battery (key fitted meshes)
	; (arm-battery key fitted meshes) -> battery
	;a gun, a +fitted, on what (meshes) -> ((mesh at) ...) are of, its own what its meshes were made
	;to be
	(bind '(weapon stand at) fitted)
	(bind '(mount made) (stand-mount stand))
	(defq make (arm-make weapon) at (doubles-of at))
	(bind '(clear fire) (arm-ways key make at mount meshes))
	(battery-new make at mount clear fire made))
;module

(defun fitted-base (fitted)
	; (fitted-base fitted) -> (at high)
	;where a gun stands, and from there, as its meshes are made, to where it tilts
	(bind '(weapon stand at) fitted)
	(defq high (first (elem-get +weapons weapon)))
	(list (doubles-of at) (doubles +double_0 (if (= stand +stand_under) (neg high) high) +double_0)))

(defun crew-fitted (kind &optional weapons)
	; (crew-fitted kind [weapons]) -> ((weapon stand at) ...)
	;the guns of one of the crew, a +fitted each: a +weapon for each of its places,
	;or those of +crew_fits, none heavier than that one may have
	(each (# (if (> (elem-get (elem-get +weapons %0) +gun_class) (n2d (elem-get +crew_class kind))) (throw "A gun too heavy for what it is on !" (list kind %0)))) (ifn weapons '()))
	(map (const cat) (map (const list) (ifn weapons (elem-get +crew_fits kind))) (elem-get +crew_mounts kind)))

(defun gun-about (fitted)
	; (gun-about fitted) -> (doubles at)
	;what is to be clear of a gun, a +fitted, by any beside it, (arm-about) as it
	;stands there, and where that is
	(bind '(weapon stand at) fitted)
	(bind '(mount &ignore) (stand-mount stand))
	(list (reduce (# (cat %0 (quat-vec3-rot mount (slice %1 0 3)) (slice %1 3 +look_stride))) (partition (nums-convert (arm-about weapon) (doubles)) +look_stride) (doubles)) (doubles-of at)))

(defun crew-host (kind)
	; (crew-host kind) -> ((mesh at) ...)
	;what of one of the crew a gun on it is to be clear of: its body, its beacon, and
	;its head, looking ahead and as far as it turns to either side
	(defq meshes (look-meshes kind) look (elem-get +crew_looks kind) head (partition (nums-convert (elem-get meshes +droid_head) (doubles)) +look_stride) neck (doubles-of (elem-get look +look_neck)))
	(cat (list (list (elem-get meshes +droid_body) (doubles +double_0 +double_0 +double_0)) (list (elem-get meshes +droid_beacon) (doubles-of (elem-get look +look_beacon))))
		(map (lambda (turn)
				(defq round (quat-axis-angle +battery_y turn))
				(list (reduce (# (cat %0 (quat-vec3-rot round (slice %1 0 3)) (slice %1 3 +look_stride))) head (doubles)) neck))
			(list (neg +look_most) +double_0 +look_most))))

(defun crew-keys (kind fitted)
	; (crew-keys kind fitted) -> (key ...)
	;of each of those guns, by which its field of fire is known, that is by them all
	(defq all (reduce (# (cat %0 " " (str (elem-get %1 +fitted_weapon)))) fitted (str kind)))
	(map! (# (cat all " " (str (!)))) '() 0 (length fitted)))

(defun crew-batteries (kind fitted)
	; (crew-batteries kind fitted) -> (battery ...)
	;those guns, on one of the crew, (crew-host), and any other gun beside it,
	;whichever way that is turned
	(defq all_fitted fitted)
	(map (lambda (key fit)
			(defq which (!))
			(arm-battery key fit (lambda ()
				(cat (crew-host kind) (map (const gun-about) (filter (lambda (&ignore) (/= (!) which)) all_fitted))))))
		(crew-keys kind fitted) fitted))

(defun drone-battery ()
	; (drone-battery) -> battery
	;a drone's, hung under it
	(arm-battery +drone_key +drone_arm (lambda () (list (list (first (drone-meshes)) (doubles +double_0 +double_0 +double_0))))))

(defun arms-keys (kind weapons)
	; (arms-keys kind weapons) -> (key ...)
	;of the guns of one of the crew, weapons as (crew-fitted), or a drone's if kind
	;is +crew_size
	(if (= kind +crew_size) (list +drone_key) (crew-keys kind (crew-fitted kind weapons))))

(defun arms-ways (kind weapons)
	; (arms-ways kind weapons) -> doubles
	;the fields of fire of those guns, one after another, for (arms-had) of another
	;task, so a farm may make them
	(apply (const cat) (map (# (cat (elem-get %0 +battery_clear) (elem-get %0 +battery_fire)))
		(if (= kind +crew_size) (list (drone-battery)) (crew-batteries kind (crew-fitted kind weapons))))))

(defun arms-had (kind weapons ways)
	; (arms-had kind weapons ways)
	;those another task has made, so they are not made here
	(each (lambda (key both)
			(unless (pfind *arm_ways* key)
				(pinsert *arm_ways* key (partition both +yaw_ways))))
		(arms-keys kind weapons) (partition ways (* 2 +yaw_ways))))

(defun arms-wanted (members)
	; (arms-wanted members) -> ((kind weapons) ...)
	;of a squad's members, (kind [weapons]) each, and a drone, those whose fields of
	;fire are not made yet
	(filter (lambda ((kind weapons)) (notevery (# (pfind *arm_ways* %0)) (arms-keys kind weapons)))
		(cat (map (lambda ((kind &optional weapons)) (list kind weapons)) members) (list (list +crew_size :nil)))))

(defun battery-turns (b)
	; (battery-turns b) -> (house gun)
	;how its house is turned on what it is on, and its gun in that, as their
	;meshes, that look along z, are
	(enum-bind +battery b mount yaw lift own)
	(defq back (quat-conj own))
	(list (quat-mul (quat-mul mount (quat-axis-angle +battery_y yaw)) back) (quat-mul (quat-mul own (quat-axis-angle +battery_x lift)) back)))

(defclass Gunner (battery) :nil
	; (Gunner battery) -> gunner
	;its charge at any of its cycle, so that no two are in step
	(defq weapon (elem-get (elem-get battery +battery_make) +make_kind))
	(enum-bind +gun (elem-get +weapons weapon) cost every pause back)
	(def this :battery battery :weapon weapon :charge (Charge cost every pause back) :clock +double_0 :spent :t :think +double_0 :mark :nil :barrel 0)
	(def (get :charge this) :level (rnd-unit))

	(defmethod :pick (at turn targets world &optional favoured worths)
		; (. gunner :pick at turn targets world [favoured worths]) -> :nil | num
		;the nearest of the targets, (at vel radius) or :nil each, that its gun turns to,
		;clear of what it is on, with nothing of the world's in the way; one of
		;them, the favoured, taken to be a little nearer than it is. Given what each
		;is worth, it is the one worth most, of those in its reach, and none that is
		;worth 0 or less, or that is not among those
		(defq battery (get :battery this) best :nil reach (elem-get (elem-get +weapons (get :weapon this)) +gun_far) least (if worths +double_0 reach))
		(enum-bind +battery battery make fire)
		(defq from (nums-add at (quat-vec3-rot turn (elem-get battery +battery_at))))
		(enum-bind +make make top low)
		(each (lambda (target)
				(when target
					(defq way (nums-sub (first target) from) far (vec-length way) seems (cond
						(worths (if (< (!) (length worths)) (neg (elem-get worths (!))) +double_0))
						((eql (!) favoured) (* far +gun_favours))
						(far)))
					(when (and (< +double_1/4 far reach) (< seems least))
						(bind '(yaw lift) (battery-aim battery at turn (first target)))
						(and (<= low lift top) (>= lift (battery-least fire yaw)) (not (. world :cast from (nums-scale way (recip far)) far))
							(setq best (!) least seems)))))
			targets)
		best)

	(defmethod :step (dt at turn targets world &optional favoured worths)
		; (. gunner :step dt at turn targets world [favoured worths]) -> ((at way mark) ...)
		;its gun on by dt, on what is there and turned so, toward what it means to
		;hit, (:pick), and the shots it fires now, if any
		(raise :battery :weapon :charge :clock :spent :think :mark :barrel)
		(enum-bind +gun (elem-get +weapons weapon) lines tiers rate low top cost every pause back salvo pace stray)
		(setq think (- think dt) clock (+ clock dt))
		(. charge :step clock dt)
		(defq level (get :level charge))
		(setq spent (cond ((< level cost) :t) ((>= level +gun_again) :nil) (spent)))
		(when (or (<= think +double_0) (not mark) (>= mark (length targets)) (not (elem-get targets mark)))
			(setq mark (when (<= think +double_0) (setq think +think_every) (. this :pick at turn targets world favoured worths))))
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

(defclass Shots (&optional colours) :nil
	; (Shots [colours]) -> shots
	;colours are each +side's, of its bolts and its missiles; if not said a bolt is of
	;its side's and a missile of its motor's
	(def this :all (list) :bolts (ifn colours +shot_colours) :motors (ifn colours (map! (const (lambda () +motor_colour)) '() 0 +side_size)))

	(defmethod :colour (side weapon)
		; (. shots :colour side weapon) -> doubles
		(elem-get (get (if (gun-homes? weapon) :motors :bolts) this) side))

	(defmethod :fire (at way side weapon mark &optional by)
		; (. shots :fire at way side weapon mark [by]) -> shots
		;by is which of its side fired it, to be told of what it met
		(push (get :all this) (list at way (elem-get (elem-get +weapons weapon) +gun_far) side weapon (if (gun-homes? weapon) mark) :nil by))
		this)

	(defmethod :step (dt targets world)
		; (. shots :step dt targets world) -> ((side weapon at way which by) ...)
		;all of them on by dt, and what they met: whose shot, of which weapon, where
		;and going which way, which of the targets of that side, :nil the
		;world's, and who fired it; targets of each +side are what it shoots at, (at vel radius) or
		;:nil each
		(defq met (list))
		(def this :all (filter (lambda (shot)
				(enum-bind +shot shot at way far side weapon mark by)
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
				(if stop (push met (list side weapon (nums-add at (nums-scale way stop)) way which by)))
				(elem-set shot +shot_at (nums-add at (nums-scale way long)))
				(elem-set shot +shot_way way)
				(elem-set shot +shot_far (- far long))
				(and (not stop) (> far long))) (get :all this)))
		met)

	(defmethod :clear ()
		; (. shots :clear) -> shots
		;none in the air
		(def this :all (list))
		this)

	(defmethod :lights (eye)
		; (. shots :lights eye) -> lights
		;each as a light, (light-of), of its colour, a bolt's in its middle and a
		;missile's at its tail
		(map (lambda (shot)
				(enum-bind +shot shot at way far side weapon)
				(defq long (elem-get (elem-get +weapons weapon) +gun_long) tail? (gun-homes? weapon))
				(light-of eye (nums-sub at (nums-scale way (if tail? long (* long +double_1/2)))) (if tail? +motor_shines +bolt_shines) (. this :colour side weapon)))
			(get :all this)))

	(defmethod :trails (trails seconds dt)
		; (. shots :trails trails seconds dt) -> shots
		;what the missiles' motors have left in the last dt, laid in trails
		(each (lambda (shot)
				(enum-bind +shot shot at way weapon trail)
				(if (gun-homes? weapon) (elem-set shot +shot_trail (. trails :lay at way (elem-get (elem-get +weapons weapon) +gun_long) trail seconds dt))))
			(get :all this))
		this)

	(defmethod :draws (mesh lens eye)
		; (. shots :draws mesh lens eye) -> (draws going coming)
		;each as it is seen, a bolt or a missile, that spins, and the glow of it, of
		;those going away from the eye and of those coming toward it, their trails
		;between, (bolt-coming?); their meshes a +shot_mesh each, from mesh on
		(defq shots (map (lambda (shot)
				(enum-bind +shot shot at way far side weapon)
				(enum-bind +gun (elem-get +weapons weapon) pace wide long)
				(defq tail? (gun-homes? weapon))
				(list (+ mesh (if tail? +shot_mesh_missile +shot_mesh_bolt)) at way wide long (. this :colour side weapon) (* far (/ +motor_spin (neg pace))) (if tail? +double_-1 +double_1)))
			(get :all this)))
		(cat (list (bolts-draws shots lens eye +bolt_files)) (bolts-glows shots (+ mesh +shot_mesh_glow) lens eye +glow_files)))
)

;module
(export-symbols '(gun-harm gun-homes? fitted-base crew-fitted crew-batteries drone-battery arms-ways arms-had arms-wanted battery-turns))
(export-classes '(Gunner Shots))
(env-pop)
