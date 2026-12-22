(report-header "Fleet: the station and the corvette made whole, the ships at their berths, their names, and the batteries: posed as their bones are, over what is in the way, never through it, on what they track")

(import "apps/demos/fleet/ships.inc")
(import "apps/demos/fleet/names.inc")
(import "lib/mesh/check.inc")

(defq tfl_near (/ +double_1 (const (n2d 1000000))) tfl_0 (const (doubles +double_0 +double_0 +double_0))
	tfl_frame (list +station_x +station_y +station_z) tfl_stride (+ +station_vert_size 3))

(defun tfl-near? (a b)
	; (tfl-near? a b) -> :t | :nil
	;are two places, or two turns, the one
	(< (vec-dist a b) tfl_near))

;every mesh is of whole triangles, each turned as its normal says
(each (lambda (name mesh)
		(assert-eq (cat name ": whole triangles") 0 (% (length mesh) (* 3 tfl_stride)))
		(assert-eq (cat name ": every triangle turned as its normal says") 0 (mesh-misturned (nums-convert mesh (doubles)) tfl_stride)))
	'("spindle" "hub" "spoke" "port" "clamp" "solar wing" "armed spoke" "corvette") (push (station-meshes) (corvette-mesh)))

;the station's parts: a spoke to each section in its pieces, the outer
;piece of every +armed_every armed, as the batteries' hosts are
(defq tfl_parts (map (const first) (station-parts tfl_frame +double_1)))
(defun tfl-count (part)
	; (tfl-count part) -> num
	(length (filter (# (= %0 part)) tfl_parts)))
(assert-eq "the pieces of the spokes" (* +ring_sections +spoke_pieces) (+ (tfl-count +part_spoke) (tfl-count +part_armed)))
(assert-eq "an armed spoke for each host of one" (length *armed_spokes*) (tfl-count +part_armed))
(assert-list-eq "one spindle, hub and port, two wings, a clamp a berth" (list 1 1 1 2 +clamps)
	(map tfl-count (list +part_spindle +part_hub +part_port +part_solar +part_clamp)))

;a wing's cells face the sun as near as its mast lets them: no other turn
;about it is nearer
(defun tfl-faces (sun a turn)
	; (tfl-faces sun a turn) -> double
	;how squarely a wing a about the axis, turned so about its mast, faces
	(defq along (- (* (second sun) (cos a)) (* (first sun) (sin a))))
	(- (* (third sun) (cos turn)) (* along (sin turn))))
(assert-true "a wing faces the sun as near as it can" (every (lambda (a)
		(defq sun (vec-norm (doubles (const (n2d 0.6)) +double_-1/2 (const (n2d 0.3)))))
		(bind '(c s) (station-wing-turn sun a))
		(defq turn (atan2 s c) best (tfl-faces sun a turn))
		(every (# (<= (tfl-faces sun a (+ turn %0)) best)) (list +double_1/10 +double_-1/10 +double_1 +double_pi)))
	(list +double_0 +double_1 +double_pi)))

;five ships, one at the berth and one a clamp, each nose on, none in
;another's way: their middles further apart than a ship is wide
(defq tfl_ships (corvette-berths tfl_frame) tfl_mids (map (lambda ((at turn))
	(nums-add at (quat-vec3-rot turn (doubles +double_0 +double_0 (* +corvette_long +double_1/2))))) tfl_ships))
(assert-eq "a ship at the berth and at each clamp" (inc +clamps) (length tfl_ships))
(assert-true "each its nose nearest the station" (every (lambda ((at &ignore) mid) (< (vec-length at) (vec-length mid))) tfl_ships tfl_mids))
(assert-true "none in another's way" (every (lambda (a)
		(defq i (!))
		(every (# (or (= (!) i) (> (vec-dist a %0) (* +corvette_round +double_2)))) tfl_mids))
	tfl_mids))

;names, of the seed: the same twice, all different, short enough
(defq tfl_names (ship-names 1234 5))
(assert-list-eq "a seed's names the same twice" tfl_names (ship-names 1234 5))
(assert-true "no two the same" (every (lambda (n) (= 1 (length (filter (# (eql %0 n)) tfl_names)))) tfl_names))
(assert-true "each as long as a plate takes" (every (# (<= +name_least (length %0) +name_most)) tfl_names))

;the rows of every host: a type there is, standing square out
(assert-true "every battery of every host a type, its way a unit" (every (lambda (host)
		(every (lambda (row)
				(bind '(& up) (battery-mount row))
				(and (<= 0 (last row) (dec +gun_size)) (< (abs (- (vec-length up) +double_1)) tfl_near)))
			(elem-get host +host_guns)))
	*hosts*))

;the more of the least lifts of the two ways a yaw is between
(defq tfl_ways (cat (doubles) (apply (const doubles) (map! (lambda () (n2d (% (* (!) 7) 5))) '() 0 +yaw_ways))) tfl_between (battery-between tfl_ways))
(assert-true "between two ways, the more of them" (some! (lambda ()
		(defq i (!) yaw (* (+ (n2d i) +double_1/2) +yaw_way))
		(= (battery-least tfl_between yaw) (max (elem-get tfl_ways (num-wrap i +yaw_ways)) (elem-get tfl_ways (num-wrap (inc i) +yaw_ways)))))
	'() :t (neg +yaw_ways) +yaw_ways))

;a battery's pose is that of its bones, lib/rig/bones.inc: its mount, its
;house on it and its guns on their axle
(defun tfl-free (lift)
	; (tfl-free lift) -> doubles
	;a table of ways, each to be faced lifted so
	(cat (doubles) (apply (const doubles) (map! (lambda () lift) '() 0 +yaw_ways))))
(defun tfl-battery (type clear)
	; (tfl-battery type clear) -> battery
	(battery-new type (doubles +double_10 +double_2 (const (n2d -30))) (battery-facing (vec-norm (doubles +double_1 +double_2 +double_0))) clear (tfl-free +lift_least)))
(defq tfl_at (doubles (const (n2d 100)) (const (n2d -40)) (const (n2d 250))) tfl_turn (quat-unit (doubles +double_1 +double_1/2 (const (n2d -0.3)) +double_1/5)))
(each! (lambda ()
		(defq type (!) b (tfl-battery type (tfl-free +lift_least)))
		(elem-set b +battery_yaw (const (n2d 0.7)))
		(elem-set b +battery_lift (const (n2d 0.4)))
		(defq rig (Rig (bones-make (list (list :mount :nil tfl_0)
			(list :house :mount (nums-scale +battery_y (* +tub_high (elem-get (elem-get +gun_types type) +gun_type_scale))))
			(list :guns :house (battery-axle type))))))
		(.-> rig (:turn :mount (elem-get b +battery_mount)) (:turn :house (quat-axis-angle +rig_up (const (n2d 0.7))))
			(:turn :guns (quat-axis-angle +rig_right (const (n2d 0.4))))
			(:pose (nums-add tfl_at (quat-vec3-rot tfl_turn (elem-get b +battery_at))) tfl_turn))
		(defq muzzles (battery-muzzles b tfl_at tfl_turn) insts (battery-insts (list :nil b) tfl_at tfl_turn))
		(bind '(& reach & lines) (rest (battery-sweep type)))
		(assert-eq (cat "a muzzle a gun, type " (str type)) (elem-get (elem-get +gun_types type) +gun_type_guns) (length muzzles))
		(assert-true "the muzzles where its bones have them, looking their way" (every (lambda ((from way) line)
				(and (tfl-near? from (. rig :place :guns (doubles line +double_0 (neg reach)))) (tfl-near? way (. rig :way :guns))))
			muzzles lines))
		(assert-true "its house and guns drawn there, single floats" (every (lambda (name k)
				(defq inst (nums-convert (elem-get insts (+ (* type 2) k)) (doubles)))
				(< (vec-dist (slice inst 0 3) (. rig :place name)) (const (n2d 0.001))))
			'(:house :guns) '(0 1)))
		(assert-eq "and none of another type" 2 (length (filter (const nempty?) (filter (# %0) insts)))))
	'() 0 +gun_size)

;turning: no faster than its type, never lower than is clear, and round
;the long way from what it can not face
(defq tfl_wall (tfl-free +lift_least) tfl_dt (const (/ +double_1 (const (n2d 60)))))
(each! (lambda () (elem-set tfl_wall (!) (const (n2d 0.8)))) '() 6 10)
(each! (lambda () (elem-set tfl_wall (!) +double_2)) '() 20 24)
(defq tfl_wall (battery-between tfl_wall) tfl_b (tfl-battery +gun_point tfl_wall) tfl_rate (elem-get (elem-get +gun_types +gun_point) +gun_type_rate)
	tfl_fast 0 tfl_low 0 tfl_through 0)
(defun tfl-turn (yaw n)
	; (tfl-turn yaw n) -> double
	;its yaw after n frames turned toward yaw, its faults on the way counted
	(times n
		(defq was (elem-get tfl_b +battery_yaw))
		(battery-turn tfl_b yaw +double_0 tfl_dt)
		(defq now (elem-get tfl_b +battery_yaw) least (battery-least tfl_wall now))
		(if (> (abs (rig-slew +double_0 (- now was) +double_pi)) (+ (* tfl_rate tfl_dt) tfl_near)) (++ tfl_fast))
		(if (< (elem-get tfl_b +battery_lift) (- (min least +lift_most) tfl_near)) (++ tfl_low))
		(if (> least +lift_most) (++ tfl_through)))
	(elem-get tfl_b +battery_yaw))
(defq tfl_to (* (const (n2d 15)) +yaw_way))
(assert-true "turned past what is in the way, over it" (< (abs (- (tfl-turn tfl_to 400) tfl_to)) tfl_near))
(defq tfl_to (* (const (n2d 30)) +yaw_way))
(assert-true "and past what it can not face, the long way" (< (abs (- (tfl-turn tfl_to 400) tfl_to)) tfl_near))
(assert-list-eq "never too fast, too low, nor through it" '(0 0 0) (list tfl_fast tfl_low tfl_through))

;a table of a real host's, the same twice, no lower than guns go, one
;facing out along its spoke's way clear
(defq tfl_spoke (elem-get *hosts* +ship_spoke) tfl_row (first (elem-get tfl_spoke +host_guns)) tfl_host ((elem-get tfl_spoke +host_host))
	tfl_table (battery-table tfl_row tfl_host))
(assert-eq "a way to be clear and a way to fire, all round" (* 2 +yaw_ways) (length tfl_table))
(assert-true "made twice the same" (eql tfl_table (battery-table tfl_row tfl_host)))
(assert-true "none lower than its guns go" (every (# (>= %0 +lift_least)) tfl_table))
(assert-true "some way clear to fire" (some! (# (< %0 +lift_most)) (list tfl_table) :nil +yaw_ways -1))

;tracking: its guns on what it tracks where that will be, and it fires;
;what is out of reach it lets go of
(defun tfl-track (target vel n)
	; (tfl-track target vel n) -> (battery shots)
	;a battery locked on to a place, n frames on, and how often it fired
	(defq b (tfl-battery +gun_point (tfl-free +lift_least)) shots 0)
	(elem-set b +battery_tracking :t)
	(elem-set b +battery_until (const (n2d 1000)))
	(times n
		(battery-step b tfl_0 (quat-unity) tfl_dt (* (n2d (!)) tfl_dt) target +station_z vel (const (n2d 300)))
		(if (elem-get b +battery_firing) (++ shots))
		;its mark at the target itself, not by it
		(elem-set b +battery_mark tfl_0))
	(list b shots))
(defq tfl_target (doubles (const (n2d 200)) (const (n2d 500)) (const (n2d -300))) tfl_vel (doubles (const (n2d 60)) +double_0 (const (n2d 40))))
(each (lambda (vel what)
		(bind '(b shots) (tfl-track tfl_target vel 600))
		(bind '(from way) (first (battery-muzzles b tfl_0 (quat-unity))))
		(defq to (nums-add tfl_target (nums-scale vel (/ (vec-dist tfl_target from) (const (n2d 300))))))
		(assert-true (cat "its guns on " what) (> (nums-dot way (vec-norm (nums-sub to from))) (const (n2d 0.9995))))
		(assert-true "and fired" (> shots 0)))
	(list tfl_0 tfl_vel) '("what stands" "where what moves will be"))
(bind '(tfl_b tfl_shots) (tfl-track (nums-scale tfl_target +double_10) tfl_0 60))
(assert-true "what is out of reach let go of, not shot at" (and (not (elem-get tfl_b +battery_tracking)) (= tfl_shots 0)))
