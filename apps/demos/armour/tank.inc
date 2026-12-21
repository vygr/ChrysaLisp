;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the tanks that go with its mechs: a low wedge of a hull on four
; pods of track, two a side, each a triangle round its three wheels, a
; turret that turns all round and a pair of lasers on it that lift. Our
; own design, its plates and its bones as a mech's, mech.inc.
;
; A track runs with no bone a link: a pod's track and wheels are made
; +tank_phases times over, each moved on by that share of a link, and as
; they come round to the first, the one drawn is by how far the pod has
; gone, (tank-phase), the two sides apart as it turns, (tank-gone). What turns with the track carries its own marks with
; it, (tank-mark).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./mech.inc")

;what (tank-make) gives after a mech's own, mech.inc: how long a link is
;and its pace
(enums +made_tank +made_size
	(enum link pace))

;module
(env-push)

;how many phases a track has; a pod's wheels, each (z y), ahead minus,
;how big, and about how long a link is; where the pods are from the
;middle, across and along; and what the marks of what turns are about
(defq +tank_phases 6 +tank_wheels ''((-1.25 0.62) (0.0 1.55) (1.25 0.62)) +tank_wheel 0.5 +tank_link 0.42
	+tank_across 2.15 +tank_along 1.95 +tank_marks 4.1)

(defun tank-track ()
	; (tank-track) -> (long run)
	;the way of a track round its wheels, clockwise seen from its right, and
	;how long it is: (run s) -> (z y az ay) where a link s along it is and
	;the way it goes
	(defq ws (map (lambda ((z y)) (list (n2d z) (n2d y))) +tank_wheels) r (n2d (+ +tank_wheel 0.06)) parts (list) all +double_0)
	(each (lambda ((z0 y0))
			(bind '(z1 y1) (elem-get ws (% (inc (!)) (length ws))))
			(bind '(z2 y2) (elem-get ws (% (+ (!) 2) (length ws))))
			(defq dz (- z1 z0) dy (- y1 y0) far (sqrt (+ (* dz dz) (* dy dy))) az (/ dz far) ay (/ dy far)
				ez (- z2 z1) ey (- y2 y1) e (sqrt (+ (* ez ez) (* ey ey)))
				;how far it turns round the next wheel
				turn (acos (max +double_-1 (min +double_1 (/ (+ (* az ez) (* ay ey)) e)))))
			;straight, then round the wheel it comes to
			(push parts (list all far :nil z0 y0 az ay) (list (+ all far) (* turn r) :t z1 y1 az ay))
			(setq all (+ all far (* turn r))))
		ws)
	(list all parts r))

(defun tank-along (parts r s)
	; (tank-along parts r s) -> (z y az ay)
	;where s along a track is, and the way it goes there
	(defq got (last parts))
	(some (lambda (p) (when (< s (+ (first p) (second p))) (setq got p))) parts)
	(bind '(from & round z y az ay) got)
	(defq t (- s from))
	;out from the wheels is to the left of the way, up as it goes back
	;over the top
	(when round
		(defq a (/ t r) c (cos a) n (sin a))
		(setq az (+ (* (defq was az) c) (* ay n)) ay (- (* ay c) (* was n)) t +double_0))
	(list (+ z (* az t) (* (neg ay) r)) (+ y (* ay t) (* az r)) az ay))

(defun tank-mark (s from fn)
	; (tank-mark s from fn)
	;every corner put into a solid since from, the length it was, marked by
	;where it is on what moves, (fn y z), about +tank_marks, and not by where
	;it is on the bone, mech_vertex.shader: the place of one that does not
	;move ends in 1
	(defq verts (solid-verts s))
	(each! (lambda ()
			(defq i (+ from (* (!) 8)))
			(elem-set verts (+ i 3) (+ (const (n2d +tank_marks)) (fn (elem-get verts (inc i)) (elem-get verts (+ i 2))))))
		'() 0 (/ (- (length verts) from) 8)))

(defun tank-pod (phase)
	; (tank-pod phase) -> solid
	;a pod's frame, and its wheels and track at a phase, its joint on the
	;ground under its middle
	(defq s (solid-make) track (tank-track))
	(bind '(all parts r) track)
	(defq links (n2i (+ (/ all (n2d +tank_link)) +double_1/2)) long (/ all (n2d links)) on (* long (/ (n2d phase) (n2d +tank_phases)))
		metal (lambda (&ignore) +mech_metal) wide (const (n2d 0.95)))
	(times links
		(defq at (tank-along parts r (+ on (* long (n2d (!))))))
		(bind '(z y az ay) at)
		(defq h (* long (const (n2d 0.48))) from (length (solid-verts s)))
		(member-box s (doubles +double_0 (- y (* ay h)) (- z (* az h))) (doubles +double_0 (+ y (* ay h)) (+ z (* az h)))
			wide +double_1/10 (doubles +double_0 az (neg ay)) +double_0 metal)
		;each link's marks the same, by how far along it
		(tank-mark s from (lambda (py pz) (+ (* (- pz z) az) (* (- py y) ay)))))
	;the wheels, eight spokes each, turned as the track goes, an eighth of a
	;turn a link, about as far round as a link of track takes them; all the
	;one tone, as marks would stay where they are
	(defq from (length (solid-verts s)))
	(each (lambda ((z y))
			(defq turn (* (/ (n2d phase) (n2d +tank_phases)) (const (/ +double_2pi (n2d 8)))))
			(mech-pipe s +mech_metal (- +tank_wheel 0.06) 12 (list -0.3 y z) (list 0.3 y z))
			(times 8
				(defq a (+ turn (* (n2d (!)) (const (/ +double_2pi (n2d 8))))) dz (n2q (sin a)) dy (n2q (cos a)))
				(mech-pipe s +mech_coat 0.07 6 (list -0.42 (+ y (* dy 0.28)) (+ z (* dz 0.28))) (list 0.42 (+ y (* dy 0.28)) (+ z (* dz 0.28))))))
		+tank_wheels)
	(tank-mark s from (lambda (&ignore) +double_0))
	;its armour, over the top of the track and down its outside
	(mech-hull s :z +mech_coat '(-0.95 0.3 0.3 0.75 1.0 0.06) '(0.0 0.36 0.36 0.65 1.6 0.1) '(0.95 0.3 0.3 0.75 1.0 0.06))
	(mech-hull s :z +mech_second '(-0.8 0.6 0.5 2.02 2.16 0.04) '(-0.35 0.62 0.5 2.2 2.4 0.06) '(0.35 0.62 0.5 2.2 2.4 0.06) '(0.8 0.6 0.5 2.02 2.16 0.04))
	s)

(defun tank-hull ()
	;its joint on the ground under its middle
	(defq s (solid-make))
	(mech-hull s :z +mech_coat '(-4.2 0.7 0.5 1.05 1.25 0.06) '(-2.9 1.45 1.1 0.8 1.75 0.16) '(0.4 1.5 1.35 0.75 2.25 0.22) '(2.9 1.45 1.2 0.8 2.2 0.2) '(3.6 1.1 0.95 1.1 1.95 0.15))
	;its axles
	(each (lambda (z) (mech-pipe s +mech_metal 0.3 10 (list -2.2 1.2 z) (list 2.2 1.2 z))) '(-1.95 1.95))
	;its nose's plate, its lights, and its engine's grilles
	(mech-hull s :z +mech_second '(-3.9 0.62 0.45 1.22 1.36 0.04) '(-2.7 1.0 0.85 1.75 1.95 0.06) '(-1.6 0.95 0.8 1.95 2.1 0.06))
	(each (lambda (x)
			(mech-hull s :z +mech_glow (list -4.1 0.16 0.16 1.1 1.2 0.02 (* x 0.42)) (list -3.4 0.18 0.18 1.2 1.34 0.02 (* x 0.95)))
			(mech-hull s :z +mech_metal (list 1.6 0.4 0.4 2.15 2.34 0.05 (* x 0.62)) (list 3.2 0.36 0.36 1.95 2.24 0.05 (* x 0.62)))
			(mech-pipe s +mech_glow 0.16 8 (list (* x 0.55) 1.55 3.4) (list (* x 0.55) 1.55 3.72)))
		'(-1.0 1.0))
	s)

(defun tank-turret ()
	(defq s (solid-make))
	(mech-pipe s +mech_metal 1.1 16 '(0.0 -0.15 0.0) '(0.0 0.2 0.0))
	(mech-hull s :z +mech_coat '(-1.9 0.55 0.4 0.2 0.5 0.06) '(-0.9 1.2 0.8 0.12 0.95 0.14) '(0.7 1.3 0.85 0.12 1.1 0.16) '(1.8 0.8 0.6 0.3 0.9 0.12))
	(mech-hull s :z +mech_second '(-0.3 0.42 0.36 1.0 1.12 0.04) '(0.5 0.5 0.42 1.05 1.22 0.05) '(1.4 0.36 0.3 0.92 1.04 0.04))
	;its eye
	(mech-hull s :z +mech_glass '(-1.2 0.2 0.16 0.78 0.94 0.03) '(-0.5 0.28 0.22 0.95 1.14 0.04))
	(each (lambda (x) (mech-pipe s +mech_metal 0.34 10 (list (* x 0.9) 0.55 -0.35) (list (* x 1.5) 0.55 -0.35))) '(-1.0 1.0))
	s)

(defun tank-gun ()
	;the pair of lasers, either side of the turret, from the one axle, each
	;with the rings that charge it
	(defq s (solid-make))
	(each (lambda (x)
			(mech-hull s :z +mech_coat (list -1.2 0.2 0.2 -0.26 0.26 0.07 x) (list -0.5 0.32 0.3 -0.36 0.4 0.1 x) (list 0.8 0.28 0.26 -0.3 0.34 0.09 x))
			(mech-pipe s +mech_metal 0.13 8 (list x 0.0 -1.1) (list x 0.0 -3.6))
			(each (lambda (z) (mech-pipe s +mech_glow 0.17 8 (list x 0.0 z) (list x 0.0 (- z 0.12)))) '(-1.5 -1.9 -2.3))
			(mech-pipe s +mech_metal 0.2 8 (list x 0.0 -3.3) (list x 0.0 -3.8)) (mech-pipe s +mech_glow 0.11 8 (list x 0.0 -3.7) (list x 0.0 -3.83)))
		'(-1.75 1.75))
	s)

(defun tank-make ()
	; (tank-make) -> (bones meshes link pace)
	;a tank: its skeleton, each bone's mesh, ((bone floats) ...), the pods'
	;a list of one a phase, how long a link is, and its pace, (mech-make)
	(defq joint (lambda (name parent x y z) (list name parent (mech-d x y z)))
		mesh (# (nums-convert (solid-verts %0) (floats))) a +tank_across l +tank_along
		bones (bones-make (list (joint :hull :nil 0.0 0.0 0.0) (joint :turret :hull 0.0 2.3 0.5) (joint :gun :turret 0.0 0.55 -0.35)
			(joint :pod_fl :hull (neg a) 0.0 (neg l)) (joint :pod_fr :hull a 0.0 (neg l)) (joint :pod_bl :hull (neg a) 0.0 l) (joint :pod_br :hull a 0.0 l))))
	(bind '(all &ignore) (tank-track))
	(list bones (list (list '(:hull) (mesh (tank-hull))) (list '(:turret) (mesh (tank-turret))) (list '(:gun) (mesh (tank-gun)))
			(list '(:pod_fl :pod_fr :pod_bl :pod_br) (map! (lambda () (mesh (tank-pod (!)))) '() 0 +tank_phases)))
		(/ all (floor (+ (/ all (const (n2d +tank_link))) +double_1/2)))
		(map (const n2d) '(9.0 4.0 0.8 1.3))))

(defun tank-gone (name gone round)
	; (tank-gone name gone round) -> double
	;how far a pod has gone over the ground, the tank's middle gone so far
	;and turned so far round, to the right more: its left side goes further,
	;its right side less, or back
	((if (find name '(:pod_fl :pod_bl)) + -) gone (* round (const (n2d +tank_across)))))

(defun tank-phase (gone link)
	; (tank-phase gone link) -> num
	;which of a pod's meshes is drawn once it has gone so far, ahead more:
	;the phases run ahead along the ground, (tank-track), and a track lies
	;still there, the tank going over it, so they are gone through backward
	(defq k (neg (/ gone link)))
	(min (dec +tank_phases) (n2i (* (- k (floor k)) (const (n2d +tank_phases))))))

(defun tank-pose (rig x z yaw aim pitch ground)
	; (tank-pose rig x z yaw aim pitch ground) -> rig
	;a tank posed on the ground, its hull facing yaw and lying as that does,
	;its turret aim, in the world, its guns up by pitch, each pod on what
	;is under it
	(defq l (const (n2d 1.95)) a (const (n2d 2.15)) s (sin yaw) c (cos yaw)
		under (map (lambda (side along)
				(defq px (+ x (* c side) (* s along)) pz (- (+ z (* s side)) (* c along)))
				(doubles px (ground px pz) pz))
			(list (neg a) a (neg a) a) (list l l (neg l) (neg l))))
	(bind '(fl fr bl br) under)
	(defq ahead (vec-unit (nums-sub (nums-add fl fr) (nums-add bl br)) (doubles s +double_0 (neg c)))
		right (nums-sub (nums-add fr br) (nums-add fl bl)) up (vec-norm (vec-cross-3d right ahead))
		turn (quat-frame ahead up))
	(. rig :turn :turret (quat-axis-angle +rig_up (neg (- aim yaw))))
	(. rig :turn :gun (quat-axis-angle +rig_right pitch))
	(. rig :pose (nums-scale (nums-add (nums-add fl fr) (nums-add bl br)) +double_1/4) turn)
	rig)

;module
(export-symbols '(tank-make tank-gone tank-phase tank-pose +tank_phases))
(env-pop)
