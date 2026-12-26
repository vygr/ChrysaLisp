;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; bones, the joints of a machine: a mech's legs, body and arms, a tank's
; turret, gun and wheels
;
; A skeleton, (bones-make), is shared by every machine of its kind: each
; bone its name, the bone it is joined to and where on it, and the root,
; the first, joined to nothing. A Rig is one machine's: each bone's turn
; from how its parent is turned, (:turn), and once posed, (:pose), where
; each is in the world and how it is turned. What is drawn is rigid, a
; mesh a bone, its places from the bone's joint, so nothing is skinned: a
; bone is an instance of its mesh, and one shot off is let go, (:off),
; with all that is joined on by it.
;
; In a bone's own frame x is right, y up and minus z ahead, as a view's
; is, and a limb goes down from its joint, minus y along it. Two bones,
; a thigh and a shin, reach for a place, (:reach), their joint bent to
; the side asked, as far as they are long: the foot where the ground is,
; not where a turn leaves it.
;
;	(defq bones (bones-make (list (list :hull :nil at) (list :turret :hull at) (list :gun :turret at))))
;	(defq rig (Rig bones))
;	(. rig :turn :turret (quat-axis-angle +rig_up yaw))
;	(. rig :pose at turn)
;	(. rig :place :gun muzzle)
;
; A turret aims as a bone does: the turn and the lift of a place seen from
; its mount's frame, (rig-aim), each come to no faster than it turns,
; (rig-slew), the short way round.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")

;module
(env-push)

;the axes a bone turns about: nodding up, turning left, and leaning left;
;how near its full length a limb goes, so its joint is never quite
;straight; and what is no length
(defq +rig_right (doubles +double_1 +double_0 +double_0) +rig_up (doubles +double_0 +double_1 +double_0)
	+rig_back (doubles +double_0 +double_0 +double_1) +rig_stretch (n2d 0.999) +rig_tiny (/ +double_1 (n2d 1000000)))

(defun bones-make (spec)
	; (bones-make ((name parent at) ...)) -> bones
	;a skeleton: each bone's name, the name of the one it is joined to, one
	;before it, :nil the first's, and where its joint is in that one's frame
	(defq names (map (const first) spec))
	(list names (map (lambda ((& parent &ignore)) (if parent (find parent names))) spec)
		(map (const third) spec)))

(defun limb-reach (from to a b way)
	; (limb-reach from to a b way) -> (joint end)
	;where the joint and the end of a limb from from are, its two bones a
	;and b long, as it reaches for to, bent toward way: the end at to, or as
	;near as they go
	(defq off (nums-sub to from) far (vec-length off))
	(if (< far +rig_tiny) (setq off (const (doubles +double_0 +double_-1 +double_0)) far +double_1))
	(defq d (max (+ (abs (- a b)) +rig_tiny) (min far (* (+ a b) +rig_stretch)))
		along (nums-scale off (/ +double_1 far))
		on (/ (+ (- (* a a) (* b b)) (* d d)) (* +double_2 d)))
	(defq out (sqrt (max +double_0 (- (* a a) (* on on))))
		side (vec-unit (nums-sub way (nums-scale along (nums-dot way along)))
			(vec-unit (vec-cross-3d along +rig_right) +rig_back)))
	(list (nums-add from (nums-add (nums-scale along on) (nums-scale side out)))
		(nums-add from (nums-scale along d))))

(defun limb-turn (from to ahead)
	; (limb-turn from to ahead) -> doubles
	;the turn of a limb's bone, its minus y from from to to, and its minus z
	;as near ahead as that lets it be
	(defq up (vec-unit (nums-sub from to) +rig_up)
		back (vec-unit (nums-sub (nums-scale up (nums-dot ahead up)) ahead) (vec-unit (vec-cross-3d +rig_right up) +rig_back)))
	(quat-axes-turn (vec-cross-3d up back) up back))

(defun limb-within (way about most)
	; (limb-within way about most) -> doubles
	;a way, or as near it as is within most, radians, of the way about it
	;leans from, both of length 1: how far a ball joint lets a foot over
	(defq far (nums-dot way about))
	(if (>= far (cos most)) way
		(nums-add (nums-scale about (cos most))
			(nums-scale (vec-unit (nums-sub way (nums-scale about far)) (vec-unit (vec-cross-3d about +rig_right) +rig_back)) (sin most)))))

(defun rig-slew (from to most)
	; (rig-slew from to most) -> double
	;an angle from from toward to, the short way round, no further than most
	(defq off (- to from) off (- off (* +double_2pi (floor (+ (/ off +double_2pi) +double_1/2)))))
	(+ from (max (neg most) (min most off))))

(defun rig-aim (at)
	; (rig-aim at) -> (turn lift)
	;how far a bone turns about its up, to the left more, and then lifts
	;about its right, up more, to look at a place at in its frame, minus z
	;ahead
	(bind '(x y z) at)
	(list (atan2 (neg x) (neg z)) (atan2 y (sqrt (+ (* x x) (* z z))))))

(defclass Rig (bones) :nil
	; (Rig bones) -> rig
	;a machine of those bones, each as its parent is turned, none off
	(def this :bones bones :turns (map (lambda (&ignore) (quat-unity)) (first bones))
		:at (list) :turned (list) :gone (map (lambda (&ignore) :nil) (first bones))
		;none held, (:pose)
		:free (map (lambda (&ignore) :nil) (first bones)))

	(defmethod :bone (name)
		; (. rig :bone name) -> :nil | num
		(find name (first (get :bones this))))

	(defmethod :turn (name turn)
		; (. rig :turn name turn) -> rig
		;a bone turned from how its parent is, from the next pose
		(elem-set (get :turns this) (. this :bone name) turn)
		this)

	(defmethod :pose (at turn &optional held)
		; (. rig :pose at turn [held]) -> rig
		;every bone's place and turn in the world, the root's joint at at and
		;turned so; each bone's after its parent's, as they are in order. held
		;is one for each bone, (place turn) of one that something else has
		;where it is, a body of a physics world, or :nil: what is joined on
		;by a held one goes with it
		(bind '(& parents joints) (get :bones this))
		(defq places (list) turned (list))
		(each (lambda (parent joint own by)
				(cond
					(by
						(push places (first by))
						(push turned (second by)))
					(parent
						(defq q (elem-get turned parent))
						(push places (nums-add (elem-get places parent) (quat-vec3-rot q joint)))
						(push turned (quat-mul q own)))
					(:t (push places (nums-add at (quat-vec3-rot turn joint)))
						(push turned (quat-mul turn own)))))
			parents joints (get :turns this) (ifn held (get :free this)))
		(def this :at places :turned turned)
		this)

	(defmethod :reach (upper lower to way &optional end)
		; (. rig :reach upper lower to way [end]) -> place
		;once posed, the limb of the bones upper and lower, the one joined on
		;by the other, reaching for to, bent toward way, (limb-reach): where
		;its end is. Their lengths are the lower's joint and the end's, the
		;bone's joined on by the lower, which is put there, its turn left
		(bind '(& & joints) (get :bones this))
		(defq u (. this :bone upper) l (. this :bone lower) e (. this :bone end) at (get :at this) turned (get :turned this)
			from (elem-get at u))
		(bind '(knee foot) (limb-reach from to (vec-length (elem-get joints l)) (vec-length (elem-get joints e)) way))
		(elem-set turned u (limb-turn from knee way))
		(elem-set at l knee)
		(elem-set turned l (limb-turn knee foot way))
		(elem-set at e foot)
		foot)

	(defmethod :put (name turn &optional at)
		; (. rig :put name turn [at]) -> rig
		;once posed, a bone's turn in the world, and where it is if that is
		;not its joint, what is joined on by it as it was: a foot's, laid on
		;the ground
		(defq i (. this :bone name))
		(elem-set (get :turned this) i turn)
		(if at (elem-set (get :at this) i at))
		this)

	(defmethod :place (name &optional at)
		; (. rig :place name [at]) -> doubles
		;where a place in a bone's frame is in the world, a muzzle, or its
		;joint
		(defq i (. this :bone name) joint (elem-get (get :at this) i))
		(if at (nums-add joint (quat-vec3-rot (elem-get (get :turned this) i) at)) joint))

	(defmethod :way (name)
		; (. rig :way name) -> doubles
		;the way a bone looks, its minus z, in the world
		(quat-vec3-rot (elem-get (get :turned this) (. this :bone name)) (const (doubles +double_0 +double_0 +double_-1))))

	(defmethod :off (name)
		; (. rig :off name) -> ((name at turn) ...)
		;a bone shot off, and all joined on by it: those that were still on,
		;each where it was and how turned, for what falls
		(bind '(names parents &ignore) (get :bones this))
		(defq gone (get :gone this) i (. this :bone name) lost (list) out (list))
		(each (lambda (name parent was at turn)
				(when (or (= (!) i) (and parent (find parent lost)))
					(push lost (!))
					(unless was
						(elem-set gone (!) :t)
						(push out (list name at turn)))))
			names parents gone (get :at this) (get :turned this))
		out)

	(defmethod :on? (name)
		; (. rig :on? name) -> :t | :nil
		(not (elem-get (get :gone this) (. this :bone name))))

	(defmethod :each (fnc)
		; (. rig :each (lambda (name at turn) ...)) -> rig
		;each bone still on, where it is in the world and how it is turned
		(defq bones_fnc fnc)
		(each (lambda (name was at turn) (unless was (bones_fnc name at turn)))
			(first (get :bones this)) (get :gone this) (get :at this) (get :turned this))
		this)
	)

;module
(export-symbols '(+rig_right +rig_up +rig_back bones-make limb-reach limb-turn limb-within rig-slew rig-aim))
(export-classes '(Rig))
(env-pop)
