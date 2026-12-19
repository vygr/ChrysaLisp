;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the walk of a machine on two legs, each foot set on the ground and left
; there till it is lifted, so none ever slides
;
; A Gait is told each frame where its body is going, how it faces and how
; fast, (:step), and gives where the hips are and where each foot is. One
; foot is on its way while the other stands: it is lifted over, to where
; the body will be half a stride past as it lands, and how far it has
; come is how far the body has, so a faster walk is the same steps, not
; longer ones. Turned where it stands, it steps round. The hips ride on
; the feet, dipping as each comes down and leaning over the one that
; stands.
;
; The ground is asked of the app, (ground x z), so feet come down on
; what is there, rubble too.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")

;module
(env-push)

;the share of a step both feet are down, before the next is lifted; how
;far a foot may be from where it should stand, a share of the stride, and
;how far turned from the body, before it is stepped there; and the least
;pace it does so at, steps a second; how far the hips dip, and how far
;over the lower foot they may be raised by the other, a share of how high
;they are; and the shortest step on the way, a share of the stride
(defq +gait_least (n2d 0.3) +gait_dip (n2d 0.04) +gait_reach (n2d 0.06) +gait_both (n2d 0.15) +gait_near (n2d 0.12) +gait_turned (n2d 0.2) +gait_shuffle (n2d 0.9))

(defun gait-ease (k)
	; (gait-ease k) -> double
	;0 to 1 as k is, slow off and slow on
	(* k k (- +double_3 (* +double_2 k))))

(defun gait-near (a)
	; (gait-near a) -> double
	;an angle, half a turn either way at most
	(- a (* +double_2pi (floor (+ (/ a +double_2pi) +double_1/2)))))

(defclass Gait (apart stride lift high) :nil
	; (Gait apart stride lift high) -> gait
	;a walk of feet so far either side of the middle, steps of stride, each
	;foot lifted so high and the hips high over them
	(def this :apart apart :stride stride :lift lift :high high :feet :nil :swing :nil :pace +double_0)

	(defmethod :home (side x z yaw)
		; (. gait :home side x z yaw) -> (x z)
		;where a foot stands under a body there facing yaw, 0 minus z, a turn
		;to the right more: side 0 the left, 1 the right
		(defq out (if (= side 0) (neg (get :apart this)) (get :apart this)))
		(list (+ x (* out (cos yaw))) (+ z (* out (sin yaw)))))

	(defmethod :stand (x z yaw ground)
		; (. gait :stand x z yaw ground) -> gait
		;both feet set down under a body there
		(def this :swing :nil :pace +double_0
			:feet (map (lambda (side)
					(bind '(fx fz) (. this :home side x z yaw))
					(list (doubles fx (ground fx fz) fz) yaw)) '(0 1)))
		this)

	(defmethod :step (x z yaw speed dt ground)
		; (. gait :step x z yaw speed dt ground) -> :nil | (side at)
		;the walk on by dt, the body now at x z facing yaw, going speed along
		;it, less back: the foot that came down, if one did, and where
		(unless (get :feet this) (. this :stand x z yaw ground))
		(raise :feet :stride)
		(defq landed :nil rate (/ (abs speed) stride))
		(unless (get :swing this)
			;a foot lifted if the body goes on, or one is not where it should
			;be: the one further from it, or the other of the last
			(defq off (map (lambda ((at foot_yaw))
					(bind '(hx hz) (. this :home (!) x z yaw))
					(+ (/ (vec-length (doubles (- (first at) hx) (- (third at) hz))) (* stride +gait_near))
						(/ (abs (gait-near (- yaw foot_yaw))) +gait_turned))) feet))
			(when (or (> rate +double_1/20) (> (max (first off) (second off)) +double_1))
				(defq side (if (> rate +double_1/20) (logxor (ifn (get :last this) 0) 1) (if (> (first off) (second off)) 0 1))
					foot (elem-get feet side) stood (first (elem-get feet (logxor side 1)))
					;as long as till the foot that stands is half a stride
					;behind: half a step, the first from where both stood
					on (- (* (- (first stood) x) (sin yaw)) (* (- (third stood) z) (cos yaw)))
					long (max (* stride +gait_least) (min stride (+ (* stride +double_1/2) (if (< speed +double_0) (neg on) on)))))
				(def this :swing (list side +double_0 (first foot) (second foot) (second (first foot)) long))))
		(when (defq swing (get :swing this))
			(bind '(side k from from_yaw & long) swing)
			(setq rate (/ (abs speed) long))
			(setq k (min +double_1 (+ k (* dt (max rate +gait_shuffle)))))
			;where it lands: under the body as it will be then, and half a
			;stride on the way it goes
			(defq left (/ (- +double_1 k) (max rate +gait_shuffle))
				on (+ (* speed left) (cond ((> speed +double_1/20) (* stride +double_1/2)) ((< speed (const (neg +double_1/20))) (* stride (const (neg +double_1/2)))) (+double_0))))
			(bind '(hx hz) (. this :home side (+ x (* on (sin yaw))) (- z (* on (cos yaw))) yaw))
			(defq to (doubles hx (ground hx hz) hz)
				f (/ (max +double_0 (- k +gait_both)) (const (- +double_1 +gait_both))) e (gait-ease f)
				;over what is between, higher for a step up
				rise (* (+ (get :lift this) (max +double_0 (- (second to) (second from)))) (sin (* +double_pi f)))
				at (nums-add (vec-lerp from to e) (doubles +double_0 rise +double_0)))
			(elem-set swing 1 k)
			(elem-set swing 4 (+ (second from) (* e (- (second to) (second from)))))
			(elem-set feet side (list at (+ from_yaw (* e (gait-near (- yaw from_yaw))))))
			(when (>= k +double_1)
				(elem-set feet side (list to yaw))
				(def this :swing :nil :last side)
				(setq landed (list side to))))
		landed)

	(defmethod :feet ()
		; (. gait :feet) -> ((at yaw up) (at yaw up))
		;the left foot's and the right's place, how it faces, and how far
		;through its step it is, 0 standing to 1, for its toe
		(defq swing (get :swing this))
		(map (lambda ((at yaw)) (list at yaw (if (and swing (= (first swing) (!))) (second swing) +double_0))) (get :feet this)))

	(defmethod :hips (x z)
		; (. gait :hips x z) -> (at lean)
		;where the hips are over a body at x z, and how far they lean to the
		;right, -1 to 1: over the ground the feet are on, dipped as a foot
		;comes down, toward the foot that stands
		(raise :feet :swing :high)
		(defq k (if swing (second swing) +double_0) s (sin (* +double_pi k))
			;the ground under them, going from the foot lifted to where it
			;comes down, as it is lifted over
			low (map (lambda ((at &ignore)) (if (and swing (= (first swing) (!))) (elem-get swing 4) (second at))) feet)
			;no higher over the lower foot than the legs reach
			y (min (* (+ (first low) (second low)) +double_1/2) (+ (min (first low) (second low)) (* high +gait_reach))))
		(list (doubles x (+ y high (* high +gait_dip (- s +double_1))) z)
			(if swing (if (= (first swing) 0) s (neg s)) +double_0)))
	)

;module
(export-symbols '(gait-ease gait-near))
(export-classes '(Gait))
(env-pop)
