;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the elevator's cars near the station: where each is on the
; stalk, by the clock alone, so it is the same however it is asked.
;
; The stalk has three tracks, at every other of its corners. A car comes
; up one, slower as evenly as it can to still in the station's spindle,
; is unloaded there out of sight, goes over to the next track and down it
; again, faster the same way. One comes in every +lift_apart, on the next
; track to the one before, and one goes half way between, so there is
; one or the other every 15 seconds. The one coming up a track and the
; one gone down it last are on it at once, but pass where the stretch
; they are seen on ends, 8 km down.
;
; A car is a slot of +lift_cars, a ship of the fleet each, a new car each
; time it is round again. Its mooring, (Lift), is the stalk, as a docked
; ship's, ./mooring.inc, is its berth: hit with its shield down it is off
; it, and nothing more comes or goes on that track till it is gone.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "apps/demos/fleet/frame.inc")
(import "lib/math/random.inc")

;the tracks, the cars, how long between one in and the next, how long one
;is in the station, and how long it is seen coming or going, seconds; how
;fast it gets slower or faster, metres a second squared, 1.2 g; and how
;far out from the stalk's middle a car's own is, metres: its body clear
;of the stalk's corner, and all of it inside the spindle's wall
(defq +lift_tracks 3 +lift_cars 5 +lift_apart (n2d 30) +lift_stay (n2d 45) +lift_seen (n2d 37.5)
	+lift_slow (n2d 11.77) +lift_round (* +lift_apart (n2d +lift_cars)) +lift_out (n2d 31.5)
	;how far down from the station's middle a car's nose is when it is in;
	;where the timetable is as a battle starts, two on the move in sight;
	;and how fast one goes out as it is knocked loose, at the least and of
	;how fast it was going, so one coming in goes by the station, and how
	;fast it turns at most, radians a second
	+lift_dock (n2d 200) +lift_from (n2d -20) +lift_thrown (n2d 6) +lift_thrown_of +double_1/4 +lift_spin (n2d 0.12))

;module
(env-push)

(defun lift-below (t)
	; (lift-below t) -> metres
	;how far down a car is so many seconds before it is in or since it went
	(* +double_1/2 +lift_slow t t))

(defun lift-car (slot seconds)
	; (lift-car slot seconds) -> (run track below speed)
	;the car of a slot: which run of the timetable it is on, its track, how
	;far down that it is, metres, 0 in the station, and how fast it goes up
	;it, metres a second, less than 0 down. The next run of a slot starts
	;where the last is as far down as it gets, out of sight
	(defq over (* (- +lift_round +lift_stay) +double_1/2)
		run (+ slot (* +lift_cars (n2i (floor (/ (+ (- seconds (* +lift_apart (n2d slot))) over) +lift_round)))))
		since (- seconds (* +lift_apart (n2d run))) up (< since +lift_stay)
		t (if up (min since +double_0) (- since +lift_stay))
		track (% (+ (% (if up run (inc run)) +lift_tracks) +lift_tracks) +lift_tracks))
	(list run track (lift-below t) (neg (* +lift_slow t))))

(defun lift-place (track below (at turn))
	; (lift-place track below frame) -> (at turn)
	;where a car is and how it is turned, as a ship is, (vessel-frame):
	;over its track's corner of the stalk, ./stalk_mesh.shader, its nose up
	;it, its back out, so far down from where it stops, in the station's
	;frame, (at turn)
	(bind '(x y z) (quat-axes turn))
	(defq a (/ (* +double_pi (n2d (inc (* track 2)))) (const (n2d +lift_tracks))) out (nums-sub (nums-scale x (cos a)) (nums-scale y (sin a))))
	(list (nums-add at (nums-add (nums-scale out +lift_out) (nums-scale z (neg (+ below +lift_dock))))) (quat-frame z out)))

(defclass Lift (slot) :nil
	; (Lift slot) -> lift
	;the mooring of the car of a slot, as (Mooring) is of a docked ship:
	;:riding the timetable, :waiting in the station for its next leg on a
	;track that is not shut, :away knocked off the stalk, or :gone, waiting
	;till all that came off it is as well
	(def this :slot slot :clock +lift_from :state :riding :burn +double_0 :shut '() :leg :nil)
	(. this :step +double_0)

	(defmethod :cast_off ()
		; (. lift :cast_off) -> :t | :nil
		;the car knocked loose, if it is out on the stalk
		(when (. this :leaving?)
			(def this :state :away)
			:t))

	(defmethod :leaving? ()
		; (. lift :leaving?) -> :t | :nil
		;is it on the move
		(and (eql (get :state this) :riding) (/= (get :speed this) +double_0)))

	(defmethod :step (dt)
		; (. lift :step dt) -> lift
		;the timetable moved on, and the car with it: at the start of each
		;leg, in from below or out from the station, it goes if its track is
		;none of :shut, and else waits in the station for the next
		(bind '(run track below up) (lift-car (get :slot this) (def this :clock (+ (get :clock this) dt))))
		(defq state (get :state this) leg (str run " " track))
		(unless (eql leg (get :leg this))
			(def this :leg leg)
			(if (find state '(:riding :waiting)) (setq state (if (find track (get :shut this)) :waiting :riding))))
		(unless (eql state :away)
			(defq rides (eql state :riding))
			(def this :state state :track track :below (if rides below +double_0) :speed (if rides (neg up) +double_0)))
		this)

	(defmethod :place (frame)
		; (. lift :place frame) -> (at turn)
		;where the car is, the station's frame that
		(lift-place (get :track this) (get :below this) frame))

	(defmethod :thrown ((at turn))
		; (. lift :thrown place) -> (vel spin)
		;how fast the car, where it is, goes and turns as it is knocked
		;loose: on as it was, aft at :speed, and off the stalk
		(bind '(across out aft) (quat-axes turn))
		(defq speed (get :speed this))
		(list (nums-add (nums-scale aft speed) (nums-scale out (max +lift_thrown (* (abs speed) +lift_thrown_of))))
			(nums-scale (rnd-way) (* +lift_spin (+ +double_1/2 (* +double_1/2 (rnd-unit)))))))

	(defmethod :gone ()
		; (. lift :gone) -> lift
		;the car that was knocked loose is no more: its slot is the
		;station's, out of sight, till (:renewed)
		(def this :state :gone :below +double_0 :speed +double_0)
		this)

	(defmethod :renewed ()
		; (. lift :renewed) -> lift
		;a new car, for the next leg there is
		(def this :state :waiting)
		this)
	)

;module
(export-symbols '(lift-below lift-car lift-place))
(export-classes '(Lift))
(env-pop)
