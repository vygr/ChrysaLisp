(report-header "Flight: the craft about it, how they come, keep off the land and go, and what is drawn of them")
;fleet.inc is a part of the app, which has the flight they come about
(defq main :nil)
(import "apps/demos/flight/app_impl.lisp")
(import "././untrue_kit.inc")

;how high the land is here, flat, all of it, where the flight is over it, and
;how near the land a craft may ever be, fleet.inc's +craft_last; the most
;craft about at once; a frame; where the flight is from its middle; and the
;frames' clock, a second on and still, so nothing here goes by the machine's
(defq +ff_land (n2d 30) +ff_high (n2d 100) +ff_last +double_3 +ff_about 3 +ff_dt (n2d 0.02)
	land_height (lambda (&ignore) +ff_land)
	place (doubles +double_0 +double_0) way (doubles +double_0 +double_1) height +ff_high lean_want +double_0
	frame_last (+ began +second))
(setq parts_had (map (const (lambda (&ignore) :t)) craft_parts))

(defun ff-live () (filter (# (get :live %0)) crafts))
(defun ff-gap (craft)
	; (ff-gap craft) -> double
	;how far a craft is from the flight
	(vec-dist (get :at craft) (doubles (first place) height (second place))))
(defun ff-frames (n)
	; (ff-frames n) -> double
	;so many frames, the flight straight on as the app has it, and the least
	;any craft was over the land
	(defq low +ff_high)
	(times n
		(setq place (nums-add-scaled place way (* +speed +ff_dt)))
		(fleet-fly +ff_dt)
		(setq low (reduce (# (min %0 (- (second (get :at %1)) +ff_land))) (ff-live) low)))
	low)

;what each is made of, all six
(setq crafts (list (make-scout) (make-orb) (make-blob) (make-triangle) (make-jelly) (make-top)))
(assert-list-eq "six craft, each of its kind" '(:scout :orb :blob :triangle :jelly :top) (map (# (get :kind %0)) crafts))
(assert-true "none is about till its time" (progn (fleet-fly +double_0) (empty? (ff-live))))
(assert-true "each has a light, or one of every colour in turn"
	(every (# (or (def? :light %0) (def? :light_hues %0))) crafts))
(assert-true "with none about, the land is given three craft and a beam, all of no size"
	(every (# (= (nums-dot (second %0) (second %0)) +double_0)) (fleet-lights +double_1)))
(assert-list-eq "each by the name the land's shader has, and there are none to draw, nor beams" '((craft_a light_a craft_b light_b craft_c light_c beam) () ())
	(list (map (const first) (fleet-lights +double_1)) (fleet-draws :nil (doubles +double_0 +ff_high +double_0) (doubles +double_0 +double_0 +double_1) +double_0)
		(fleet-beams :nil (doubles +double_0 +ff_high +double_0) +double_0)))

;all due at once, no more come than may be about
(each (# (def %0 :wait 0)) crafts)
(fleet-fly +double_0)
(assert-eq "three come, no more" +ff_about (length (ff-live)))
(assert-true "out of the haze, far ahead, further than a craft is ever drawn to, each over the land"
	(every (# (and (< (const (n2d 430)) (third (get :at %0)) (const (n2d 520))) (>= (second (get :at %0)) (+ +ff_land +ff_last)))) (ff-live)))

;and they come up to the flight, and stay about it
(defq ff_low (ff-frames 700))
(assert-list-eq "never nearer the land than they may be, and after 14 seconds each about the flight" '(:t :t)
	(list (>= ff_low (- +ff_last (const (n2d 0.001)))) (every (# (< (ff-gap %0) (const (n2d 330)))) (ff-live))))

;what is drawn of one, 100 ahead: a draw for each part of it, turned and
;sized, never a mirror, which would turn its faces inside out
(each (# (def %0 :live :nil :wait (+ (fleet-time) (* 60 +second)))) crafts)
(defq ff_scout (first crafts) ff_eye (doubles (first place) height (second place)) ff_to (doubles +double_0 +double_0 +double_1))
(def ff_scout :live :t :phase :pace :at (nums-add-scaled ff_eye ff_to +ff_high))
(defun ff-drawn (forward) (length (fleet-draws :nil ff_eye forward +double_1)))
(defun ff-parts (craft)
	; (ff-parts craft) -> num
	(defq n 0)
	(. craft :each_node (# (if (def? :part %0) (++ n))))
	n)
(assert-list-eq "looked at, all its parts are drawn, away from, none, nor a part whose mesh has not come" (list (ff-parts ff_scout) 0 (dec (ff-parts ff_scout)))
	(list (ff-drawn ff_to) (ff-drawn (nums-scale ff_to +double_-1)) (progn (elem-set parts_had +craft_ring :nil) (ff-drawn ff_to))))
(elem-set parts_had +craft_ring :t)
(assert-true "each part's matrix goes round as a right hand does"
	(every (lambda ((& vvals &ignore))
			(defq m (second (first vvals)))
			(bind '(a b c & d e f & g h i &ignore) m)
			(> (+ (* a (- (* e i) (* f h))) (* b (- (* f g) (* d i))) (* c (- (* d h) (* e g)))) +double_0))
		(fleet-draws :nil ff_eye ff_to +double_1)))

;a beam, on a craft stopped over land: it snaps on, a cow comes up it, and
;the land has its light where the craft is
(defq ff_now (fleet-time))
(def ff_scout :phase :beam :beam :t :wet :nil :stop (cat (get :at ff_scout)) :beamed ff_now
	:until (+ ff_now (* 60 +second)) :beam_power +double_0)
(assert-list-eq "no beam to see as it comes on, then a beam, all but full on in a second" '(0 1 :t)
	(list (length (fleet-beams :nil ff_eye +double_0)) (progn (ff-frames 60) (length (fleet-beams :nil ff_eye +double_0))) (> (get :beam_power ff_scout) (const (n2d 0.99)))))
(bind '(ff_name ff_pool) (last (fleet-lights +double_0)))
(bind '(ff_x ff_y ff_z) (get :at ff_scout))
(assert-list-eq "its pool on the land is under it" (list 'beam ff_x ff_z) (list ff_name (first ff_pool) (second ff_pool)))
(defq ff-cows (lambda (wet) (def ff_scout :wet wet) (length (fleet-draws :nil ff_eye (nums-scale (nums-sub (get :at ff_scout) ff_eye) +double_-1) +double_0))))
(assert-list-eq "a cow is drawn besides, though the craft is not looked at, but none over water" '(1 0) (list (ff-cows :nil) (ff-cows :t)))

;its time up it goes, and the fleet's world has no more of it
(def ff_scout :phase :out :beam :nil)
(defq ff_most 3000)
(while (and (get :live ff_scout) (> ff_most 0))
	(ff-frames 20)
	(setq ff_most (- ff_most 20)))
(assert-true "it goes, off into the haze and out of the world, to come back later" (and (not (get :live ff_scout)) (not (get :thing ff_scout)) (> (get :wait ff_scout) (fleet-time))))
