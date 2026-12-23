;the fleets made of a battle's name: the first there was, as it was; the
;others the same for the same name, all of each clear of the ring and of
;each other
(import "apps/demos/fleet/ships.inc")

(assert-list-eq "the home fleet is what it was" *home_fleet* (fleet-of "Home Fleet"))
(assert-list-eq "a name's is always the same" (fleet-of "red dawn") (fleet-of "red dawn"))
(defq tfs_names (map! (# (str "world " (!))) '() 0 60) tfs_fleets (map (const fleet-of) tfs_names)
	tfs_frame (list +station_x +station_y +station_z))
(assert-true "there are fleets of every kind" (> (length (unique (sort (map (# (str (first %0) (map (const first) (second %0)))) tfs_fleets)))) 6))
(defq tfs_mids (lambda (fleet)
	; (tfs_mids fleet) -> ((mid reach) ...)
	(map (lambda (kind (at turn))
			(list (nums-add at (quat-vec3-rot turn (elem-get (elem-get *designs* kind) +design_mid))) (elem-get (elem-get *designs* kind) +design_reach)))
		(map (const first) (second fleet)) (slice (fleet-places tfs_frame fleet) (first fleet) -1))))
(assert-true "each clear of the ring" (every (lambda (fleet)
	(every (lambda ((mid reach)) (> (- (vec-length mid) reach) +ring_radius)) (tfs_mids fleet))) tfs_fleets))
(defq tfs_apart (lambda (fleet)
	; (tfs_apart fleet) -> :t | :nil
	(defq mids (tfs_mids fleet))
	(every (lambda ((mid reach)) (= 1 (length (filter (lambda ((other wide)) (< (vec-dist mid other) (+ reach wide))) mids)))) mids))
	tfs_alone (map (# (fleet-of %0 :t)) tfs_names))
(assert-true "and of the others" (every tfs_apart tfs_fleets))
(assert-true "with no station none is docked, and all are clear of each other" (every (# (and (= (first %0) 0) (tfs_apart %0))) tfs_alone))
(assert-true "the first of them in the middle" (every (# (< (vec-length (first (first (tfs_mids %0)))) +double_2)) tfs_alone))
(assert-eq "as many as it says" (+ (first (first tfs_fleets)) (length (second (first tfs_fleets)))) (length (fleet-kinds (first tfs_fleets))))

;with a stalk the same fleet and its elevator's cars after it, passengers'
;and cargo's by turns, each to go by the station's frame
(defq tfs_stalk (fleet-of "red dawn" :nil :t))
(assert-list-eq "a stalk changes no ship" (fleet-of "red dawn") (slice tfs_stalk 0 2))
(assert-list-eq "but there are cars" (list 0 +lift_cars) (map (const fleet-lifts) (list (fleet-of "red dawn") tfs_stalk)))
(assert-list-eq "the last of them" (list +ship_lift +ship_freight +ship_lift +ship_freight +ship_lift) (slice (fleet-kinds tfs_stalk) (neg (inc +lift_cars)) -1))
(assert-eq "a place for each" (length (fleet-kinds tfs_stalk)) (length (fleet-places tfs_frame tfs_stalk)))
;a car clear of the stalk, and all of it inside the bay
(each (lambda (kind)
		(defq far +double_0 near (const (n2d 1000)))
		(each (lambda ((x y z))
				(setq y (+ y +lift_out) far (max far (sqrt (+ (* y y) (* z z))))
					;how far out from the nearer of the two faces of the stalk by its track
					near (min near (- (+ (* y (const (sqrt (n2d 0.75)))) (* (abs z) +double_1/2)) (const (* (n2d 20) (sqrt (n2d 0.75))))))))
			(partition (vessel-corners ((elem-get (elem-get *designs* kind) +design_sections) kind)) 3))
		(assert-true "a car goes in the bay" (< far +bay_in))
		(assert-true "and by the stalk" (> near +double_2)))
	(list +ship_lift +ship_freight))

;with no stalk the station's core is vessels: each half of the spindle of
;sections each held to the next, the two of them from its foot to its top,
;and a hub that takes in where the spokes start
(defq tfs_core (map (# (vessel-tree ((elem-get (elem-get *designs* %0) +design_sections) %0))) (list +ship_core_low +ship_core_top)))
(each (lambda ((masses tree joints))
		(assert-eq "five sections" 5 (length masses))
		(assert-true "each held to another" (every (# (/= (. %0 :size) 0)) joints)))
	tfs_core)
(defq tfs_ends (map (# (map (const first) (elem-get (elem-get *designs* %0) +design_box))) (list +ship_core_low +ship_core_top)))
(assert-true "from the foot of it" (< (abs (+ (first (first tfs_ends)) +spindle_half)) +double_2))
(assert-true "to the top" (< (abs (- (second (second tfs_ends)) +core_top)) +double_2))
(bind '(tfs_lo tfs_hi) (elem-get (elem-get *designs* +ship_wedge) +design_box))
(assert-true "the hub as deep as the station's own" (< (abs (- (second tfs_hi) +hub_half)) +double_2))
(assert-true "and out to the spokes" (> (first tfs_hi) (first (station-spoke-from))))
(assert-true "each wedge in the spindle" (< (first tfs_lo) (third (second (elem-get (elem-get *designs* +ship_core_low) +design_box)))))
(assert-eq "a wedge an eighth of the way round from the last" 0 (n2i (* (const (n2d 100)) (- (nums-dot (first (quat-axes (second (wedge-place tfs_frame 0)))) (first (quat-axes (second (wedge-place tfs_frame 1)))))
	(cos (/ +double_pi +double_4))))))
