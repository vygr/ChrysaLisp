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
