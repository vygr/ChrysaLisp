(report-header "Fleet: the station and the corvette made whole, the ships at their berths, their names, and the batteries: posed as their bones are, over what is in the way, never through it, on what they track")

(import "apps/demos/fleet/ships.inc")
(import "apps/demos/fleet/names.inc")
(import "apps/demos/fleet/block.inc")
(import "apps/demos/fleet/hull_wreck.inc")
(import "apps/demos/fleet/fighters.inc")
(import "apps/demos/fleet/bomb.inc")
(import "apps/demos/fleet/adrift.inc")
(import "apps/demos/fleet/mooring.inc")
(import "lib/motion/iframe.inc")
(import "apps/demos/fleet/hulls.inc")
(import "apps/demos/fleet/section.inc")
(import "lib/mesh/check.inc")

(defq tfl_near (/ +double_1 (const (n2d 1000000))) tfl_0 (const (doubles +double_0 +double_0 +double_0))
	tfl_frame (list +station_x +station_y +station_z) tfl_stride (+ +station_vert_size 3))

(defun tfl-near? (a b)
	; (tfl-near? a b) -> :t | :nil
	;are two places, or two turns, the one
	(< (vec-dist a b) tfl_near))

;every mesh is of whole triangles, each turned as its normal says, and
;none in one plane with one of another kind
(each (lambda (name mesh)
		(assert-eq (cat name ": whole triangles") 0 (% (length mesh) (* 3 tfl_stride)))
		(assert-eq (cat name ": every triangle turned as its normal says") 0 (mesh-misturned (nums-convert mesh (doubles)) tfl_stride))
		(assert-eq (cat name ": no two kinds of face in one plane") 0 (mesh-fights (nums-convert mesh (doubles)) tfl_stride +station_vert_kind)))
	'("spindle" "hub" "bay") (station-meshes))

;the station's parts
(defq tfl_parts (map (const first) (station-parts tfl_frame +double_1)))
(defun tfl-count (part)
	; (tfl-count part) -> num
	(length (filter (# (= %0 part)) tfl_parts)))
(assert-list-eq "with no stalk its core is vessels" (list 0 0 0)
	(map tfl-count (list +part_spindle +part_hub +part_bay)))
(setq tfl_parts (map (const first) (station-parts tfl_frame +double_1 :t)))
(assert-list-eq "with one, a spindle, a hub and a bay" (list 1 1 1)
	(map tfl-count (list +part_spindle +part_hub +part_bay)))

;how thick a blast door is, half how deep the corvette's forward hull, and
;how far a missile's blast reaches and twice that, metres; and how many
;frames a second
(defq +tfl_door (n2d 0.4) +tfl_deep (n2d 13) +tfl_14 (n2d 14) +tfl_20 (n2d 20) +tfl_40 (n2d 40) +tfl_50 (n2d 50) +tfl_0.4 (n2d 0.4) +tfl_100 (n2d 100) +tfl_0.7 (n2d 0.7) +tfl_120 (n2d 120) +tfl_rate (n2d 60) +tfl_300 (n2d 300) +tfl_1000 (n2d 1000))

;a block of hull, of any size, is all there: of each kind of leaf as
;much as the face it is of, every leaf within the hull and its collar, a
;section for every bay, and its tree made flat with a cell for each
(defun tfl-leaves (storeys)
	; (tfl-leaves storeys) -> (leaf ...)
	(defq out (list))
	(each (lambda (storey) (each (lambda (sec) (each (# (push out %0)) (elem-get sec +built_parts))) (elem-get storey +built_parts))) storeys)
	out)
(defun tfl-area (leaves name i j)
	; (tfl-area leaves name i j) -> double
	;how much face the leaves of a name have, their sizes i and j of each
	(reduce (lambda (sum leaf)
			(defq size (slice (second (elem-get leaf +built_leaf_link)) +inst_sx (+ +inst_sx 3)))
			(+ sum (* (elem-get size i) (elem-get size j))))
		(filter (# (eql (elem-get %0 +built_name) name)) leaves) +double_0))
(each (lambda ((name ni nj wide deep long decks more))
		(defq block (block-make ni nj wide deep long +double_1/2 decks +double_2 more +kind_windows '(2 1 1) '(2 1 1))
			cut (/ (* +double_2 wide) (n2d nj)) floors (+ (length decks) 3) x0 +tfl_100 storeys (block-storeys block x0 +double_1)
			leaves (tfl-leaves storeys) same (# (< (abs (- %0 %1)) tfl_near))
			lo (doubles x0 (neg more) (- (neg wide) more)) hi (doubles (+ x0 long) (+ (* +double_2 deep) more) (+ wide more)))
		(assert-true (cat name ": its sides whole") (same (tfl-area leaves :side 0 1) (* +double_2 long (- (* +double_2 deep) (* +double_2 cut)))))
		(assert-true (cat name ": its outer faces whole") (same (tfl-area leaves :shell 0 2) (* +double_4 long (- wide cut))))
		(assert-true (cat name ": its chamfers whole") (same (tfl-area leaves :chamfer 0 2) (* +double_4 long cut (sqrt +double_2))))
		(assert-true (cat name ": its ends whole, a gusset half its box") (same (+ (tfl-area leaves :end 1 2) (* (tfl-area leaves :fill 1 2) +double_1/2))
			(- (* +double_4 (+ (* wide deep) (* (+ wide more) (+ deep more)))) (* +double_4 cut cut))))
		(assert-true (cat name ": no leaf out of it") (every (# (and (every (# (>= %0 (- %1 tfl_near))) (elem-get %0 +built_lo) lo)
			(every (# (<= %0 (+ %1 tfl_near))) (elem-get %0 +built_hi) hi))) leaves))
		(assert-eq (cat name ": a section a bay") (* floors (+ (* 2 (+ ni nj)) (* ni nj)))
			(reduce (# (+ %0 (length (elem-get %1 +built_parts)))) storeys 0))
		(bind '(& & masses &ignore) (wreck-tree (list (list :mass '() 0 :nil :nil storeys)) (list (block-cuts block x0))))
		(assert-true (cat name ": every cell of its tree filled") (every (# (= %0 1)) (elem-get (first masses) 10))))
	(list (list "a corvette's forward hull" 12 7 (const (n2d 18)) +tfl_deep (const (n2d 67)) (list +tfl_deep) (const (n2d 1.5)))
		(list "a bigger ship's" 16 10 (const (n2d 45)) (const (n2d 35)) +tfl_120 (list +tfl_20 (const (n2d 35)) +tfl_50) +double_2)
		(list "one with no deck nor collar" 3 4 +double_4 +double_4 +double_10 '() +double_0)))

;a section of the ring furnished: its skin the bare one's, every use's
;leaves of shapes there are and in its hull, and a tree moved round the
;ring the one made there
(defq tfl_look (section-look) tfl_bases (section-bases tfl_look) tfl_garden '(:garden :lounge) tfl_ring_block (section-block tfl_garden 2))
(assert-true "a furnished section looks as a bare one" (eql (str (block-seen (block-storeys (section-block) +double_0 +double_1))) (str (block-seen (block-storeys tfl_ring_block +double_0 +double_1)))))
(assert-true "every leaf of it of a shape there is" (every (lambda ((keys &ignore)) (every (# (find %0 +section_keys)) keys)) tfl_bases))
(assert-true "each use its own" (nql (str (first (first tfl_bases))) (str (first (second tfl_bases)))))
(defun tfl-flat (x0 id)
	; (tfl-flat x0 id) -> flat
	(bind '(& & (flat) &ignore) (wreck-tree (list (list :mass '() 0 :nil :nil (block-storeys tfl_ring_block x0 id))) (list (block-cuts tfl_ring_block x0))))
	(cat flat (list (floats))))
(defun tfl-same? (a b)
	; (tfl-same? a b) -> :t | :nil
	;are two trees the same, their numbers a hair off at most
	(defq a (flatten a) b (flatten b))
	(and (= (length a) (length b)) (every (lambda (u v)
			(cond
				((and (seq? u) (nempty? u)) (and (= (length u) (length v))
					(< (reduce (const max) (nums-abs (nums-sub (nums-convert u (doubles)) (nums-convert v (doubles))))) (const (n2d 0.001)))))
				((eql (str u) (str v))))) a b)))
(assert-true "a tree moved is the one made there" (tfl-same? (wreck-tree-moved (tfl-flat +double_0 +double_1) (doubles +section_long +double_0 +double_0) +double_2)
	(tfl-flat +section_long +double_3)))
(defq tfl_ring (. (. (Section-wreck :nil '("" "") 2000 0 tfl_bases) :shots +double_9) :build))
(. tfl_ring :blast (doubles (* +section_long +double_1/2) (const (n2d 25)) +tfl_40) +tfl_20)
(times 40 (. tfl_ring :step (const (/ +double_1 +tfl_rate)) (/ (n2d (!)) +tfl_rate)))
(assert-true "a section shot open, its furniture loose, within the budget" (< 0 (length (get :moving tfl_ring)) 600))

;a spoke: three sections held one to the next, the inner by the hub and
;the outer by the ring, its foot at the ring's inner face, as it turns;
;whole nothing of it moves; cut at both its joints its middle goes, the
;others stay; and its foot let go of and its joint cut its outer goes
(defq tfl_spoke_design (elem-get *designs* +ship_spoke) tfl_spoke_tree (vessel-tree (spoke-sections 3)) tfl_spoke_at (spoke-place tfl_frame (spoke-angle 3)))
(assert-list-eq "a spoke's inner section and outer held from outside it" '((:t :nil :nil) (:nil :nil :t))
	(map (lambda (box) (map (const nempty?) (vessel-held tfl_spoke_tree box))) (elem-get tfl_spoke_design +design_held)))
(assert-true "each section of a spoke on the next" (every (# (nempty? (. %0 :tolist))) (third tfl_spoke_tree)))
(bind '(tfl_spoke_from tfl_spoke_long) (station-spoke-from))
(assert-true "a spoke's foot on the ring" (> +double_1/10
	(vec-dist (frame-out (doubles +double_0 (- +double_2 +ring_radius (neg +ring_half_deep)) +double_0) (vessel-frame tfl_spoke_at))
		(quat-vec3-rot (quat-axis-angle +station_z (spoke-angle 3)) (doubles (- +ring_radius +ring_half_deep +double_2) +double_0 +double_0)))))
(defun tfl-spoke-cut (joints let)
	; (tfl-spoke-cut joints let) -> (num ...)
	;the parts of each section of a spoke that stand two seconds after its
	;joints numbered, in halves of a section along it, are blown out all
	;round, its foot let go of or not
	(defq wreck (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-copy tfl_spoke_tree) (const spoke-pull) (elem-get tfl_spoke_design +design_held)))
	(if let (. wreck :let_go +spoke_by_foot))
	(each (lambda (joint)
			(each (# (. wreck :blast (doubles %0 (neg (+ tfl_spoke_from (* tfl_spoke_long +double_1/2 (n2d joint)))) %1) +tfl_20))
				(list +double_-9 +double_9 +double_-9 +double_9) (list +double_-9 +double_-9 +double_9 +double_9)))
		joints)
	(times 120 (. wreck :step (const (/ +double_1 +tfl_rate)) (/ (n2d (!)) +tfl_rate)))
	(map (lambda (mass)
			(enum-bind +mass mass wcells bcells)
			(length (filter (# (/= %0 -1)) (cat wcells bcells))))
		(get :masses wreck)))

(defq tfl_spoke_whole (tfl-spoke-cut '() :nil))
(assert-true "a spoke not shot at stands whole" (every (const =) tfl_spoke_whole (rest tfl_spoke_whole)))
;a section of the ring whose spoke is broken goes, all of it as one, its
;neighbours stay, and there is nothing then at its spoke's foot
(defq tfl_ring (. (. (Section-wreck :nil '("" "") 2000 0 tfl_bases) :shots +double_9) :build))
(assert-true "a spoke's foot has the ring under it" (. tfl_ring :foot? 5))
(. tfl_ring :let_go 5)
(times 30 (. tfl_ring :step (const (/ +double_1 +tfl_rate)) (/ (n2d (!)) +tfl_rate)))
(assert-true "a section let go goes whole" (and (= (length (get :moving tfl_ring)) 1) (not (. tfl_ring :foot? 5))))
(assert-true "out, as the turn throws it" (< (second (. (. (get :world tfl_ring) :mover) :vel (first (get :moving tfl_ring)))) +double_-4))
(assert-true "the sections either side stay" (and (. tfl_ring :foot? 4) (. tfl_ring :foot? 6)))
;thrown clear of the ring it goes straight in the world, as fast as it
;went, and is given to the wreck of all that is loose there, as it is
(defq tfl_all (. (. (Hull-wreck :nil '("" "") 9000 0) :shots +double_9) :build :nil) tfl_all_mover (. (get :world tfl_all) :mover)
	tfl_ring_mover (. (get :world tfl_ring) :mover) tfl_flown 30 tfl_ways `(,+station_x ,+station_y ,+station_z))
(. tfl_all :takes)
(defun tfl-going ()
	; (tfl-going) -> (at turn vel round)
	;that section in the world now
	(defq h (first (get :moving tfl_ring)))
	(section-going (. tfl_ring_mover :place h) (. tfl_ring_mover :vel h) tfl_ways (* (/ (n2d tfl_flown) +tfl_rate) +ring_turn)))
(defun tfl-clear? ()
	; (tfl-clear?) -> :t | :nil
	(defq h (first (get :moving tfl_ring)))
	(section-clear? (. tfl_ring_mover :place h) (. tfl_ring_mover :turned h) (elem-get (elem-get (get :recs tfl_ring) h) +rec_dims)))
(assert-true "it is not clear of the ring as it goes" (not (tfl-clear?)))
(while (and (not (tfl-clear?)) (< tfl_flown 900))
	(. tfl_ring :step (const (/ +double_1 +tfl_rate)) (/ (n2d (setq tfl_flown (inc tfl_flown))) +tfl_rate)))
(assert-true "but is a few seconds on" (< tfl_flown 600))
(bind '(tfl_out_at & tfl_out_vel &ignore) (tfl-going))
(times 300 (. tfl_ring :step (const (/ +double_1 +tfl_rate)) (/ (n2d (setq tfl_flown (inc tfl_flown))) +tfl_rate)))
(bind '(tfl_far_at tfl_far_turn tfl_far_vel tfl_far_round) (tfl-going))
(assert-true "nothing holds it, so it goes as fast yet" (< (vec-dist tfl_out_vel tfl_far_vel) +double_1))
(assert-true "and straight" (< (vec-dist tfl_far_at (nums-add tfl_out_at (nums-scale tfl_out_vel (const (/ (n2d 300) +tfl_rate))))) +double_2))
(defq tfl_far_h (first (get :moving tfl_ring)))
(. tfl_all :take_loose tfl_ring -1 -1 (list (nums-sub tfl_far_at (quat-vec3-rot tfl_far_turn (. tfl_ring_mover :place tfl_far_h))) tfl_far_turn)
	(nums-sub tfl_far_vel (quat-vec3-rot tfl_far_turn (. tfl_ring_mover :vel tfl_far_h))) tfl_far_round tfl_far_at (list tfl_far_h))
(assert-list-eq "taken, it is the other's and the ring's no more" '(1 0) (list (length (get :moving tfl_all)) (length (get :moving tfl_ring))))
(defq tfl_far_h (first (get :moving tfl_all)))
(assert-true "where it was, going as it went" (and (< (vec-dist (. tfl_all_mover :place tfl_far_h) tfl_far_at) +double_1/10) (< (vec-dist (. tfl_all_mover :vel tfl_far_h) tfl_far_vel) +double_1/10)))
(. tfl_all :batches)
(assert-true "drawn as what came off the ring" (and (nempty? (first (. tfl_all :hull_draws '() '() '() '("" "") '("" "") :nil -1))) (empty? (first (. tfl_all :hull_draws '() '() '() '("" "") '("" ""))))))
;out of view it is kept till it is some way off, as it is looked for
(defun tfl-far-left (off)
	; (tfl-far-left off) -> num
	(.-> tfl_all (:looked (lambda (& &) (list (n2d off) :nil))) (:clear_far +tfl_100 (const (n2d 400)) 0))
	(length (get :moving tfl_all)))
(assert-list-eq "whole, out of view, it is there yet a few kilometres off, and not further" '(1 1 0) (map (const tfl-far-left) '(1000 5000 7000)))
;what comes off a spoke by the ring is there yet after it is broken off
(defq tfl_rubble (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-copy tfl_spoke_tree) (const spoke-pull) (elem-get tfl_spoke_design +design_held)))
(. tfl_rubble :blast (doubles +double_0 (neg (+ tfl_spoke_from (* tfl_spoke_long (const (n2d 2.6))))) (* +spoke_deep +double_1/2)) +tfl_20)
(times 10 (. tfl_rubble :step (const (/ +double_1 +tfl_rate)) (/ (n2d (!)) +tfl_rate)))
(assert-true "what is broken off a spoke at its foot is not lost" (> (length (get :moving tfl_rubble)) 5))
(assert-list-eq "a piece of a spoke is clear of it off the ring's sides, or out past the ring, and not between" '(:t :t :nil)
	(map (# (spoke-clear? %0 (const (doubles +double_2 +double_2 +double_2)))) (list (const (doubles +double_0 (n2d -300) +tfl_50)) (const (doubles (n2d 300) (n2d -900) +double_0)) (const (doubles (n2d 30) (n2d -300) +double_0)))))
(defq tfl_whole (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-copy tfl_spoke_tree) (const spoke-pull) (elem-get tfl_spoke_design +design_held)))
(assert-true "a spoke whole from end to end" (. tfl_whole :through?))
(. tfl_whole :blast (doubles +double_0 (neg (+ tfl_spoke_from (* tfl_spoke_long +double_1/2))) (* +spoke_deep +double_1/2)) +tfl_20)
(assert-true "and yet, with a hole in one face" (. tfl_whole :through?))
(each (# (. tfl_whole :blast (doubles +double_0 (neg (+ tfl_spoke_from (* tfl_spoke_long +double_1/2))) %0) +tfl_20)) (list (* +spoke_deep +double_-1/2) +double_0))
(assert-true "and not once a storey of it has no wall" (not (. tfl_whole :through?)))
(each (lambda (what joints let stands)
		(defq left (tfl-spoke-cut joints let))
		(assert-list-eq what stands (map (# (if (> (* %0 2) %1) :t (if (= %0 0) :nil :some))) left tfl_spoke_whole)))
	'("cut at one joint, all three held yet" "cut at both, its middle gone and the others held" "its foot let go of and its joint cut, its outer gone")
	'((2) (2 4) (4)) '(:nil :nil :t) '((:t :t :t) (:t :nil :t) (:t :t :nil)))
;what is between two cuts, though it goes over the joints of three
;sections, is held by nothing: each of them has the next, and none the hub
;or the ring
(assert-eq "cut half way along the first and the last, all between goes" 0 (second (tfl-spoke-cut '(1 5) :nil)))
(assert-list-eq "cut half way along the first with no foot, all past it goes" '(0 0) (rest (tfl-spoke-cut '(1) :t)))

;the corvette's forward hull furnished: every compartment's fittings in
;the hull, of shapes there are, none of them drawn while it is whole, a
;blast door at each end of each deck's passage, the same ship of a seed;
;then shot at one spot from the side, each shot meeting what is further
;in than the last, till there is a way through
(defun tfl-hull (seed)
	; (tfl-hull seed) -> (block storeys leaves)
	(defq block (elem-get (elem-get (corvette-sections seed) +corvette_fore) +sect_block) storeys (block-storeys block +double_0 +double_1))
	(list block storeys (tfl-leaves storeys)))
(bind '(block storeys leaves) (tfl-hull 7))
(defq insides (filter (# (eql (elem-get %0 +built_name) :fitting)) leaves) box (block-box block +double_0)
	key_of (# (first (elem-get %0 +built_leaf_link))) keys (reduce (# (if (find %1 %0) %0 (push %0 %1))) (map key_of insides) (list)))
(assert-true "a hull has its fittings" (> (length insides) 1000))
(assert-true "every fitting inside the hull" (every (# (and (every (# (>= %0 (- %1 tfl_near))) (elem-get %0 +built_lo) (first box))
	(every (# (<= %0 (+ %1 tfl_near))) (elem-get %0 +built_hi) (second box)))) insides))
(assert-true "every fitting of a shape there is" (every (# (find %0 +hull_keys)) keys))
(assert-eq "a shape for each key" (length +hull_keys) (+ (length (hull-meshes)) (length *turret_meshes*)))
(assert-eq "none drawn while it is whole" (length (block-seen storeys)) (length (filter (# (not (find (elem-get %0 +built_name) '(:fitting :deck :rod)))) leaves)))
(assert-true "the same ship of a seed" (eql (str (map key_of leaves)) (str (map key_of (third (tfl-hull 7))))))
(assert-true "another of another" (nql (str (map key_of leaves)) (str (map key_of (third (tfl-hull 8))))))
(assert-eq "a bay of deck one leaf with its light" (length (filter (# (eql (elem-get %0 +built_name) :deck)) leaves)) (length (filter (# (eql (key_of %0) :decking)) leaves)))
(assert-true "its tree no bigger than it need be" (every (# (<= (length (elem-get %0 +built_parts)) 10)) (reduce (# (cat %0 (elem-get %1 +built_parts))) storeys (list))))
(assert-eq "a blast door at each end of each passage" 10
	(length (filter (# (and (eql (elem-get %0 +built_name) :fitting) (< (abs (- (first (nums-sub (elem-get %0 +built_hi) (elem-get %0 +built_lo))) +tfl_door)) tfl_near)
		(> (third (nums-sub (elem-get %0 +built_hi) (elem-get %0 +built_lo))) +double_5))) leaves)))
(defq tfl_block (vessel-tree (list (vessel-section block (const (doubles +double_0 +double_0 +double_0))))))
(defq hull (. (Hull-wreck :nil '("" "") 2000 0) :build tfl_block) from (doubles (const (n2d 41)) +double_-2 (const (n2d -60))) way (doubles +double_0 +double_0 +double_1)
	mets (list) most_moving 0 now +double_0)
(while (and (< (length mets) 20) (defq met (. hull :aim from way +tfl_120)))
	(push mets (first met))
	(. hull :blast (nums-add from (nums-scale way (+ (first met) +double_1))) +double_9)
	(times 40 (setq now (+ now +double_1/20)) (. hull :step +double_1/20 now) (setq most_moving (max most_moving (length (get :moving hull))))))
(assert-true "the first shot meets the skin" (< (abs (- (first mets) (const (n2d 42)))) +double_1/2))
(assert-true "the next goes in through the hole" (> (second mets) (+ (first mets) +double_5)))
(assert-true "shot through in the end" (< 2 (length mets) 20))
(assert-true "what moves within the budget" (< 0 most_moving 600))
;a blast no bigger than the app's shots, (:shots), knocks parts off and
;makes dust of none; the same one, a missile's if they are less, of most
(bind '((tfl_off tfl_dust) (tfl_off_big tfl_dust_big)) (map (lambda (far)
		(defq hull (. (. (Hull-wreck :nil '("" "") 2000 0) :shots far) :build tfl_block))
		(. hull :blast (nums-add from (nums-scale way (+ (first mets) +double_1))) +double_9)
		(list (length (get :moving hull)) (length (. hull :dusted))))
	(list +double_9 +double_7)))
(assert-true "a bolt breaks sections and panels off" (and (> tfl_off tfl_off_big) (= tfl_dust 0)))
(assert-true "a missile makes dust" (> tfl_dust_big 0))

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
(defq tfl_round (vec-length (slice (reduce (# (nums-max %0 (nums-abs %1))) (elem-get (elem-get *designs* +ship_corvette) +design_box) (doubles +double_0 +double_0 +double_0)) 1 -1))
	tfl_ships (corvette-berths tfl_frame) tfl_mids (map (lambda ((at turn))
	(nums-add at (quat-vec3-rot turn (doubles +double_0 +double_0 (* +corvette_long +double_1/2))))) tfl_ships))
(assert-eq "a ship at the berth and at each clamp" (inc +clamps) (length tfl_ships))
(assert-true "each its nose nearest the station" (every (lambda ((at &ignore) mid) (< (vec-length at) (vec-length mid))) tfl_ships tfl_mids))
(assert-true "none in another's way" (every (lambda (a)
		(defq i (!))
		(every (# (or (= (!) i) (> (vec-dist a %0) (* tfl_round +double_2)))) tfl_mids))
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

;a turret's parts, each a closed solid turned as its normals say; every
;type of those same parts, its base, its house and its guns each drawn as
;those joined, closed, from its foot to its top, and as a tree of its own
;its base, its house and each gun its leaves, in the box they stand in
(each (lambda ((key part))
		(assert-list-eq (cat (str key) ": closed") '(0 0) (mesh-edges part tfl_stride))
		(assert-eq (cat (str key) ": turned as its normals say") 0 (mesh-misturned part tfl_stride)))
	*turret_parts*)
(defq tfl_places (list (list tfl_0 +turned_no) (list (doubles +double_0 +double_3 +double_0) +turned_y) (list (doubles +double_0 +double_5 +double_0) +turned_x)))
(assert-list-eq "a mesh a storey of each type, and a gun of each of two" (list +turret_size +turret_size) (list (length *turret_meshes*) (length +turret_leaves)))
(defun tfl-loose (type)
	; (tfl-loose type) -> (rung ...)
	;what a turret of a type comes apart into, a leaf for its base, its
	;house and each of its guns
	(map! (lambda () +rung_leaf) '() 0 (+ 2 (elem-get (elem-get +gun_types type) +gun_type_guns))))
(times +gun_size
	(defq type (!) puts (turret-storeys type) tree (turret-tree type tfl_places +double_5 +double_1))
	(assert-list-eq "each storey as drawn of as many corners as its parts"
		(map (lambda (storey) (reduce (# (+ %0 (length (second (elem-get *turret_parts* (find (first %1) +turret_keys)))))) storey 0)) puts)
		(map! (const length) (list *turret_meshes*) (* type +storey_size) (* (inc type) +storey_size)))
	(assert-eq "a plate over its base and one under it" 2 (length (filter (# (eql (first %0) :table)) (first puts))))
	(assert-eq "as a tree, a leaf for its base, its house and each gun" (length (tfl-loose type)) (/ (length (elem-get (first (third (rest (second tree)))) 5)) 6)))

;a battery's pose is that of its bones, lib/physics/bones.inc: its mount, its
;house on it and its guns on their axle
(defun tfl-free (lift)
	; (tfl-free lift) -> doubles
	;a table of ways, each to be faced lifted so
	(cat (doubles) (apply (const doubles) (map! (lambda () lift) '() 0 +yaw_ways))))
(defun tfl-battery (type clear)
	; (tfl-battery type clear) -> battery
	(battery-scanner (elem-get *battery_makes* type) (doubles +double_10 +double_2 (const (n2d -30))) (battery-facing (vec-norm (doubles +double_1 +double_2 +double_0))) clear (tfl-free +lift_least)))
(defq tfl_at (doubles +tfl_100 (const (n2d -40)) (const (n2d 250))) tfl_turn (quat-unit (doubles +double_1 +double_1/2 (const (n2d -0.3)) +double_1/5)))
(each! (lambda ()
		(defq type (!) b (tfl-battery type (tfl-free +lift_least)))
		(elem-set b +battery_yaw +tfl_0.7)
		(elem-set b +battery_lift +tfl_0.4)
		(defq rig (Rig (bones-make (list (list :mount :nil tfl_0)
			(list :house :mount (nums-scale +battery_y (* +tub_high (elem-get (elem-get +gun_types type) +gun_type_scale))))
			(list :guns :house (battery-axle type))))))
		(.-> rig (:turn :mount (elem-get b +battery_mount)) (:turn :house (quat-axis-angle +rig_up +tfl_0.7))
			(:turn :guns (quat-axis-angle +rig_right +tfl_0.4))
			(:pose (nums-add tfl_at (quat-vec3-rot tfl_turn (elem-get b +battery_at))) tfl_turn))
		(defq muzzles (battery-muzzles b tfl_at tfl_turn) insts (battery-insts (list :nil b) tfl_at tfl_turn))
		(enum-bind +make (elem-get *battery_makes* type) reach lines)
		(assert-eq (cat "a muzzle a gun, type " (str type)) (elem-get (elem-get +gun_types type) +gun_type_guns) (length muzzles))
		(assert-true "the muzzles where its bones have them, looking their way" (every (lambda ((from way) line)
				(and (tfl-near? from (. rig :place :guns (doubles line +double_0 (neg reach)))) (tfl-near? way (. rig :way :guns))))
			muzzles lines))
		(assert-true "its base, its house and its guns drawn there, single floats" (every (lambda (name k)
				(defq inst (nums-convert (elem-get insts (+ (* type +storey_size) k)) (doubles)))
				(< (vec-dist (slice inst 0 3) (. rig :place name)) (const (n2d 0.001))))
			'(:mount :house :guns) (list +storey_base +storey_house +storey_guns)))
		(assert-true "each storey's place in another's frame, there" (every (lambda (name (at turn))
				(and (tfl-near? at (. rig :place name)) (tfl-near? (quat-vec3-rot turn +battery_ahead) (. rig :way name))))
			'(:mount :house :guns) (battery-places b (list tfl_at tfl_turn))))
		(assert-eq "and none of another type" +storey_size (length (filter (const nempty?) (filter (# %0) insts)))))
	'() 0 +gun_size)

;a turret met by a shot where it is drawn: its house, the gap between its
;two guns, never, and how near it a place is
(bind '(tfl_out tfl_line) (list (battery-out +gun_main) (- (battery-out +gun_main) (* +cradle_wide +gun_large +double_1/2))))
(defq +tfl_most (n2d 200) tfl_stood (map (# (list %0 +turned_no)) (list tfl_0 (doubles +double_0 +double_3 +double_0) (doubles +double_0 +double_5 +double_-1)))
	tfl_far (doubles +double_0 +double_0 (const (n2d -100))) tfl_from (# (nums-add tfl_far (doubles %0 %1 +double_0))))
(assert-true "a gun of two met, at its lens" (tfl-near? (doubles (turret-aim +gun_main tfl_stood (tfl_from tfl_line +double_5) +station_z +tfl_most))
	(doubles (- (const (n2d 99)) (* (+ +cradle_ahead +emitter_long) +gun_large)))))
(assert-true "no further than asked" (not (turret-aim +gun_main tfl_stood (tfl_from tfl_line +double_5) +station_z +double_10)))
(assert-true "over it, nothing" (not (turret-aim +gun_main tfl_stood (tfl_from +double_0 +double_10) +station_z +tfl_most)))
(assert-true "in it no way off it, ten metres over it seven or so" (and (= (turret-far +gun_main tfl_stood (doubles +double_0 +double_1 +double_0)) +double_0)
	(< +double_5 (turret-far +gun_main tfl_stood (doubles +double_0 +tfl_14 +double_0)) +double_9)))

;one on a hull: its bay gone, or shot at, it comes off it whole, and
;drifts, nothing but a shot opening it, into its base, its house and its
;guns, its leaves, and each of those shot is dust; the hull under it whole
(defq tfl_tree (vessel-tree (corvette-sections 5)) tfl_ats (battery-ats +corvette_guns) tfl_feet (hull-feet tfl_tree tfl_ats)
	tfl_places (map (lambda (row) (battery-places (battery-of row (cat (tfl-free +lift_least) (tfl-free +lift_least))) (vessel-frame (list tfl_0 (quat-unity)))))
		+corvette_guns))
(assert-true "every turret of a ship on a part of its hull" (every (lambda ((d p) at)
		(bind '(& & & & lohi &ignore) (elem-get (third (rest (second tfl_tree))) d))
		(defq o (* p +lohi_size))
		(< (box-far at (slice lohi o (+ o +lohi_hi_first)) (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size))) +double_1)) tfl_feet tfl_ats))

;a ship is one thing of its sections: each held to another, all of them
;by way of those; each its engines' plasma of the engine that burns it,
;energy cells in every engine and the engineering hull; and no leaf is
;drawn out of its section's box
(defq tfl_ship (corvette-sections 5) tfl_joints (third tfl_tree) tfl_held (list 0) tfl_look (list 0))
(while (nempty? tfl_look)
	(each (lambda ((& on)) (each (lambda ((e &ignore)) (unless (find e tfl_held) (push tfl_held e) (push tfl_look e))) on))
		(. (elem-get tfl_joints (pop tfl_look)) :tolist)))
(assert-eq "every section held to the rest" (length tfl_ship) (length tfl_held))
(assert-list-eq "each engine its own plasma" (list +corvette_engine0 +corvette_engine1 +corvette_engine2 +corvette_engine3)
	(map (const first) (hull-feet tfl_tree (map (# (frame-in (first %0) *vessel_own*)) (corvette-mouths)))))
(assert-true "energy cells in each engine and its engineering hull" (every (lambda (section)
		(nempty? (filter (# (eql (first (elem-get %0 +built_leaf_link)) :cell)) (tfl-leaves (section-nodes section +double_0)))))
	(cat (list (elem-get tfl_ship +corvette_aft)) (slice tfl_ship +corvette_engine0 -1))))
(assert-true "a section's hulls closed, every triangle" (every (lambda ((runs extras))
		(every (# (= 0 (% (length %0) 9))) (cat runs extras))) (first (list (vessel-solids tfl_ship)))))
(assert-true "the nose narrower than what is behind it" (every (const <) (section-scales (elem-get tfl_ship +corvette_prow) +double_0)
	(section-scales (elem-get tfl_ship +corvette_prow) +tfl_40)))

(defun tfl-standing (hull)
	; (tfl-standing hull) -> (num ...)
	;how many parts of each section stand
	(map (lambda (mass) (enum-bind +mass mass wcells bcells) (length (filter (# (/= %0 -1)) (cat wcells bcells)))) (get :masses hull)))

(defun tfl-steps (hull n)
	; (tfl-steps hull n) -> hull
	(times n (. hull :step (const (/ +double_1 +tfl_rate)) (/ (n2d (!)) +tfl_rate)))
	hull)
;a ship not shot at stands whole; shot, the sections the blast does not
;reach are as they were; and an engine with nothing left of what held it
;is cut off, and whole
(defq tfl_still (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_tree) tfl_was (tfl-standing tfl_still))
(tfl-steps tfl_still 30)
(assert-true "a ship not shot at stands whole" (and (empty? (get :moving tfl_still)) (eql (str tfl_was) (str (tfl-standing tfl_still)))))
(defq tfl_at (doubles (const (n2d 70)) +double_0 (const (n2d 21))) tfl_reached (. tfl_still :reached tfl_at +double_9))
(. tfl_still :blast tfl_at +double_9)
(tfl-steps tfl_still 60)
(assert-list-eq "a shot reaches the section it is at" (list +corvette_fore) tfl_reached)
(assert-true "and takes parts of that one alone" (every (# (if (find (!) tfl_reached) (< %1 %0) (= %0 %1))) tfl_was (tfl-standing tfl_still)))
;every class of ship: each section joined to the rest, on through those
;that touch, so nothing of a ship hangs free; every battery on a part of
;the hull, as near it as its tub is deep; a mouth to each bell; and as
;long as it is wide or more, its nose where its frame starts
(each (lambda ((name kind bells))
		(defq design (elem-get *designs* kind) tree (vessel-tree ((elem-get design +design_sections) 1)) joints (third tree) reached (list 0) rows (elem-get (elem-get *hosts* kind) +host_guns))
		(defq at 0)
		(while (< at (length reached))
			(. (elem-get joints (elem-get reached at)) :each (lambda (p ties) (each (# (unless (find (first %0) reached) (push reached (first %0)))) ties)))
			(++ at))
		(assert-eq (cat name ": all its sections joined") (length joints) (length reached))
		(assert-true (cat name ": every battery stands on it") (every (lambda ((d p) at)
				(defq lohi (elem-get (elem-get (third (rest (second tree))) d) 4) o (* p +lohi_size))
				(< (box-far at (slice lohi o (+ o +lohi_hi_first)) (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size))) +double_1))
			(hull-feet tree (battery-ats rows)) (battery-ats rows)))
		(assert-eq (cat name ": its engines' mouths") bells (length ((elem-get design +design_mouths))))
		(bind '(lo hi) (elem-get design +design_box))
		(assert-true (cat name ": longer than wide") (> (- (first hi) (first lo)) (- (third hi) (third lo)))))
	(list (list "corvette" +ship_corvette 4) (list "destroyer" +ship_destroyer 6) (list "carrier" +ship_carrier 8) (list "capital ship" +ship_capital 8)))

;the docks: a module held by the core, a clamp's arm and pad through it
;alone, the berth by the core's top; each module in its eighth of the
;way round, so none is in the next; a clamp's pad where a ship docks; and
;a clamp shot off at its root leaves the module, and the module shot
;about has its other sections as they were
(each (lambda ((name kind held))
		(defq design (elem-get *designs* kind))
		(assert-list-eq (cat "what the core holds of " name) held (map (const nempty?) (vessel-held (vessel-tree ((elem-get design +design_sections) 1)) (first (elem-get design +design_held))))))
	(list (list "a module" +ship_dock '(:t)) (list "a clamp's" +ship_clamp '(:t :nil :nil)) (list "the berth" +ship_berth '(:t))))
(assert-true "a module in its eighth of the way round" (every (lambda ((x & z)) (<= (abs z) (+ (* x (- (sqrt +double_2) +double_1)) tfl_near)))
	(partition (vessel-corners (dock-sections 0)) 3)))
(assert-true "a clamp's pad where a ship's collar comes to" (< (abs (- (first (second (elem-get (elem-get *designs* +ship_clamp) +design_box)))
	(- (vec-length (slice (first (second (corvette-berths (list +station_x +station_y +station_z)))) 0 2)) +dock_long))) +double_1/10))
(defq tfl_clamp (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-tree (clamp-sections 1)) :nil (elem-get (elem-get *designs* +ship_clamp) +design_held))
	tfl_clamp_was (tfl-standing tfl_clamp))
(. tfl_clamp :blast (doubles (const (n2d 95)) +double_0 +double_0) +double_9)
(tfl-steps tfl_clamp 60)
(assert-true "a bolt at its arm takes parts of that and no more of the module" (and (< (second (tfl-standing tfl_clamp)) (second tfl_clamp_was)) (= (first (tfl-standing tfl_clamp)) (first tfl_clamp_was))))

;a solar wing: its mast held by the spindle, each array by the one before
;it, all four faced to the sun; an array cut from the one inside it goes
;with those outside it, whole; and a bolt breaks a few panels, no more
(defq tfl_wing_design (elem-get *designs* +ship_solar) tfl_wing_tree (vessel-tree (solar-sections 0))
	tfl_wing (lambda () (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-copy tfl_wing_tree) :nil (elem-get tfl_wing_design +design_held)))
	tfl_array_at (lambda (n) (+ +solar_from (* (n2d n) (/ (- +solar_to +solar_from) (const (n2d +arrays)))))))
(assert-list-eq "a wing's mast alone held from outside it" '(:t :nil :nil :nil :nil)
	(map (const nempty?) (vessel-held tfl_wing_tree (first (elem-get tfl_wing_design +design_held)))))
(each (lambda (sun)
		(times 2
			(bind '(at turn) (vessel-frame (solar-place tfl_frame (!) sun)))
			(bind '(out face &ignore) (quat-axes turn))
			(defq to (vec-norm (nums-sub sun (nums-scale out (nums-dot sun out)))))
			(assert-true "its cells to the sun, as near as its mast lets it" (< (vec-dist to face) tfl_near))))
	(map (# (vec-norm %0)) (list (doubles +double_1 +double_2 +double_3) (doubles +double_0 +double_-1 +double_1/10) (doubles +double_2 +double_1 +double_-3))))
(defq tfl_shot (tfl_wing) tfl_wing_was (tfl-standing tfl_shot))
(. tfl_shot :blast (doubles (+ (tfl_array_at 1) +tfl_40) +double_1 +tfl_20) +double_9)
(tfl-steps tfl_shot 60)
(defq tfl_lost (map (const -) tfl_wing_was (tfl-standing tfl_shot)))
(assert-list-eq "a bolt takes panels of the array it is at alone" '(0 0 :t 0 0) (map (# (if (< 0 %0 12) :t %0)) tfl_lost))
(defq tfl_cut (tfl_wing))
(times 15 (. tfl_cut :blast (doubles (tfl_array_at 2) +double_0 (+ (const (n2d -70)) (* +double_10 (n2d (!))))) +double_9))
(tfl-steps tfl_cut 60)
(assert-true "an array cut off held as it is, those inside it too" (every (# (> (* %0 10) (* %1 8))) (tfl-standing tfl_cut) tfl_wing_was))

;an engine shot open by a missile again and again: its energy cells come
;loose and none is ever dust, only thrown, and is there till it is taken
(defq tfl_fuel (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_tree) tfl_fuel_mover (. (get :world tfl_fuel) :mover)
	tfl_box (elem-get (elem-get (get :details tfl_fuel) +corvette_engine0) +det_box) tfl_mid (nums-scale (nums-add (first tfl_box) (second tfl_box)) +double_1/2))
(defun tfl-cells (hull)
	; (tfl-cells hull) -> (thing ...)
	(filter (lambda (thing)
			(defq rec (elem-get (get :recs hull) thing))
			(and (= (first rec) +rung_leaf) (eql (first (first (wreck-groups hull rec))) :cell)))
		(get :moving hull)))
(defq tfl_counts (map (lambda (n)
		(. tfl_fuel :blast (nums-add tfl_mid (doubles (n2d (* n 2)) +double_0 +double_0)) +tfl_20)
		(tfl-steps tfl_fuel 30)
		(length (tfl-cells tfl_fuel)))
	'(0 1 2 3)))
(assert-true "an engine shot open lets its energy cells go, never fewer" (and (> (first tfl_counts) 0) (every (const <=) (most tfl_counts) (rest tfl_counts))))
(defq tfl_cell (first (tfl-cells tfl_fuel)) tfl_n (length (tfl-cells tfl_fuel)))
(. tfl_fuel :blast (. tfl_fuel_mover :place tfl_cell) +tfl_20)
(assert-true "shot at, one is thrown, not dust" (find tfl_cell (tfl-cells tfl_fuel)))
(assert-true "nor any other" (<= tfl_n (setq tfl_n (length (tfl-cells tfl_fuel)))))
(defq tfl_got (. tfl_fuel :collect (. tfl_fuel_mover :place tfl_cell)))
(assert-true "flown through, taken" (and (> tfl_got 0) (= (- tfl_n tfl_got) (length (tfl-cells tfl_fuel))) (= 0 (. tfl_fuel :collect (const (doubles +double_0 (n2d 1000) +double_0))))))

(bind '(tfl_wcells tfl_bcells) (slice (elem-get (get :masses tfl_still) +corvette_aft) +mass_wcells (+ +mass_wcells 2)))
(each (lambda (cells) (each (lambda (&ignore) (elem-set cells (!) -1)) cells)) (list tfl_wcells tfl_bcells))
(assert-eq "an engine cut off held as it is, whole" (+ (length (elem-get (elem-get (get :masses tfl_still) +corvette_engine0) +mass_wcells))
		(length (elem-get (elem-get (get :masses tfl_still) +corvette_engine0) +mass_bcells)))
	(length (. tfl_still :anchors (elem-get (get :masses tfl_still) +corvette_engine0))))

;the capital ship's bells, 29 m long and more than a kilometre from where
;its frame is: near it wherever it is hit, and one shot from astern, at
;its face, broken by a bolt and dust by a missile, however far its middle
(defq tfl_aft (doubles +double_-1 +double_0 +double_0) tfl_big (vessel-tree (capital-sections 5)) tfl_bells (list) tfl_big_hull (. (Hull-wreck :nil '("" "") 1 1) :build tfl_big))
(each (lambda (det)
		(defq keys (elem-get det +det_keys) boxes (elem-get det +det_boxes))
		(each (lambda (k)
				(when (eql (elem-get keys (/ k +parts_names)) :bell)
					(defq o (* (!) +lohi_size) box (nums-convert (slice boxes o (+ o +lohi_size)) (doubles)))
					(push tfl_bells (nums-scale (nums-add (slice box 0 3) (slice box 3 6)) +double_1/2))))
			(elem-get det +det_lkeys)))
	(get :details tfl_big_hull))
(assert-true "a capital ship's bells near it, a kilometre from its nose" (every (# (and (> (vec-length %0) +tfl_1000)
		(design-near? (elem-get *designs* +ship_capital) %0 +double_1))) tfl_bells))
(assert-true "and what is far off it is not" (not (design-near? (elem-get *designs* +ship_capital) (const (doubles (n2d -900) +double_0 +double_0)) (const (n2d 800)))))
(bind '(tfl_by_bolt tfl_by_missile) (map (lambda (far)
		(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_big) from (nums-sub (first tfl_bells) (nums-scale tfl_aft +tfl_40))
			met (. hull :aim from tfl_aft +tfl_300))
		(list (. hull :blast (nums-add from (nums-scale tfl_aft (first met))) far) (length (. hull :dusted))))
	(list +double_9 +tfl_20)))
(assert-true "a bell shot from astern breaks off, by a bolt" (and (> (first tfl_by_bolt) 0) (= (second tfl_by_bolt) 0)))
(assert-true "and is dust by a missile" (> (second tfl_by_missile) 0))

(defun tfl-rungs (hull)
	; (tfl-rungs hull) -> (rung ...)
	(map (# (first (elem-get (get :recs hull) %0))) (get :moving hull)))
(defq tfl_foot (first tfl_feet) tfl_row 0 tfl_type (last (first +corvette_guns))
	tfl_hull (. (Hull-wreck :nil '("" "") 1 1) :build tfl_tree) tfl_mover (. (get :world tfl_hull) :mover))
(. tfl_hull :turret_loose tfl_row tfl_type (first tfl_places) (doubles +double_0 +double_2 +double_0) (const (doubles +double_0 +double_1/2 +double_0)))
(assert-list-eq "come off, one thing, whole" (list +rung_mass) (tfl-rungs tfl_hull))
(defq tfl_thing (first (get :moving tfl_hull)) tfl_was (cat (. tfl_mover :place tfl_thing)))
(tfl-steps tfl_hull 60)
(assert-true "drifting off as it was let go" (< +double_1 (second (nums-sub (. tfl_mover :place tfl_thing) tfl_was)) +double_3))
(tfl-steps tfl_hull 600)
(assert-list-eq "ten seconds on, drifting whole yet, no shot at it" (list +rung_mass) (tfl-rungs tfl_hull))
(. tfl_mover :push tfl_thing (doubles +double_0 (const (n2d -30)) +double_0))
(tfl-steps tfl_hull 120)
(assert-list-eq "nor opened by a knock" (list +rung_mass) (tfl-rungs tfl_hull))
(. tfl_hull :dusted)
(. tfl_hull :blast (. tfl_mover :place tfl_thing) +double_2)
(assert-list-eq "shot, its base, its house and its guns, leaves" (tfl-loose tfl_type) (tfl-rungs tfl_hull))
(assert-true "none of them into what it stood on, by a shot from over it" (every (lambda (type)
		(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build :nil) mover (. (get :world hull) :mover))
		(. hull :turret_loose 0 type tfl_stood tfl_0 tfl_0)
		(. hull :blast (doubles +double_2 +double_7 +double_0) +double_9)
		(tfl-steps hull 60)
		(every (# (> (second (. mover :vel %0)) +double_1)) (get :moving hull)))
	'(0 1 2)))
;as it stands on its host, shot, its parts come clear of each other, meeting
;nothing till they have and then all, and two guns go either side of it
(each (lambda (type)
		(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build :nil) world (get :world hull) mover (. world :mover) at (const (doubles +double_0 +double_0 +double_0))
			places (battery-places (battery-scanner (elem-get *battery_makes* type) at +turned_no (tfl-free +lift_least) (tfl-free +lift_least)) (list at +turned_no)))
		(. hull :turret_loose 0 type places tfl_0 tfl_0)
		(. hull :blast (doubles +double_3 +double_2 +double_1) +double_9)
		(defq parts (cat (get :moving hull)) masks (lambda () (map (# (elem-get (elem-get (get :forms world) %0) +form_mask)) parts)))
		(assert-true "coming apart, meeting nothing loose" (notany (# (bits? %0 +type_part)) (masks)))
		;the time it takes them goes by how each was set turning
		(times 6 (if (nempty? (get :opening hull)) (tfl-steps hull 60)))
		(assert-true "clear of each other, and meeting all" (and (empty? (get :opening hull)) (every (# (bits? %0 +type_part)) (masks))))
		(assert-true "each where no other is" (every (lambda (a) (notany (lambda ((b depth &ignore)) (and (/= a b) (> depth +double_1/10)))
			(. world :within (. world :bound a) (. mover :place a) +type_part :nil (. mover :turned a)))) parts))
		(when (= (length parts) 4)
			(defq guns (sort (map! (# (first (. mover :place %0))) (list parts) 2 4) (lambda (a b) (if (< a b) -1 1))) mid (first (. mover :place (second parts))))
			(assert-true "a gun either side" (< (+ (first guns) +double_3) mid (- (second guns) +double_3)))))
	'(0 1 2))
;what comes loose of a ship meets the station and the ships as walls: a
;plate thrown at the pad of the clamp its ship is docked at, edge on, on
;its corner, flat and spinning, is never in it, and goes back off it
(defq tfl_solids (map (# (vessel-skins ((elem-get (elem-get *designs* %0) +design_sections) 5))) (list +ship_corvette +ship_dock +ship_clamp)))
(defq tfl_hulls (Station-hulls (station-meshes) (section-solids (section-look))
		(cat (map (# (list (first tfl_solids) %0 :nil :nil)) (corvette-berths +hulls_frame))
			(map! (# (list (elem-get tfl_solids (inc (% (!) 2))) (dock-place +hulls_frame (!)) :nil :t)) '() 0 +docks)) +tfl_40 +tfl_1000)
	tfl_frame (vessel-frame (second (corvette-berths +hulls_frame)))
	tfl_pad (nums-scale (vec-norm (doubles +double_1 +double_1 +double_0)) (+ +port_radius +clamp_out)) tfl_picks (list))
(each (lambda (x) (each (lambda (y) (each (lambda (z) (push tfl_picks (doubles x y z))) (list +double_-1 +double_0 +double_1))) (list +double_-1 +double_0 +double_1)))
	(list +double_-1 +double_0 +double_1))
(assert-true "every section of a ship walls to what is loose of another" (every (# (nempty? (. tfl_hulls :ship_walls 0 %0 tfl_frame)))
	(map (const !) tfl_ship)))
(defq tfl_in (frame-out (const (doubles (n2d 70) +double_0 (n2d 17.5))) tfl_frame) tfl_met (# (. tfl_hulls :near tfl_in +double_0 +double_0)))
(assert-true "a section is met till it is hit" (tfl_met))
(. tfl_hulls :hit_ship 1 +corvette_fore)
(assert-true "and then is not" (not (tfl_met)))
(. tfl_hulls :whole_ship 1)
(assert-true "the ship whole again, it is again" (tfl_met))
(. tfl_hulls :hit_ship 1 +corvette_fore)
(. tfl_hulls :whole)
(assert-true "and in a new battle" (tfl_met))

;a ship attacked casts off, backs straight out and stands off, and is met
;where it is, and not where it was. On the way it is in nothing, and it is
;clear of the ring, the spokes and the other ships
(defq tfl_moor (Mooring) tfl_berths (corvette-berths +hulls_frame) tfl_berth (second tfl_berths) tfl_tick (/ +double_1 (const (n2d 60))))
(assert-eq "at its berth it stays" +double_0 (. tfl_moor :step tfl_tick))
(assert-list-eq "and is where the berth is" tfl_berth (. tfl_moor :place tfl_berth))
(assert-list-eq "let go the once" '(:t :nil) (list (. tfl_moor :cast_off) (. tfl_moor :cast_off)))
(defq tfl_ticks 0 tfl_fast +double_0 tfl_burnt +double_0 tfl_sum +double_0 tfl_back :nil)
(while (and (. tfl_moor :leaving?) (< tfl_ticks 6000))
	(defq tfl_was (get :gone tfl_moor) tfl_sum (+ tfl_sum (. tfl_moor :step tfl_tick)))
	(if (< (get :gone tfl_moor) tfl_was) (setq tfl_back :t))
	(setq tfl_ticks (inc tfl_ticks) tfl_fast (max tfl_fast (get :speed tfl_moor)) tfl_burnt (max tfl_burnt (get :burn tfl_moor))))
(assert-true (cat "it gets there, in " (str (/ tfl_ticks 60)) " s") (< (* 15 60) tfl_ticks (* 40 60)))
(assert-eq "as far out as it goes" +moor_far (get :gone tfl_moor))
(assert-eq "as fast as it goes at most" +moor_fast tfl_fast)
(assert-true "never back the way it came" (not tfl_back))
(assert-true "at rest: all the speed it had, lost" (< (abs tfl_sum) tfl_near))
(assert-eq "its engines at a full burn as it slowed" +double_1 tfl_burnt)
(assert-eq "it can not be let go again" :nil (. tfl_moor :cast_off))
(times 200 (. tfl_moor :step tfl_tick))
(assert-eq "and idle once it is there" +double_0 (get :burn tfl_moor))
(defq tfl_there (. tfl_moor :place tfl_berth) tfl_off (frame-out (const (doubles (n2d 70) +double_0 (n2d 17.5))) (vessel-frame tfl_there)))
(assert-true "straight out, turned as it was" (and (eql (second tfl_there) (second tfl_berth))
	(< (abs (- (vec-dist (first tfl_there) (first tfl_berth)) +moor_far)) tfl_near)
	(> (vec-length (first tfl_there)) (vec-length (first tfl_berth)))))
(. tfl_hulls :moved 1 tfl_there)
(assert-list-eq "its hull met where it is, not at its berth" '(:nil :t)
	(map (# (if (. tfl_hulls :near %0 +double_0 +double_0) :t)) (list tfl_in tfl_off)))
(assert-true "a wall there to what is loose of another" (nempty? (. tfl_hulls :ship_walls 1 0 tfl_frame)))
;every ship out at once, a place down the middle of each and at its sides
;looked at each 20 m of the way, those in its own hull not
(assert-list-eq "none meets anything on its way" '() (reduce (lambda (bad berth)
		(defq n (!))
		(. tfl_hulls :moved n (list (nums-add (first berth) (const (doubles +double_0 +double_0 (n2d 5000)))) (second berth)))
		(times (inc (/ (n2i +moor_far) 20))
			(defq gone (n2d (* 20 (!))) frame (vessel-frame (list (nums-add (first berth) (nums-scale (quat-vec3-rot (second berth) +moor_aft) (+ gone +double_2))) (second berth))))
			(each (lambda (x)
					(each (lambda ((y z))
							(if (. tfl_hulls :near (frame-out (doubles (n2d x) (n2d y) (n2d z)) frame) +double_1 +double_0)
								(push bad (list n gone x y z))))
						'((0 0) (0 18) (0 -18) (18 0) (-18 0))))
				'(20 80 140 200 250)))
		(. tfl_hulls :moved n berth)
		bad) tfl_berths (list)))
(. tfl_hulls :moved 1 tfl_berth)
(assert-true "a new battle, back at its berth" (tfl_met))

(defq tfl_left (. (Hull-wreck :nil '("" "") 1 1) :build tfl_tree) tfl_left_mover (. (get :world tfl_left) :mover))
(. tfl_left :blast (const (doubles (n2d 70) +double_0 (n2d 17))) (const (n2d 20)))
(tfl-steps tfl_left 2)
;what is loose let go of as the eye sees it, by how far off for its size,
;and if there are more than are wanted: out of view quietly and first, in
;view a puff of dust each, the furthest first
(defq tfl_clear_eye (doubles +double_0 +double_0 +double_0) tfl_clear_seen :t tfl_clear_far (const (n2d 1000000)) tfl_clear_at (const (n2d 70)))
(defun tfl-left-loose () (length (get :moving tfl_left)))
(defun tfl-offs () (map (# (vec-dist (. tfl_left_mover :place %0) tfl_clear_eye)) (get :moving tfl_left)))
(assert-eq "not said how it is seen, none cleared" 0 (. tfl_left :clear_far +double_0 +double_0 5))
(. tfl_left :looked (lambda (p size) (list (vec-dist p tfl_clear_eye) (if (eql tfl_clear_seen :half) (> (first p) tfl_clear_at) tfl_clear_seen))))
(. tfl_left :dusted)
(defq tfl_had (tfl-left-loose))
(assert-true "enough loose to clear" (> tfl_had 12))
(assert-eq "all near for their size, none cleared" 0 (. tfl_left :clear_far tfl_clear_far tfl_clear_far 0))
;and as it looks it counts what all that is loose may yet come to, a
;storey as many as the parts it is of, right once it has been through them
(defun tfl-could-be ()
	(reduce (lambda (n thing)
			(defq rec (elem-get (get :recs tfl_left) thing))
			(+ n (if (within (first rec) +rung_whole) (length (elem-get (elem-get rec +rec_slot) +whole_parts)) 1)))
		(get :moving tfl_left) 0))
(times (inc (/ tfl_had 48)) (. tfl_left :clear_far tfl_clear_far tfl_clear_far 0))
(assert-eq "what is loose counted by the sweep, in parts" (tfl-could-be) (get :could_be tfl_left))
(assert-true "and how many of each level" (every (const =) (map! (lambda () (defq rung (!)) (length (filter (# (= (first (elem-get (get :recs tfl_left) %0)) rung)) (get :moving tfl_left)))) '() 0 (inc +rung_size))
	(get :levels tfl_left)))
;what stands, counted a mass at a time, right once round them all
(defun tfl-stands () (reduce (const +) (map (lambda (&ignore) (. tfl_left :standing (!))) (get :masses tfl_left)) 0))
(assert-eq "what stands, the first time asked" (tfl-stands) (. tfl_left :stood))
(times (length (get :masses tfl_left)) (. tfl_left :stood))
(assert-eq "and counted again, in turn" (tfl-stands) (. tfl_left :stood))
(assert-eq "of one mass alone" (. tfl_left :standing 1) (. tfl_left :stood '(1)))
(assert-true "more than there are things loose, if any is a whole" (>= (get :could_be tfl_left) tfl_had))
(defq tfl_offs (sort (tfl-offs) (# (if (< %0 %1) -1 1))) tfl_went (. tfl_left :clear_far tfl_clear_far tfl_clear_far 3))
(assert-eq "three over, three go" 3 tfl_went)
(assert-eq "and are loose no more" (- tfl_had 3) (tfl-left-loose))
(assert-eq "in view, a puff each" 3 (length (. tfl_left :dusted)))
(assert-true "the furthest of the small ones" (< (reduce max (map (# (vec-dist (. tfl_left_mover :place %0) tfl_clear_eye))
	(filter (# (within (first (elem-get (get :recs tfl_left) %0)) +rung_small)) (get :moving tfl_left))) +double_0) (last tfl_offs)))
(setq tfl_clear_seen :half)
(defq tfl_behind (length (filter (# (and (<= (first (. tfl_left_mover :place %0)) tfl_clear_at) (within (first (elem-get (get :recs tfl_left) %0)) +rung_small))) (get :moving tfl_left))))
(. tfl_left :clear_far tfl_clear_far tfl_clear_far 2)
(assert-eq "out of view first, and no dust" (max 0 (- 2 tfl_behind)) (length (. tfl_left :dusted)))
(setq tfl_clear_seen :nil tfl_had (tfl-left-loose))
(assert-eq "in view's distance is not out of view's" 0 (. tfl_left :clear_far tfl_clear_far +double_0 0))
(assert-true "too far for their size, out of view, some go a call" (> (setq tfl_went (. tfl_left :clear_far +double_0 tfl_clear_far 0)) 0))
(assert-eq "those and no others" (- tfl_had tfl_went) (tfl-left-loose))
(times 40 (. tfl_left :clear_far +double_0 tfl_clear_far 0))
(assert-eq "in the end every small one that is not spared" '() (filter (# (and (within (first (elem-get (get :recs tfl_left) %0)) +rung_small)
	(not (wreck-spares? tfl_left (elem-get (get :recs tfl_left) %0))))) (get :moving tfl_left)))
(assert-eq "and no dust of it" 0 (length (. tfl_left :dusted)))
;a turret come off is a whole: let go of by a sweep only once it is far off
;and not seen, and counted as all its parts till then
(defq tfl_adrift (. (Hull-wreck :nil '("" "") 1 1) :build tfl_tree) tfl_off +double_0 tfl_seen :t tfl_turret_at (list (list (doubles tfl_clear_at +tfl_50 +double_0) (quat-unity))
		(list (doubles tfl_clear_at (+ +tfl_50 +double_2) +double_0) (quat-unity)) (list (doubles tfl_clear_at (+ +tfl_50 +double_4) +double_0) (quat-unity)))
	tfl_wholes (# (length (filter (# (within (first (elem-get (get :recs tfl_adrift) %0)) +rung_whole)) (get :moving tfl_adrift))))
	tfl_sweep (# (. tfl_adrift :clear_far (const (* +double_2 +tfl_50)) tfl_clear_far 0)))
(. tfl_adrift :looked (lambda (& &) (list tfl_off tfl_seen)))
(. tfl_adrift :turret_loose 0 +gun_main tfl_turret_at (doubles +double_0 +double_1 +double_0) (doubles +double_0 +double_0 +double_0))
(tfl_sweep)
(assert-eq "a turret loose, one whole" 1 (tfl_wholes))
(assert-true "counted as all its parts" (> (get :could_be tfl_adrift) (length (get :moving tfl_adrift))))
(setq tfl_off (const (n2d 5000)))
(tfl_sweep)
(assert-eq "far off but seen, it stays" 1 (tfl_wholes))
(setq tfl_seen :nil tfl_off (const (n2d 390)))
(tfl_sweep)
(assert-eq "not seen but near, it stays" 1 (tfl_wholes))
(setq tfl_off (const (n2d 410)))
(tfl_sweep)
(assert-eq "not seen and far off, it goes" 0 (tfl_wholes))
(tfl_sweep)
(assert-eq "and is counted no more" 0 (get :could_be tfl_adrift))

;torn round a place, past what a blast there broke: a patch of a storey
;near, a whole storey further off, no more than asked, and nothing nearer
;or further; and drawn in, a whole broken as it comes near, not before
(defq tfl_torn (. (Hull-wreck :nil '("" "") 1 1) :build tfl_tree) tfl_tore_at (nums-scale (apply (const nums-add) (section-box (second (corvette-sections 1)))) +double_1/2)
	tfl_tore_rung (lambda (rung) (filter (# (= (first (elem-get (get :recs tfl_torn) %0)) rung)) (get :moving tfl_torn))) tfl_tore_stood (. tfl_torn :stood))
(defun tfl-tear (near mid far few) (. tfl_torn :tear tfl_tore_at near mid far few))
(assert-eq "none where it is to reach nowhere" 0 (tfl-tear +double_0 +double_0 +double_0 4))
(assert-eq "a storey past the middle ring, one" 1 (tfl-tear +double_0 +double_0 +double_10 4))
(assert-eq "it is loose, whole" 1 (length (tfl_tore_rung +rung_storey)))
(assert-eq "no patch, none asked for" 0 (length (tfl_tore_rung +rung_patch)))
(defq tfl_tore (tfl-tear +double_0 +double_10 +double_10 2))
(assert-true (cat "patches nearer, no more than asked, " (str tfl_tore)) (and (< 0 tfl_tore 4) (< 0 (length (tfl_tore_rung +rung_patch)) 3)))
;a patch loose, wall and floor, is met by boxes that fit it, all of them
;in the one it had, and no more than seven tenths of that
(defq tfl_tore_world (get :world tfl_torn) tfl_leg_share (map (lambda (thing)
	(defq collide (. tfl_tore_world :collide))
	(list (length (. collide :bodies thing)) (/ (reduce (# (+ %0 (* +double_8 (reduce (const *) (rest (. collide :bound %1)))))) (. collide :bodies thing) +double_0)
			(reduce (const *) (elem-get (elem-get (get :recs tfl_torn) thing) +rec_dims)))
		(progn (bind '(lo hi) (. tfl_tore_world :aabb thing)) (every (const <=) (nums-sub hi lo) (elem-get (elem-get (get :recs tfl_torn) thing) +rec_dims)))))
	(tfl_tore_rung +rung_patch)))
(assert-true (cat "a patch loose of boxes that fit it " (str (map (# (list (first %0) (n2i (* (second %0) +tfl_100)))) tfl_leg_share)))
	(and (some (# (> (first %0) 1)) tfl_leg_share) (every (# (or (= (first %0) 1) (< (second %0) +tfl_0.7))) tfl_leg_share) (every (const third) tfl_leg_share)))
(times (inc (length (get :masses tfl_torn))) (. tfl_torn :stood))
(assert-true "and they stand no more" (< (. tfl_torn :stood) tfl_tore_stood))
;what stands of a section torn, by the boxes its world has, each in the
;section's own, and none of one that is whole
(defq tfl_lefts (. tfl_torn :left_boxes 1) tfl_round (lambda (boxes) (list (reduce (const nums-min) (map (const first) boxes)) (reduce (const nums-max) (map (const second) boxes))))
	tfl_in (lambda ((alo ahi) (blo bhi)) (every (# (> %0 +double_-1)) (cat (map (const identity) (nums-sub alo blo)) (map (const identity) (nums-sub bhi ahi))))))
(assert-true "a section torn is of the boxes left of it" (and (nempty? tfl_lefts) (tfl_in (tfl_round tfl_lefts) (tfl_round (section-parts (second (corvette-sections 1)))))))
(assert-eq "a whole one of none" 0 (length (. tfl_torn :left_boxes 0)))
(defq tfl_slabs (# (length (filter (# (within (first (elem-get (get :recs tfl_torn) %0)) +rung_whole)) (get :moving tfl_torn)))) tfl_had (tfl_slabs))
(. tfl_torn :draw_in (nums-add tfl_tore_at (doubles +double_0 +tfl_300 +double_0)) +double_1 (* +double_2 +tfl_300) +double_1 (/ +double_1 +tfl_rate) :nil +double_1)
(assert-eq "drawn from far off, whole yet" tfl_had (tfl_slabs))
(assert-true "counted near as all their parts" (>= (get :drawn tfl_torn) (length (get :moving tfl_torn))))
(times 20 (. tfl_torn :draw_in tfl_tore_at +double_1/10 +tfl_300 +double_0 (/ +double_1 +tfl_rate) :nil +tfl_50))
(assert-eq "come near, broken" 0 (tfl_slabs))

(defun tfl-deep (hull thing)
	; (tfl-deep hull thing) -> depth
	;how far a corner, an edge or a face of a thing's box is in the station
	(defq mover (. (get :world hull) :mover) at (. mover :place thing) q (. mover :turned thing) half (nums-scale (elem-get (elem-get (get :recs hull) thing) +rec_dims) +double_1/2))
	(reduce (lambda (most pick)
			(defq got (. tfl_hulls :near (frame-out (nums-add at (quat-vec3-rot q (nums-mul pick half))) tfl_frame) +double_0 +double_0))
			(if got (max most (first got)) most)) tfl_picks +double_0))
(each (lambda ((name turn spin))
		(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_tree) world (get :world hull) mover (. world :mover))
		(. hull :walls :station (. tfl_hulls :walls tfl_frame :nil))
		(times +docks
			(defq n (+ (!) (inc +clamps)))
			(times (length (elem-get (get :skins tfl_hulls) n)) (. hull :walls (sym (str n "_" (!))) (. tfl_hulls :ship_walls n (!) tfl_frame))))
		(. hull :blast (doubles (const (n2d 65)) +tfl_deep +double_0) +double_9)
		;the widest for how thin it is of what came off, a panel of the
		;skin or a deck, alone
		(defq plate :nil widest +double_0)
		(each (lambda (thing)
				(defq dims (elem-get (elem-get (get :recs hull) thing) +rec_dims) thin (reduce min dims) wide (/ (reduce * dims) (* thin thin (reduce max dims))))
				(if (> wide widest) (setq widest wide plate thing)))
			(get :moving hull))
		(each (# (if (/= %0 plate) (. world :mask %0 +type_ground))) (get :moving hull))
		;from out to the side of the pad, straight at its rim
		(defq side (vec-norm (doubles +double_1 +double_-1 +double_0)) to (nums-add tfl_pad (nums-scale +station_z +port_up)) from (nums-add to (nums-scale side +tfl_40))
			dims (elem-get (elem-get (get :recs hull) plate) +rec_dims) back (quat-conj (second tfl_frame)) way (quat-vec3-rot back (nums-scale side +double_-10)))
		(. mover :push plate (nums-sub way (. mover :vel plate)))
		(nums-convert (frame-in from tfl_frame) (. mover :place plate))
		(defq s (elem-get (get :spins mover) plate) most +double_0)
		(each (lambda (field v) (elem-set s field v)) (list +whirl_x +whirl_y +whirl_z) spin)
		(each (lambda (field v) (elem-set s field v)) (list +whirl_w +whirl_i +whirl_j +whirl_k) turn)
		(times 480 (tfl-steps hull 1) (setq most (max most (tfl-deep hull plate))))
		(assert-true (cat "a plate thrown at the docking pad, " name ": no further in it than it is thick, a step's flight") (< most (reduce (const min) dims)))
		(assert-true (cat name ": knocked back off it") (> (nums-dot (. mover :vel plate) way) (const (n2d -100))))
		(assert-true (cat name ": it was met") (< (nums-dot (. mover :vel plate) way) (const (n2d 90)))))
	(list (list "as it lay" +turned_no tfl_0) (list "a quarter round" (quat-axis-angle +station_x +double_hpi) tfl_0) (list "a quarter over" (quat-axis-angle +station_z +double_hpi) tfl_0)
		(list "a quarter about" (quat-axis-angle +station_y +double_hpi) tfl_0)
		(list "on its corner" (quat-unit (doubles +double_1 +double_1/2 +double_1/3 +double_1/4)) tfl_0) (list "spinning" +turned_no (doubles +double_1 +double_2 +double_1/2))))
;energy cells in view stay however far off they are, and go the last of
;all when there are more loose than may be; out of view as the rest do
(defq tfl_kept (. (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_tree) :looked (lambda (p size) (list (vec-length p) tfl_kept_seen))) tfl_kept_seen :t)
(. tfl_kept :blast tfl_mid +tfl_20)
(tfl-steps tfl_kept 30)
(defq tfl_kept_n (length (tfl-cells tfl_kept)))
(. tfl_kept :clear_far tfl_clear_far tfl_clear_far (length (filter (# (notany (lambda ((key &ignore)) (find key +cell_keys)) (wreck-groups tfl_kept (elem-get (get :recs tfl_kept) %0)))) (get :moving tfl_kept))))
(assert-list-eq "all but the energy cells go" (list tfl_kept_n :t) (list (length (tfl-cells tfl_kept)) (> tfl_kept_n 1)))
;what is left is cells, and sections that hold some
(setq tfl_kept_n (length (get :moving tfl_kept)))
(times 9 (. tfl_kept :clear_far +double_0 +double_0 0))
(assert-eq "in view and far off, none of those" tfl_kept_n (length (get :moving tfl_kept)))
(. tfl_kept :clear_far tfl_clear_far tfl_clear_far 1)
(assert-eq "one more wanted gone than all else, one of those" (dec tfl_kept_n) (length (get :moving tfl_kept)))
(setq tfl_kept_seen :nil)
(times 9 (. tfl_kept :clear_far +double_0 tfl_clear_far 0))
(assert-eq "out of view and far off, they go" 0 (length (tfl-cells tfl_kept)))
;in space what is shot off drifts on, slowed by nothing, and never goes to
;dust with no shot, but is gone once it is far off
(each (lambda (type)
		;whole and alone, as its parts may touch one another as they go
		(defq hull (. (Hull-wreck :nil '("" "") 1 1) :build :nil) mover (. (get :world hull) :mover))
		(. hull :turret_loose 0 type tfl_stood +station_x tfl_0)
		(tfl-steps hull 1800)
		(assert-true "half a minute on, as fast as it went" (< (vec-dist (. mover :vel (first (get :moving hull))) +station_x) tfl_near))
		(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build :nil))
		(. hull :turret_loose 0 type tfl_stood tfl_0 tfl_0)
		(. hull :blast (doubles +double_2 +double_7 +double_0) +double_9)
		(tfl-steps hull 1860)
		(assert-list-eq "half a minute on, its parts" (tfl-loose type) (tfl-rungs hull))
		(times 400 (if (nempty? (get :moving hull)) (tfl-steps hull 60)))
		(assert-true "gone once far off, and no dust" (and (empty? (get :moving hull)) (empty? (. hull :dusted)))))
	'(0 1 2))
;a bolt opens one into its parts, none of it dust; a missile leaves
;nothing of it but dust
(each (lambda (name far got)
		(assert-list-eq name got (map (lambda (type)
				(defq hull (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build :nil))
				(. hull :turret_loose 0 type tfl_stood tfl_0 tfl_0)
				(. hull :blast (doubles +double_2 +double_0 +double_0) far)
				(list (length (tfl-rungs hull)) (nempty? (. hull :dusted))))
			'(0 1 2))))
	'("a bolt's blast opens one, and no dust" "a missile's leaves nothing of one but dust") (list +double_9 +tfl_20)
	'(((4 :nil) (4 :nil) (3 :nil)) ((0 :t) (0 :t) (0 :t))))
(tfl-steps tfl_hull 120)
(assert-eq "no more than those, no shot at them" (length (tfl-loose tfl_type)) (length (tfl-rungs tfl_hull)))
(. tfl_hull :dusted)
(. tfl_hull :blast (. tfl_mover :place (first (get :moving tfl_hull))) +double_1/2)
(assert-eq "one of them shot, gone" (dec (length (tfl-loose tfl_type))) (length (filter (# (nql (elem-get (elem-get (get :recs tfl_hull) %0) +rec_state) :gone)) (get :moving tfl_hull))))
(assert-true "to dust" (nempty? (. tfl_hull :dusted)))
(assert-true "and what it stood on stands" (. tfl_hull :there? (first tfl_foot) (second tfl_foot)))
(. tfl_hull :blast (first tfl_ats) +double_9)
(assert-true "the hull shot at there, it does not" (not (. tfl_hull :there? (first tfl_foot) (second tfl_foot))))

;turning: no faster than its type, never lower than is clear, and round
;the long way from what it can not face
(defq tfl_wall (tfl-free +lift_least) tfl_dt (const (/ +double_1 +tfl_rate)))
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
	(elem-set (elem-get b +battery_own) +scan_tracking :t)
	(elem-set (elem-get b +battery_own) +scan_until +tfl_1000)
	(times n
		(battery-step b tfl_0 (quat-unity) tfl_dt (* (n2d (!)) tfl_dt) target +station_z vel +tfl_300)
		(if (elem-get (elem-get b +battery_own) +scan_firing) (++ shots))
		;its mark at the target itself, not by it
		(elem-set (elem-get b +battery_own) +scan_mark tfl_0))
	(list b shots))
(defq tfl_target (doubles +tfl_most (const (n2d 500)) (const (n2d -300))) tfl_vel (doubles +tfl_rate +double_0 +tfl_40))
(each (lambda (vel what)
		(bind '(b shots) (tfl-track tfl_target vel 600))
		(bind '(from way) (first (battery-muzzles b tfl_0 (quat-unity))))
		(defq to (nums-add tfl_target (nums-scale vel (/ (vec-dist tfl_target from) +tfl_300))))
		(assert-true (cat "its guns on " what) (> (nums-dot way (vec-norm (nums-sub to from))) (const (n2d 0.9995))))
		(assert-true "and fired" (> shots 0)))
	(list tfl_0 tfl_vel) '("what stands" "where what moves will be"))
(bind '(tfl_b tfl_shots) (tfl-track (nums-scale tfl_target +double_10) tfl_0 60))
(assert-true "what is out of reach let go of, not shot at" (and (not (elem-get (elem-get tfl_b +battery_own) +scan_tracking)) (= tfl_shots 0)))

;a design's tree kept in the cache is an I-frame of it, the same read back
(defq tfl_made (vessel-tree (clamp-sections 0)) tfl_kept (string-stream (cat "")))
(iframe-write tfl_kept tfl_made (iframe-sent))
(stream-seek tfl_kept 0 0)
(defq tfl_kept (iframe-read tfl_kept (iframe-outlines tfl_kept (list))))
(assert-list-eq "its masses and its leaves" (most tfl_made) (most tfl_kept))
(assert-list-eq "and its joints" (map (# (length (. %0 :tolist))) (third tfl_made)) (map (# (length (. %0 :tolist))) (third tfl_kept)))

;the bomb: thrown at a corvette, through it, slowed, and back; with none
;to pull it, straight on till it has burnt away; a shot by it turned
;toward it as fast as it was, one far off not, one at it gone in;
;the last section it goes through falls in to it
(defq tfl_spent (list))
(defun tfl-hole (pulls secs)
	; (tfl-hole pulls secs) -> (hole state least far)
	(defq hole (Hole (frame-out (doubles (const (n2d 60)) +double_0 (const (n2d -300))) *vessel_own*) (quat-vec3-rot (second *vessel_own*) (doubles +double_0 +double_0 (const (n2d 150)))))
		state :flies t 0 passes 0 was +double_-1)
	(while (and (nql state :gone) (< t (* secs 60)))
		(setq state (. hole :step (const (/ +double_1 (n2d 60))) pulls))
		(if (defq pull (. hole :spent)) (push tfl_spent pull))
		(if (< (* was (defq now (third (frame-in (get :at hole) *vessel_own*)))) +double_0) (++ passes))
		(setq was now)
		(++ t))
	(list hole state passes t))
(defq tfl_pulls (map (# (hole-pull (section-box %0) *vessel_own* 0 (!))) (corvette-sections 1)))
(defq tfl_spent (list)) (bind '(tfl_hole tfl_state tfl_passes tfl_ticks) (tfl-hole tfl_pulls 180))
(assert-true "the bomb through a small ship and back, again and again" (>= tfl_passes 4))
(assert-true "with the one section all the while, the rest of it falling in at the last"
	(and (= (length (defq tfl_been (get :been tfl_hole))) 1) (= (length tfl_spent) 1) (eql (first (first tfl_spent)) (first tfl_been))))
;each goes by places at random, so by a small ship some ten seconds more or less
(assert-true (cat "and gone, in about a minute, " (str (/ tfl_ticks 60)) " s") (and (eql tfl_state :gone) (< (* 60 30) tfl_ticks (* 60 90))))
;one ended as another is charged closes at once, however big, long before
;the seven seconds that takes
(defq tfl_hole (Hole tfl_0 tfl_0) tfl_ticks 0)
(. tfl_hole :locks tfl_pulls tfl_0 tfl_0)
(. (. tfl_hole :eaten 100000) :ends)
(while (and (< tfl_ticks 600) (nql (. tfl_hole :step tfl_tick tfl_pulls) :gone)) (++ tfl_ticks))
(assert-true "ended, the biggest is gone in under three seconds" (< 0 tfl_ticks 180))
;it bites however much is loose near it, further each bite that brings
;next to nothing, till it is starved, and no further once one has
(defq tfl_hole (Hole tfl_0 tfl_0) tfl_reach (. tfl_hole :reach))
(assert-true "plenty near it, it bites, as far as ever" (= (. (. tfl_hole :bit 1000) :reach) tfl_reach))
(assert-true "nothing near, but the last brought plenty, the same" (progn (. tfl_hole :eaten 100) (< (. (. tfl_hole :bit 0) :reach) (+ tfl_reach +double_1))))
(assert-true "that brought nothing, the next reaches further, not starved yet" (and (> (. (. tfl_hole :bit 0) :reach) (+ tfl_reach +double_1)) (not (. tfl_hole :starved?))))
(times 50 (. tfl_hole :bit 0))
(assert-true "but no further than so much, and it is starved" (and (< (. tfl_hole :reach) (+ tfl_reach +tfl_50)) (. tfl_hole :starved?)))
(. tfl_hole :eaten 100)
(assert-true "one that brought plenty, as far as ever, and fed" (and (< (. (. tfl_hole :bit 0) :reach) (+ tfl_reach +double_1)) (not (. tfl_hole :starved?))))
;never off to another ship, but to what has come off its own; and with
;nothing left there it is done
(defq tfl_two (map (lambda ((x ship home)) (hole-pull (list (doubles +double_0 +double_-1 +double_-1) (doubles +double_2 +double_1 +double_1)) (list (doubles (n2d x) +double_0 +double_0) (quat-unity)) ship 0 home))
		'((0 0 0) (40 1 1) (90 9 0))) tfl_hole (Hole (cat tfl_0) (cat tfl_0)))
(. tfl_hole :for (first tfl_two))
(assert-eq "past a nearer ship, to what came off its own" 9 (progn (. tfl_hole :goes tfl_two) (elem-get (get :pull tfl_hole) +pull_ship)))
(assert-eq "none of its own left, not to the other" :nil (. tfl_hole :goes tfl_two))
;starved, it leaves the section it is in for another of the ship, and the
;rest of that one falls in; fed, it stays
(defq +tfl_box_lo (doubles +double_0 (n2d -40) (n2d -40)) +tfl_box_hi (doubles (n2d 150) (n2d 40) (n2d 40)) +tfl_box_next (doubles (n2d 200) +double_0 +double_0)
	+tfl_box_mid (doubles (n2d 75) +double_0 +double_0) +tfl_from (doubles (n2d 75) +double_0 (n2d 200)) +tfl_in (doubles +double_0 +double_0 (n2d -100)))
(defun tfl-moves (tfl_near)
	(defq tfl_two (map (# (hole-pull (list (nums-add +tfl_box_lo %0) (nums-add +tfl_box_hi %0)) (list tfl_0 (quat-unity)) 0 (!))) (list tfl_0 +tfl_box_next))
		tfl_hole (Hole +tfl_from +tfl_in) tfl_left (list))
	(. tfl_hole :locks tfl_two +tfl_from +tfl_box_mid)
	(times 1800
		(if (eql (. tfl_hole :step (const (n2d 0.016667)) tfl_two) :bites) (. tfl_hole :bit tfl_near))
		(if (defq tfl_pull (. tfl_hole :spent)) (push tfl_left (elem-get tfl_pull +pull_sect))))
	(list (length (get :been tfl_hole)) tfl_left))
(assert-list-eq "fed, thirty seconds with the one section" '(1 ()) (tfl-moves 1000))
(assert-list-eq "starved, on to the next, the first falling in" '(2 (0)) (tfl-moves 0))
(bind '(tfl_hole tfl_state tfl_passes tfl_ticks) (tfl-hole '() 60))
(assert-true "with nothing to pull it, on and away" (and (eql tfl_state :gone) (= tfl_passes 1) (< 600 tfl_ticks 2400)))
(defq tfl_hole (Hole (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)) tfl_fast (const (n2d 900)) tfl_shot (doubles tfl_fast +double_0 +double_0)
	tfl_bent (. tfl_hole :bend (doubles +double_0 +double_10 +double_0) tfl_shot +double_1/20))
(assert-true "a shot by it turned to it, as fast" (and (< (second tfl_bent) +double_-1) (< (abs (- (vec-length tfl_bent) tfl_fast)) tfl_near)))
;its ship moved, what pulls it is where that is, and a hole that has gone
;for it goes after it
(defq tfl_pull (hole-pull (list (doubles +double_0 +double_-1 +double_-1) (doubles +double_2 +double_1 +double_1)) (vessel-frame (list tfl_0 (quat-unity))) 0 0)
	tfl_mid (first tfl_pull) tfl_at (cat tfl_mid) tfl_far (doubles +double_10 +double_0 +double_0))
(hole-pull-moved tfl_pull (vessel-frame (list tfl_far (quat-unity))))
(assert-true "the bomb's pull goes with its ship" (and (eql tfl_mid (first tfl_pull)) (< (vec-dist tfl_mid (nums-add tfl_at tfl_far)) tfl_near)))
;fired at a section that goes by as the ring does, with bigger things all
;round, it goes for that and meets it; at nothing, straight on
(defq tfl_box (list (doubles +double_-10 +double_-10 +double_-10) (doubles +double_10 +double_10 +double_10))
	tfl_by (lambda (x y z) (vessel-frame (list (doubles x y z) (quat-unity))))
	tfl_mark (hole-pull tfl_box (tfl_by +double_0 +double_0 +tfl_300) 0 0) tfl_big (hole-pull (map (# (nums-scale %0 +double_5)) tfl_box) (tfl_by +tfl_300 +double_0 +double_0) 0 1)
	tfl_thrown (lambda () (Hole (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +tfl_120))) tfl_shot (tfl_thrown) tfl_least +tfl_300 tfl_speed (const (n2d 88)))
(assert-true "fired at a section, it goes for it" (and (. tfl_shot :locks (list tfl_big tfl_mark) tfl_0 (nums-add (first tfl_mark) (const (doubles +double_0 +double_10 +double_0)))) (eql (get :goal tfl_shot) (first tfl_mark))))
(times 240
	(hole-pull-moved tfl_mark (tfl_by (* tfl_speed (/ (n2d (!)) +tfl_rate)) +double_0 +tfl_300))
	(. tfl_shot :step (/ +double_1 +tfl_rate) (list tfl_big tfl_mark))
	(setq tfl_least (min tfl_least (vec-dist (get :at tfl_shot) (first tfl_mark)))))
(assert-true (cat "and meets it though it goes by, " (str (n2i tfl_least)) " m off") (< tfl_least +double_10))
(defq tfl_shot (tfl_thrown))
(assert-true "fired where there is none, at none" (not (. tfl_shot :locks (list tfl_big) tfl_0 (const (doubles +double_0 +double_0 (n2d 300))))))
(times 60 (. tfl_shot :step (/ +double_1 +tfl_rate) (list tfl_big)))
(assert-true "straight there" (< (abs (first (get :at tfl_shot))) tfl_near))
;the first ship on the line, none behind it, however big, nor by it; the
;biggest of that one near where it is met; and when most of
;what it is at is gone, another of that ship, before a nearer of another
(defq tfl_line (map (lambda ((x z size ship))
		(hole-pull (map (# (nums-scale %0 (n2d size))) tfl_box) (tfl_by (n2d x) +double_0 (n2d z)) ship (!)))
	'((0 200 1 0) (0 600 4 1) (0 900 6 0) (300 600 9 2) (0 240 2 0) (300 200 2 0))) tfl_shot (tfl_thrown))
(. tfl_shot :locks tfl_line tfl_0 (const (doubles +double_0 +double_0 (n2d 2000))))
(assert-eq "of the first on the line, the biggest that is near where it is met" 4 (elem-get (get :pull tfl_shot) +pull_sect))
(each (# (elem-set %0 +pull_big (* (elem-get %0 +pull_built) +tfl_0.4))) (list (first tfl_line) (elem-get tfl_line 4)))
(defq tfl_shot (tfl_thrown))
(. tfl_shot :locks tfl_line tfl_0 (const (doubles +double_0 +double_0 (n2d 2000))))
(assert-eq "those mostly gone, the nearest whole one of that ship, not the big one behind" 5 (elem-get (get :pull tfl_shot) +pull_sect))
(each (# (elem-set (elem-get tfl_line %0) +pull_big +double_0)) '(0 2 4 5))
(defq tfl_shot (tfl_thrown))
(. tfl_shot :locks tfl_line tfl_0 (const (doubles +double_0 +double_0 (n2d 2000))))
(assert-eq "nothing left of that ship, the next on the line" 1 (elem-get (get :pull tfl_shot) +pull_sect))
(defq tfl_line (map (lambda ((x ship)) (hole-pull tfl_box (tfl_by (n2d x) +double_0 +double_0) ship (!))) '((0 0) (60 1) (160 0))) tfl_shot (Hole (doubles +double_0 +double_0 +double_-10) (doubles +double_0 +double_0 +double_10)))
(. tfl_shot :for (first tfl_line))
(elem-set (first tfl_line) +pull_big +double_1)
(assert-eq "most of one eaten, on to another of its ship" 2 (progn (. tfl_shot :goes tfl_line) (elem-get (get :pull tfl_shot) +pull_sect)))
(assert-list-eq "one far off not, one at it in" '(:nil :in)
	(map (# (. tfl_hole :bend (doubles +double_0 (n2d %0) +double_0) tfl_shot +double_1/20)) '(1000 2)))
;at rest between two that pull it as hard, it goes for one
(defq tfl_hole (Hole (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0))
	tfl_even (map (# (hole-pull (list (doubles (n2d (- %0 10)) +double_-10 +double_-10) (doubles (n2d (+ %0 10)) +double_10 +double_10))
		(list (doubles +double_0 +double_0 +double_0) (quat-unity)) 0 (!))) '(-80 80)))
(times 120 (. tfl_hole :step +double_1/20 tfl_even))
(assert-true "at rest between two sections it goes for one" (and (get :goal tfl_hole) (> (abs (first (get :at tfl_hole))) +tfl_50)))
;off the spindle and the hub, never through, but through the stalk; past them, or on
;its way out, as it was
(defq tfl_in (doubles +double_-10 +double_0 +double_5) tfl_off (doubles +double_10 +double_0 +double_5) tfl_axis (const (doubles +double_0 +double_0 +double_1)))
(each (lambda ((far up vel out))
		(assert-true (cat "thrown off the station's middle, at " (str far) " " (str up)) (every (const =) out
			(station-throws (doubles (n2d far) +double_0 (n2d up)) vel +double_3 tfl_axis))))
	(list (list 44 200 tfl_in tfl_off) (list 100 20 tfl_in tfl_off) (list 40 -300 tfl_in tfl_off) (list 10 -9000 tfl_in tfl_in) (list 44 200 tfl_off tfl_off)
		(list 100 200 tfl_in tfl_in) (list 20 400 tfl_in tfl_in)))
;a hole at a corvette's middle, two seconds: it eats, but no pod
(defq hull (. (. (Hull-wreck :nil '("" "") 2000 0) :shots +tfl_20) :build (vessel-tree (corvette-sections 1))) tfl_whole (. hull :standing 1) tfl_eaten 0
	at (nums-scale (apply (const nums-add) (section-box (second (corvette-sections 1)))) +double_1/2))
(assert-eq "all of a section stands, as built" (. hull :parts 1) tfl_whole)
(times 40
	(if (= (% (!) 10) 0) (. hull :blast at +tfl_14))
	(setq tfl_eaten (+ tfl_eaten (. hull :swallow at +double_5 +tfl_300 (const (n2d 48)) +double_1/20)))
	(. hull :step +double_1/20 (* (n2d (!)) +double_1/20)))
(assert-true "what is loose drawn in and eaten" (and (> tfl_eaten 10) (< (. hull :standing 1) tfl_whole)))

;at an engine, two seconds: it eats, but none of its energy cells, nor is
;it any less hungry for those about it
(defq hull (. (. (Hull-wreck :nil '("" "") 2000 0) :shots +tfl_20) :build (vessel-tree (corvette-sections 1))) tfl_eaten 0 tfl_lost 0 tfl_most 0
	at (nums-scale (apply (const nums-add) (section-box (elem-get (corvette-sections 1) +corvette_engine0))) +double_1/2))
(times 40
	(if (= (% (!) 10) 0) (. hull :blast at +tfl_14))
	(defq was (length (tfl-cells hull)))
	(setq tfl_eaten (+ tfl_eaten (. hull :swallow at +double_5 +tfl_300 (const (n2d 48)) +double_1/20))
		tfl_lost (max tfl_lost (- was (length (tfl-cells hull)))) tfl_most (max tfl_most was))
	(. hull :step +double_1/20 (* (n2d (!)) +double_1/20)))
(assert-true "an engine's parts eaten" (> tfl_eaten 10))
(assert-true "its energy cells adrift, and none eaten" (and (> tfl_most 0) (= tfl_lost 0)))

;the fighters: one stood in each mouth of a carrier's hangars, where the
;next flies from
(defq tfl_stood (list))
(defq tfl_bays (carrier-bays) tfl_nodes (reduce (const cat) (map! (lambda (section) (section-nodes section +double_1))
		(list (carrier-sections 0)) +carrier_hangar_first (inc +carrier_hangar_last))))
(each (lambda (storey) (each (lambda (part) (each (lambda (leaf) (and (eql (first leaf) :craft) (eql (first (last leaf)) :craft_body)
		(push tfl_stood (list (elem-get leaf +built_lo) (elem-get leaf +built_hi))))) (elem-get part +built_parts))) (elem-get storey +built_parts))) tfl_nodes)
(assert-eq "a fighter stood in each mouth" (length tfl_bays) (length tfl_stood))
(assert-true "each where one flies from" (every (lambda ((at &ignore)) (some (lambda ((lo hi)) (= (box-far at lo hi) +double_0)) tfl_stood)) tfl_bays))

;what a hit takes of one: the part it is on, a gun with its wing, a pod
;not till its engine has gone, all of it as it is hit enough; and a
;shield first
(defq tfl_fighters (Fighters) tfl_none (doubles +double_0 +double_0 +double_0)
	tfl_one (lambda (wing) (. tfl_fighters :launch wing (cat tfl_none) (doubles +double_0 +double_0 +double_-1) (doubles +double_0 +double_1 +double_0) +double_0 +double_0))
	tfl_on (lambda (fighter key) (some (lambda ((at_key at turn size) stands) (and stands (eql at_key key)
		(nums-add at (quat-vec3-rot turn (nums-scale size +double_1/2))))) (get :parts fighter) (get :standing fighter)))
	tfl_ours (tfl_one 0) tfl_foe (tfl_one 1))
(assert-eq "four guns on four wings" 4 (length (. tfl_ours :guns)))
(defq tfl_got (. tfl_ours :hit (first (. tfl_ours :guns))))
(assert-list-eq "a wing shot off, one part" (list +struck_part 1 :craft_wing 3) (list (first tfl_got) (length (second tfl_got)) (first (last (first (first (second tfl_got))))) (length (. tfl_ours :guns))))
(setq tfl_got (. tfl_ours :hit (tfl_on tfl_ours :craft_pod)))
(assert-list-eq "a pod keeps till its engine goes" '(:craft_engine 1 2) (list (first (last (first (first (second tfl_got))))) (. tfl_ours :has :craft_engine) (. tfl_ours :has :craft_pod)))
(setq tfl_got (. tfl_ours :hit (tfl_on tfl_ours :craft_engine)))
(assert-eq "with no engine it blows up" +struck_whole (first tfl_got))
(assert-eq "all that was left of it thrown" 7 (length (second tfl_got)))
(assert-eq "and none of it left" 0 (length (filter (const identity) (get :standing tfl_ours))))
(assert-list-eq "a shield takes the first of them" (list 0 0 0 0) (map! (lambda () (first (. tfl_foe :hit tfl_none))) '() 0 4))
(assert-eq "and then no more" +struck_part (first (. tfl_foe :hit (first (. tfl_foe :guns)))))

;what comes off one is a leaf, dust as it is shot, but a pod, which is
;flown through
(defq tfl_off (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build (vessel-copy (vessel-tree '()))))
(. tfl_off :craft_loose (. (tfl_one 0) :burst))
(assert-eq "each part of one loose" 9 (length (get :moving tfl_off)))
(times 40 (. tfl_off :step (const (/ +double_1 (n2d 60))) +double_0))
;a fighter flying into one is thrown off it, and it off the fighter
(defq tfl_bit (first (get :moving tfl_off)) tfl_bits (. (get :world tfl_off) :mover) tfl_bit_at (cat (. tfl_bits :place tfl_bit)) tfl_right (doubles +double_1 +double_0 +double_0)
	tfl_bit_was (cat (. tfl_bits :vel tfl_bit)) tfl_bit_mass (. tfl_bits :mass tfl_bit) tfl_flew (nums-add tfl_bit_was (nums-scale tfl_right +double_-10)))
(assert-eq "a place in a piece is in it" tfl_bit (first (. tfl_off :adrift tfl_bit_at +double_1/20 +double_0)))
(assert-eq "but not if it is too small to matter" :nil (. tfl_off :adrift tfl_bit_at +double_1/20 +tfl_100))
(bind '(tfl_flies tfl_closed) (. tfl_off :bumped tfl_bit tfl_bit_at tfl_right tfl_flew +double_10))
(assert-true "it closed as fast as it flew at it" (< (abs (- tfl_closed +double_10)) +double_1/10))
(assert-true "and is thrown off" (> (first (nums-sub tfl_flies (. tfl_bits :vel tfl_bit))) +double_0))
(assert-true "what the two had between them kept" (< (vec-length (nums-add (nums-scale (nums-sub tfl_flies tfl_flew) +double_10)
	(nums-scale (nums-sub (. tfl_bits :vel tfl_bit) tfl_bit_was) tfl_bit_mass))) +double_1/10))
(assert-eq "parting from it, not met" :nil (. tfl_off :bumped tfl_bit tfl_bit_at tfl_right tfl_flies +double_10))
(defq tfl_put (tfl_one 0))
(. tfl_put :knocked (doubles +double_1 +double_2 +double_3) tfl_right)
(assert-list-eq "a fighter knocked is there, and goes so" (map (const str) (list (doubles +double_1 +double_2 +double_3) tfl_right))
	(map (const str) (list (. tfl_put :at) (. (. (get :world tfl_put) :mover) :vel (get :thing tfl_put)))))
(times 3 (each (# (if (find %0 (get :moving tfl_off)) (. tfl_off :blast (cat (. (. (get :world tfl_off) :mover) :place %0)) +double_9))) (cat (get :moving tfl_off))))
(assert-eq "shot, only its pods left" 2 (length (get :moving tfl_off)))
(assert-eq "and those are taken" 2 (reduce (lambda (n &ignore)
	(+ n (if (nempty? (get :moving tfl_off)) (. tfl_off :collect (. (. (get :world tfl_off) :mover) :place (first (get :moving tfl_off))) :t) 0))) '(0 1) 0))

;half a minute of a battle, round what stands: as many as there are to
;be, shots fired, and none deep in it: one cuts its edge now and then, by
;up to some 25 m of its 200, which none that steers goes further than
(setq tfl_fighters (Fighters))
(defq tfl_fired 0 tfl_deep +double_0 tfl_dt (const (/ +double_1 (n2d 30))) tfl_ball (const (n2d 200))
	tfl_from (lambda (wing) (list (nums-scale (rnd-way) (const (n2d 500))) (rnd-way) (doubles +double_0 +double_0 +double_1) (const (n2d 45))))
	tfl_solid (lambda (p r) (defq depth (- (+ tfl_ball r) (vec-length p))) (if (> depth +double_0) (list depth (vec-norm p)))))
(times 900
	(defq tfl_now (* (n2d (!)) tfl_dt))
	(. tfl_fighters :squadrons tfl_now tfl_from)
	(setq tfl_fired (+ tfl_fired (length (. tfl_fighters :step tfl_dt tfl_now tfl_none tfl_none tfl_solid))))
	(each (# (setq tfl_deep (max tfl_deep (- tfl_ball (vec-length (. %0 :at)))))) (get :all tfl_fighters)))
(assert-eq "every squadron made up" (reduce (# (+ %0 (elem-get %1 +wing_count))) +wings 0) (length (get :all tfl_fighters)))
(assert-true "they fire" (> tfl_fired 0))
(assert-true (cat "none deep in what stands, " (str (n2i tfl_deep)) " m") (< tfl_deep +tfl_50))

;a part of a ship cut off: nothing of one whole is; an engine whose joints
;are all but broken is, whichever way they went; made a hull of its own it
;is what it was, of the same parts, met where it was, the ship without it
(defq tfl_ship (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (capital-sections 5))) tfl_engine 16
	tfl_stood (lambda (hull) (map! (# (. hull :standing (!))) '() 0 (length (get :masses hull))))
	tfl_now +double_0 tfl_tick (const (/ +double_1 (n2d 60)))
	tfl_mid (nums-scale (reduce nums-add (elem-get (elem-get (get :details tfl_ship) tfl_engine) +det_box)) +double_1/2))
(assert-list-eq "a ship whole, nothing cut off" '() (. tfl_ship :cut_off))
;opened, its parts each their own; then one in ten left of each joint
(. tfl_ship :blast (nums-add tfl_mid (const (doubles +double_0 (n2d 22) +double_0))) +double_9)
(times 3 (. tfl_ship :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))
(defq tfl_unjoin (lambda (share)
	(each (lambda ((d e pairs))
			(when (or (= d tfl_engine) (= e tfl_engine))
				(each (lambda ((p q))
						(defq mass (elem-get (get :masses tfl_ship) (if (= d tfl_engine) e d)) part (if (= d tfl_engine) q p)
							walls (length (elem-get mass +mass_wcells)))
						(if (/= (% (!) 10) share) (elem-set (elem-get mass (if (< part walls) +mass_wcells +mass_bcells)) (if (< part walls) part (- part walls)) -1)))
					pairs)))
		(. tfl_ship :links))))
(tfl_unjoin 0)
(assert-list-eq "all but one in ten of its joints gone, it snaps" (list (list tfl_engine)) (. tfl_ship :cut_off))
(defq tfl_was (tfl_stood tfl_ship) tfl_from (nums-add tfl_mid (const (doubles +double_0 (n2d 60) +double_0))) tfl_down (const (doubles +double_0 +double_-1 +double_0))
	tfl_met (. tfl_ship :aim tfl_from tfl_down +tfl_120)
	tfl_part (. tfl_ship :part (list tfl_engine) (. (. (Hull-wreck :nil '("" "") 100000 1) :shots +double_9) :build :nil)))
(assert-list-eq "each part in one or the other" tfl_was (map (const +) (tfl_stood tfl_ship) (tfl_stood tfl_part)))
(assert-list-eq "none of it left in the ship" (list 0 (elem-get tfl_was tfl_engine)) (map (# (. %0 :standing tfl_engine)) (list tfl_ship tfl_part)))
(assert-true "met where it was, and not in the ship" (and tfl_met (defq tfl_got (. tfl_part :aim tfl_from tfl_down +tfl_120))
	(< (abs (- (first tfl_met) (first tfl_got))) +double_1/2) (or (not (defq tfl_left (. tfl_ship :aim tfl_from tfl_down +tfl_120))) (> (first tfl_left) (first tfl_met)))))
(defq tfl_all (. tfl_part :standing tfl_engine))
(. tfl_part :blast (nums-add tfl_from (nums-scale tfl_down (first tfl_got))) +double_9)
(times 3 (. tfl_part :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))) (. tfl_ship :step tfl_tick tfl_now))
(assert-true "and broken as it was" (and (< (. tfl_part :standing tfl_engine) tfl_all) (nempty? (get :moving tfl_part))))
(assert-list-eq "neither has more cut off" '(() ()) (list (. tfl_ship :cut_off) (. tfl_part :cut_off)))
;an engine whose pylon is shot through a plate at a time goes whole, the
;stub of it too, and never in pieces
(defq tfl_engine 20 tfl_plates (list) tfl_all (. tfl_ship :standing tfl_engine) tfl_lohi (elem-get (elem-get (get :details tfl_ship) tfl_engine) +det_lohi))
(each (lambda ((d e pairs)) (if (= e tfl_engine) (each (lambda ((& q)) (unless (find q tfl_plates) (push tfl_plates q))) pairs))) (. tfl_ship :links))
(some (lambda (q)
		(defq o (* q +lohi_size))
		(. tfl_ship :blast (nums-scale (nums-add (slice tfl_lohi o (+ o +lohi_hi_first)) (slice tfl_lohi (+ o +lohi_hi_first) (+ o +lohi_size))) +double_1/2) +double_9)
		(times 6 (. tfl_ship :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))
		(nempty? (. tfl_ship :cut_off)))
	(sort tfl_plates (const -)))
(assert-list-eq "its pylon shot through, it is cut off" (list (list tfl_engine)) (. tfl_ship :cut_off))
(assert-true "and whole" (> (* (. tfl_ship :standing tfl_engine) 10) (* tfl_all 9)))
;what the station holds: a port's pad goes with its arm gone, not what is on
;the core, and all of it with nothing on the core left; so do a solar
;wing's arrays past one gone, and the wing with its mast's foot gone
(defq tfl_gone (lambda (hull d parts)
	; (tfl_gone hull d parts)
	;those parts of section d gone, all if :nil
	(enum-bind +mass (elem-get (get :masses hull) d) wcells bcells)
	(defq walls (length wcells))
	(each (# (if (< %0 walls) (elem-set wcells %0 -1) (elem-set bcells (- %0 walls) -1)))
		(ifn parts (map (const !) (cat wcells bcells)))))
	tfl_held (lambda (sections held)
		(. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (sections 5)) :nil (held)))
	tfl_clamp (tfl_held clamp-sections dock-held) tfl_wing (tfl_held solar-sections solar-held))
(assert-true "some of it left" (every (# (. tfl_clamp :left? %0)) (list +clamp_module +clamp_arm +clamp_pad)))
(assert-list-eq "a port and a wing whole, nothing cut off" '(() ()) (map (# (. %0 :cut_off)) (list tfl_clamp tfl_wing)))
(tfl_gone tfl_clamp +clamp_arm :nil)
(assert-list-eq "none of its arm left" '(:t :nil :t) (map (# (if (. tfl_clamp :left? %0) :t :nil)) (list +clamp_module +clamp_arm +clamp_pad)))
(assert-list-eq "its arm gone, a port's pad goes" (list (list +clamp_pad)) (. tfl_clamp :cut_off))
(tfl_gone tfl_wing 2 :nil)
(assert-list-eq "an array gone, those past it go" '((3 4)) (. tfl_wing :cut_off))
(each (# (tfl_gone %0 0 (first (first (get :held %0))))) (list tfl_clamp tfl_wing))
(assert-list-eq "nothing holding it, all of it goes" '(((0) (2)) ((0 1) (3 4))) (map (# (. %0 :cut_off)) (list tfl_clamp tfl_wing)))

;as it drifts, one thing: away from what it left, with what that had of
;speed, about its own middle, the more parts the slower
(defq tfl_frame (list (doubles +double_10 +double_0 +double_0) (quat-unity)) tfl_box (list (doubles +tfl_20 +double_-1 +double_-1) (doubles +tfl_40 +double_1 +double_1))
	tfl_adrift (lambda (parts) (. (Adrift 9 7 tfl_frame tfl_box parts) :off (const (doubles +double_0 +double_0 +double_3)) (const (doubles +double_0 +double_0 +double_0)) (const (doubles (n2d 40) (n2d 9) +double_0))))
	tfl_isle (tfl_adrift 900) tfl_at (cat (get :at tfl_isle)) tfl_still (. tfl_isle :frame))
(assert-true "it starts where it was" (and (< (vec-dist (first tfl_still) (first tfl_frame)) tfl_near) (< (vec-dist tfl_at (const (doubles +tfl_40 +double_0 +double_0))) tfl_near)))
(times 60 (. tfl_isle :step tfl_tick))
(defq tfl_gone (nums-sub (get :at tfl_isle) tfl_at) tfl_there (. tfl_isle :frame))
(assert-true "off away from the ship, as fast as that went" (and (> (first tfl_gone) +double_1) (< (abs (- (third tfl_gone) +double_3)) tfl_near)))
(assert-true "turning about its own middle" (and (nql (second tfl_there) (second tfl_frame))
	(< (vec-dist (frame-out (const (doubles (n2d 30) +double_0 +double_0)) tfl_there) (get :at tfl_isle)) tfl_near)))
(assert-true "the bigger the slower" (< (get :rate (tfl_adrift 9000)) (get :rate (tfl_adrift 900))))

;an energy cell adrift near what takes them comes to it, as it goes by; one
;further off does not, nor what is no cell
(defq tfl_fuel (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build tfl_tree) tfl_mover (. (get :world tfl_fuel) :mover) tfl_now +double_0
	tfl_mid (nums-scale (reduce nums-add (elem-get (elem-get (get :details tfl_fuel) +corvette_engine0) +det_box)) +double_1/2))
(times 12 (if (empty? (tfl-cells tfl_fuel)) (. tfl_fuel :blast (nums-add tfl_mid (doubles (n2d (* (!) 2)) +double_0 +double_0)) +tfl_20)) (. tfl_fuel :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))
(defq tfl_cell (first (tfl-cells tfl_fuel)) tfl_other (some (# (if (find %0 (tfl-cells tfl_fuel)) :nil %0)) (get :moving tfl_fuel))
	tfl_going (const (doubles +double_0 +double_0 +double_5)) tfl_p (nums-add (. tfl_mover :place tfl_cell) (const (doubles +double_0 (n2d 50) +double_0)))
	tfl_vel (cat (. tfl_mover :vel tfl_other)))
(. tfl_fuel :scoop tfl_p tfl_going +tfl_40 +tfl_20 tfl_tick)
(assert-true "one too far off is not drawn" (< (second (. tfl_mover :vel tfl_cell)) +double_10))
;how fast it comes toward a place so far over it, once it has got to that,
;and with how fast that goes
(defq tfl_drawn (lambda (off)
	(defq at (nums-add (. tfl_mover :place tfl_cell) (doubles +double_0 off +double_0)))
	(times 300 (. tfl_fuel :scoop at tfl_going +tfl_120 +tfl_20 tfl_tick))
	(cat (. tfl_mover :vel tfl_cell))))
(defq tfl_slow (tfl_drawn (const (n2d 110))) tfl_mids (tfl_drawn +tfl_50) tfl_fast (tfl_drawn +double_10))
(assert-true (cat "one near comes, slowly from far off, " (str tfl_slow)) (< +double_0 (second tfl_slow) +double_2))
(assert-true (cat "and the faster the nearer, " (str tfl_mids) (str tfl_fast)) (< (* +double_3 (second tfl_slow)) (second tfl_mids) (* +double_1/2 (second tfl_fast))))
(assert-true "with how fast that goes" (every (# (< (abs (- (third %0) +double_5)) +double_1/10)) (list tfl_slow tfl_mids tfl_fast)))
(assert-list-eq "and nothing else" tfl_vel (. tfl_mover :vel tfl_other))

;a lot let go at once, the end of a nose shot through behind it: all of it
;a body yet, no clump, which nothing meets; none hung where it was, and
;each piece adrift met by a shot at it
(defq tfl_ship (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (capital-sections 5))) tfl_mover (. (get :world tfl_ship) :mover) tfl_now +double_0
	tfl_nose (first (get :masses tfl_ship)) tfl_at (lambda (x) (doubles (n2d x) +double_0 +double_0))
	tfl_range (lambda (a b) (map! (const !) '() a b))
	tfl_go (lambda (n) (times n (. tfl_ship :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))))
(enum-bind +mass tfl_nose perim floors wcells bcells ni nj)
(each (# (. tfl_ship :blast (tfl_at %0) +double_9) (tfl_go 3)) '(30 50 70))
(defq tfl_were (cat (get :moving tfl_ship)) tfl_stood (. tfl_ship :standing 0) tfl_row 5)
(each (# (elem-set %0 %1 -1)) (map (lambda (&ignore) wcells) (tfl_range (* tfl_row perim) (* (inc tfl_row) perim))) (tfl_range (* tfl_row perim) (* (inc tfl_row) perim)))
(each (# (elem-set %0 %1 -1)) (map (lambda (&ignore) bcells) (tfl_range (* tfl_row ni nj) (* (inc tfl_row) ni nj))) (tfl_range (* tfl_row ni nj) (* (inc tfl_row) ni nj)))
(. tfl_ship :blast (tfl_at 74) +double_9) (tfl_go 30)
(defq tfl_new (filter (# (not (find %0 tfl_were))) (get :moving tfl_ship)))
(assert-true (cat "the end of it lets go, " (str (- tfl_stood (. tfl_ship :standing 0))) " parts, " (str (length tfl_new)) " things") (> (- tfl_stood (. tfl_ship :standing 0)) (* 2 perim)))
(assert-eq "and is no clump" 0 (length (get :clumps tfl_ship)))
(assert-true "it goes, all but what is wedged in what stands" (> (length (filter (# (> (vec-length (. tfl_mover :vel %0)) +double_1/10)) tfl_new)) (* (/ (length tfl_new) 4) 3)))
(assert-eq "each adrift met by a shot at it" 0 (length (filter (lambda (thing)
		(defq at (cat (. tfl_mover :place thing)) way (vec-norm (nums-sub (tfl_at 100) at)))
		(not (. tfl_ship :aim (nums-sub at (nums-scale way +tfl_20)) way +tfl_40)))
	(get :moving tfl_ship))))

;a section falling in to a place, a few things a step: none of it stands,
;all of it gone or on its way there
(defq tfl_ship (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (capital-sections 5))) tfl_mover (. (get :world tfl_ship) :mover) tfl_now +double_0
	tfl_to (nums-add (nums-scale (reduce nums-add (elem-get (elem-get (get :details tfl_ship) 16) +det_box)) +double_1/2) (const (doubles +double_0 (n2d 200) +double_0))) tfl_eaten 0 tfl_steps 0)
(while (and (< tfl_steps 200) (defq parts (. tfl_ship :crush 16 tfl_to +tfl_40 40 100)))
	(++ tfl_steps) (setq tfl_eaten (+ tfl_eaten parts))
	(. tfl_ship :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))
(assert-true (cat "a section crushed, in " (str tfl_steps) " steps") (and (= (. tfl_ship :standing 16) 0) (< tfl_steps 60)))
(assert-true "no more of it loose than is asked" (<= 1 (length (get :moving tfl_ship)) 140))
(assert-true "the rest gone" (> tfl_eaten 0))
(assert-true "what is loose is on its way there" (> (reduce (# (+ %0 (second (. tfl_mover :vel %1)))) (get :moving tfl_ship) +double_0) +double_0))
(assert-eq "and no other of its sections touched" (. tfl_ship :parts 17) (. tfl_ship :standing 17))
(times 240 (setq tfl_eaten (+ tfl_eaten (. tfl_ship :draw_in tfl_to +double_8 +tfl_1000 +tfl_120 tfl_tick))) (. tfl_ship :step tfl_tick (setq tfl_now (+ tfl_now tfl_tick))))
(assert-true (cat "most of it in, " (str tfl_eaten) " parts of " (str (. tfl_ship :parts 16))) (> (* 2 tfl_eaten) (. tfl_ship :parts 16)))

;what is loose of every ship in one world: a hull that is one of it gives
;up what comes loose of it, and what is loose of another is stopped by what
;stands of it, where it is, and by nothing once that is gone
(defq tfl_loose (. (. (. (Hull-wreck :nil '("" "") 1000 0) :shots +double_9) :build :nil) :takes)
	tfl_there (list (const (doubles (n2d 300) (n2d -200) (n2d 500))) (quat-axis-angle (vec-norm (doubles +double_1 +double_2 +double_3)) +double_1))
	tfl_one_of (. (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (corvette-sections 1))) :joins tfl_loose 2 tfl_there :t)
	tfl_loose_mover (. (get :world tfl_loose) :mover) tfl_walls (length (. (get :mirrored tfl_one_of) :tolist)))
(assert-eq "whole, a wall for each of its sections" (length (get :masses tfl_one_of)) tfl_walls)
(. tfl_one_of :blast (const (doubles (n2d 70) +double_0 (n2d 17))) (const (n2d 20)))
(defq tfl_gone (length (get :moving tfl_one_of)))
(. tfl_loose :take_loose tfl_one_of 2 2 tfl_there)
(assert-list-eq "what came loose is all in the one world" (list 0 tfl_gone) (list (length (get :moving tfl_one_of)) (length (get :moving tfl_loose))))
(assert-true "and there is some" (> tfl_gone 0))
;a piece sent at the middle of its nose from ahead of it
(defun tfl-sent ()
	; (tfl-sent) -> along
	;how far along the ship, in its frame, it is two seconds on
	(defq tfl_piece (first (get :moving tfl_loose)) tfl_box (elem-get (last (get :details tfl_one_of)) +det_box)
		tfl_mid (nums-scale (nums-add (first tfl_box) (second tfl_box)) +double_1/2) tfl_from (nums-add tfl_mid (const (doubles +double_0 (n2d 60) +double_0))))
	(nums-add (frame-out tfl_from tfl_there) tfl_none_way (. tfl_loose_mover :place tfl_piece))
	(. tfl_loose_mover :push tfl_piece (nums-sub (quat-vec3-rot (second tfl_there) (const (doubles +double_0 (n2d -60) +double_0))) (. tfl_loose_mover :vel tfl_piece)))
	(times 120 (. (get :world tfl_loose) :step (const (/ +double_1 (n2d 60)))))
	(- (second (frame-in (. tfl_loose_mover :place tfl_piece) tfl_there)) (second tfl_mid)))
(defq tfl_none_way (doubles +double_0 +double_0 +double_0))
(assert-true "it does not go through" (> (tfl-sent) +double_0))
(. tfl_one_of :stand_out)
(assert-true "but where it was, once it is there no more" (< (tfl-sent) (const (n2d -25))))

;a section behind a shield: a blast and a tear at the join break only what
;is on the other side of it, till it is said to be open too
(defq +tfl_near (n2d 20) +tfl_far (n2d 60) tfl_halved (. (. (. (Hull-wreck :nil '("" "") 1 1) :shots +double_9) :build (vessel-tree (corvette-sections 1))) :shelter '(1))
	tfl_join (elem-get (second (get :details tfl_halved)) +det_box) tfl_join (nums-scale (nums-add (first tfl_join) (second tfl_join)) +double_1/2)
	tfl_whole (map (# (. tfl_halved :standing %0)) '(0 1)))
(defun tfl-hit ()
	; (tfl-hit) -> (num num)
	;how many of each of the two sections go to a blast and a tear there
	(. tfl_halved :blast tfl_join (const (n2d 40)))
	(. tfl_halved :tear tfl_join +tfl_near (const (n2d 40)) +tfl_far 4)
	(map (# (- %1 (. tfl_halved :standing %0))) '(0 1) tfl_whole))
(defq tfl_went (tfl-hit))
(assert-eq "none of what is sheltered" 0 (second tfl_went))
(assert-true "and some of what is not" (> (first tfl_went) 0))
(assert-list-eq "and its cells and its pods are spared as ever" '(:cell :craft_pod) (get :spared tfl_halved))
(. tfl_halved :shelter '())
(assert-true "and that too, sheltered no more" (> (second (tfl-hit)) 0))
