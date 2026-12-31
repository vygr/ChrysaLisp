(report-header "Fleet: the station and the ships as what may be met, each in what it is part of")

(import "apps/demos/fleet/hulls.inc")
(import "apps/demos/fleet/section.inc")

(defq +tfh_700 (n2d 700) tfh_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z))) tfh_skins (vessel-skins (corvette-sections 0))
	tfh_ship (lambda (x) (list tfh_skins (list (tfh_at x 0 0) (quat-unity)) :nil :nil)) *tfh_boxes* (map (const section-box) (corvette-sections 0))
	;two ships, no station, and no stalk
	tfh_hulls (Station-hulls '() (section-solids (section-look)) (list (tfh_ship 0) (tfh_ship 700)) +double_0 (const (n2d 1000)))
	;the middle of a section of one, in the station's frame
	tfh_mid (lambda (n k)
		(bind '(lo hi) (elem-get *tfh_boxes* k))
		(frame-out (nums-scale (nums-add lo hi) +double_1/2) (vessel-frame (list (tfh_at (* n 700) 0 0) (quat-unity))))))
(defun tfh-is (n k)
	; (tfh-is n k) -> :t | :nil
	;is what is met in the middle of a section that section
	(if (defq got (. tfh_hulls :skin_at (tfh_mid n k) +double_4 +double_0)) (eql (str (slice got 0 2)) (str (list n k)))))
(assert-list-eq "a section of each of two ships as it was, one hit, its ship whole again, hit, and all whole again" '((:t :t) (:t :nil) (:t :t) (:t :nil) (:t :t))
	(map (lambda (does)
			(does)
			(list (tfh-is 0 1) (tfh-is 1 1)))
		(list (const progn) (# (. tfh_hulls :hit_ship 1 1)) (# (. tfh_hulls :whole_ship 1)) (# (. tfh_hulls :hit_ship 1 1)) (# (. tfh_hulls :whole)))))
;looked for down a line through where it was, and where it goes
(defun tfh-met ()
	(map (# (if (. tfh_hulls :meet (nums-add (tfh_mid 1 1) (tfh_at %0 0 300)) (tfh_at 0 0 -600) +double_0) :t)) '(0 4300)))
(defq tfh_there (tfh-met))
(. tfh_hulls :moved 1 (list (tfh_at 5000 0 0) (quat-unity)))
(assert-list-eq "met by a line, and moved met there and not where it was" '((:t :nil) (:nil :t)) (list tfh_there (tfh-met)))
