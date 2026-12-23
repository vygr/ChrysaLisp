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
(defun tfh-skin (n k)
	(if (defq got (. tfh_hulls :skin_at (tfh_mid n k) +double_4 +double_0)) (slice got 0 2)))
(assert-list-eq "which section of which ship a place is in" '((0 1) (1 1)) (list (tfh-skin 0 1) (tfh-skin 1 1)))
(. tfh_hulls :hit_ship 1 1)
(assert-true "one hit is not that any more" (nql (str (tfh-skin 1 1)) "(1 1)"))
(assert-list-eq "the other ship's is" '(0 1) (tfh-skin 0 1))
(. tfh_hulls :whole)
(assert-list-eq "whole again, it is" '(1 1) (tfh-skin 1 1))
(assert-true "met by a line" (. tfh_hulls :meet (nums-add (tfh_mid 1 1) (tfh_at 0 0 300)) (tfh_at 0 0 -600) +double_0))
(. tfh_hulls :moved 1 (list (tfh_at 5000 0 0) (quat-unity)))
(assert-eq "gone from where it was" :nil (. tfh_hulls :meet (nums-add (tfh_mid 1 1) (tfh_at 0 0 300)) (tfh_at 0 0 -600) +double_0))
