;assures apps/demos/voxel/castle
(report-header "Voxel's castle: what of it is loose stands where it was built, comes down and goes back")
(import "apps/demos/voxel/castle.inc")
(import "./set_kit.inc")

(defq vc_tumble (sk-tumble (cat *works_shapes* *castle_shapes*) 96) vc_castle (Castle vc_tumble) vc_sets (get :sets vc_castle)
	vc_teeth (filter (# (within (elem-get %0 +tumbled_which) +castle_tooth +castle_tooth_small_dark)) (get :things vc_tumble)))
(assert-eq "teeth on the four towers and the two of the gate" (* 6 +teeth_round) (length vc_teeth))
(assert-list-eq "each stands on the top of its own" (list (* 4 +teeth_round) (* 2 +teeth_round))
	(map (lambda (top half) (length (filter (# (= (second (elem-get %0 +tumbled_at)) (n2d (+ 96 top (second half))))) vc_teeth)))
		(list +keep_top +gate_top) (list *tooth_half* *tooth_small*)))
(sk-on vc_castle vc_tumble 120)
(assert-true "all of it is asleep till it is hit, and none has moved" (and (every (# (. vc_tumble :resting? %0)) (get :things vc_tumble)) (every (# (= (sk-out %0) 0)) vc_sets)))
;the back wall, from in the yard
(times 8 (. vc_tumble :fire +works_steel (castle-at 0 24 -120) (sk-at 0 0 -480)) (sk-on vc_castle vc_tumble 12))
(assert-list-eq "a wall comes down, and goes back up" '(:t :t) (sk-back? vc_castle vc_tumble 0 1500))
;the balls go on through the panes of the hall, with no wall carved round them here
(sk-on vc_castle vc_tumble 600)
(assert-true "and in the end so does all else that was hit" (every (# (= (sk-out %0) 0)) vc_sets))
