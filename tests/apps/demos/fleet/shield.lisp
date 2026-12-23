(report-header "Fleet: the shields, when a generator holds and when it falls, its strength back, its shape and what meets it")

(import "apps/demos/fleet/shield.inc")

(defq tfs_shields (Shields 3))
(assert-list-eq "each shield up at the start" '(:t :t :t) (map (# (. tfs_shields :up? %0)) '(0 1 2)))
;two missiles bring one down, if there is room for what it is round
(defq +tfs_missile (n2d 0.55))
(assert-eq "one missile, it holds" :holds (. tfs_shields :hit 0 +tfs_missile :t))
(assert-eq "the second, it falls" :falls (. tfs_shields :hit 0 +tfs_missile :t))
(assert-list-eq "and only that one is down" '(:nil :t :t) (map (# (. tfs_shields :up? %0)) '(0 1 2)))
(assert-eq "one that is down is hurt no more" :nil (. tfs_shields :hit 0 +tfs_missile :t))
;no room for it to come apart: it holds, whatever hits it
(defq tfs_got :nil)
(times 20 (setq tfs_got (. tfs_shields :hit 1 +tfs_missile :nil)))
(assert-list-eq "no room, twenty missiles and it holds" '(:holds :t) (list tfs_got (. tfs_shields :up? 1)))
(assert-eq "and falls to the next once there is" :falls (. tfs_shields :hit 1 +tfs_missile :t))
;let alone it mends, and one that is down does not
(. tfs_shields :hit 2 +tfs_missile :t)
(times 60 (. tfs_shields :step +double_1/2))
(assert-eq "let alone, it takes two again" :holds (. tfs_shields :hit 2 +tfs_missile :t))
(assert-true "one that is down stays down" (not (. tfs_shields :up? 0)))

;its shape, as the station's shaders take one: three corners a face, each
;facing out, its dome of its own light in a dark collar
(defq tfs_stride (+ +station_vert_size 3) tfs_mesh (nums-convert (shield-mesh) (doubles)) tfs_verts (partition tfs_mesh tfs_stride))
(assert-eq "whole faces" 0 (% (length tfs_mesh) (* tfs_stride 3)))
(assert-true "each the way round its corners face" (every (lambda (tri)
		(bind '(a b c) (map (# (slice %0 0 3)) (partition tri tfs_stride)))
		(> (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) (slice tri +solid_vert_normal_first (inc +solid_vert_normal_last))) +double_0))
	;but the slivers at its top, of no size
	(filter (lambda (tri)
			(bind '(a b c) (map (# (slice %0 0 3)) (partition tri tfs_stride)))
			(> (vec-length (vec-cross-3d (nums-sub b a) (nums-sub c a))) (const (n2d 0.0001))))
		(partition tfs_mesh (* tfs_stride 3)))))
(assert-true "some of it its dome's, some its collar's" (and (some (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_verts)
	(some (# (= (elem-get %0 +station_vert_kind) +kind_lens)) tfs_verts)))

;a shot at a ball: the near side of it, none by it, behind or too far
(defq +tfs_far (n2d 100) tfs_from (doubles +double_0 +double_0 +double_0) tfs_way (doubles +double_1 +double_0 +double_0) tfs_ball (doubles +double_10 +double_0 +double_0))
(assert-eq "a dome met at its near side" +double_8 (ball-along tfs_from tfs_way tfs_ball +double_2 +tfs_far))
(assert-list-eq "not by it, nor behind, nor past how far it goes" '(:nil :nil :nil)
	(list (ball-along (doubles +double_0 +double_3 +double_0) tfs_way tfs_ball +double_2 +tfs_far)
		(ball-along tfs_from (nums-scale tfs_way +double_-1) tfs_ball +double_2 +tfs_far)
		(ball-along tfs_from tfs_way tfs_ball +double_2 +double_5)))
