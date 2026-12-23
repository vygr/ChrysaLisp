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
(defq tfs_stride (+ +station_vert_size 3) tfs_mesh (nums-convert (shield-mesh +kind_shield) (doubles)) tfs_verts (partition tfs_mesh tfs_stride))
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

;one that can be shot down now, the same but for its dome's kind
(assert-list-eq "ready, the same shape, its dome of the other kind" (list (length tfs_verts) 0 (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_verts)))
	(progn (defq tfs_ready (partition (nums-convert (shield-mesh +kind_ready) (doubles)) tfs_stride))
		(list (length tfs_ready) (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_ready)) (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_ready)) tfs_ready)))))

;a shot at a ball: the near side of it, none by it, behind or too far
(defq +tfs_far (n2d 100) tfs_from (doubles +double_0 +double_0 +double_0) tfs_way (doubles +double_1 +double_0 +double_0) tfs_ball (doubles +double_10 +double_0 +double_0))
(assert-eq "a dome met at its near side" +double_8 (ball-along tfs_from tfs_way tfs_ball +double_2 +tfs_far))
(assert-list-eq "not by it, nor behind, nor past how far it goes" '(:nil :nil :nil)
	(list (ball-along (doubles +double_0 +double_3 +double_0) tfs_way tfs_ball +double_2 +tfs_far)
		(ball-along tfs_from (nums-scale tfs_way +double_-1) tfs_ball +double_2 +tfs_far)
		(ball-along tfs_from tfs_way tfs_ball +double_2 +double_5)))

;the bomb thrown back off a shield as fast as it came, and let go once it
;is on its way off
(defq tfs_out (doubles +double_0 +double_1 +double_0) tfs_in (doubles +double_3 (neg +double_4) +double_0))
(assert-list-eq "it goes off as it came" (list +double_3 +double_4 +double_0) (map (const identity) (shield-throws tfs_in tfs_out)))
(assert-list-eq "and is left alone once it goes off" (list +double_3 +double_4 +double_0) (map (const identity) (shield-throws (shield-throws tfs_in tfs_out) tfs_out)))
;the way out of a box: from what of it is nearest, and in it by the face
;that is nearest
(defq tfs_lo (doubles +double_-10 +double_-2 +double_-4) tfs_hi (doubles +double_10 +double_2 +double_4))
(assert-list-eq "over it, up" (list +double_0 +double_1 +double_0) (map (const identity) (box-out (doubles +double_1 +double_5 +double_1) tfs_lo tfs_hi)))
(assert-list-eq "in it by its low side, down" (list +double_0 +double_-1 +double_0) (map (const identity) (box-out (doubles +double_1 +double_-1 +double_1) tfs_lo tfs_hi)))
(assert-list-eq "in it by its far end, that way" (list +double_1 +double_0 +double_0) (map (const identity) (box-out (doubles +double_9 +double_0 +double_0) tfs_lo tfs_hi)))

;how many parts are yet to go before a generator can fall, and from what
(defq tfs_due (Shields 2))
(assert-list-eq "from no less than what it is round" '(50 600) (. tfs_due :due 0 50 600))
(assert-list-eq "from more, if it is" '(900 900) (. tfs_due :due 0 900 600))
(assert-list-eq "and still, as it goes down" '(700 900) (. tfs_due :due 0 700 600))
(assert-list-eq "each its own" '(10 300) (. tfs_due :due 1 10 300))
(assert-list-eq "none left" '(0 0) (. tfs_due :due 0 0 600))
(assert-list-eq "begun again after" '(20 600) (. tfs_due :due 0 20 600))
;one shot down, and up again as at first
(assert-eq "it falls" :falls (. tfs_due :hit 0 +double_2 :t))
(assert-true "and is down" (not (. tfs_due :up? 0)))
(. tfs_due :raise 0)
(assert-true "raised, it is up" (. tfs_due :up? 0))
(assert-eq "as strong as it was" :holds (. tfs_due :hit 0 (const (n2d 0.9)) :t))
;the nearest few
(defq tfs_domes (map (# (list (!) (doubles (n2d %0) +double_0 +double_0) +double_1)) '(50 -10 30 20)))
(assert-list-eq "the nearest first, no more than asked" '(1 3 2) (map (const first) (domes-near tfs_domes (doubles +double_0 +double_0 +double_0) 3)))
(assert-list-eq "fewer, if there are" '(0 2 3 1) (map (const first) (domes-near tfs_domes (const (doubles (n2d 60) +double_0 +double_0)) 9)))
(assert-eq "none of none" 0 (length (domes-near '() (doubles +double_0 +double_0 +double_0) 4)))
