(report-header "Fleet: the shields, when a generator holds and when it falls, its strength back, its shape and what meets it")

(import "apps/demos/fleet/shield.inc")

(defq tfs_shields (Shields 3))
;two missiles bring one down, if there is room for what it is round
(defq +tfs_missile 0.55d)
(assert-list-eq "one missile, it holds, the second, it falls, only that one is down, and is hurt no more" '(:holds :falls (:nil :t :t) :nil)
	(list (. tfs_shields :hit 0 +tfs_missile :t) (. tfs_shields :hit 0 +tfs_missile :t) (map (# (. tfs_shields :up? %0)) '(0 1 2)) (. tfs_shields :hit 0 +tfs_missile :t)))
;no room for it to come apart: it holds, whatever hits it
(defq tfs_got :nil)
(times 20 (setq tfs_got (. tfs_shields :hit 1 +tfs_missile :nil)))
(assert-list-eq "no room, twenty missiles and it holds, and falls to the next once there is" '(:holds :t :falls) (list tfs_got (. tfs_shields :up? 1) (. tfs_shields :hit 1 +tfs_missile :t)))
;let alone it mends, and one that is down does not
(. tfs_shields :hit 2 +tfs_missile :t)
(times 60 (. tfs_shields :step 0.5d))
(assert-list-eq "let alone, it takes two again, and one that is down stays down" '(:holds :nil) (list (. tfs_shields :hit 2 +tfs_missile :t) (. tfs_shields :up? 0)))

;its shape, as the station's shaders take one: three corners a face, each
;facing out, its dome of its own light in a dark collar
(defq tfs_stride (+ +station_vert_size 3) tfs_mesh (nums-convert (shield-mesh +kind_shield) (doubles)) tfs_verts (partition tfs_mesh tfs_stride))
(assert-true "each the way round its corners face" (every (lambda (tri)
		(bind '(a b c) (map (# (slice %0 0 3)) (partition tri tfs_stride)))
		(> (nums-dot (vec-cross-3d (nums-sub b a) (nums-sub c a)) (slice tri +solid_vert_normal_first (inc +solid_vert_normal_last))) 0d))
	;but the slivers at its top, of no size
	(filter (lambda (tri)
			(bind '(a b c) (map (# (slice %0 0 3)) (partition tri tfs_stride)))
			(> (vec-length (vec-cross-3d (nums-sub b a) (nums-sub c a))) 0.0001d))
		(partition tfs_mesh (* tfs_stride 3)))))
(assert-true "whole faces, some of them its dome's, some its collar's" (and (= (% (length tfs_mesh) (* tfs_stride 3)) 0) (some (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_verts)
	(some (# (= (elem-get %0 +station_vert_kind) +kind_lens)) tfs_verts)))

;one that can be shot down now, the same but for its dome's kind
(assert-list-eq "ready, the same shape, its dome of the other kind" (list (length tfs_verts) 0 (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_verts)))
	(progn (defq tfs_ready (partition (nums-convert (shield-mesh +kind_ready) (doubles)) tfs_stride))
		(list (length tfs_ready) (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_shield)) tfs_ready)) (length (filter (# (= (elem-get %0 +station_vert_kind) +kind_ready)) tfs_ready)))))

;the bomb thrown back off a shield as fast as it came, and let go once it
;is on its way off
(defq tfs_out (doubles 0d 1d 0d) tfs_in (doubles 3d (neg 4d) 0d))
(assert-list-eq "it goes off as it came, and is left alone once it goes off" '((3 4 0) (3 4 0)) (map (# (map (const n2i) %0)) (list (shield-throws tfs_in tfs_out) (shield-throws (shield-throws tfs_in tfs_out) tfs_out))))
;the way out of a box: from what of it is nearest, and in it by the face
;that is nearest
(defq tfs_lo (doubles -10d -2d -4d) tfs_hi (doubles 10d 2d 4d))
(assert-list-eq "over it, up, in it by its low side, down, and by its far end, that way" '((0 1 0) (0 -1 0) (1 0 0)) (map (# (map (const n2i) (box-out %0 tfs_lo tfs_hi)))
	(list (doubles 1d 5d 1d) (doubles 1d -1d 1d) (doubles 9d 0d 0d))))

;how many parts are yet to go before a generator can fall, and from what
(defq tfs_due (Shields 2))
(assert-list-eq "from no less than what it is round, from more if it is, still as it goes down, each its own, none left, and begun again after" '((50 600) (900 900) (700 900) (10 300) (0 0) (20 600))
	(map (# (. tfs_due :due %0 %1 %2)) '(0 0 0 1 0 0) '(50 900 700 10 0 20) '(600 600 600 300 600 600)))
;one shot down, and up again as at first
(. tfs_due :hit 0 2d :t)
(. tfs_due :raise 0)
(assert-eq "raised, it is up, as strong as it was" :holds (. tfs_due :hit 0 0.9d :t))
;the nearest few
(defq tfs_domes (map (# (list (!) (doubles (n2d %0) 0d 0d) 1d)) '(50 -10 30 20)))
(assert-list-eq "the nearest first, no more than asked, fewer if there are, and none of none" '((1 3 2) (0 2 3 1) ()) (map (lambda (domes x n) (map (const first) (domes-near domes (doubles (n2d x) 0d 0d) n)))
	(list tfs_domes tfs_domes (list)) '(0 60 0) '(3 9 4)))
