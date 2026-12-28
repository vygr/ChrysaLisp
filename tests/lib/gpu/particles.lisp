(report-header "GPU: particles, pieces thrown out and moved by the vertex shader, all of a kind the one draw")

(import "lib/gpu/particles.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/math/matrix.inc")

;the class: pieces of each kind kept together, the oldest let go of first
;once older than life, a draw of each kind that has any
(defq tp_parts (Particles '(7 8) +double_2)
	tp_piece (lambda (born) (particle-piece (doubles +double_1 +double_2 +double_3) (doubles +double_0 +double_0 +double_1)
		(doubles +double_0 +double_0 +double_1) +double_1 +double_1 born)))
(assert-eq "a piece is so many numbers" +particle_floats (length (tp_piece +double_0)))
(assert-eq "none at first" 0 (. tp_parts :count))
(assert-list-eq "no draws with none" '() (. tp_parts :draws +double_0 '() '() '() '()))
(. tp_parts :add 0 +double_0 (list (tp_piece +double_0) (tp_piece +double_0)))
(. tp_parts :add 1 +double_1 (list (tp_piece +double_1)))
(. tp_parts :add 0 +double_1 (list (tp_piece +double_1)))
(. tp_parts :add 1 +double_1 '())
(assert-eq "all added" 4 (. tp_parts :count))
(defq tp_draws (. tp_parts :draws +double_1 '((lens 1)) '((tint 2)) '() '("v" "p")))
(assert-eq "a draw for each kind with any" 2 (length tp_draws))
(assert-list-eq "a draw names its kind's mesh" '(7 8) (map (# (first (first %0))) tp_draws))
(assert-eq "its pieces, a floats of them" (* 3 +particle_floats) (length (second (first (first tp_draws)))))
(assert-list-eq "seconds and life given the vertex shader before the app's"
	(list 'seconds 'life 'lens) (map (const first) (second (first tp_draws))))
(assert-true "the pixel shader's, pictures and files as given"
	(every (lambda (d) (and (eql (str (third d)) "((tint 2))") (eql (str (elem-get d 4)) (str '("v" "p"))))) tp_draws))
(. tp_parts :draws +double_2 '() '() '() '())
(assert-eq "those older than life let go of, the oldest" 2 (. tp_parts :count))
(defq tp_left (second (first (first (. tp_parts :draws +double_2 '() '() '() '())))))
(assert-true "those left the younger" (= (n2d (elem-get tp_left 11)) +double_1))
(. tp_parts :clear)
(assert-eq "none once cleared" 0 (. tp_parts :count))
(. tp_parts :add 0 +double_0 (list (tp_piece +double_0) (tp_piece +double_0)))
(. tp_parts :add 1 +double_0 (list (tp_piece +double_0)))
(. tp_parts :add 0 +double_0 (list (tp_piece +double_0)))
(. tp_parts :trim +double_0 2)
(assert-eq "no more than so many kept, the oldest let go of" 2 (. tp_parts :count))
(. tp_parts :clear)

;the meshes, each corner where it is, its normal and its form
(defq tp_shard (particle-shard-mesh) tp_streak (particle-streak-mesh) tp_speck (particle-speck-mesh))
(assert-eq "a shard, a triangle each face, a +particle_vert a corner" (* 6 +particle_vert_size) (length tp_shard))
(assert-eq "a speck, two triangles" (* 6 +particle_vert_size) (length tp_speck))
(assert-true "a streak, a box, whole corners" (and (> (length tp_streak) 0) (= (% (length tp_streak) +particle_vert_size) 0)))
(each (lambda (mesh form)
		(assert-true (cat "each corner of form " (str form))
			(every (# (= (n2i (n2d (elem-get %0 +particle_vert_form))) form)) (partition mesh +particle_vert_size))))
	(list tp_shard tp_streak tp_speck) (list +particle_shard +particle_streak +particle_speck))

;the vertex shader, on the CPU, as the nodes draw: where a piece is after
;so long, by a lens that leaves a place as it is
(defq tp_vert (shader-load +particle_vertex) tp_native (shader-vp-vertex tp_vert)
	tp_out_floats (elem-get tp_native +native_vertex_outs))
(assert-eq "an instance is a piece" +particle_floats (shader-instance-floats tp_vert))

(defun tp-place (mesh piece vals)
	; (tp-place mesh piece vals) -> list of (x y z fade)
	(defq out (shader-vp-place tp_native (shader-vp-frame tp_vert tp_native
			(cat (list (list 'lens (mat4x4-unity)) (list 'life +double_2)) vals))
		(shader-instance-expand tp_vert mesh (nums-convert piece (floats)))))
	(map (lambda (v) (list (n2d (first v)) (n2d (second v)) (n2d (third v)) (n2d (elem-get v 13))))
		(partition out tp_out_floats)))

;how near two places are to be the same
(defq +tp_near (n2d 0.001))

(defun tp-near? (a b)
	(every (# (< (abs (- %0 %1)) +tp_near)) a b))

;a shard, thrown at 2 a second along x from 1 2 3, spinning about z a
;quarter turn a second, twice its size: a second on, its top corner, 0 1
;0, turned to -1 0 0, so 2 back from where it has gone
(defq tp_shard_at (first (tp-place tp_shard
		(particle-piece (doubles +double_1 +double_2 +double_3) (doubles +double_2 +double_0 +double_0)
			(doubles +double_0 +double_0 +double_1) +double_hpi +double_2 +double_0)
		(list (list 'seconds +double_1)))))
(assert-true "a shard gone on and turned by its spin" (tp-near? (slice tp_shard_at 0 3) (list +double_1 +double_2 +double_3)))
(assert-true "faded by half at half its life" (tp-near? (list (elem-get tp_shard_at 3)) (list +double_1/2)))

;a speck with gravity: a second on it has fallen half of g, its corner 1 1
;its size each way along the eye's right and up
(defq tp_speck_at (third (tp-place tp_speck
		(particle-piece (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)
			(doubles +double_1 +double_0 +double_0) +double_0 +double_1/2 +double_0)
		(list (list 'seconds +double_1) (list 'gravity (doubles +double_0 +double_-2 +double_0))
			(list 'right (doubles +double_1 +double_0 +double_0)) (list 'up (doubles +double_0 +double_1 +double_0))
			(list 'eye (doubles +double_0 +double_0 +double_10))))))
(assert-true "a speck fallen by gravity, facing the eye" (tp-near? (slice tp_speck_at 0 3) (list +double_1/2 +double_-1/2 +double_0)))

;in a world 10 wide that wraps, a piece at 9 is at -1 from an eye at 0
(defq tp_wrapped (first (tp-place tp_shard
		(particle-piece (doubles +double_9 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)
			(doubles +double_0 +double_0 +double_1) +double_0 +double_1 +double_0)
		(list (list 'seconds +double_0) (list 'wrap (doubles +double_10 +double_10 +double_10))))))
(assert-true "where it is nearest the eye round a world that wraps" (tp-near? (slice tp_wrapped 0 3) (list +double_-1 +double_1 +double_0)))

;a streak flying away from the eye down z, its tail as long as long by how
;much is left of it
(defq tp_tails (filter (# (< (abs (- (third %0) +double_-2)) +tp_near))
	(tp-place tp_streak
		(particle-piece (doubles +double_0 +double_0 +double_-2) (doubles +double_0 +double_0 +double_-1)
			(doubles +double_0 +double_0 +double_1) +double_0 +double_1/2 +double_0)
		(list (list 'seconds +double_1) (list 'long +double_2) (list 'eye (doubles +double_0 +double_0 +double_0))))))
(assert-true "a streak's tail a long behind, by its fade" (nempty? tp_tails))

;a shard's edge, (shard-edge) of lib/gpu/shaders/spark.shader, by the
;native code: its corners a unit from its middle, rounded by 0 to 0.5
(defq tp_sparks (shader-load "lib/gpu/shaders/spark.shader")
	tp_edge (shader-vp-func tp_sparks 'shard-edge) tp_cover (shader-vp-func tp_sparks 'shard-cover))
(defun tp-edge (x y rounded)
	(tp_edge (doubles (n2d x) (n2d y)) (n2d rounded)))
(assert-true "its middle well inside" (< (tp-edge 0.0 0.0 0.0) (const (n2d -0.49))))
(assert-true "a corner on the edge, not rounded" (< (abs (tp-edge 0.0 1.0 0.0)) +tp_near))
(assert-true "a side half a unit from the middle" (< (abs (tp-edge 0.0 -0.5 0.15)) +tp_near))
(assert-true "a corner cut off when rounded" (> (tp-edge 0.0 0.9 0.15) +double_0))
(assert-true "a disc when as rounded as may be" (and (< (abs (tp-edge 0.5 0.0 0.5)) +tp_near)
	(< (abs (tp-edge 0.0 0.5 0.5)) +tp_near) (< (abs (tp-edge -0.3536 -0.3536 0.5)) +tp_near)))
(assert-true "all there inside, none outside, a hard edge"
	(and (= (tp_cover (doubles +double_0 +double_0) (const (n2d 0.15)) +double_0) +double_1)
		(= (tp_cover (doubles +double_0 (const (n2d 0.9))) (const (n2d 0.15)) +double_0) +double_0)))
(assert-true "a soft edge part there"
	(< +double_0 (tp_cover (doubles +double_0 (const (n2d -0.46))) +double_0 +double_1/10) +double_1))

;a trail, the puffs left along the way gone in a step: one each time it
;has gone so far since the last, the newest where it is, each born as it
;was there, its axis the way it went, and how far it has gone since the last
(defq tp_from (doubles +double_0 +double_0 +double_0) tp_to (doubles +double_4 +double_0 +double_0)
	tp_trail (list) tp_gone (particle-trail tp_trail tp_from tp_to +double_0 +double_10 +double_1/10 +double_1 20 +double_1/2))
(assert-eq "one each time it has gone so far" 4 (length tp_trail))
(assert-true "nothing over, the last where it is" (= tp_gone +double_0))
(assert-true "the newest where it is, now" (and (eql (slice (last tp_trail) 0 3) tp_to) (= (elem-get (last tp_trail) 11) +double_10)))
(assert-true "each before born earlier, further back"
	(and (< (elem-get (first tp_trail) 11) (elem-get (last tp_trail) 11)) (< (first (first tp_trail)) (first (last tp_trail)))))
(assert-true "its axis the way it went" (eql (slice (first tp_trail) 6 9) (doubles +double_1 +double_0 +double_0)))
;in two steps, the one way, the same places as in one: so far apart at
;any frame rate
(defq tp_two (list) tp_mid (doubles (const (n2d 1.5)) +double_0 +double_0)
	tp_gone (particle-trail tp_two tp_from tp_mid +double_0 +double_9 +double_1/20 +double_1 20 +double_1/2))
(assert-true "half a step over" (= tp_gone +double_1/2))
(particle-trail tp_two tp_mid tp_to tp_gone +double_10 +double_1/20 +double_1 20 +double_1/2)
(assert-true "in two steps the same places" (eql (str (map (const first) tp_two)) (str (map (const first) tp_trail))))
(defq tp_most (list))
(particle-trail tp_most tp_from tp_to +double_0 +double_10 +double_1/10 +double_1 2 +double_1/2)
(assert-eq "no more than most" 2 (length tp_most))
(defq tp_short (list) tp_gone (particle-trail tp_short tp_from (doubles +double_1/10 +double_0 +double_0) +double_0 +double_10 +double_1/10 +double_1 20 +double_1/2))
(assert-true "none, gone less than apart, how far kept" (and (empty? tp_short) (= tp_gone +double_1/10)))
(defq tp_held (list))
(assert-true "none if no time has gone, a game held, how far as it was"
	(and (= (particle-trail tp_held tp_from tp_to +double_1/4 +double_10 +double_0 +double_1 20 +double_1/2) +double_1/4) (empty? tp_held)))
(defq tp_slow (list))
(particle-trail tp_slow tp_from tp_to +double_0 +double_10 +double_1/10 +double_1 20 +double_1/2 :nil :nil (const (n2d 50)))
(assert-true "none if it went no further than least a second" (empty? tp_slow))
(defq tp_spread (list))
(particle-trail tp_spread tp_from tp_to +double_0 +double_10 +double_1/10 +double_1 20 +double_1/2 +double_1 +double_1)
(assert-true "sizes about the size if spread" (every (# (<= +double_1/4 (elem-get %0 10) (const (n2d 0.75)))) tp_spread))
