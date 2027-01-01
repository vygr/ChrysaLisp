(report-header "GPU: particles, pieces thrown out and moved by the vertex shader, all of a kind the one draw")

(import "lib/gpu/particles.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/math/matrix.inc")

;the class: pieces of each kind kept together, the oldest let go of first
;once older than life, a draw of each kind that has any
(defq tp_parts (Particles '(7 8) 2d)
	tp_piece (lambda (born) (particle-piece (doubles 1d 2d 3d) (doubles 0d 0d 1d)
		(doubles 0d 0d 1d) 1d 1d born)))
(assert-eq "a piece is so many numbers" +particle_floats (length (tp_piece 0d)))
(assert-list-eq "none at first, no draws with none" '(0 ()) (list
	(. tp_parts :count)
	(. tp_parts :draws 0d '() '() '() '())))
(. tp_parts :add 0 0d (list (tp_piece 0d) (tp_piece 0d)))
(. tp_parts :add 1 1d (list (tp_piece 1d)))
(. tp_parts :add 0 1d (list (tp_piece 1d)))
(. tp_parts :add 1 1d '())
(defq tp_draws (. tp_parts :draws 1d '((lens 1)) '((tint 2)) '() '("v" "p")))
(assert-list-eq "a draw names its kind's mesh, its pieces, a floats of them, seconds and life given the vertex shader before the app's, the pixel shader's, pictures and files as given" (list '(7 8) (* 3 +particle_floats) (list 'seconds 'life 'lens) :t) (list
	(map (# (first (first %0))) tp_draws)
	(length (second (first (first tp_draws))))
	(map (const first) (second (first tp_draws)))
	(if (every (lambda (d) (and (eql (str (third d)) "((tint 2))") (eql (str (elem-get d 4)) (str '("v" "p"))))) tp_draws) :t)))
(. tp_parts :draws 2d '() '() '() '())
(assert-eq "those older than life let go of, the oldest" 2 (. tp_parts :count))
(defq tp_left (second (first (first (. tp_parts :draws 2d '() '() '() '())))))
(assert-true "those left the younger" (= (n2d (elem-get tp_left 11)) 1d))
(. tp_parts :clear)
(assert-eq "none once cleared" 0 (. tp_parts :count))
(. tp_parts :add 0 0d (list (tp_piece 0d) (tp_piece 0d)))
(. tp_parts :add 1 0d (list (tp_piece 0d)))
(. tp_parts :add 0 0d (list (tp_piece 0d)))
(. tp_parts :trim 0d 2)
(assert-eq "no more than so many kept, the oldest let go of" 2 (. tp_parts :count))
(. tp_parts :clear)

;the meshes, each corner where it is, its normal and its form
(defq tp_shard (particle-shard-mesh) tp_streak (particle-streak-mesh) tp_speck (particle-speck-mesh))
(assert-list-eq "a shard, a triangle each face, a +particle_vert a corner, a speck, two triangles, a streak, a box, whole corners" (list (* 6 +particle_vert_size) (* 6 +particle_vert_size) :t) (list
	(length tp_shard)
	(length tp_speck)
	(and (> (length tp_streak) 0) (= (% (length tp_streak) +particle_vert_size) 0) :t)))
(assert-list-eq "each corner of a mesh has its form: the forms of those that have not" '()
	(filter (# (notevery (lambda (vert) (= (n2i (n2d (elem-get vert +particle_vert_form))) %0)) (partition (elem-get (list tp_shard tp_streak tp_speck) (!)) +particle_vert_size)))
		(list +particle_shard +particle_streak +particle_speck)))

;the vertex shader, on the CPU, as the nodes draw: where a piece is after
;so long, by a lens that leaves a place as it is
(defq tp_vert (shader-load +particle_vertex) tp_native (shader-vp-vertex tp_vert)
	tp_out_floats (elem-get tp_native +native_vertex_outs))
(assert-eq "an instance is a piece" +particle_floats (shader-instance-floats tp_vert))

(defun tp-place (mesh piece vals)
	; (tp-place mesh piece vals) -> list of (x y z fade)
	(defq out (shader-vp-place tp_native (shader-vp-frame tp_vert tp_native
			(cat (list (list 'lens (mat4x4-unity)) (list 'life 2d)) vals))
		(shader-instance-expand tp_vert mesh (nums-convert piece (floats)))))
	(map (lambda (v) (list (n2d (first v)) (n2d (second v)) (n2d (third v)) (n2d (elem-get v 13))))
		(partition out tp_out_floats)))

;how near two places are to be the same
(defq +tp_near 0.001d)

(defun tp-near? (a b)
	(every (# (< (abs (- %0 %1)) +tp_near)) a b))

;a shard, thrown at 2 a second along x from 1 2 3, spinning about z a
;quarter turn a second, twice its size: a second on, its top corner, 0 1
;0, turned to -1 0 0, so 2 back from where it has gone
(defq tp_shard_at (first (tp-place tp_shard
		(particle-piece (doubles 1d 2d 3d) (doubles 2d 0d 0d)
			(doubles 0d 0d 1d) +double_hpi 2d 0d)
		(list (list 'seconds 1d)))))
(assert-list-eq "a shard gone on and turned by its spin, faded by half at half its life" '(:t :t) (list
	(if (tp-near? (slice tp_shard_at 0 3) (list 1d 2d 3d)) :t)
	(if (tp-near? (list (elem-get tp_shard_at 3)) (list 0.5d)) :t)))

;a speck with gravity: a second on it has fallen half of g, its corner 1 1
;its size each way along the eye's right and up
(defq tp_speck_at (third (tp-place tp_speck
		(particle-piece (doubles 0d 0d 0d) (doubles 0d 0d 0d)
			(doubles 1d 0d 0d) 0d 0.5d 0d)
		(list (list 'seconds 1d) (list 'gravity (doubles 0d -2d 0d))
			(list 'right (doubles 1d 0d 0d)) (list 'up (doubles 0d 1d 0d))
			(list 'eye (doubles 0d 0d 10d))))))
(assert-true "a speck fallen by gravity, facing the eye" (tp-near? (slice tp_speck_at 0 3) (list 0.5d -0.5d 0d)))

;in a world 10 wide that wraps, a piece at 9 is at -1 from an eye at 0
(defq tp_wrapped (first (tp-place tp_shard
		(particle-piece (doubles 9d 0d 0d) (doubles 0d 0d 0d)
			(doubles 0d 0d 1d) 0d 1d 0d)
		(list (list 'seconds 0d) (list 'wrap (doubles 10d 10d 10d))))))
(assert-true "where it is nearest the eye round a world that wraps" (tp-near? (slice tp_wrapped 0 3) (list -1d 1d 0d)))

;a streak flying away from the eye down z, its tail as long as long by how
;much is left of it
(defq tp_tails (filter (# (< (abs (- (third %0) -2d)) +tp_near))
	(tp-place tp_streak
		(particle-piece (doubles 0d 0d -2d) (doubles 0d 0d -1d)
			(doubles 0d 0d 1d) 0d 0.5d 0d)
		(list (list 'seconds 1d) (list 'long 2d) (list 'eye (doubles 0d 0d 0d))))))
(assert-true "a streak's tail a long behind, by its fade" (nempty? tp_tails))

;a trail, the puffs left along the way gone in a step: one each time it
;has gone so far since the last, the newest where it is, each born as it
;was there, its axis the way it went, and how far it has gone since the last
(defq tp_from (doubles 0d 0d 0d) tp_to (doubles 4d 0d 0d)
	tp_trail (list) tp_gone (particle-trail tp_trail tp_from tp_to 0d 10d 0.1d 1d 20 0.5d))
(assert-list-eq "one each time it has gone so far, nothing over, the last where it is, the newest where it is, now, each before born earlier, further back, its axis the way it went" '(4 :t :t :t :t) (list
	(length tp_trail)
	(= tp_gone 0d)
	(and (eql (slice (last tp_trail) 0 3) tp_to) (= (elem-get (last tp_trail) 11) 10d) :t)
	(and (< (elem-get (first tp_trail) 11) (elem-get (last tp_trail) 11)) (< (first (first tp_trail)) (first (last tp_trail))) :t)
	(eql (slice (first tp_trail) 6 9) (doubles 1d 0d 0d))))
;in two steps, the one way, the same places as in one: so far apart at
;any frame rate
(defq tp_two (list) tp_mid (doubles 1.5d 0d 0d)
	tp_gone (particle-trail tp_two tp_from tp_mid 0d 9d 0.05d 1d 20 0.5d))
(assert-true "half a step over" (= tp_gone 0.5d))
(particle-trail tp_two tp_mid tp_to tp_gone 10d 0.05d 1d 20 0.5d)
(assert-true "in two steps the same places" (eql (str (map (const first) tp_two)) (str (map (const first) tp_trail))))
(defq tp_most (list))
(particle-trail tp_most tp_from tp_to 0d 10d 0.1d 1d 2 0.5d)
(assert-eq "no more than most" 2 (length tp_most))
(defq tp_short (list) tp_gone (particle-trail tp_short tp_from (doubles 0.1d 0d 0d) 0d 10d 0.1d 1d 20 0.5d))
(assert-true "none, gone less than apart, how far kept" (and (empty? tp_short) (= tp_gone 0.1d)))
(defq tp_held (list))
(assert-true "none if no time has gone, a game held, how far as it was"
	(and (= (particle-trail tp_held tp_from tp_to 0.25d 10d 0d 1d 20 0.5d) 0.25d) (empty? tp_held)))
(defq tp_slow (list))
(particle-trail tp_slow tp_from tp_to 0d 10d 0.1d 1d 20 0.5d :nil :nil 50d)
(assert-true "none if it went no further than least a second" (empty? tp_slow))
(defq tp_spread (list))
(particle-trail tp_spread tp_from tp_to 0d 10d 0.1d 1d 20 0.5d 1d 1d)
(assert-true "sizes about the size if spread" (every (# (<= 0.25d (elem-get %0 10) 0.75d)) tp_spread))
