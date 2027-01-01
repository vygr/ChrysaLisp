;stands on the files of lib/nest .shader
(report-header "Shapes that are turned, as on a lathe, and what a ray meets of them")
(import "lib/math/random.inc")
(import "lib/nest/turned.inc")
(import "lib/nest/scenery.inc")
(import "././gpu/shaders/shade_kit.inc")

;a ray to each run: where it goes in and where from there it comes out, by the formula of
;each band; and the same by going along it so little at a time, asking is the place in it
(defq tt_program (shader-from-text (cat (shader-text "lib/nest/nest.shader") {
(defbuffer rays :float :read)
(defbuffer answers :float :write)
(defconst creep 0.005)
(defun in-it :bool (:vec3 p :int at)
	(defq bands (int (elem-get nest_shapes (+ at +nest_shape_parts))))
	(for (n 0 +nest_bands_most)
		(if (>= n bands) (break))
		(defq from (+ at +nest_shape_size (* n +nest_band_size)) lo (shape-four from) up (- (:y p) (:x lo)))
		(if (and (and (>= up 0.0) (< (:y p) (:y lo))) (< (dot (:xz p) (:xz p)) (+ (:z lo) (* up (+ (:w lo) (* up (elem-get nest_shapes (+ from +nest_band_curve)))))))) (return :t)))
	:nil)
(defun main :void (:int i)
	(defq r (* i 6) p (vec3 (elem-get rays r) (elem-get rays (+ r 1)) (elem-get rays (+ r 2))) w (vec3 (elem-get rays (+ r 3)) (elem-get rays (+ r 4)) (elem-get rays (+ r 5)))
		in (turned-met p w 0 0.0 200.0 :t) out -1.0 begins -1.0 ends -1.0 faces 0.0 leaves 0.0 near 0.0)
	(when (>= in 0.0)
		(defq on (+ p (* w in)))
		(setq out (+ in (turned-met on w 0 turned_leave 200.0 :nil)) faces (dot w (turned-out on 0)) leaves (dot w (turned-out (+ p (* w out)) 0)) near (:x (turned-at on 0))))
	(for (n 0 16000)
		(defq along (* creep (float n)) here (in-it (+ p (* w along)) 0))
		(if (and here (< begins 0.0)) (setq begins along))
		(when (and (not here) (>= begins 0.0))
			(setq ends along)
			(break)))
	(elem-set answers (* i 7) in)
	(elem-set answers (+ (* i 7) 1) out)
	(elem-set answers (+ (* i 7) 2) begins)
	(elem-set answers (+ (* i 7) 3) ends)
	(elem-set answers (+ (* i 7) 4) faces)
	(elem-set answers (+ (* i 7) 5) leaves)
	(elem-set answers (+ (* i 7) 6) near))
})) tt_native (shader-vp-kernel tt_program) tt_state 11)

(defun tt-some (most)
	; (tt-some most) -> double
	;a number either way of 0, of a seed, the same every time
	(setq tt_state (rnd-hash-next tt_state))
	(* (n2d most) (- (* (rnd-hash-unit tt_state) +double_2) +double_1)))

(defun tt-rays (n high)
	; (tt-rays num num) -> floats
	;from all round one so high, each to somewhere in it
	(defq rays (floats) mid (doubles +double_0 (n2d (/ high 2)) +double_0))
	(times n
		(defq from (nums-add mid (nums-scale (vec-norm (doubles (tt-some 1) (tt-some 1) (tt-some 1))) (const (n2d 40))))
			to (nums-add mid (doubles (tt-some 5) (tt-some (/ high 2)) (tt-some 5))))
		(each (# (push rays (n2f %0))) (cat from (vec-norm (nums-sub to from)))))
	rays)

(defun tt-wrong (shape high n)
	; (tt-wrong shape num num) -> (many in out faced off)
	;of so many rays, do enough meet it, and how many of those are not where creeping along it finds
	;them, going in or coming out, are told a way out that is not back at it, or are not on it. One that
	;goes by an edge, in for less than is crept at a time, may be missed by that, and one right at
	;an edge may be told the way out of the other side of it
	(defq got (fill (floats) (* n 7) +float_0) in_off 0 out_off 0 faced 0 off 0 hits 0 near (const (n2f 0.02)))
	(shader-vp-run tt_program tt_native (shader-vp-frame tt_program tt_native '()) 0 n (list shape (const (floats +float_0)) (tt-rays n high) got))
	(each (lambda ((in out begins ends faces leaves on))
			(when (>= in +float_0)
				(++ hits)
				(when (> (- out in) near)
					(if (> (abs (- in begins)) near) (++ in_off))
					(if (> (abs (- out ends)) near) (++ out_off)))
				(if (or (> faces (const (n2f 0.001))) (< leaves (const (n2f -0.001)))) (++ faced))
				(if (> (abs on) near) (++ off)))
			(and (< in +float_0) (>= begins +float_0) (> (- ends begins) near) (++ in_off)))
		(partition got 7))
	(list (> hits (/ n 4)) in_off out_off (> faced 1) off))

(each (lambda ((name high shape))
		(assert-list-eq name '(:t 0 0 :nil 0) (tt-wrong shape high 400)))
	(list
		(list "a cone, and a rod on it" 12 (nest-turned 1 6 '((:to 6 3) (:to 6 3))))
		(list "a ball on a foot" 14 (nest-turned 1 5 '((:to 2 5) (:step 2) (:ball 6 12))))
		(list "beads, coves, a neck and a dome" 30 (nest-turned 1 7 '((:to 1 7) (:bead 2 1) (:cove 2 1.5) (:step 5) (:ease 14 2 -0.6 0) (:bead 1.5 2) (:step 3) (:ease 5 4 0.5 0) (:dome 3))))
		(list "a ring stood out, narrow over and under" 10 (nest-turned 1 1 '((:to 4 1) (:step 6) (:to 1 6) (:step 1) (:to 5 1))))))

;the flat top of one is the top of its box, where a ray from over it is taken to first: none goes by it there
(defq tt_caps (shader-from-text (cat (shader-text "lib/nest/nest.shader") {
(defbuffer rays :float :read)
(defbuffer answers :float :write)
(defun main :void (:int i)
	(defq at (* i 6) from (vec3 (elem-get rays at) (elem-get rays (+ at 1)) (elem-get rays (+ at 2))) to (vec3 (elem-get rays (+ at 3)) (elem-get rays (+ at 4)) (elem-get rays (+ at 5))))
	(elem-set answers i (abs (- (thing-met from (normalize (- to from)) (int (:w (nest-four (* +nest_in_still +nest_run_size)))) 0.0 1000.0) (length (- to from))))))
}))
	;where the middle of its top is
	tt_top (apply (const doubles) (map (const n2d) '(11 5 -7))) tt_flat (nest-turned 1 2 '((:to 1 2) (:step 3) (:to 0.7 3))) tt_kit (Scenery) tt_many 2000 tt_by (floats) tt_off (fill (floats) 2000 +float_0))
(. tt_kit :put (. tt_kit :shape tt_flat) (nums-sub tt_top (doubles +double_0 (const (n2d 1.7)) +double_0)))
(times tt_many
	;all over it but its very edge, from high enough over it that none comes to its side
	(each (# (push tt_by (n2f %0))) (cat (nums-add tt_top (doubles (tt-some 40) (+ (const (n2d 45)) (tt-some 20)) (tt-some 40)))
		(nums-add tt_top (doubles (tt-some 2) +double_0 (tt-some 2))))))
(shader-vp-run tt_caps (defq tt_native (shader-vp-kernel tt_caps)) (shader-vp-frame tt_caps tt_native '()) 0 tt_many (list (get :shapes tt_kit) (nest-sent (list (scenery-run (get :spans tt_kit) (get :things tt_kit)) (scenery-run '() '()) (scenery-run '() '()))) tt_by tt_off))
(assert-eq "rays that go by a flat top, from over it" 0 (reduce (# (if (> %1 (const (n2f 0.01))) (inc %0) %0)) tt_off 0))

(assert-list-eq "each stroke ends where it says, and one that is smooth has no edge in it" '(9.0 4.0 0 0) (progn
	(defq tt_bands (nest-turned-bands 1 6 '((:ease 5 3 -1 0) (:ease 4 4 0 0.5))))
	(defq tt_ends (lambda ((low high square slope curve &ignore)) (defq all (- high low)) (list (+ square (* all (+ slope (* all curve)))) (+ slope (* all curve +double_2)))))
	(defq tt_last (last tt_bands))
	(list (n2q (second tt_last)) (n2q (sqrt (first (tt_ends tt_last))))
		(reduce! (lambda (n was band) (if (> (abs (- (first (tt_ends was)) (third band))) (const (n2d 0.001))) (inc n) n)) (list tt_bands (rest tt_bands)) 0)
		(reduce! (lambda (n was band) (if (> (abs (- (second (tt_ends was)) (elem-get band +nest_band_slope))) (const (n2d 0.001))) (inc n) n)) (list tt_bands (rest tt_bands)) 0))))
(assert-error "no stroke of another name" (nest-turned 1 1 '((:twirl 2))) "No such stroke")
