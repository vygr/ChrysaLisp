(report-header "Held turns")

(import "lib/physics/collide.inc")
(import "lib/consts/numbers.inc")

;the one type of the bodies here
(bits +type 0
	(bit a))

;the same bodies in two worlds: one follows each thing's tumble held, the
;native pass as it refiles; the other turned by hand, (:turn), of
;(quat-mul) in Lisp. They must agree to the bit
(defun th-at (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun th-spin (axis angle)
	;a Mover's spin, its last four the quaternion
	(cat (doubles +double_0 +double_0 +double_0) (quat-axis-angle axis angle)))
(defq +th_tumble (n2d 0.7) th_fit (quat-axis-angle (th-at 1 0 0) (const (n2d 0.4)))
	th_bounds (list (list :box +double_3 +double_1 +double_1/2) (list :box +double_2 +double_2 +double_1/5)
		(list :sphere (const (n2d 1.5))) (list :box +double_1 +double_4 +double_1))
	th_fits (list th_fit :nil :nil th_fit)
	th_spins (list (th-spin (th-at 0 0 1) +double_1/2) (th-spin (th-at 0 1 0) (const (n2d 1.1)))
		(th-spin (th-at 1 1 0) (const (n2d 0.3))) (th-spin (th-at 1 0 1) +double_2))
	th_centres (list (th-at 10 10 10) (th-at 14 10 10) (th-at 10 15 10) (th-at 30 30 30))
	th_held (Collide +double_8 (th-at 100 100 100)) th_hand (Collide +double_8 (th-at 100 100 100)))
(each (lambda (c b f s)
		(defq id (. th_held :add c b +type_a))
		(. th_held :hold id s f)
		(. th_hand :add (cat c) b +type_a)
		(. th_hand :turn id (collide-after (slice s 3 7) f)))
	th_centres th_bounds th_fits th_spins)
(defun th-same? ()
	(and (every (lambda (id) (eql (str (. th_held :turned id)) (str (. th_hand :turned id)))) '(0 1 2 3))
		(every (lambda (id) (eql (str (. th_held :aabb id)) (str (. th_hand :aabb id)))) '(0 1 2 3))
		(eql (get :flat_turns th_held) (get :flat_turns th_hand))
		(eql (get :flat_sizes th_held) (get :flat_sizes th_hand))))
(assert-true "held, each turned as by hand, its box too, to the bit" (th-same?))
(assert-true "and its turn its tumble after its fit"
	(eql (str (. th_held :turned 0)) (str (quat-mul (slice (first th_spins) +whirl_turn_first +whirl_size) th_fit))))

;the things tumble: the held follow as the world refiles
(each (lambda (s id)
		(defq q (quat-axis-angle (th-at 0 1 1) (* +th_tumble (n2d (inc id)))))
		(each! (lambda (v) (elem-set s (+ +whirl_turn_first (!)) v)) (list q))
		(. th_hand :turn id (collide-after q (elem-get th_fits id))))
	th_spins '(0 1 2 3))
(assert-true "before it refiles, not yet" (not (th-same?)))
(. th_held :refile)
(assert-true "refiled, as by hand again" (th-same?))
(assert-true "the pairs as by hand" (eql (str (. th_held :pairs)) (str (. th_hand :pairs))))

;one gone is held no more
(. th_held :remove 1)
(assert-eq "one gone, three held" 3 (length (get :held th_held)))
(. th_held :refile)
(assert-true "and the others still followed" (eql (str (. th_held :turned 3)) (str (. th_hand :turned 3))))

;one still is held no more till it wakes: not turned as the world
;refiles, then turned as its thing is now
(. th_held :still 0 :t)
(assert-eq "one still, two held" 2 (length (get :held th_held)))
(defq th_was (str (. th_held :turned 0)) th_q (quat-axis-angle (th-at 1 0 0) +th_tumble))
(each! (lambda (v) (elem-set (first th_spins) (+ +whirl_turn_first (!)) v)) (list th_q))
(. th_held :refile)
(assert-true "still, not turned as it refiles" (eql th_was (str (. th_held :turned 0))))
(assert-true "the others followed" (eql (str (. th_held :turned 3)) (str (. th_hand :turned 3))))
(. th_held :still 0 :nil)
(assert-eq "woken, three held" 3 (length (get :held th_held)))
(assert-true "woken, turned as its thing is now" (eql (str (. th_held :turned 0)) (str (quat-mul th_q th_fit))))
(assert-true "each held where it is kept"
	(every (# (= (!) (elem-get (get :held_at th_held) %0))) (get :held th_held)))
;the native refuses what is not a world's: a body there is not, lists not
;as long as each other, a vector not a doubles or too short to read or
;write
(defun th-turns (ids &optional th_key th_val)
	(apply (const collide-turns) (cat (list ids) (map (# (if (eql %0 th_key) th_val (get %0 th_held)))
		'(:srcs :fits :bounds :turns :extents :flat_turns :flat_sizes :offsets :bases :centres)))))
(defq th_sig {(collide-turns held srcs fits bounds turns extents flat_turns flat_sizes offsets bases centres)})
(assert-true "its own lists, as (:refile) gives them" (not (th-turns (nums 0 2 3))))
(assert-error "a body there is not" (th-turns (nums 99999)) th_sig)
(assert-error "nor one under 0" (th-turns (nums -1)) th_sig)
(assert-error "held that is a list" (th-turns (list 0)) th_sig)
(assert-error "fits not as many as the sources" (th-turns (nums 0) :fits (list)) th_sig)
(assert-error "flat turns not four a body" (th-turns (nums 0) :flat_turns (doubles +double_0)) th_sig)
(assert-error "flat sizes not three a body" (th-turns (nums 0) :flat_sizes (doubles +double_0)) th_sig)
(assert-error "a source that is a nums"
	(th-turns (nums 0) :srcs (cat (list (nums 1 2 3 4)) (rest (get :srcs th_held)))) th_sig)
(assert-error "a turn too short to write to"
	(th-turns (nums 0) :turns (cat (list (doubles +double_0 +double_0 +double_0)) (rest (get :turns th_held)))) th_sig)
(assert-error "an extent too short to write to"
	(th-turns (nums 0) :extents (cat (list (doubles +double_0)) (rest (get :extents th_held)))) th_sig)
(assert-error "a bound that is no list"
	(th-turns (nums 0) :bounds (cat (list (doubles +double_0 +double_0)) (rest (get :bounds th_held)))) th_sig)
(assert-error "a bound not of doubles" (progn (elem-set (get :bounds th_held) 0 '(:box 1 2 3)) (. th_held :refile))
	{(collide-turns held srcs fits bounds turns extents flat_turns flat_sizes offsets bases centres)})

;a thing added by its mesh, the world baking it: a box off the mesh's
;origin, its middle at 1 0 0, half sizes 2 1 1/2
(defq th_verts (apply (const cat) (map (lambda ((x y z)) (th-at x y z))
		'((-1 -1 -0.5) (3 -1 -0.5) (-1 1 -0.5) (3 1 -0.5) (-1 -1 0.5) (3 -1 0.5) (-1 1 0.5) (3 1 0.5))))
	th_world (Collide +double_8 (th-at 100 100 100)) th_shape (. th_world :bake th_verts)
	th_place (th-at 50 50 50) th_spin (th-spin (th-at 0 0 1) (const (n2d 0.6)))
	th_id (. th_world :add_shape :rock th_place th_shape :scale +double_2 :spin th_spin :type +type_a))
(assert-true "of its mesh, baked a box" (eql (first (. th_world :bound th_id)) :box))
(assert-true "scaled" (eql (str (. th_world :bound th_id)) (str (list :box +double_4 +double_2 +double_1))))
(assert-true "tumbling, its centre its middle turned with it, to the bit"
	(eql (str (. th_world :centre th_id)) (str (nums-add th_place (quat-vec3-rot (slice th_spin +whirl_turn_first +whirl_size) (th-at 2 0 0))))))
(assert-true "and turned as it is" (eql (str (. th_world :turned th_id)) (str (slice th_spin +whirl_turn_first +whirl_size))))
(defq th_q (quat-axis-angle (th-at 1 1 1) (const (n2d 1.3))))
(each! (lambda (v) (elem-set th_spin (+ +whirl_turn_first (!)) v)) (list th_q))
(elem-set th_place 0 (const (n2d 60)))
(. th_world :refile)
(assert-true "it moves and tumbles, the world follows"
	(and (eql (str (. th_world :centre th_id)) (str (nums-add th_place (quat-vec3-rot th_q (th-at 2 0 0)))))
		(eql (str (. th_world :turned th_id)) (str th_q))))
(defq th_still (quat-axis-angle (th-at 0 1 0) (const (n2d 0.9)))
	th_lies (. th_world :add_shape :stone (th-at 20 20 20) th_shape :turn th_still :type +type_a))
(assert-true "lying still, its middle turned as it lies"
	(and (eql (str (. th_world :centre th_lies)) (str (nums-add (th-at 20 20 20) (quat-vec3-rot th_still (th-at 1 0 0)))))
		(eql (str (. th_world :turned th_lies)) (str th_still))))
(defq th_flat (. th_world :add_shape :stone (th-at 30 30 30) th_shape :type +type_a))
(assert-true "not turned, its middle where it is" (eql (str (. th_world :centre th_flat)) (str (th-at 31 30 30))))
(assert-true "the world's box of it about its middle" (eql (str (. th_world :aabb th_flat)) (str (list (th-at 29 29 29.5) (th-at 33 31 30.5)))))
