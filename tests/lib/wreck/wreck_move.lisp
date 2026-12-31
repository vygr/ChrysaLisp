(report-header "What moves of a wreck, done in VP: (wreck-move) and (wreck-carry)")

;each native beside the Lisp it took over, of random things that never
;were in a world, every number the same
(import "lib/wreck/wreck.inc")

(defq +mt_n 120 +mt_dt (/ +double_1 (n2d 60)) +mt_steps 80 +mt_high +double_1/2 +mt_wide (n2d 0.2)
	+mt_lost (n2d -20) +mt_far (n2d 30) +mt_section +double_2 +mt_air (* (second +gravity) +roll_air +mt_dt) +mt_keep (n2d 0.9) +mt_keep_turn (n2d 0.95))

(defun mt-any (most)
	; (mt-any most) -> double
	;any from less most to most
	(* most (/ (n2d (- (random 20001) 10000)) (const (n2d 10000)))))

(defun mt-vec (most) (doubles (mt-any most) (mt-any most) (mt-any most)))

(defun mt-height (x z)
	; (mt-height x z) -> y
	;a ground in waves, nowhere steeper than +mt_high times +mt_wide each way
	(* +mt_high (+ (sin (* x +mt_wide)) (cos (* z +mt_wide)))))

(defun mt-thing (rung)
	; (mt-thing rung) -> (place velocity spin rec)
	;one of a rung, near the ground, slow or not, its turn any
	(defq x (mt-any (const (n2d 50))) z (mt-any (const (n2d 50))) slow (elem-get (list +double_1/10 +double_1/2 +double_3 (const (n2d 12))) (random 4)))
	(list (doubles x (+ (mt-height x z) (abs (mt-any (if (= (random 3) 0) (const (n2d 15)) +double_1)))) z)
		(mt-vec slow) (cat (mt-vec +double_2) (quat-axis-angle (vec-norm (nums-add (mt-vec +double_1) (const (doubles +double_0 +double_2 +double_0)))) (mt-any +double_3)))
		(list rung '() :nil -1 +double_0 (nums-add (nums-abs (mt-vec +double_2)) (const (doubles +double_1/10 +double_1/10 +double_1/10))) +double_0
			:moving :nil :nil :nil (mt-any +double_1) :nil (mt-vec +double_3))))

(defun mt-lean (p q dims)
	; (mt-lean p q dims) -> :nil | (angle way ground)
	;as (wreck-move) has it, in Lisp
	(defq axes (quat-axes q) half (nums-scale dims +double_1/2) ups (map (const second) axes)
		reach (+ (* (abs (first ups)) (first half)) (* (abs (second ups)) (second half)) (* (abs (third ups)) (third half)))
		ground (< (- (second p) reach (mt-height (first p) (third p))) +flat_near)
		i (reduce (# (if (> (abs (elem-get ups %1)) (abs (elem-get ups %0))) %1 %0)) '(1 2) 0)
		thin (reduce (# (if (< (elem-get half %1) (elem-get half %0)) %1 %0)) '(1 2) 0))
	(if (> (elem-get half i) (* (elem-get half thin) +topple_thick)) (setq i thin))
	(defq c (elem-get ups i) a (if (< c +double_0) (nums-scale (elem-get axes i) +double_-1) (elem-get axes i)))
	(if (< (abs c) (if ground (const (cos +topple_from)) (const (cos +prop_from))))
		(list (acos (abs c)) (vec-norm (vec-cross-3d a (const (doubles +double_0 +double_1 +double_0)))) ground)))

(defun mt-far? (p rung)
	; (mt-far? p rung) -> :t | :nil
	(> (/ (vec-length (doubles (first p) (third p))) (if (= rung +rung_leaf) +double_1 +mt_section)) +mt_far))

(defun mt-kept? (thing) (= (% thing 3) 0))

(defun mt-step-lisp (set things turn now)
	; (mt-step-lisp set things turn now) -> (going rested broke looked lost crashes crash_at)
	;a step of them by the Lisp it took over: its records' tracks a list
	;here, (prev rest)
	(bind '(places vels spins recs) set)
	(defq going (list) rested (list) broke (list) looked (list) gone (list) crashes 0 crash_at (doubles +double_0 +double_0 +double_0))
	(each (lambda (thing)
			(defq rec (elem-get recs thing) rung (first rec) p (elem-get places thing) v (elem-get vels thing) spin (elem-get spins thing)
				track (elem-get rec +rec_track) before (slice track 0 3) jolt (vec-dist v before) speed (vec-length v)
				touch (> (- (second v) (second before)) +mt_air) rest (elem-get track +track_rest) went :nil
				tick (lambda (k) (setq rest (+ rest k)) (push (if (> rest +rest_for) rested going) thing)))
			(when (and (within rung +rung_small) touch)
				(elem-set v 0 (* (first v) +mt_keep)) (elem-set v 2 (* (third v) +mt_keep))
				(each (# (elem-set spin %0 (* (elem-get spin %0) +mt_keep_turn))) (list +whirl_x +whirl_y +whirl_z)))
			(when (> jolt +crash_jolt) (++ crashes) (setq crash_at (nums-add crash_at p)))
			(cond
				((and (= (% (+ thing turn) +far_every) 0) (within rung +rung_built) (mt-far? p rung) (progn (push looked thing) (setq went (not (mt-kept? thing))))))
				((> jolt (if (= rung +rung_leaf) +break_piece +break_section)) (push broke thing))
				((and (>= rung +rung_mass) (or (> jolt +crash_jolt) (and (< speed +settle_speed) (> (- now (elem-get rec +rec_moved)) +rest_for)))) (push broke thing))
				((and (= rung +rung_size) (< (abs (second (quat-vec3-rot (slice spin +whirl_turn_first +whirl_size) (const (doubles +double_0 +double_1 +double_0))))) +double_1/2)) (push broke thing))
				((< (second p) +mt_lost) (push gone thing) (setq went :t))
				((and (< speed +settle_speed) (or (within rung +rung_small) (= rung +rung_size)) (defq lean (mt-lean p (slice spin +whirl_turn_first +whirl_size) (elem-get rec +rec_dims))))
					(bind '(angle way ground) lean)
					(defq w (if ground (min +topple_most (* angle +topple_rate)) (min +prop_most (* angle +prop_rate))))
					(elem-set spin +whirl_x (* (first way) w)) (elem-set spin +whirl_y (* (second way) w)) (elem-set spin +whirl_z (* (third way) w))
					(tick (* +mt_dt (cond (ground +rest_lean) ((< speed +rest_speed) +double_1) (+rest_rock)))))
				((< speed +rest_speed) (tick +mt_dt))
				((< speed +settle_speed) (tick (* +mt_dt +rest_rock)))
				(:t (setq rest +double_0) (push going thing)))
			;one gone has no track to keep
			(unless went
				(each (# (elem-set track %0 (elem-get v %0))) '(0 1 2))
				(elem-set track +track_rest rest)
				(if (> speed +settle_speed) (elem-set track +track_tipped +double_0))))
		things)
	(list going rested broke looked gone crashes crash_at))

(defq mt_asked 0)
(defun mt-step-vp (set things turn now)
	; (mt-step-vp set things turn now) -> (going rested broke looked lost crashes crash_at)
	(bind '(places vels spins recs) set)
	(defq going (list) rested (list) broke (list) looked (list) gone (list) state (nums 0 0 0) crash_at (doubles +double_0 +double_0 +double_0)
		nums (doubles +mt_dt +mt_air +mt_keep +mt_keep_turn +mt_lost now +double_0 +double_0 +mt_far (const (* +double_2 +mt_high +mt_wide))
			+crash_jolt +break_piece +break_section +settle_speed +rest_for +rest_speed +rest_lean +rest_rock
			+flat_near +topple_thick (cos +topple_from) (cos +prop_from) +topple_rate +topple_most +prop_rate +prop_most
			+mt_section +double_1/2 +double_1 +double_0 +double_0 +double_0))
	(while (/= (defq want (wreck-move places vels spins recs things going rested broke turn crash_at state nums)) +want_none)
		(defq thing (elem-get things (first state)) p (elem-get places thing) track (elem-get (elem-get recs thing) +rec_track))
		(case want
			(+want_high (++ mt_asked)
				(elem-set track +track_high (mt-height (first p) (third p)))
				(elem-set track +track_hx (first p)) (elem-set track +track_hz (third p)))
			(+want_look (push looked thing)
				(cond
					((mt-kept? thing) (elem-set state +move_stage 1))
					((elem-set state +move_at (inc (first state))))))
			(:t (push gone thing) (elem-set state +move_at (inc (first state))))))
	(list going rested broke looked gone (elem-get state +move_crashes) crash_at))

;of every rung, the leaves the most, and an app's own
(defq mt_rungs (list +rung_wall +rung_floor +rung_leaf +rung_leaf +rung_leaf +rung_mass +rung_storey +rung_patch +rung_size))
(defq mt_things (map! (# (mt-thing (elem-get mt_rungs (random (length mt_rungs))))) '() 0 +mt_n)
	mt_sets (map (lambda (_)
		(defq all (map (lambda ((p v s rec)) (defq rec (cat rec)) (elem-set rec +rec_track (doubles +double_0 +double_0 +double_0 +double_0 +double_1 +double_0 (const (n2d 1000000000)) +double_0))
			(each (# (elem-set (elem-get rec +rec_track) %0 (elem-get v %0))) '(0 1 2)) (list (cat p) (cat v) (cat s) rec)) mt_things))
		(map (lambda (i) (map (# (elem-get %0 i)) all)) '(0 1 2 3))) '(0 1))
	mt_told (list 0 0 0 0 0) mt_wrong 0 mt_crashes 0 mt_all (map! (const !) '() 0 +mt_n)
	;what of a set is compared: not where its ground was asked, the VP's own
	mt_seen (lambda ((places vels spins recs)) (str places vels spins (map (# (slice (elem-get %0 +rec_track) 0 +track_high)) recs))))
(times +mt_steps
	(defq step (!) now (* (n2d step) +mt_dt) lisp_got (mt-step-lisp (first mt_sets) mt_all step now) vp_got (mt-step-vp (second mt_sets) mt_all step now))
	(unless (and (eql (str lisp_got) (str vp_got)) (eql (mt_seen (first mt_sets)) (mt_seen (second mt_sets)))) (++ mt_wrong))
	(setq mt_crashes (+ mt_crashes (elem-get vp_got 5)))
	(setq mt_told (map! (# (+ %0 (length %1))) (list mt_told vp_got) 0 5))
	;each moved on, some kicked, five once dropped out of the world, and
	;thirty held still from then, so some come to rest whatever was picked
	(times +mt_n
		(defq i (!) kick (if (= (random 12) 0) (mt-vec +double_10) (mt-vec +double_1/20)) shut (and (= step 20) (< i 5)) held (and (> step 20) (<= 5 i 34)))
		(each (lambda ((places vels spins &))
				(defq p (elem-get places i) v (elem-get vels i))
				(each (# (elem-set v %0 (* (+ (elem-get v %0) (elem-get kick %0)) +mt_keep)) (elem-set p %0 (+ (elem-get p %0) (* (elem-get v %0) +mt_dt)))) '(0 1 2))
				(if held (each (# (elem-set v %0 +double_0) (elem-set (elem-get spins i) %0 +double_0)) '(0 1 2)))
				(if shut (elem-set p 1 (const (n2d -30)))))
			mt_sets)))
(assert-list-eq "each step as the Lisp has it, every list and every number, some of each told of: going, rested, broke, looked at, lost, crashed, the ground's height asked for few, as each goes a way" '(0 :t :t) (list
	mt_wrong
	(and (every (# (> %0 0)) mt_told) (> mt_crashes 0) :t)
	(< 0 mt_asked (/ (* +mt_n +mt_steps) 4))))
(assert-error "a thing there is no record of"
	(progn (bind '(places vels spins recs) (first mt_sets))
		(wreck-move places vels spins recs (list 9999) (list) (list) (list) 0 (doubles +double_0 +double_0 +double_0) (nums 0 0 0) (doubles)))
	{(wreck-move places vels spins recs things going rested broke turn crash_at state nums) wrong_types})

;what moves carried, each of its leaves placed as (quat-place) does, on the
;end of its key's cell, the cells in the order they were first put in
(defun mt-insts (n)
	; (mt-insts n) -> floats
	(nums-convert (apply (const cat) (map! (# (cat (mt-vec +double_4) (doubles +double_0) (slice (quat-axis-angle (vec-norm (nums-add (mt-vec +double_1)
		(const (doubles +double_0 +double_2 +double_0)))) (mt-any +double_3)) 1 4) (apply (const doubles) (map! (# (mt-any +double_1)) '() 0 13)))) '() 0 n)) (floats)))
(bind '(mt_places mt_vels mt_spins mt_recs) (first mt_sets))
(defq mt_cells (map (# (list %0 (floats))) '(:a :b :c)) mt_order (list) mt_few (map! (# (* (!) 3)) '() 0 40))
(each (lambda (thing)
		(elem-set (elem-get mt_recs thing) +rec_groups (map! (lambda (k) (list k (mt-insts (inc (random 5))) (elem-get mt_cells k)))
			'((2 0 1 2 1)) (defq i (random 3)) (+ i 1 (random 2)))))
	mt_few)
(defq mt_hand (Fmap 11) mt_keys (list) mt_jolts (apply (const cat) (map (lambda (_) (mt-vec +double_1/10)) mt_few)))
(each (lambda (jolts)
		(each (lambda (thing)
				(defq j (!) p (elem-get mt_places thing) q (slice (elem-get mt_spins thing) +whirl_turn_first +whirl_size) rec (elem-get mt_recs thing)
					p (if jolts (nums-add p (slice jolts (* j 3) (+ (* j 3) 3))) p))
				(each (lambda ((k src &))
						(unless (defq got (. mt_hand :find k)) (push mt_keys k) (setq got (floats)))
						(. mt_hand :insert k (cat got (quat-place (cat src) +inst_size (nums-sub p (quat-vec3-rot q (elem-get rec +rec_origin))) q))))
					(elem-get rec +rec_groups)))
			mt_few))
	(list :nil mt_jolts))
(assert-eq "all of them carried" 40 (wreck-carry mt_places mt_spins mt_recs mt_few 0 mt_order :nil))
(assert-eq "and each jolted" 40 (wreck-carry mt_places mt_spins mt_recs mt_few 0 mt_order mt_jolts))
(assert-list-eq "cells in the order first put in, each leaf where it is by hand" '(:t :t) (list
	(eql (str (map (# (find %0 mt_cells)) mt_order)) (str mt_keys))
	(if (every (# (eql (second (elem-get mt_cells %0)) (. mt_hand :find %0))) mt_keys) :t)))
(elem-set (elem-get mt_recs (elem-get mt_few 7)) +rec_groups :nil)
(assert-eq "stopped at one whose leaves are not asked for" 7 (wreck-carry mt_places mt_spins mt_recs mt_few 0 mt_order :nil))
(assert-error "too few jolts" (wreck-carry mt_places mt_spins mt_recs mt_few 0 mt_order (doubles +double_0))
	{(wreck-carry places spins recs things from order jolts) wrong_types})

;what stands of a shape put together, beside the Lisp it took over
(defun mt-drawn (runs shown buf)
	; (mt-drawn runs shown buf) -> floats
	(defq out (list (floats)) i 0)
	(while (< i (length runs))
		(when (= (elem-get shown (elem-get runs i)) 1)
			(defq at (elem-get runs (inc i)))
			(push out (slice buf (* at +inst_size) (* (+ at (elem-get runs (+ i 2))) +inst_size))))
		(setq i (+ i 3)))
	(apply (const cat) out))
(defq mt_buf (mt-insts 60) mt_same 0 mt_some 0)
(times 40
	(defq runs (nums) shown (nums) share (inc (random 5)))
	(times 30 (push shown (if (= (random share) 0) 1 0)))
	(times (random 50) (defq at (random 60)) (push runs (random 30) at (random (- 61 at))))
	(defq got (wreck-drawn runs shown mt_buf))
	(if (eql got (mt-drawn runs shown mt_buf)) (++ mt_same))
	(if (nempty? got) (++ mt_some)))
(assert-list-eq "each the same instances in the same order, some of them of some" '(40 :t) (list
	mt_same
	(> mt_some 10)))
(assert-eq "of no runs none" 0 (length (wreck-drawn (nums) (nums) mt_buf)))
(assert-error "a run past the end of them" (wreck-drawn (nums 0 59 2) (nums 1) mt_buf) {(wreck-drawn runs shown buf) wrong_types})
(assert-error "one of a section there is not" (wreck-drawn (nums 1 0 1) (nums 1) mt_buf) {(wreck-drawn runs shown buf) wrong_types})
(assert-error "not whole runs" (wreck-drawn (nums 0 0) (nums 1) mt_buf) {(wreck-drawn runs shown buf) wrong_types})
