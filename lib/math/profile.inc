;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The heights of a closed curve: a profile, a doubles, a height at each of
; its n samples, step apart, round the loop.
;
; Waves along it, each a whole number of times round so it closes, the
; longer the higher, as the square of how much longer, as high as asked,
; no steeper than a grade and no crest or dip sharper than a radius; then
; at each place it crosses itself a bump up of the part over and one down
; of the part under, so the one clears the other by just what is asked of
; that crossing, whatever the waves had there, all of them found at once,
; (profile-make). Its steepest grade, (profile-steepest), and its
; sharpest crest or dip, (profile-sharpest), and the mean of each sample
; and those either way of it, (profile-box).
;
; Of a closed curve of lib/math/curve.inc; Drive's circuits are made of
; the two, apps/demos/drive/circuit.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/curve.inc")

;module
(env-push)

;the least height a profile is scaled by, and the least pivot of the
;elimination its bumps are found by
(defq +profile_height_least (n2d 0.001) +profile_pivot_least (/ +double_1 (n2d 1000000)))

(defun profile-box (hs w)
	; (profile-box hs w) -> doubles
	;each the mean of those w either way of it, round the loop, by a sum
	;that runs along it
	(defq n (length hs) out (doubles) sum +double_0 span (n2d (inc (* 2 w))))
	(each! (lambda () (setq sum (+ sum (elem-get hs (% (+ (!) n) n))))) '() (neg w) (inc w))
	(times n
		(push out (/ sum span))
		(setq sum (+ sum (- (elem-get hs (% (+ (!) w 1) n)) (elem-get hs (% (+ (!) n (neg w)) n))))))
	out)

(defun profile-steepest (hs step)
	; (profile-steepest hs step) -> grade
	;the steepest grade of a profile
	(defq n (length hs) widest +double_0)
	(times n
		(setq widest (max widest (abs (/ (- (elem-get hs (% (inc (!)) n)) (elem-get hs (% (+ (!) n -1) n))) (* +double_2 step))))))
	widest)

(defun profile-sharpest (hs step)
	; (profile-sharpest hs step) -> 1 over radius
	;the sharpest crest or dip of a profile
	(defq n (length hs) widest +double_0)
	(times n
		(setq widest (max widest (abs (/ (- (+ (elem-get hs (% (inc (!)) n)) (elem-get hs (% (+ (!) n -1) n)))
			(* +double_2 (elem-get hs (!)))) (* step step))))))
	widest)

(defun profile-solve (rows wants)
	; (profile-solve rows wants) -> doubles
	;x with rows times x wants, a few of them, by elimination, the largest
	;of a column the pivot; 0 for one that moves nothing
	(defq n (length wants) c 0
		m (map (lambda (row want) (cat (apply (const doubles) row) (doubles want))) rows wants))
	(while (< c n)
		(defq p c r (inc c))
		(while (< r n)
			(if (> (abs (elem-get (elem-get m r) c)) (abs (elem-get (elem-get m p) c))) (setq p r))
			(setq r (inc r)))
		(defq held (elem-get m c))
		(elem-set m c (elem-get m p))
		(elem-set m p held)
		(defq pr (elem-get m c) pv (elem-get pr c) r (inc c))
		(unless (< (abs pv) +profile_pivot_least)
			(while (< r n)
				(defq row (elem-get m r) f (/ (elem-get row c) pv) k c)
				(while (<= k n)
					(elem-set row k (- (elem-get row k) (* f (elem-get pr k))))
					(setq k (inc k)))
				(setq r (inc r))))
		(setq c (inc c)))
	(defq x (fill (doubles) n +double_0) r (dec n))
	(while (>= r 0)
		(defq row (elem-get m r) pv (elem-get row r) v (elem-get row n) k (inc r))
		(while (< k n)
			(setq v (- v (* (elem-get row k) (elem-get x k))) k (inc k)))
		(elem-set x r (if (< (abs pv) +profile_pivot_least) +double_0 (/ v pv)))
		(setq r (dec r)))
	x)

(defun profile-bumped (hs step slope grade share crosses clears)
	; (profile-bumped hs step slope grade share crosses clears) -> doubles
	;the heights hs, a doubles, with the bumps of its crossings, each (i j)
	;of crosses clearing the other by its clear of clears: the higher of
	;the two over, a bump up of it and one down of the part under, or the
	;other way where the waves have them too far apart, all as wide as the
	;share of grade they may take lets the most any must move, each slope
	;steep of its height over its width. A bump reaches
	;along to the crossings near, so how high each is found together, of
	;their heights at the crossings alone: what each moves each gap, and
	;what each gap is off, solved the once, (profile-solve), then all of
	;them laid along it
	(defq n (length hs) hs (apply (const doubles) hs)
		pairs (map (lambda ((i j)) (if (>= (elem-get hs i) (elem-get hs j)) (list i j) (list j i))) crosses)
		widest (reduce (const max) clears +double_0))
	(each (lambda ((over under) clear)
			(setq widest (max widest clear (abs (- (elem-get hs over) (elem-get hs under) clear)))))
		pairs clears)
	(defq w (/ (* slope widest +double_1/2) (* grade share))
		bump (lambda (k at) (defq d (/ (* step (n2d (curve-apart k at n))) w)) (exp (neg (* d d))))
		amps (fill (doubles) (length pairs) +double_0)
		;how much the gap at crossing c grows of a bump pair of crossing d
		reach (map (lambda ((over under))
				(map (lambda ((o u)) (- (+ (bump over o) (bump under u)) (bump over u) (bump under o))) pairs))
			pairs))
	(setq amps (profile-solve reach (map (lambda ((over under) clear)
			(- clear (- (elem-get hs over) (elem-get hs under)))) pairs clears)))
	(times n
		(defq k (!) h (elem-get hs k))
		(each (lambda ((over under) a) (setq h (+ h (* a (- (bump k over) (bump k under)))))) pairs amps)
		(elem-set hs k h))
	hs)

(defun profile-make (n step high grade crosses clears picks shape)
	; (profile-make n step high grade crosses clears picks shape) -> doubles
	;the heights of a closed curve of n samples step apart: waves along it,
	;each a whole number of times round so it closes, the longer the
	;higher, as the square of how much longer, so the long climbs are what
	;is high and the short ones do not use up its grade, rising and falling
	;high, less if that is too steep for what of grade the crossings' bumps
	;leave, or a crest or dip sharper than its radius; then the bumps that
	;make the part over clear the part under at each crossing by just its
	;clear, (profile-bumped), whatever the waves had there. Two picks from 0
	;to 1 a wave, its height and its phase. shape is (waves shortest radius
	;crest less tries room share slope): how many waves at most and the
	;shortest; the gentlest a crest or dip of the waves may be, its least
	;radius, and the sharpest with the bumps; how much less high the waves
	;are made a time the bumps make it steeper than grade, by room at most,
	;or sharper than crest, and how many times at most; the share of the
	;grade the bumps may take, and how steep a bump is of its height over
	;its width
	(bind '(waves_most shortest radius crest less tries room share slope) shape)
	(defq len (* step (n2d n)) waves (max 1 (min waves_most (n2i (/ len shortest))))
		hs (fill (doubles) n +double_0)
		base_grade (* grade (- +double_1 (if (nempty? crosses) share +double_0))))
	(times waves
		(defq k (inc (!)) a (/ (elem-get picks (* 2 (!))) (n2d (* k k)))
			phase (* +double_2pi (elem-get picks (inc (* 2 (!))))) turn (/ (* +double_2pi (n2d k)) (n2d n)))
		(times n (elem-set hs (!) (+ (elem-get hs (!)) (* a (sin (+ phase (* turn (n2d (!))))))))))
	(task-slice)
	;as high as asked, then no steeper and no sharper than it may be
	(defq lo (reduce (const min) hs (elem-get hs 0)) hi (reduce (const max) hs (elem-get hs 0))
		f (/ high (max +profile_height_least (- hi lo))) gentlest (/ +double_1 radius) sharpest (/ +double_1 crest))
	(if (> (defq steep (* f (profile-steepest hs step))) base_grade) (setq f (* f (/ base_grade steep))))
	(if (> (defq sharp (* f (profile-sharpest hs step))) gentlest)
		(setq f (* f (/ gentlest sharp))))
	(times n (elem-set hs (!) (- (elem-get hs (!)) lo)))
	;with the bumps of its crossings, as high as that, and less a time if
	;the bumps make it steeper than its grade or a crest or dip sharper than
	;crest: crossings close together each held just so far apart can need
	;bumps that meet steep and sharp
	(defq out :nil)
	(while (> tries 0)
		(setq out (profile-bumped (map (# (* f %0)) hs) step slope grade share crosses clears) tries (dec tries))
		(if (and (<= (profile-steepest out step) (* grade room))
				(<= (profile-sharpest out step) sharpest))
			(setq tries 0)
			(setq f (* f less))))
	out)

;module
(export-symbols '(profile-box profile-steepest profile-sharpest profile-solve profile-bumped profile-make))
(env-pop)
