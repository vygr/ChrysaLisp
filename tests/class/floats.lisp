;assures class/float
(report-header "Floats (32 bit Floating Point)")

(import "lib/consts/numbers.inc")
(defq +tf_m2_5f (n2f -2.5) +tf_1_5f (n2f 1.5))

;a float holds the 32 bits of an IEEE single, the upper half of its value
;clear, so the same float is always the same value
(defq tf_a +tf_1_5f tf_b (n2f +double_1/4) tf_c +float_3 tf_m +tf_m2_5f)

(test-cases
	;from each kind of number, the nearest float
	(n2d +tf_1_5f) (const (n2d 1.5))
	;and back to each
	(n2i (const (n2f 4.75))) 4
	(n2q +tf_m2_5f) -2.5
	(n2f tf_a) tf_a)

(test-cases
	;arithmetic in 32 bits
	(- tf_a tf_b) (const (n2f 1.25))
	(* tf_a tf_c) (const (n2f 4.5))
	(/ tf_c +float_4) (const (n2f 0.75))
	(% (const (n2f 7.5)) +float_2) +tf_1_5f
	(+ tf_a tf_b tf_c) (const (n2f 4.75))
	(abs tf_m) (const (n2f 2.5))
	(neg tf_a) (const (n2f -1.5))
	(floor tf_m) +float_-3
	(ceil tf_m) +float_-2
	(frac tf_m) +float_1/2
	(recip +float_4) +float_1/4
	(sqrt (const (n2f 16))) +float_4
	(sign tf_m) +float_-1)

;compares, chained as the others are
(assert-true "float <=" (<= tf_b tf_b tf_a))
(assert-true "float >=" (>= tf_c tf_a tf_a))
(assert-true "float = negative" (= tf_m +tf_m2_5f))
;as IEEE has them, as a double's: -0.0 is = 0.0, not eql, and a NaN is
;only /= anything
(defq tf_z +float_0 tf_mz (neg tf_z) tf_nan (n2f (- (exp (const (n2d 1000))) (exp (const (n2d 1000))))))
(assert-true "float -0.0 = 0.0" (and (= tf_mz tf_z) (not (/= tf_mz tf_z)) (nql tf_mz tf_z)))
(assert-list-eq "float NaN = itself, /= itself, eql itself" '(:nil :t :t) (list (= tf_nan tf_nan) (/= tf_nan tf_nan) (eql tf_nan tf_nan)))
;no compare with it is true, so the first given is kept
(assert-list-eq "float min and max of a NaN" (list tf_nan tf_z tf_nan tf_z)
	(list (min tf_nan tf_z) (min tf_z tf_nan) (max tf_nan tf_z) (max tf_z tf_nan)))
(assert-true "float NaN no order with 0"
	(nor (< tf_nan tf_z) (<= tf_nan tf_z) (> tf_nan tf_z) (>= tf_nan tf_z)
	(< tf_z tf_nan) (<= tf_z tf_nan) (> tf_z tf_nan) (>= tf_z tf_nan)))
(assert-true "float /= no two equal" (and (/= tf_a tf_b tf_c) (not (/= tf_z tf_a tf_mz))))

;rounded to 32 bits: a third is not a double's third, but the float nearest it
(assert-true "a float third, its 24 bits" (< (abs (- (n2d (/ +float_1 +float_3)) (/ +double_1 +double_3)))
	(str-to-double "1e-7")))
;the maths in 32 bits, by the f_ functions of sys/math: sin and cos the
;nearest single, where they come to 1 too, exp and log within a bit of it
(assert-true "float sin" (< (abs (- (n2d (sin +float_1)) (sin +double_1))) (str-to-double "1e-7")))
(assert-eq "float cos of 0 is 1" +float_1 (cos +float_0))
(assert-eq "float sin of 3pi/2 is -1" +float_-1 (sin (n2f (str-to-double "4.71238898"))))
(assert-true "float cos 2" (< (abs (- (n2d (cos +float_2)) (str-to-double "-0.4161468365471424"))) (str-to-double "3e-8")))
(assert-true "float exp 3" (< (abs (- (n2d (exp +float_3)) (str-to-double "20.085536923187668"))) (str-to-double "4e-6")))
(assert-eq "float log of one" +float_0 (log +float_1))
(assert-true "float log 10" (< (abs (- (n2d (log +float_10)) (str-to-double "2.302585092994046"))) (str-to-double "5e-7")))
(assert-true "float log of a subnormal" (< (abs (- (n2d (log (n2f (str-to-double "1e-40")))) (str-to-double "-92.10340910966488"))) (str-to-double "2e-5")))
(assert-true "float log of 0, minus infinity" (< (log +float_0) (n2f (str-to-double "-3e38"))))
;tanh, by f_tanh in 32 bits, within two of its last bits of the nearest single
(defq tf_near (lambda (a b) (< (abs (- (n2d a) b)) (* (abs b) (str-to-double "2.5e-7")))))
(assert-eq "float tanh of 0" +float_0 (tanh +float_0))
(assert-true "float tanh 0.25" (tf_near (tanh +float_1/4) (str-to-double "0.24491866240370913")))
(assert-true "float tanh -2" (tf_near (tanh +float_-2) (str-to-double "-0.9640275800758169")))
(assert-eq "float tanh 20" +float_1 (tanh (const (n2f 20.0))))
;the inverse turns by f_atan and those of it, in 32 bits, near the
;nearest single
(assert-eq "float atan of 0" +float_0 (atan +float_0))
(assert-true "float atan 0.5" (tf_near (atan +float_1/2) (str-to-double "0.46364760900080615")))
(assert-true "float atan -3" (tf_near (atan +float_-3) (str-to-double "-1.2490457723982544")))
(assert-true "float atan2 1 -1" (tf_near (atan2 +float_1 +float_-1) (str-to-double "2.356194490192345")))
(assert-true "float atan2 -0.5 2" (tf_near (atan2 +float_-1/2 +float_2) (str-to-double "-0.24497866312686414")))
(assert-true "float asin 0.5" (tf_near (asin +float_1/2) (str-to-double "0.5235987755982988")))
(assert-true "float acos -0.75" (tf_near (acos (const (n2f -0.75))) (str-to-double "2.4188584057763776")))

(assert-error "float divide by zero" (/ tf_a +float_0) {(/ num num ...) wrong_types})
(assert-error "float mod by zero" (% tf_a +float_0) {(% num num ...) wrong_types})

;compares across the sign, where the order of the raw bits is not the
;order of the floats
(defq tf_m2 +float_-2 tf_m1 +float_-1 tf_p1 +float_1)
(assert-true "float < negatives" (< tf_m2 tf_m1))
(assert-true "float < across zero" (< tf_m1 tf_p1))
(assert-eq "float min negatives" tf_m2 (min tf_m1 tf_m2 tf_p1))
(assert-eq "float max negatives" tf_p1 (max tf_m1 tf_p1 tf_m2))

; --- floats, a vector of them, packed 4 bytes an element ---
(defun tf-floats (&rest ns) (apply (const floats) (map (const n2f) ns)))
(defun tf-ints (fs) (map (const n2i) fs))
(defq tf_v (tf-floats 1 2 3 4 5))

(assert-eq "floats elem" +float_3 (third tf_v))
(assert-true "floats elem is a float" (float? (first tf_v)))
(assert-list-eq "floats slice" '(2 3 4) (tf-ints (slice tf_v 1 4)))

; --- raw, as push is for the other arrays: a number's low 32 bits, an
;array's or a str's bytes 4 to an element
(defq tf_r (floats))
(push tf_r +float_2 "\x00\x00\x80\x3F" (nums 0x3F80000040000000))
(assert-list-eq "floats push raw" '(2 1 2 1) (tf-ints tf_r))

;the vector ops that are only for these, in 32 bits
(test-cases
	(tf-ints (fixeds-floor (tf-floats -1.5 2.5))) '(-2 2)
	(tf-ints (fixeds-ceil (tf-floats -1.5 2.5))) '(-1 3)
	(n2d (first (fixeds-frac (tf-floats -1.5 2.25)))) +double_1/2)
(assert-error "floats divide by zero" (nums-div tf_v (tf-floats 1 0 1 1 1)) {(nums-div nums nums [nums]) wrong_types})

;every vector of an op is of the one kind, a scaled one too: a floats'
;numbers are half the size of the others', so one among doubles would be
;read, or written, past its end. The floats written to has room for them
(defq tf_d (doubles +double_1 +double_2 +double_3 +double_4 +double_5) tf_room (cap 16 (cat tf_v)))
(assert-error "doubles and floats added, scaled" (nums-add-scaled tf_d tf_v +double_1) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "doubles added, scaled, into floats" (nums-add-scaled tf_d tf_d +double_1 tf_room) {(nums-add-scaled nums nums scale [nums]) wrong_types})
(assert-error "doubles scaled into floats" (nums-scale tf_d +double_2 tf_room) {(nums-scale nums scale [nums]) wrong_types})
(assert-list-eq "and the floats are as they were" '(1 2 3 4 5) (tf-ints tf_room))

;into a buf whole, 4 bytes an element
(defq tf_b (buf 64))
(buf-set tf_b 0 20 tf_v)
(assert-eq "floats into a buf, 4 bytes each" 0x40000000 (code (buf-get tf_b 0 20) 4 4))
