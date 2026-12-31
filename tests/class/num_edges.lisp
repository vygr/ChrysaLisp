(report-header "Integer Edges: overflow, division, shifts, n-ary forms")
(import "lib/consts/numbers.inc")
(defq +ie_1000000000 (n2d 1000000000))

(defq edge_max 9223372036854775807 edge_min -9223372036854775808)

; --- 64 bit wrap around, there is no overflow error ---
(test-cases
	(+ edge_max 1) edge_min
	(- edge_min 1) edge_max
	(* edge_max 2) -2
	(neg edge_min) edge_min
	(abs edge_min) edge_min
	(max 3 edge_min edge_max 7) edge_max
	(min 3 edge_max edge_min 7) edge_min
	0xffffffffffffffff -1)

; --- division truncates toward zero, the remainder takes the sign of the dividend ---
(test-cases
	(/ -7 2) -3		(% -7 2) -1
	(/ 7 -2) -3		(% 7 -2) 1
	(/ -7 -2) 3		(% -7 -2) -1
	(/ 0 5) 0)

; --- shifts, the count is taken mod 64 ---
(test-cases
	(<< 1 63) edge_min
	(<< 1 64) 1
	(<< 1 -1) edge_min
	(>> -1 63) 1
	(>> -1 64) -1
	(>>> -1 63) -1
	(>>> -8 64) -8)

; --- n-ary comparisons are monotonic chains ---
(test-cases
	(= 1 1 1) :t		(= 1 1 2) :nil
	(< 1 2 3) :t		(< 1 3 2) :nil
	(<= 1 1 2) :t		(> 3 2 1) :t
	(>= 3 3 1) :t
	(/= 1 2 3) :t		(/= 1 2 1) :nil)

; --- n-ary and no argument bitwise, identity values ---
(test-cases
	(logand) -1		(logior) 0		(logxor) 0
	(logand -1 0xf0 0x3c) 48
	(logior 1 2 4) 7
	(logxor 7 2 1) 4
	(lognot -1) 0)

; --- bit counting at the ends ---
(test-cases
	(nlz 0) 64		(nlz 1) 63		(nlz -1) 0
	(nlo -1) 64
	(ntz 0) 64		(ntz 1) 0		(ntz edge_min) 63
	(nto -1) 64		(nto 0) 0
	(bitcnt 0) 0		(bitcnt -1) 64	(bitcnt 0xF0F0) 8
	(log2 1) 0		(log2 0) :nil	(log2 6) :nil	(log2 -8) :nil)

; --- a number of so many bits, and one kept between two ---
(test-cases
	(sign-extend 0x80 8) -128		(sign-extend 0x7f 8) 127
	(sign-extend 1 1) -1			(sign-extend 5 0) 5
	(clamp 0 1 3) 1					(clamp 2 1 3) 2		(clamp 5 1 3) 3)

; --- pow ---
(test-cases
	(pow 2 0) 1		(pow 0 0) 1
	(pow 2 62) 4611686018427387904
	(pow -2 3) -8)

; --- zero and sign ---
(test-cases
	(sign 0) 0
	(sign 5) 1		(sign -5) -1
	(neg? 0) :nil	(pos? 0) :nil
	(neg? -5) :t	(pos? 5) :t
	(odd? -3) :t	(odd? 0) :nil
	(even? 0) :t	(even? 11) :nil
	(sqrt 17) 4)

; --- ++ and -- step a variable, by 1 or by a given amount ---
(defq ie_n 10)
(++ ie_n)
(-- ie_n 2)
(assert-eq "++ by 1, then -- by 2" 9 ie_n)

; --- number readers ---
(test-cases
	0b101 5		0o17 15		-0x10 -16
	(num 42) 42)

; --- a shift is by the low 6 bits of its count, on every CPU and on the emulator ---
(assert-eq "right, keeping the sign, by -62 is by 2" -4 (>>> -16 -62))

; --- a double made an integer is toward 0 ---
(assert-eq "2.9 is 2" 2 (n2i (const (n2d 2.9))))
(assert-eq "-2.9 is -2" -2 (n2i (const (n2d -2.9))))
;one too big to be an integer is not the same on every CPU, the most
;negative number on x86-64 and the biggest on ARM64. The emulator is the
;one thing on whatever it runs: the biggest, and the most negative for one
;too far the other way
(defq ie_big (* +ie_1000000000 +ie_1000000000 +ie_1000000000))
(when (starts-with "obj/vp64" (load-path))
	(assert-eq "emulated, a double too big is the biggest integer" 9223372036854775807 (n2i ie_big))
	(assert-eq "emulated, one too far below is the most negative" (<< 1 63) (n2i (- +double_0 ie_big))))
