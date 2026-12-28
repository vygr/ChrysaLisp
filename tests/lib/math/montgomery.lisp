(report-header "Montgomery: numbers in their form mod m and back, a product, a power and 1 over, against the same worked by Python")
(import "lib/math/montgomery.inc")

(defun mo-n (s) (bn-from-bytes (hex-decode s)))
(defun mo-x (a) (hex-encode (bn-bytes a 32)))

;the prime of Curve25519, 2 to the 255 less 19, ten limbs of 26 bits, and
;two numbers less than it
(defq mo_p (bn-mont (mo-n "7FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFED"))
	mo_a_hex "123456789ABCDEF0FEDCBA98765432100F1E2D3C4B5A69788796A5B4C3D2E1F0" mo_a (mo-n mo_a_hex)
	mo_b (mo-n "0F0E0D0C0B0A09080706050403020100FFEEDDCCBBAA99887766554433221100")
	mo_fa (bn-to-mont mo_a mo_p) mo_fb (bn-to-mont mo_b mo_p) mo_one (bn-from-num 1))
(assert-eq "a number's form and back" mo_a_hex (mo-x (bn-from-mont mo_fa mo_p)))
(assert-eq "one past m is taken mod m" "01"
	(hex-encode (bn-bytes (bn-from-mont (bn-to-mont (bn-add (first mo_p) mo_one) mo_p) mo_p) 1)))
(assert-true "0 has the form 0" (bn-zero? (bn-from-mont (bn-to-mont (bn-from-num 0) mo_p) mo_p)))
(assert-eq "a product of forms is the form of the product"
	"64BE7B5DA79B7B64E1EC6018F2C978DED333B303D8E4D804A47A5B1B908EEB75"
	(mo-x (bn-from-mont (bn-mul-mont mo_fa mo_fb mo_p) mo_p)))
(assert-eq "a power" "4E67158F57C61330589DB18506064AC91BECA5B41F75B77DAD0F764ACDD10C35"
	(mo-x (bn-from-mont (bn-pow-mont mo_fa (bn-from-num 0x10001) mo_p) mo_p)))
(assert-eq "to the 0 is 1" 0 (bn-cmp mo_one (bn-from-mont (bn-pow-mont mo_fa (bn-from-num 0) mo_p) mo_p)))
(assert-eq "1 over it" "056B154A1D0C5E9AADBB0B48ED4C6A2841F3F3FFAA891C1FDAB39A70038159B0"
	(mo-x (bn-from-mont (bn-inv-mont mo_fa mo_p) mo_p)))

;m of the one limb, by hand: R is 2 to the 26, 4 mod 7, its square 2, and
;the -1 over 7 times 7 is one less than R
(defq mo_7 (bn-mont (bn-from-num 7)))
(assert-list-eq "R and its square, mod 7" '((4) (2)) (list (bn-trim (elem-get mo_7 3)) (bn-trim (elem-get mo_7 4))))
(assert-eq "-1 over 7, mod 2 to the 26" (dec (<< 1 26)) (logand (* 7 (third mo_7)) (dec (<< 1 26))))
(assert-list-eq "1 over each, mod 7" '((1) (4) (5) (2) (3) (6))
	(map (# (bn-from-mont (bn-inv-mont (bn-to-mont (bn-from-num %0) mo_7) mo_7) mo_7)) '(1 2 3 4 5 6)))
