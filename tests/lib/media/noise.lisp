(report-header "Streams: noise, the numbers of the generator the standards name")
(import "lib/media/noise.inc")

(import "lib/consts/numbers.inc")

;the first of the generator from a seed of 0, as Numerical Recipes gives them
(defq ns_first '(0x3c6ef35f 0x47502932 0xd1ccf6e9 0xaaf95334) ns_half (<< 1 31)
	ns_out (fill (doubles) 6 +double_5))

(defq ns_left (noise-fill ns_out 1 5 0 +double_1))
(assert-list-eq "each less half of 32 bits, from the start to the end, no others written, the seed left the last number"
	(cat '(5) (map (# (- %0 ns_half)) ns_first) '(5) (list (last ns_first))) (cat (map (const n2i) ns_out) (list ns_left)))
(assert-eq "none, and the seed is as it was" 7 (noise-fill ns_out 2 2 7 +double_1))
(assert-list-eq "a part at a time is the same" (map! (const n2i) (list ns_out) 1 5) (progn
	(defq ns_parts (fill (doubles) 4 +double_0))
	(noise-fill ns_parts 2 4 (noise-fill ns_parts 0 2 0 +double_1) +double_1)
	(map (const n2i) ns_parts)))
(assert-true "by a scale of 1/2^31 it is of -1 to 1, both sides of 0" (progn
	(defq ns_many (fill (doubles) 256 +double_0))
	(noise-fill ns_many 0 256 1 (recip (n2d ns_half)))
	(and (every (# (<= +double_-1 %0 +double_1)) ns_many)
		(> (reduce (const max) ns_many) +double_1/2) (< (reduce (const min) ns_many) +double_-1/2))))
(assert-error "a scale that is no double" (noise-fill ns_out 0 1 0 1) "(media-noise out start end seed scale) wrong_types")
