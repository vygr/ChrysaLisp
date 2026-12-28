(report-header "Sums: CRC-32 and Adler-32 by their check values, in parts, and what they refuse")

(import "lib/crypto/sums.inc")

(defq cs_check "123456789" cs_ones (pad "" 6000 "\xff"))

;the check value every table of CRCs gives CRC-32, and zlib's of nothing
(assert-eq "CRC-32 of 123456789" 0xcbf43926 (crc32 cs_check))
(assert-eq "of nothing" 0 (crc32 ""))
(assert-eq "nothing more leaves it as it was" 0xcbf43926 (crc32 "" 0xcbf43926))
(assert-eq "of 4 zeros, which are not nothing" 0x2144df1c (crc32 "\x00\x00\x00\x00"))
(assert-eq "of 32 bytes of 0xff" 0xff6cab0b (crc32 (pad "" 32 "\xff")))
(assert-true "cut anywhere, it is the one sum" (notany (# (/= 0xcbf43926
			(crc32 (slice cs_check %0 -1) (crc32 (slice cs_check 0 %0))))) '(0 1 2 3 4 5 6 7 8 9)))

;RFC 1950: a is 1 and the bytes, b the sum of each a, both modulo 65521
(assert-eq "Adler-32 of 123456789" 0x091e01de (adler32 cs_check))
(assert-eq "of nothing" 1 (adler32 ""))
(assert-eq "nothing more leaves it as it was" 0x091e01de (adler32 "" 0x091e01de))
(assert-true "cut anywhere, it is the one sum" (notany (# (/= 0x091e01de
			(adler32 (slice cs_check %0 -1) (adler32 (slice cs_check 0 %0))))) '(0 1 2 3 4 5 6 7 8 9)))
;b is over 32 bits part way through a run like this, if it is not brought
;down in time: zlib does so every 5552 bytes
(defq cs_a 1 cs_b 0)
(times 6000 (setq cs_a (% (+ cs_a 255) 65521) cs_b (% (+ cs_b cs_a) 65521)))
(assert-eq "a long run of 0xff, as the RFC says it" (+ (* cs_b 65536) cs_a) (adler32 cs_ones))
(assert-eq "and in two parts" (adler32 cs_ones) (adler32 (slice cs_ones 0 447) (adler32 (slice cs_ones 447 -1))))

(assert-error "a CRC of a number" (crc32 1) {(crc32 data crc) wrong_types})
(assert-error "from what is not a number" (crc32 "a" "0") {(crc32 data crc) wrong_types})
(assert-error "an Adler of a list" (adler32 '(1 2)) {(adler32 data adler) wrong_types})
(assert-error "from what is not a number" (adler32 "a" "1") {(adler32 data adler) wrong_types})
