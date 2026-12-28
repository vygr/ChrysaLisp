(report-header "exFAT upper case: the table of the specification, by its size and checksum")

(import "lib/fs/upcase.inc")

(defq fu_table (exfat-upcase-table))

;7.2.5.1 of the specification, the recommended table: its bytes, and its
;checksum, each byte added to the sum turned right by a bit
(assert-eq "its size" 5836 (length fu_table))
(assert-eq "its checksum" 0xe619d30d
	(reduce (# (logand (+ (logior (<< (logand %0 1) 31) (>> %0 1)) (code %1)) 0xffffffff)) fu_table 0))

(defun fu-at (c)
	; (fu-at char_num) -> its upper case, of those before the first gap
	(get-ushort fu_table (* c 2)))
(assert-list-eq "letters, and the characters each side of them" (map (const code) '("@" "`" "A" "Z" "{"))
	(map (# (fu-at (code %0))) '("@" "`" "a" "z" "{")))
(assert-eq "0 is itself" 0 (fu-at 0))
(assert-list-eq "e acute goes up, the divide sign that is among them does not" '(0xc9 0xf7) (map (const fu-at) '(0xe9 0xf7)))
(assert-eq "y with two dots is out of the run of the others" 0x178 (fu-at 0xff))
(assert-eq "small alpha is capital alpha" 0x391 (fu-at 0x3b1))
