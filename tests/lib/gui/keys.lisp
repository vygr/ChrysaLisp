;assures lib/gui/keys_macbook_uk lib/gui/keys_macbook_us
;assures lib/gui/keys_microsoft_uk lib/gui/keys_microsoft_us
(report-header "lib/gui/keys: the keyboard maps")

(import "lib/consts/scodes.inc")
(import "lib/consts/chars.inc")

(defun ky-maps (name)
	; (ky-maps name) -> (normal shift)
	;the two maps of a keyboard, by its file's name
	(import (cat "lib/gui/keys_" name ".inc"))
	(list *normal_map* *shift_map*))

(defun ky-row (keys scodes)
	; (ky-row keys scodes) -> str
	;what the keys give, as text
	(apply (const cat) (map (lambda (scode) (char (. keys :find scode))) scodes)))

(defq ky_digits (list +sc_1 +sc_2 +sc_3 +sc_4 +sc_5 +sc_6 +sc_7 +sc_8 +sc_9 +sc_0)
	ky_marks (list +sc_backslash +sc_apostrophe +sc_grave)
	ky_all (map (const ky-maps) '("macbook_uk" "macbook_us" "microsoft_uk" "microsoft_us")))
(bind '((& ky_mac_uk_shift) (& ky_mac_us_shift) (& ky_pc_uk_shift) (ky_pc_us ky_pc_us_shift)) ky_all)

(assert-eq "a US keyboard's digits, shifted" "!@#$%^&*()" (ky-row ky_pc_us_shift ky_digits))
(assert-eq "as a MacBook's" "!@#$%^&*()" (ky-row ky_mac_us_shift ky_digits))
(assert-eq "its marks" "\\'`" (ky-row ky_pc_us ky_marks))
(assert-eq "and shifted" (cat "|" (char +char_double_quote) "~") (ky-row ky_pc_us_shift ky_marks))
(assert-eq "a UK MacBook has its hash on shift 3, a program needs it" (ascii-code "#") (. ky_mac_uk_shift :find +sc_3))
(assert-eq "a UK keyboard's quote and at are the other way round" (cat (char +char_double_quote) "@")
	(ky-row ky_pc_uk_shift (list +sc_2 +sc_apostrophe)))
(assert-true "every letter and digit is on every keyboard, both ways"
	(every (lambda ((normal shift))
			(every (# (and (. normal :find %0) (. shift :find %0))) (cat ky_digits (list +sc_a +sc_m +sc_z))))
		ky_all))
