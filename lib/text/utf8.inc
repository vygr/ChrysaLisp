;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Text of more than ASCII. A string is bytes, its length and its places too, and
; a character past ASCII is two to four of them, UTF-8. Where text is laid in
; cells, a Vdu, it is made a cell a character here.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

;what is plain, a byte a character and all of them seen, a char class
(defq +char_class_ascii (const (cat " !" {""}
			"#$%&'()*+,-./0123456789:;<=>?@"
			"ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`"
			"abcdefghijklmnopqrstuvwxyz{|}~")))

(defun utf8-size (s i n)
	; (utf8-size str i n) -> 0 | bytes
	;how many bytes the UTF-8 character at i of a str of n is, 0 if none
	;starts there: its lead, then those after it, the first in a range of
	;its lead's, no overlong form, surrogate or past 0x10FFFF, the rest
	;0x80 to 0xBF
	(defq c (code s 1 i) k 0 lo 0x80 hi 0xbf)
	(cond
		((<= 0xc2 c 0xdf) (setq k 1))
		((<= 0xe0 c 0xef) (setq k 2)
			(cond ((= c 0xe0) (setq lo 0xa0)) ((= c 0xed) (setq hi 0x9f))))
		((<= 0xf0 c 0xf4) (setq k 3)
			(cond ((= c 0xf0) (setq lo 0x90)) ((= c 0xf4) (setq hi 0x8f)))))
	(cond
		((or (= k 0) (>= (+ i k) n)) 0)
		((not (<= lo (code s 1 (inc i)) hi)) 0)
		(:t (defq j 2)
			(while (and (<= j k) (<= 0x80 (code s 1 (+ i j)) 0xbf)) (++ j))
			(if (> j k) (inc k) 0))))

(defun utf8-place (s n &optional i)
	; (utf8-place str n [i]) -> i
	;where in a string n characters from i are past, or its end
	(setd i 0)
	(defq end (length s))
	(while (and (> n 0) (< i end))
		(defq run (min n (- (bskip +char_class_ascii s i) i)))
		(if (> run 0)
			(setq i (+ i run) n (- n run))
			(setq i (+ i (max 1 (utf8-size s i end))) n (dec n))))
	i)

(defun utf8-stand-in (c)
	; (utf8-stand-in code) -> :nil | code
	;what is shown for a character few fonts have that has one near to it, or is a
	;space of some other width, :nil for one that only says how others are shown
	(case c
		((0xa0 0x2000 0x2001 0x2002 0x2003 0x2004 0x2005 0x2006 0x2007 0x2008 0x2009 0x200a 0x202f 0x205f 0x3000) 0x20)
		((0x200b 0x200c 0x200d 0x200e 0x200f 0x2060 0xfe0e 0xfe0f 0xfeff) :nil)
		;ticks, crosses, a box with neither, stars and a warning
		((0x2705 0x2713 0x2714 0x2611) 0x221a)
		((0x274c 0x2716 0x2717 0x2718 0x2612) 0xd7)
		(0x2610 0x25a1)
		((0x2605 0x2b50) 0x2a)
		(0x26a0 0x21)
		(:t c)))

(defun utf8-cells (s)
	; (utf8-cells str) -> str | nums
	;a line for a Vdu, a cell a character: a string of plain ASCII as it is, else
	;the code of each. A byte that is no part of a character is 0, shown as a dot
	(if (= (bskip +char_class_ascii s 0) (length s)) s
		;the native is looked up as it is called, this is read before one can be made
		(apply (const nums) (reduce (# (if (defq %1 (if (> %1 0x7e) (utf8-stand-in %1) %1)) (push %0 %1) %0))
			((ffi "lib/text/utf8_codes") s) (list)))))

;module
(export-symbols '(utf8-size utf8-place utf8-cells +char_class_ascii))
(env-pop)
