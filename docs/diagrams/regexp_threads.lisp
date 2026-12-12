;docs/lisp/searching.md: the one pass of ab|ac over the text xac, the
;threads of each step, a column a place of the text
(defq s (dia-scene) +cw 150 +col 190)

(defun at (i) (* i +col))

;the text, a character a column, and the end
(each (lambda (c)
		(dia-put s :nil (dia-box (list (cat "place " (str (!))) c) +cw 44 +dia_grey 12 :first) (at (!)) 60))
	'("x" "a" "c" "the end"))

(dia-put s 'skip (dia-box '("passed over" "a match begins" "only with a") +cw 62 +dia_grey 11 :first) (at 0) 130)
(dia-put s 'a1 (dia-box '("2 a, of ab" "passes") +cw 44 +dia_green 12 :first) (at 1) 130)
(dia-put s 'a2 (dia-box '("5 a, of ac" "passes") +cw 44 +dia_green 12 :first) (at 1) 200)
(dia-put s 'b (dia-box '("3 b" "fails, let go") +cw 44 +dia_red 12 :first) (at 2) 130)
(dia-put s 'c (dia-box '("6 c" "passes") +cw 44 +dia_green 12 :first) (at 2) 200)
(dia-put s 'end (dia-box '("7 ) the end" "a match, 1 to 3") +cw 44 +dia_gold 12 :first) (at 3) 200)
(dia-join s 'a1 'b "")
(dia-join s 'a2 'c "")
(dia-join s 'c 'end "")

(dia-say s "ab|ac over xac: at each place a match may begin a thread starts, from the split, ab's way first;" 0 16 12 :nil +dia_ink)
(dia-say s "each step every thread is tested against the character in order, and those that pass go on to the next" 0 34 12 :nil +dia_ink)
(dia-say s "The first to reach the end is the match, the leftmost: the threads behind it, those of later places too, are let go." 0 280 12 :nil +dia_ink)
(dia-say s "Each thread keeps where its match began and its own groups' edges. No step is taken back over the text." 0 298 12 :nil +dia_ink)
(diagram "regexp_threads" (dia-scene-doc s))
