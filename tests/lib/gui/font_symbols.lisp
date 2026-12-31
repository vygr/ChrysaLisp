(report-header "The kit of the symbols: what each shape is, and a glyph to the byte; the symbols are in lib/gui/symbol_set")
(import "lib/gui/font_symbols.inc")

(assert-list-eq "a loop is its points" '((:loop (1.0 2.0 3.0 4.0 5.0 6.0))) (s-loop 1 2 3 4 5 6))
(assert-list-eq "each thing is a list, to be put together" '((:ring 1.0 2.0 3.0) (:disc 4.0 5.0 6.0)) (cat (s-ring 1 2 3) (s-disc 4 5 6)))
(assert-list-eq "mirrored, left is right, flipped, top is bottom, turned, across is down" '((:line (18.0 6.0 6.0 18.0)) (:line (6.0 18.0 18.0 6.0)) (:ring 7.0 5.0 2.0))
	(map (const first) (list (s-mirror (s-line 6 6 18 18)) (s-flip (s-line 6 6 18 18)) (s-turn (s-ring 5 7 2)))))
(assert-list-eq "smaller about 2 2, its radius too" '((:disc 7.0 12.0 1.5)) (s-small (s-disc 12 22 3) 0.5))
(assert-list-eq "a quarter from 0 is from the right to the top, y down" '((18 12) (12 6)) (progn
	(defq sg_arc (partition (second (first (s-arc 12 12 6 0 90))) 2))
	(map (# (map (# (n2i (+ %0 0.5))) %0)) (list (first sg_arc) (last sg_arc)))))
(assert-list-eq "for everywhere, a ring with a line across it" '(:ring :line) (map! (const first) (list (s-global (s-line 6 6 18 18))) 1 3))
(assert-true "an arc's points are all as far from the middle" (every (lambda ((x y)) (defq x (- x 12.0) y (- y 12.0)) (< (abs (- (+ (* x x) (* y y)) 36.0)) 0.1))
	(partition (second (first (s-arc 12 12 6 0 90))) 2)))

;two that go round opposite ways are made to go the one way, by the biggest
(defq sg_square (path 0.0 0.0 10.0 0.0 10.0 10.0 0.0 10.0) sg_back (path 0.0 10.0 10.0 10.0 10.0 0.0 0.0 0.0))
(assert-list-eq "one that goes the right way is let be, one that does not is turned" (list (list sg_square) (list sg_square)) (map (# (sym-wind (list %0))) (list sg_square sg_back)))

;a glyph of a triangle, docs/ai_digest/ctf_command.md, by hand: the work
;grid is 192 a side, 8192 of the font, the ink from x 48 to 144, y 0 down:
;its code, its width, how long its commands are, 0, a move and three lines
(defq sg_glyph (sym-glyph 0xe001 (list (path 48.0 0.0 144.0 0.0 48.0 192.0))))
(assert-list-eq "its code, width, the length of its commands, and a whole number of ints long" (list 0xe001 4096 (* 4 6) 0)
	(list (get-ushort sg_glyph 0) (get-short sg_glyph 2) (get-uint sg_glyph 4) (% (length sg_glyph) +int_size)))
(assert-list-eq "a move and a line to each, and back, its left edge at 0"
	'((0 0 -7680) (1 4096 -7680) (1 0 512) (1 0 -7680))
	(partition (map! (# (get-short sg_glyph (+ 12 (* 2 (!))))) '() 0 12) 3))
