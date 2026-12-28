(report-header "ctf: glyphs read from TrueType, OpenType and its own files, and written")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name. And opt_r, the
;codes asked for, none being all
(defq main :nil opt_r (list))
(import "cmd/ctf.lisp")
(import "lib/task/pipe.inc")

(defun cf-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

(defun cf-shorts (&rest nums)
	;16 bits of each, big endian as the standard's files are
	(apply (const cat) (map (# (cat (char (logand (>> %0 8) 0xff)) (char (logand %0 0xff)))) nums)))

(defun cf-commands (glyph)
	;the commands of a glyph, its places as whole numbers
	(map (lambda ((type &rest args)) (cat (list type) (map (const n2i) args))) (. glyph :find :commands)))

(defun cf-span (glyph)
	;the width of a glyph less how far its points go across
	(- (n2i (* (. glyph :find :advance) +double_8192))
		(n2i (* (- (. glyph :find :max_x) (. glyph :find :min_x)) +double_8192))))

(defun cf-box (glyph)
	;how far a glyph goes, as whole numbers
	(map (# (n2i (. glyph :find %0))) '(:min_x :max_x :min_y :max_y)))

; --- a CFF table: an index, the numbers of a dict, and charstrings ---
;a byte before it, then two things, "ab" and "c", offsets of a byte from 1
(defq cf_index (cat "?" (cf-shorts 2) (char 1) (char 1) (char 3) (char 4) "abc?"))
(test-cases
	(get-cff-index-item cf_index 1 0) '(7 2)
	(get-cff-index-item cf_index 1 1) '(9 1)
	(get-cff-index-item cf_index 1 2) '(0 0)
	(get-cff-index-end cf_index 1) 10
	(get-cff-index-end (cf-shorts 0) 0) 2)
;where the charstrings are, operator 17, by each of the numbers the CFF
;specification, Adobe's 5176, has for an example of its encoding
(assert-list-eq "the numbers of a dict" '(0 100 -100 1000 -1000 10000 -10000 100000 -100000)
	(map (lambda (hex)
			;a version before it, operator 0
			(defq dict (hex-decode (cat "8B00" hex "11")))
			(get-cff-charstrings-offset dict 0 (length dict)))
		'("8B" "EF" "27" "FA7C" "FE7C" "1C2710" "1CD8F0" "1D000186A0" "1DFFFE7960")))

(defun cf-glyph (&rest codes)
	; (cf-glyph num | (op) ...) -> glyph
	;of a charstring, its numbers small ones, a byte each, and its operators
	(defq text (apply (const cat) (map (# (char (if (list? %0) (first %0) (+ %0 139)))) codes)))
	(parse-cff-glyph text 0 (length text) 1.0))

;the operators of Adobe's 5177, the y of each other way up and x from the
;left of the glyph
(defq cf_rect (cf-glyph 10 20 '(21) 30 40 -30 '(6) '(14)))
(test-cases
	;rmoveto and hlineto, one way and then the other
	(cf-commands cf_rect) (list (list +font_element_move 0 -20)
		(list +font_element_line 30 -20) (list +font_element_line 30 -60) (list +font_element_line 0 -60))
	(cf-box cf_rect) '(0 30 -60 -20)
	;the width of a glyph may be put before its first move
	(cf-commands (cf-glyph 99 10 20 '(21) 30 40 -30 '(6) '(14))) (cf-commands cf_rect)
	;rlineto, hmoveto and vmoveto
	(cf-commands (cf-glyph 0 '(22) 1 2 3 4 '(5) 5 '(4) '(14))) (list (list +font_element_move 0 0)
		(list +font_element_line 1 -2) (list +font_element_line 4 -6) (list +font_element_move 4 -11))
	;rrcurveto, hvcurveto and vhcurveto
	(cf-commands (cf-glyph 0 0 '(21) 1 2 3 4 5 6 '(8) '(14)))
	(list (list +font_element_move 0 0) (list +font_element_curve 1 -2 4 -6 9 -12))
	(cf-commands (cf-glyph 0 0 '(21) 10 20 30 40 '(31) '(14)))
	(list (list +font_element_move 0 0) (list +font_element_curve 10 0 30 -30 30 -70))
	(cf-commands (cf-glyph 0 0 '(21) 10 20 30 40 '(30) '(14)))
	(list (list +font_element_move 0 0) (list +font_element_curve 0 -10 20 -40 60 -40))
	;three stems, so a mask of a byte after hintmask, here one that would be
	;endchar
	(cf-commands (cf-glyph 1 2 3 4 '(18) 5 6 '(19) '(14) 10 20 '(21) 30 40 -30 '(6) '(14))) (cf-commands cf_rect))

(defun cf-curves (&rest codes)
	;where it all goes to and by, no types, of a glyph from 0 0
	(apply (const cat) (map (const rest) (cf-commands (apply cf-glyph (cat (list 0 0 '(21)) codes '((14))))))))

;the operators that draw more than the one thing. Of a curve by its ends the
;two that are not given are 0, but for the first of the first curve
(test-cases
	;hhcurveto, 27, dy1? {dxa dxb dyb dxc}+
	(cf-curves 10 20 30 40 '(27)) '(0 0 10 0 30 -30 70 -30)
	(cf-curves 5 10 20 30 40 1 2 3 4 '(27)) '(0 0 10 -5 30 -35 70 -35 71 -35 73 -38 77 -38)
	;vvcurveto, 26, dx1? {dya dxb dyb dyc}+
	(cf-curves 10 20 30 40 '(26)) '(0 0 0 -10 20 -40 20 -80)
	(cf-curves 5 10 20 30 40 1 2 3 4 '(26)) '(0 0 5 -10 25 -40 25 -80 25 -81 27 -84 27 -88)
	;rcurveline, 24, curves and then a line, and rlinecurve, 25, lines and
	;then a curve
	(cf-curves 1 2 3 4 5 6 7 8 '(24)) '(0 0 1 -2 4 -6 9 -12 16 -20)
	(cf-curves 1 2 3 4 5 6 1 1 1 1 1 1 7 8 '(24)) '(0 0 1 -2 4 -6 9 -12 10 -13 11 -14 12 -15 19 -23)
	(cf-curves 7 8 1 2 3 4 5 6 '(25)) '(0 0 7 -8 8 -10 11 -14 16 -20)
	(cf-curves 7 8 1 1 1 2 3 4 5 6 '(25)) '(0 0 7 -8 8 -9 9 -11 12 -15 17 -21)
	(map (const first) (cf-commands (cf-glyph 0 0 '(21) 1 2 3 4 5 6 7 8 '(24) '(14))))
	(list +font_element_move +font_element_curve +font_element_line)
	(map (const first) (cf-commands (cf-glyph 0 0 '(21) 7 8 1 2 3 4 5 6 '(25) '(14))))
	(list +font_element_move +font_element_line +font_element_curve))

;the operators of two bytes, 12 and another. The flexes, two curves each
(test-cases
	;hflex, dx1 dx2 dy2 dx3 dx4 dx5 dx6, ends level with its start
	(cf-curves 1 2 3 4 5 6 7 '(12) '(34)) '(0 0 1 0 3 -3 7 -3 12 -3 18 0 25 0)
	;flex, six pairs and a depth, and what is after it has its own numbers
	(cf-curves 1 2 3 4 5 6 7 8 9 10 11 12 50 '(12) '(35) 9 9 '(5))
	'(0 0 1 -2 4 -6 9 -12 16 -20 25 -30 36 -42 45 -51)
	;hflex1, dx1 dy1 dx2 dy2 dx3 dx4 dx5 dy5 dx6, ends level with its start
	(cf-curves 1 2 3 4 5 6 7 8 9 '(12) '(36)) '(0 0 1 -2 4 -6 9 -6 15 -6 22 -14 31 0)
	;flex1, five pairs and one more, the way it has gone the most: up 30 and
	;over 25, then over 30 and up 25
	(cf-curves 1 2 3 4 5 6 7 8 9 10 11 '(12) '(37)) '(0 0 1 -2 4 -6 9 -12 16 -20 25 -30 0 -41)
	(cf-curves 2 1 4 3 6 5 8 7 10 9 11 '(12) '(37)) '(0 0 2 -1 6 -4 12 -9 20 -16 30 -25 41 0))

(defun cf-left (&rest codes)
	;the numbers codes leave, by hlineto: a line across, up, across ...
	(defq drawn (cf-commands (apply cf-glyph (cat (list 0 0 '(21)) codes '((6) (14))))))
	(map (lambda ((& x0 y0) (& x1 y1)) (+ (- x1 x0) (- y0 y1))) (most drawn) (rest drawn)))

;the sums, a 1 is true and a 0 is not
(test-cases
	(cf-left -5 '(12) '(9)) '(5)
	(cf-left 3 4 '(12) '(10)) '(7)
	(cf-left 9 4 '(12) '(11)) '(5)
	(cf-left 12 4 '(12) '(12)) '(3)
	(cf-left 5 '(12) '(14)) '(-5)
	(cf-left 3 4 '(12) '(24)) '(12)
	(cf-left 16 '(12) '(26)) '(4)
	(cf-left 3 3 '(12) '(15) 3 4 '(12) '(15)) '(1 0)
	(cf-left 0 '(12) '(5) 7 '(12) '(5)) '(1 0)
	(cf-left 2 1 '(12) '(3) 1 0 '(12) '(3)) '(1 0)
	(cf-left 0 1 '(12) '(4) 0 0 '(12) '(4)) '(1 0)
	;s1 s2 v1 v2 ifelse, s1 if v1 is no more than v2
	(cf-left 5 6 1 2 '(12) '(22) 5 6 2 1 '(12) '(22)) '(5 6)
	;val i put, i get
	(cf-left 42 3 '(12) '(20) 7 3 '(12) '(21)) '(7 42)
	(cf-left 7 8 '(12) '(18)) '(7)
	(cf-left 7 '(12) '(23) '(12) '(18)) '(7)
	(cf-left 7 '(12) '(27)) '(7 7)
	(cf-left 7 8 '(12) '(28)) '(8 7)
	;the one that many under the top, the top if it is less than 0
	(cf-left 4 5 6 1 '(12) '(29)) '(4 5 6 5)
	(cf-left 4 5 6 -1 '(12) '(29)) '(4 5 6 6)
	;n j roll, the last n, j of them from the top to under the rest
	(cf-left 9 1 2 3 3 1 '(12) '(30)) '(9 3 1 2)
	(cf-left 9 1 2 3 3 -1 '(12) '(30)) '(9 2 3 1)
	;dotsection, one there is no more use for, takes none
	(cf-left 7 '(12) '(0)) '(7))

;how far curves go, not what bends them. Half way along a cubic of 0 40 40 0
;is 3/4 of 40, and a cubic of 0 1 -1 0, 3k(1-k)(1-2k), goes sqrt 3 over 6
;each way. A quad of 0 2 1 turns at 2/3, 4/3 there
(test-cases
	(cf-box (cf-glyph 0 0 '(21) 10 0 40 50 50 50 '(8) '(14))) '(0 100 -100 0)
	(cf-box (cf-glyph 0 0 '(21) 0 40 100 0 0 -40 '(8) '(14))) '(0 100 -30 0)
	;30 to the left of its start, so its start is at 30
	(cf-box (cf-glyph 0 0 '(21) -40 0 0 100 40 0 '(8) '(14))) '(0 30 -100 0)
	(cf-curves -40 0 0 100 40 0 '(8)) '(30 0 -10 0 -10 -100 30 -100)
	;a move that nothing is drawn from is not ink
	(cf-box (cf-glyph 0 0 '(21) 10 5 '(5) 50 50 '(21) '(14))) '(0 10 -5 0)
	(cf-box (cf-glyph 0 0 '(21) '(14))) '(0 0 0 0)
	(map (# (n2i (* %0 (const (n2d 3000))))) (bezier-range (map (const n2d) '(0 1 -1 0)))) '(-866 866)
	(map (# (n2i (+ (* %0 +double_3) +double_1/2))) (bezier-range (map (const n2d) '(0 2 1)))) '(0 4)
	(map (const n2i) (bezier-range (map (const n2d) '(5 -7)))) '(-7 5))

; --- a glyph of a glyf table ---
;three points, 0 0, 100 0 off the curve and 100 100, a short y or x a byte,
;in units of 100 to the em, 50 to the right
(defq cf_flags (list (bit-mask +sfnt_point_on_curve +sfnt_point_y_same)
		(bit-mask +sfnt_point_x_short +sfnt_point_x_same +sfnt_point_y_same)
		(bit-mask +sfnt_point_on_curve +sfnt_point_x_same +sfnt_point_y_short +sfnt_point_y_same))
	cf_ttf (cat (cf-shorts 1 50 0 150 100) (cf-shorts 2) (cf-shorts 0) (apply (const cat) (map (const char) cf_flags))
		(cf-shorts 50) (char 100) (char 100))
	cf_curve (parse-ttf-glyph cf_ttf 0 (length cf_ttf) +double_1 (Lmap) +sfnt_loca_short))
(assert-list-eq "a contour, a quad for the point off the curve, and back to its start"
	(list (list +font_element_move 0 0) (list +font_element_quad 100 0 100 -100) (list +font_element_line 0 0))
	(cf-commands cf_curve))
(assert-list-eq "and how far it goes" '(0 100 -100 0) (cf-box cf_curve))

(defun cf-longs (&rest nums)
	;32 bits of each
	(apply cf-shorts (apply (const cat) (map (# (list (>> %0 16) %0)) nums))))

(defun cf-none (n)
	;n numbers of 0
	(map! (lambda () 0) '() 0 n))

(defun cf-font (glyphs)
	;a TrueType font of 64 units to the em, its first glyph with nothing in
	;it, the rest those given, from A on
	(defq n (length glyphs) end (+ 64 n) at 0
		tables (list
			"head" (apply cf-shorts (cat '(1 0 1 0 0 0 0 0 0 64) (cf-none 15) '(1 0)))
			"hhea" (apply cf-shorts (cat '(1 0) (cf-none 16)))
			"maxp" (cf-shorts 1 0 (inc n))
			"loca" (apply cf-longs (reduce (# (push %0 (+ (last %0) (length %1)))) glyphs (list 0 0)))
			"glyf" (apply (const cat) glyphs)
			;a windows subtable of format 4, a segment from A and the last
			"cmap" (cf-shorts 0 1 3 1 0 12 4 32 0 4 0 0 0 end 0xffff 0 65 0xffff -64 1 0 0)))
	(defq held (partition tables 2) start (+ 12 (* 16 (length held))))
	(apply (const cat) (cat
		(list (cf-shorts 1 0 (length held) 0 0 0))
		(map (lambda ((tag table))
			(defq from at)
			(++ at (length table))
			(cat tag (cf-longs 0 (+ start from) (length table)))) held)
		(map (const second) held))))

(defun cf-outline (box &rest points)
	;a glyph of the one contour, each point (x y on), all of it in shorts
	(defq xs (map (const first) points) ys (map (const second) points))
	(cat (apply cf-shorts (cat '(1) box (list (dec (length points)) 0)))
		(apply (const cat) (map (# (char (third %0))) points))
		(apply cf-shorts (cat (map (const -) xs (cat '(0) xs)) (map (const -) ys (cat '(0) ys))))))

(defun cf-made-of (box &rest parts)
	;a glyph made of others, each its flags, glyph and what is after them
	(apply (const cat) (cat (list (apply cf-shorts (cat '(-1) box))) parts)))

(defun cf-drawn (&rest glyphs)
	;the width and then where it goes, of the first glyph of a font
	(defq glyph (first (. (first (. (load-otf-ttf-buf (cf-font glyphs) "") :find :pages)) :find :glyphs)) em (const (n2d 64)))
	(reduce (lambda (out (& &rest at)) (cat out (map (# (n2i (* %0 em))) at)))
		(. glyph :find :commands) (list (n2i (* (. glyph :find :advance) em)))))

;a triangle, 0 0, 8 0 and 8 16, the second glyph of each font, and glyphs
;of it by the rules of the glyf table. 0x0001 words, 0x0002 xy, 0x0008 a
;scale, 0x0020 more parts, 0x0040 an x and a y scale, 0x0080 all four, 0x0800
;offsets scaled and 0x1000 not
(defq cf_tri (cf-outline '(0 0 8 16) '(0 0 1) '(8 0 1) '(8 16 1))
	cf_two (cf-made-of '(0 -4 28 16) (cf-shorts 0x23 2 0 0) (cf-shorts 0x03 2 20 -4)))
(test-cases
	(cf-drawn cf_tri) '(8 0 0 8 0 8 -16 0 0)
	;two of it, one 20 over and 4 down
	(cf-drawn cf_two cf_tri) '(28 0 0 8 0 8 -16 0 0 20 4 28 4 28 -12 20 4)
	;how far in bytes, and what is left of it all is off its x, with the
	;bits of the grid, of instructions and of whose width it has set
	(cf-drawn (cf-made-of '(10 -3 18 13) (cf-shorts 0x0306 2) (char 10) (char 0xfd)) cf_tri)
	'(8 0 3 8 3 8 -13 0 3)
	;half of it, 0x2000 of 2.14, put at 4 2, and 4 2 in its own units
	(cf-drawn (cf-made-of '(4 2 8 10) (cf-shorts 0x000b 2 4 2 0x2000)) cf_tri) '(4 0 -2 4 -2 4 -10 0 -2)
	(cf-drawn (cf-made-of '(2 1 6 9) (cf-shorts 0x080b 2 4 2 0x2000)) cf_tri) '(4 0 -1 4 -1 4 -9 0 -1)
	;both said is as neither
	(cf-drawn (cf-made-of '(4 2 8 10) (cf-shorts 0x180b 2 4 2 0x2000)) cf_tri) '(4 0 -2 4 -2 4 -10 0 -2)
	;1.5 of x and -1 of y
	(cf-drawn (cf-made-of '(0 -16 12 0) (cf-shorts 0x0043 2 0 0 0x6000 0xc000)) cf_tri) '(12 0 0 12 0 12 16 0 0)
	;xscale scale01 scale10 yscale of 0 1 -1 0, x is -y and y is x, a turn
	;to the left. Then 2 4 turned as well, -4 2
	(cf-drawn (cf-made-of '(-16 0 0 8) (cf-shorts 0x0083 2 0 0 0 0x4000 0xc000 0)) cf_tri) '(16 16 0 16 -8 0 -8 16 0)
	(cf-drawn (cf-made-of '(-20 2 -4 10) (cf-shorts 0x0883 2 2 4 0 0x4000 0xc000 0)) cf_tri) '(16 16 -2 16 -10 0 -10 16 -2)
	;by points, the third of those placed and the first of the part
	(cf-drawn (cf-made-of '(0 0 16 32) (cf-shorts 0x22 2 0) (cf-shorts 0 2) (char 2) (char 0)) cf_tri)
	'(16 0 0 8 0 8 -16 0 0 8 -16 16 -16 16 -32 8 -16)
	;one of a glyph that is made of others, half of it and 1 over
	(cf-drawn (cf-made-of '(1 -2 15 8) (cf-shorts 0x0b 3 1 0 0x2000)) cf_tri cf_two)
	'(14 0 0 4 0 4 -8 0 0 10 2 14 2 14 -6 10 2)
	;one that has itself in it, and two that have each other
	(cf-drawn (cf-made-of '(0 0 8 16) (cf-shorts 0x23 1 5 5) (cf-shorts 0x03 2 0 0)) cf_tri) '(8 0 0 8 0 8 -16 0 0)
	(cf-drawn (cf-made-of '(0 0 16 16) (cf-shorts 0x23 3 0 0) (cf-shorts 0x03 2 0 0)) cf_tri
		(cf-made-of '(8 0 16 16) (cf-shorts 0x23 1 0 0) (cf-shorts 0x03 2 8 0)))
	'(16 8 0 16 0 16 -16 8 0 0 0 8 0 8 -16 0 0)
	;one whose first point is off the curve starts at the first that is on it
	(cf-drawn (cf-outline '(0 0 8 16) '(8 8 0) '(8 16 1) '(0 0 1))) '(8 8 -16 0 0 8 -8 8 -16))
;twelve that are each the next one twice, 4096 of the last: it stops
(assert-true "no more parts than the most" (<= (length (apply cf-drawn (push (map! (# (cf-made-of '(0 0 8 16)
				(cf-shorts 0x23 (+ (!) 2) 0 0) (cf-shorts 0x03 (+ (!) 2) 0 0))) '() 0 12) cf_tri)))
		(* 8 +ttf_parts_most)))

; --- the kerning ---
;by each row the one goes to 8 and 10 and the other starts at 0 and 2, with a
;gap of 1: 9 between them at the least, and the first is 10 wide
(test-cases
	(calculate-pair-kern '((0.0 0.0 8.0) (1.0 0.0 10.0)) '((0.0 0.0 5.0) (1.0 2.0 5.0)) 10.0 0.0 1.0) -1.0
	;rows with nothing of one or the other are no matter
	(calculate-pair-kern '((0.0 0.0 8.0) (1.0 :nil :nil)) '((0.0 :nil :nil) (1.0 0.0 5.0)) 10.0 0.0 1.0) :nil)

; --- its own file, written and read, docs/ai_digest/ctf_command.md ---
(defun cf-made (c width commands &optional kerns)
	(scatter (Lmap) :char_code c :advance (n2d width) :kerns (ifn kerns '())
		:commands (map (lambda ((type &rest args)) (cat (list type) (map (const n2d) args))) commands)))

(defq cf_base (cat "tests/scratch/test_ctf_" (str (pii-pid))) cf_file (cat cf_base ".ctf") cf_copy (cat cf_base "_copy.ttf")
	cf_made (list (cf-made 65 0.5 (list (list +font_element_move 0.0 0.0) (list +font_element_line 0.5 -0.25)) (list (list 66 +double_-1/8)))
		(cf-made 66 1.0 (list (list +font_element_move 0.0 -1.0) (list +font_element_quad 0.25 0.0 1.0 0.5)))
		(cf-made 70 0.25 (list (list +font_element_move 0.0 0.0) (list +font_element_curve 0.0 0.125 0.25 -0.5 0.125 0.75))))
	cf_db (scatter (Lmap) :ascent (const (n2d 0.75)) :descent +double_1/4 :xkern +double_-1/2 :pages
		;the pages the wrong way about, they are put in order
		(list (scatter (Lmap) :start 70 :end 70 :glyphs (slice cf_made 2 3))
			(scatter (Lmap) :start 65 :end 66 :glyphs (slice cf_made 0 2)))))

(defun cf-said (font_db)
	;all there is in a font, as text
	(str (map (# (. font_db :find %0)) '(:ascent :descent :xkern))
		(map (lambda (page) (list (. page :find :start) (. page :find :end)
					(map (lambda (glyph) (map (# (. glyph :find %0)) '(:char_code :advance :commands :kerns))) (. page :find :glyphs))))
			(. font_db :find :pages))))

(assert-eq "written" :t (write-ctf cf_db cf_file))
(defq cf_bytes (load cf_file))
;0.75 0.25 and -0.5 in 3.13, the padding, and a page of 65 to 66, its end first
(assert-eq "the head of it, and of the first page" "0018000800F0000042004100" (hex-encode (slice cf_bytes 0 12)))
(assert-eq "and read back it is what it was" (cf-said cf_db) (cf-said (load-ctf cf_file)))
(write-ctf (scatter (Lmap) :ascent +double_1 :descent +double_0 :xkern +double_0 :pages
	(list (scatter (Lmap) :start 65 :end 65 :glyphs
		(list (cf-made 65 1.0 (list (list +font_element_move 0.0 0.0) (list +font_element_quad 0.5 -1.0 1.0 0.0)))))))
	cf_copy)
(assert-list-eq "how far a quad goes, half way to what bends it" '(0.0 1.0 -0.5 0.0)
	(map (# (n2q (. (first (. (first (. (load-ctf cf_copy) :find :pages)) :find :glyphs)) :find %0))) '(:min_x :max_x :min_y :max_y)))
(setq opt_r '((66 69)))
(assert-list-eq "of the codes asked for" '((66 66))
	(map (# (list (. %0 :find :start) (. %0 :find :end))) (. (load-ctf cf_file) :find :pages)))
(setq opt_r (list))
(assert-list-eq "packed from a code, one page with no gaps" '((48 50 (48 49 50)))
	(map (lambda (page) (list (. page :find :start) (. page :find :end) (map (# (. %0 :find :char_code)) (. page :find :glyphs))))
		(. (pack-glyphs (load-ctf cf_file) 48) :find :pages)))

; --- the command, of a font of the tree ---
;what the tables of the file have, read from outside
(defq cf_font "fonts/OpenSans-Regular.ttf" cf_lines (split (cf-out (cat "ctf " cf_font)) "\n"))
(assert-list-eq "what a font says of itself" '()
	(filter (# (not (find %0 cf_lines))) (list (cat "File: " cf_font) "\tType: TTF (OpenType/TrueType Font)" "\tVersion: 0000000000010000"
			"\tFamily: Open Sans" "\tUnitsPerEm: 2048.00000" "\tAscender: 2189 (1.06885)" "\tDescender: -600 (0.29297)"
			"\tNumGlyphs: 938" "\tNumberOfHMetrics: 931")))
(save (load cf_font) cf_copy)
(assert-eq "-c: made one of its own" (cat "Compiled and wrote font: " cf_base "_copy.ctf\n") (cf-out (cat "ctf -c -r 65 67 " cf_copy)))
(defq cf_abc (first (. (load-ctf (cat cf_base "_copy.ctf")) :find :pages)))
(assert-list-eq "the codes asked for, each as wide as its points go" '(65 67 (0 0 0))
	(list (. cf_abc :find :start) (. cf_abc :find :end) (map (const cf-span) (. cf_abc :find :glyphs))))
(cf-out (cat "ctf -c -r 233 233 " cf_copy))
(defq cf_acute (first (. (first (. (load-ctf (cat cf_base "_copy.ctf")) :find :pages)) :find :glyphs)))
;the glyph of it in the file has a box from 115 to 1042 of 2048, and its
;parts an e of two contours and an acute of one
(assert-list-eq "an e acute, a glyph of two others" '(3 3708)
	(list (length (filter (# (= (first %0) +font_element_move)) (. cf_acute :find :commands)))
		(n2i (* (. cf_acute :find :advance) +double_8192))))
(assert-list-eq "what is no font is said, and one not there" (list (cat "Error: Unsupported font file format " cf_base ".txt\n\n")
		(cat "Error: Cannot open font file " cf_base "_none.ctf\n"))
	(list (cf-out (cat "ctf " cf_base ".txt")) (cf-out (cat "ctf " cf_base "_none.ctf"))))

(each (const pii-remove) (list cf_file cf_copy (cat cf_base "_copy.ctf")))
