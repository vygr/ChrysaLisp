(report-header "Skin: what widgets are drawn with, its corners by where a thing is in a group, its colours, and the one made of each")

(import "usr/env.inc")
(import "gui/lisp.inc")

(defq sk_left_top (+ +flag_location_left +flag_location_top) sk_middle (+ +flag_location_top +flag_location_bottom))
(assert-list-eq "a corner is round if both its sides are on the outside, not if one is" '(:t :t :nil :nil)
	(list (skin-corner? +flag_location_all +flag_location_right +flag_location_bottom)
		(skin-corner? sk_left_top +flag_location_left +flag_location_top)
		(skin-corner? sk_middle +flag_location_left +flag_location_top)
		(skin-corner? 0 +flag_location_left +flag_location_top)))

(defun sk-has (path x y)
	; (sk-has path x y) -> :t | :nil
	;is one of its points that corner
	(defq near 0.01)
	(if (some (lambda ((px py)) (and (< (abs (- px x)) near) (< (abs (- py y)) near))) (partition path 2)) :t))
(defun sk-corners (r location)
	; (sk-corners r location) -> (left_top left_bottom right_bottom right_top)
	;which of its corners are square
	(defq path (skin-shape 1.0 2.0 21.0 32.0 r location))
	(map (lambda ((x y)) (sk-has path x y)) '((1.0 2.0) (1.0 32.0) (21.0 32.0) (21.0 2.0))))
(assert-list-eq "alone it has none that is square, first in a row the right two, in the middle all, and of no radius all"
	'((:nil :nil :nil :nil) (:nil :nil :t :t) (:t :t :t :t) (:t :t :t :t))
	(list (sk-corners 6.0 +flag_location_all) (sk-corners 6.0 (+ sk_middle +flag_location_left))
		(sk-corners 6.0 sk_middle) (sk-corners 0.0 +flag_location_all)))

(assert-list-eq "a grey is as much of each" '(0xff000000 0xff808080 0xffffffff) (map (const skin-grey) '(0 0x80 0xff)))
(assert-list-eq "a wash of none leaves a colour, all of it is the wash, and half is between" '(0xff204060 0xffffffff 0xff808080)
	(list (skin-over 0xff204060 0x00ffffff) (skin-over 0xff204060 0xffffffff) (skin-over 0xff000000 0x80ffffff)))
(assert-list-eq "mixed by a part of 1" '(0xff204060 0xffffffff) (list (skin-mix 0xff204060 0xffffff 0.0) (skin-mix 0xff204060 0xffffff 1.0)))
;the tint that a face of a grey takes to be the colour asked for
(assert-true "tinted, the face is the colour asked for, to a step, one lighter than it can be as light as it goes"
	(every (lambda (col face)
		(defq tint (skin-tint (list face 0 0 0 0) col))
		(every (# (<= (abs (- (min face (logand (>>> col %0) 0xff)) (/ (* face (logand (>>> tint %0) 0xff)) 0xff))) 1)) '(16 8 0)))
		'(0xff262a32 0xffc0c0c0 0xffffffff) '(0xa2 0xff 0xa2)))

(defq sk_greys '(0xa2 0xf0 0xd4 0xac 0x98))
(assert-list-eq "a colour no brighter than the face has the greys as they are, a brighter one all of them as much lighter, what is past white as far again darker by half"
	'((0xa2 0xf0 0xd4 0xac 0x98) (0xc0 0xf1 0xfb 0xcb 0xb4) (0xff 0xc2 0xd8 0xf8 0xef) (0xff 0xff 0xff 0xff 0xff))
	(cat (map (# (skin-lit sk_greys %0 :nil)) '(0xffa20000 0xff0000c0 0xff20f020)) (list (skin-lit +skin_flat 0xffffffff :nil))))
(assert-true "a plain face is any colour asked for, all of it, to a step"
	(every (lambda (col)
		(bind '(face & & face1 face2) (defq greys (skin-lit sk_greys col :t)))
		(defq tint (skin-tint greys col))
		(and (= face face1 face2)
			(every (# (<= (abs (- (logand (>>> col %0) 0xff) (/ (* face (logand (>>> tint %0) 0xff)) 0xff))) 1)) '(16 8 0))))
		'(0xff262a32 0xffc0c0c0 0xffffffff 0xff00ff00 0xffff6600 0xffe0a010 0xff000000)))

(defq sk_made 0)
(defun sk-make () (++ sk_made) (list sk_made))
(assert-list-eq "a thing is made the once for its key, and is the same one after" '((1) (1) (2))
	(list (skin-kept :sk_one sk-make) (skin-kept :sk_one sk-make) (skin-kept :sk_two sk-make)))
(each (# (. *skins* :erase %0)) '(:sk_one :sk_two))

;a sheet, its corner as big as its round one and one more, and the shadow round it
(bind '(sk_sheet sk_corner) (skin-made '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 +flag_location_all 0 0 0xff))
(bind '(sk_dark sk_dark_corner) (skin-made '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 +flag_location_all 8 0x80 0xff))
(assert-list-eq "a sheet is two corners and a middle, with a shadow so much more" (list 7 (+ 14 +skin_middle) 15 (+ 30 +skin_middle))
	(list sk_corner (first (. sk_sheet :pref_size)) sk_dark_corner (first (. sk_dark :pref_size))))
(assert-true "the same asked for again is the same one, in another place of a group it is another"
	(and (eql sk_sheet (first (skin-made '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 +flag_location_all 0 0 0xff)))
		(nql sk_sheet (first (skin-made '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 sk_middle 0 0 0xff)))))
;how solid a sheet is at a place of it, of 255
(defun sk-solid (sheet x y)
	(bind '(w h) (. sheet :pref_size))
	(defq stream (memory-stream))
	(pixmap-write (getf sheet +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(defq d (read-blk stream 1000000))
	(logand (>> (get-uint d (+ (- (length d) (* w h 4)) (* 4 (+ (* y w) x)))) 24) 0xff))
(bind '(sk_clear &ignore) (skin-made '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 +flag_location_all 8 0x80 0xc0))
(assert-list-eq "a face that is seen through is as solid as its colour, nothing of the shadow nor of the edge behind it" '(0xc0 0xff)
	(list (sk-solid sk_clear 30 30) (sk-solid sk_dark 30 30)))
(assert-list-eq "its edge is solid, and its shadow is what a solid one's is" (list 0xff 0xff (sk-solid sk_dark 30 3))
	(list (sk-solid sk_clear 30 8) (sk-solid sk_dark 30 8) (sk-solid sk_clear 30 3)))
(assert-true "a window's button is one for each colour, with its sign or not, down or not"
	(and (eql (skin-drop :paper_close 0xffff5f57 :nil :nil) (skin-drop :paper_close 0xffff5f57 :nil :nil))
		(nql (skin-drop :paper_close 0xffff5f57 :nil :nil) (skin-drop :paper_close 0xffff5f57 :t :nil))
		(nql (skin-drop :paper_close 0xffff5f57 :nil :nil) (skin-drop :paper_close 0xff00ff00 :nil :nil))))
;two colours that fall in the one place, one after the other and back
(defq sk_far (+ 0xff102030 +skin_ready_size) sk_had (map (# (skin-ready '(0xa2 0xf0 0xd4 0xac 0x98) 1 6 +flag_location_all 0 0 %0 :nil)) (list 0xff102030 sk_far 0xff102030)))
(assert-list-eq "what is kept to draw with is of the colour asked for, whatever was in its place"
	(map (# (skin-tint '(0xa2 0xf0 0xd4 0xac 0x98) %0)) (list 0xff102030 sk_far 0xff102030)) (map (# (elem-get %0 3)) sk_had))
