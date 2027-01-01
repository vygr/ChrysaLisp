(report-header "Drawing bindings: what each puts in the list of a view, and what each will not take")
;nothing before it, so what it needs and does not import is an error here
(import "./draws.inc")
(import "gui/lisp.inc")

(defq cx_view (View) cx_texture (font-sym-texture (create-font "fonts/OpenSans-Regular.ctf" 11) 'ctx))
(assert-list-eq "a view that has not drawn has no list" '() (draws-ops cx_view))
(defq cx_gave (list (. cx_view :ctx_set_color +argb_red) (. cx_view :ctx_box 1 2 3 4)
	(. cx_view :ctx_filled_box 5 6 7 8) (. cx_view :ctx_blit cx_texture +argb_white 1 1 2 2)
	(. cx_view :ctx_filled_region +view_opaque_region)))
(assert-list-eq "each gives the view, to be asked for more, and is in the list as it was asked, in order, a region of nothing none"
	(list (list :color +argb_red) '(:box 1 2 3 4) '(:filled 5 6 7 8) (list :blit 1 1 2 2 +argb_white 0 0 2 2) :t)
	(push (draws-ops cx_view) (every (# (eql %0 cx_view)) cx_gave)))
(assert-list-eq "a blit of a part of a texture says where in it" '((:blit 1 -2 30 40 0x80ffffff 5 6 30 40))
	(progn (defq cx_part (View)) (. cx_part :ctx_blit cx_texture 0x80ffffff 1 -2 30 40 5 6) (draws-ops cx_part)))

(assert-error "a color that is a str" (. cx_view :ctx_set_color "red") "(ctx-set-color view mth col) wrong_types")
(assert-error "a box short of a side" (. cx_view :ctx_box 1 2 3) "(ctx-box view mth x y w h) wrong_types")
(assert-error "a side that is a str" (. cx_view :ctx_filled_box 1 2 "3" 4) "(ctx-filled-box view mth x y w h) wrong_types")
(assert-error "a region by name" (. cx_view :ctx_filled_region :opaque) "(ctx-filled-region view mth region) wrong_types")
(assert-error "a width that is a str" (. cx_view :ctx_blit cx_texture 0 0 0 "1" 1) "(ctx-blit view mth texture col x y w h [sx sy [sw sh]]) wrong_types")
(assert-error "where across in a texture and not where down" (. cx_view :ctx_blit cx_texture 0 0 0 1 1 5)
	"(ctx-blit view mth texture col x y w h [sx sy [sw sh]]) wrong_types")

;the corners of 6 as they are, what is between stretched from the 32 there
(defun cx-nine (w h)
	(defq view (View))
	(. view :ctx_blit_nine cx_texture +argb_white 3 4 w h 6 32)
	(draws-ops view))
(assert-list-eq "nine parts of a texture, the corners first, fill the box"
	(map (# (list :blit (first %0) (second %0) (third %0) (elem-get %0 3) +argb_white
			(elem-get %0 4) (elem-get %0 5) (elem-get %0 6) (elem-get %0 7)))
		'((3 4 6 6 0 0 6 6) (37 4 6 6 38 0 6 6) (3 28 6 6 0 38 6 6) (37 28 6 6 38 38 6 6)
			(9 4 28 6 6 0 32 6) (9 28 28 6 6 38 32 6) (3 10 6 18 0 6 6 32) (37 10 6 18 38 6 6 32)
			(9 10 28 18 6 6 32 32)))
	(cx-nine 40 30))
(assert-list-eq "a box too small for the corners has the outside of each, and nothing between"
	(map (# (list :blit (first %0) (second %0) 4 3 +argb_white (third %0) (last %0) 4 3)) '((3 4 0 0) (7 4 40 0) (3 7 0 41) (7 7 40 41)))
	(cx-nine 8 6))
(assert-error "nine parts and no middle" (. cx_view :ctx_blit_nine cx_texture 0 0 0 9 9 3)
	"(ctx-blit-nine view mth texture col x y w h corner middle) wrong_types")
