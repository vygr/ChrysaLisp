(report-header "Drawing bindings: what each puts in the list of a view, and what each will not take")
;nothing before it, so what it needs and does not import is an error here
(import "./draws.inc")
(import "gui/lisp.inc")

(defq cx_view (View) cx_texture (font-sym-texture (create-font "fonts/OpenSans-Regular.ctf" 11) 'ctx))
(assert-list-eq "a view that has not drawn has no list" '() (draws-ops cx_view))
(assert-true "each gives the view, to be asked for more"
	(every (# (eql %0 cx_view)) (list (. cx_view :ctx_set_color +argb_red) (. cx_view :ctx_box 1 2 3 4)
		(. cx_view :ctx_filled_box 5 6 7 8) (. cx_view :ctx_blit cx_texture +argb_white 1 1 2 2)
		(. cx_view :ctx_filled_region +view_opaque_region))))
(assert-list-eq "each is in the list as it was asked, in order, a region of nothing none"
	(list (list :color +argb_red) '(:box 1 2 3 4) '(:filled 5 6 7 8) (list :blit 1 1 2 2 +argb_white 0 0 2 2))
	(draws-ops cx_view))
(assert-list-eq "a blit of a part of a texture says where in it" '((:blit 1 -2 30 40 0x80ffffff 5 6 30 40))
	(progn (defq cx_part (View)) (. cx_part :ctx_blit cx_texture 0x80ffffff 1 -2 30 40 5 6) (draws-ops cx_part)))

(assert-error "a color that is a str" (. cx_view :ctx_set_color "red") "(ctx-set-color view mth col) wrong_types")
(assert-error "a box short of a side" (. cx_view :ctx_box 1 2 3) "(ctx-box view mth x y w h) wrong_types")
(assert-error "a side that is a str" (. cx_view :ctx_filled_box 1 2 "3" 4) "(ctx-filled-box view mth x y w h) wrong_types")
(assert-error "a region by name" (. cx_view :ctx_filled_region :opaque) "(ctx-filled-region view mth region) wrong_types")
(assert-error "a width that is a str" (. cx_view :ctx_blit cx_texture 0 0 0 "1" 1) "(ctx-blit view mth texture col x y w h [sx sy]) wrong_types")
(assert-error "where across in a texture and not where down" (. cx_view :ctx_blit cx_texture 0 0 0 1 1 5)
	"(ctx-blit view mth texture col x y w h [sx sy]) wrong_types")
(assert-eq "none of those is in the list" 4 (length (draws-ops cx_view)))
