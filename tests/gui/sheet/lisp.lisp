(report-header "Sheet: what it scrolls made to fit it, as wide as it is and as long as its rows")
;nothing before it, so what it needs and does not import is an error here
(import "gui/sheet/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

(defun sh-sheet (high)
	; (sh-sheet high) -> sheet
	;a sheet over rows that want 30 by high
	(ui-window sh_window ()
		(ui-sheet sh_sheet ()
			(ui-backdrop sh_rows (:min_width 30 :min_height high))))
	sh_sheet)
(defun sh-laid (sheet w h)
	; (sh-laid sheet w h) -> ((view_w view_h) (x y w h))
	;the room it has for what it scrolls, and where that is
	(.-> sheet (:constrain :t) (:change 0 0 w h :t))
	(list (. sheet :view_size) (. (get :child sheet) :get_bounds)))

(defq sh_long (sh-sheet 500))
(bind '((sh_vw sh_vh) sh_bounds) (sh-laid sh_long 200 100))
(assert-list-eq "the slider's width is not what it scrolls'" (list (- 200 (first (. (get :vslider sh_long) :get_size))) 100)
	(list sh_vw sh_vh))
(assert-list-eq "its rows as wide as there is room for, and as long as they are" (list 0 0 sh_vw 500) sh_bounds)
(assert-list-eq "a new size of the sheet, a new width of them" (list 0 0 (+ sh_vw 100) 500) (second (sh-laid sh_long 300 100)))
(assert-list-eq "and its slider goes as far as the last of them" '(400 100)
	(progn (sh-laid sh_long 200 100) (map (# (get %0 (get :vslider sh_long))) '(:maximum :portion))))
(def (get :vslider sh_long) :value 9999)
(assert-list-eq "moved past the end, it is at the end" (list 0 -400 sh_vw 500) (second (sh-laid sh_long 200 100)))

(defq sh_short (sh-sheet 40))
(assert-list-eq "rows shorter than it, no longer than they are" (list 0 0 sh_vw 40) (second (sh-laid sh_short 200 100)))
(assert-eq "with nowhere to scroll" 0 (get :maximum (get :vslider sh_short)))

;rows in what it scrolls: that is as long as the rows, or the sheet if it is longer
(defun sh-behind (high)
	(ui-window sh_window ()
		(ui-sheet sh_sheet ()
			(ui-backdrop sh_page (:paper 0)
				(ui-backdrop sh_rows (:min_width 30 :min_height high)))))
	(def sh_sheet :rows sh_rows)
	(defq out (second (sh-laid sh_sheet 200 100)))
	(list out (. sh_rows :get_size)))
(assert-list-eq "rows in a page longer than it, the page as long as they are"
	(list (list 0 0 sh_vw 500) (list sh_vw 500)) (sh-behind 500))
(assert-list-eq "and shorter, the page all of the sheet" (list (list 0 0 sh_vw 100) (list sh_vw 40)) (sh-behind 40))
