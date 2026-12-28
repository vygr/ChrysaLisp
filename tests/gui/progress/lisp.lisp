(report-header "Progress: how much of its trough is done")
;nothing before it, so what it needs and does not import is an error here
(import "gui/progress/lisp.inc")
(import "gui/lisp.inc")
(import "././ctx/draws.inc")

(defq pg_bar (Progress))
(def pg_bar :paper 0xff8040c0 :maximum 200 :value 0)
(. pg_bar :set_bounds 7 9 104 10)
(defun pg-done (value)
	; (pg-done value) -> (x y w h)
	;the box of its paper, what is done
	(def pg_bar :value value)
	(rest (some (# (if (= (first %0) 0xff8040c0) %0)) (draws-filled (draws-of pg_bar)))))

;in a bar 104 wide are 100 pixels, two clear at each end
(assert-list-eq "nothing done" '(2 2 0 6) (pg-done 0))
(assert-list-eq "a half" '(2 2 50 6) (pg-done 100))
(assert-list-eq "a pixel is whole before it is drawn" '(2 2 49 6) (pg-done 99))
(assert-list-eq "all of it, two clear of the far end" '(2 2 100 6) (pg-done 200))
(assert-list-eq "the trough is a shade darker, its edge darker again"
	'((:color 0xff201030) (:box 0 0 104 10) (:color 0xff402060) (:filled 1 1 102 8))
	(slice (draws-of pg_bar) 0 4))

(assert-list-eq "the size it asks for" '(256 10) (. pg_bar :constraint))
(def pg_bar :min_width 30 :min_height 5)
(assert-list-eq "or what it is told, more or less" '(30 5) (. pg_bar :constraint))
