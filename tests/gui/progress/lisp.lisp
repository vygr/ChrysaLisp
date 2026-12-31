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
(assert-list-eq "nothing done, a pixel is whole before it is drawn, and all of it, two clear of the far end" '((2 2 0 6) (2 2 49 6) (2 2 100 6)) (map (const pg-done) '(0 99 200)))
(assert-list-eq "the trough is a shade darker, its edge darker again"
	'((:color 0xff201030) (:box 0 0 104 10) (:color 0xff402060) (:filled 1 1 102 8))
	(slice (draws-of pg_bar) 0 4))

(def pg_bar :min_width 30 :min_height 5)
(assert-list-eq "the size it is told, less than it asks for" '(30 5) (. pg_bar :constraint))

;one made and drawn before it is told how much there is to do
(defq pg_bar (Progress))
(def pg_bar :paper 0xff8040c0)
(. pg_bar :set_bounds 0 0 104 10)
(assert-list-eq "of a maximum of 0, none is done" '(2 2 0 6) (pg-done 0))
;one in a chart is out of what the chart is
(def (defq pg_chart (View)) :maximum 200)
(. pg_chart :add_child pg_bar)
(assert-list-eq "with none of its own, that of what it is in" '(2 2 50 6) (pg-done 100))
