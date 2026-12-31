(report-header "Items: of a long list only those seen are views")
;nothing before it, so what it needs and does not import is an error here
(import "gui/items/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

(defq it_asked (list))
(defun it-item (index)
	(push it_asked index)
	(def (defq view (View)) :index index :min_width 33 :min_height 10)
	view)
(defun it-took ()
	; (it-took) -> (index ...)
	;those asked for since the last time
	(defq out (sort (cat it_asked) (const -)))
	(clear it_asked)
	out)
(defun it-seen (items)
	; (it-seen items) -> (index ...)
	(sort (map (# (get :index %0)) (. items :children)) (const -)))
(defun it-range (start end)
	(map! (const !) '() start end))

;a thousand of 10 high, in a view of 95
(defq it_view (View) it_list (Items))
(def it_view :paper 0xffffffff)
(. it_view :set_size 50 95)
(. it_view :add_child it_list)
(def it_list :item_fn it-item)
(. it_list :set_count 1000)
(assert-list-eq "the first is asked for, for the height of all, it wants the width of one and the height of them all" '((0) (33 10000)) (list (it-took) (. it_list :constraint)))
(. it_list :set_bounds 0 0 50 10000)
(assert-list-eq "those seen, a part of one is seen, and one it has is not asked for again"
	(list (it-range 0 10) (it-range 1 10)) (list (it-seen it_list) (it-took)))
(. it_list :set_bounds 0 -25 50 10000)
(assert-list-eq "scrolled, those come into sight asked for, those gone let go of"
	(list (it-range 2 12) '(10 11)) (list (it-seen it_list) (it-took)))
(assert-true "each is where its place in the list is, as wide as the list"
	(every (# (eql (str (. %0 :get_bounds)) (str (list 0 (* 10 (get :index %0)) 50 10)))) (. it_list :children)))
(. it_list :set_bounds 0 -9905 50 10000)
(assert-list-eq "at the end, the last and none past it" (list (it-range 990 1000) (it-range 990 1000))
	(list (it-seen it_list) (it-took)))
(. it_list :refresh)
(assert-list-eq "refreshed, all seen are asked for again" (list (it-range 990 1000) (it-range 990 1000))
	(list (it-seen it_list) (it-took)))

;a new count
(. it_list :set_count 3)
(assert-list-eq "a new count lets them all go" '(() () (0 30)) (list (it-seen it_list) (it-took) (. it_list :constraint)))
(. it_list :set_bounds 0 0 50 95)
(defq it_few (it-seen it_list))
(. it_list :set_count 0)
(. it_list :show)
(assert-list-eq "fewer than there is room for, all of them, and none of none" (list (it-range 0 3) '() '(0 0)) (list it_few (it-seen it_list) (. it_list :constraint)))

;solid only of a paper of its own that is, and that is all it draws
(defun it-solid? (paper)
	(if paper (def it_list :paper paper) (undef it_list :paper))
	(if (bits? (. (. it_list :layout) :get_flags) +view_flag_opaque) :t))
(assert-list-eq "solid with a solid paper of its own, not one seen through, nor with none, not one it is on" '(:t :nil :nil) (map (const it-solid?) '(0xff000000 0x80000000 :nil)))
