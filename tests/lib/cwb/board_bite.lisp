(report-header "Whiteboard bite: an eraser that takes out just what it covers, of anything")

(import "gui/lisp.inc")
(import "lib/cwb/board.inc")

(defun bt-board ()
	;a box with a line round it, a line, and a box out of the way
	(defq doc (cwb-doc 400 300))
	(cwb-add doc (cwb-shape (cwb-d-rect 50 50 250 150) :fill 0xffffd070 :stroke 0xff000000 :width 4))
	(cwb-add doc (cwb-shape (cwb-d "M" 20 200 "L" 380 200) :stroke 0xff0000ff :width 6))
	(cwb-add doc (cwb-shape (cwb-d-rect 300 20 380 80) :fill 0xff00ff00 :stroke 0))
	(Board doc))
(defun bt-said (board)
	; what is on it: the id, fill and stroke of each, and of a group what
	; is in it
	(str (map (# (if (cwb-group? %0)
					(list :group (map (# (list (elem-get %0 +cwb_id) (elem-get %0 +cwb_fill) (elem-get %0 +cwb_stroke))) (elem-get %0 +cwb_items)))
					(list (elem-get %0 +cwb_id) (elem-get %0 +cwb_fill) (elem-get %0 +cwb_stroke))))
			(cwb-items (. board :get_doc)))))
(defun bt-area (board color)
	; the area that is filled with a colour
	(defq sum 0.0)
	(cwb-walk (cwb-items (. board :get_doc)) +mat3x2_unity (lambda (shape m)
			(if (= (elem-get shape +cwb_fill) color)
				(setq sum (+ sum (poly-area (poly-union (cwb-mat-paths m (first (cwb-flat shape))) (list) 0)))))))
	sum)
(defun bt-in? (board x y) (if (cwb-hit (. board :get_doc) x y 0) :t :nil))

(defq bt (bt-board))
(def bt :rub_mode :bite)
(defq bt_was (bt-said bt))
(. bt :snapshot)
;an eraser 20 wide drawn down through the box and the line
(. bt :rub_along 150 0 150 280 10.0)
(assert-eq "the box is two things now, what is left of its fill and of its line, no group of them, and the line one, each filled and with no line"
	(str (list (list 4 0xffffd070 0) (list 5 0xff000000 0) (list 6 0xff0000ff 0) (list 3 0xff00ff00 0))) (bt-said bt))
(assert-true "the fill has lost a strip 20 wide and 100 tall, as near as a circle of straight sides is to 20"
	(< 17990.0 (bt-area bt 0xffffd070) 18080.0))
(assert-list-eq "where it went there is neither box nor line, to each side there is, and the line round the box" '(:nil :nil :t :t :t :t :t)
	(map (# (apply (const bt-in?) (cat (list bt) %0))) '((150 100) (150 200) (100 100) (200 100) (60 200) (300 200) (50 100))))
(. bt :undo)
(assert-eq "undo, and they are what they were, a box and a line" bt_was (bt-said bt))

;where nothing is, nothing is done
(defq bt (bt-board))
(def bt :rub_mode :bite)
(defq bt_was (bt-said bt))
(. bt :rub_along 10 270 390 290 5.0)
(assert-eq "an eraser drawn where nothing is bites nothing, and nothing is flat that was not" bt_was (bt-said bt))
(. bt :rub 340 50 2.0)
(assert-true "a small one in the green box does not take it whole, as the other eraser takes a thing that is not a line: it has a small hole"
	(< 4780.0 (bt-area bt 0xff00ff00) 4795.0))

;a dot is a hole
(. bt :rub 100 100 15.0)
(assert-true "a dot of it in the middle of the box is a hole of a circle of 15" (< 19200.0 (bt-area bt 0xffffd070) 19320.0))

;an eraser of a shape
(defq bt (bt-board))
(def bt :rub_mode :bite)
;a cloth 40 by 10 drawn across the box
(. bt :bite (path 100.0 100.0 200.0 100.0) 0.0 (path -20.0 -5.0 20.0 -5.0 20.0 5.0 -20.0 5.0))
(assert-eq "a cloth takes a strip 140 by 10 out of it, to the pixel" 18600.0 (bt-area bt 0xffffd070))

;a thing in a group that is turned, and a group with nothing left
(defq bt (bt-board) bt_doc (. bt :get_doc))
(def bt :rub_mode :bite)
(defq bt_g (cwb-group (list (cwb-shape (cwb-d-rect 300 150 360 190) :fill 0xffff8080 :stroke 0))))
(cwb-set bt_g :m (mat3x2-rot 0.5 330 170))
(cwb-add bt_doc bt_g)
(defq bt_all (bt-area bt 0xffff8080))
(. bt :rub_along 290 170 370 170 5.0)
(assert-true "an eraser drawn through a turned group takes a strip out of the box in it" (< 1500.0 (bt-area bt 0xffff8080) (- bt_all 500.0)))
(assert-true "the group is there, with what is left in it"
	(and (find bt_g (cwb-items bt_doc)) (= 1 (length (elem-get bt_g +cwb_items)))))
(. bt :rub 330 170 60.0)
(assert-true "the group has gone with the last thing in it" (not (find bt_g (cwb-items bt_doc))))

;words
(defq bt (Board (cwb-doc 400 300)))
(def bt :rub_mode :bite)
(cwb-add (. bt :get_doc) (cwb-text {Hello} 50 100 :font_size 40))
(defq bt_ink (elem-get (first (cwb-items (. bt :get_doc))) +cwb_fill) bt_all (bt-area bt bt_ink))
(. bt :rub_along 40 85 200 85 4.0)
(assert-true "words bitten through are the most of them still, as a shape" (and (< (* 0.4 bt_all) (bt-area bt bt_ink) bt_all)
		(nql (elem-get (first (cwb-items (. bt :get_doc))) +cwb_kind) :text)))

;all but a sliver gone: the shape is out of the document, and undo has it back
(defq bt (Board (cwb-doc 400 300)) bt_doc (. bt :get_doc))
(. bt :add (cwb-shape (cwb-d-rect 100 100 120 120) :fill 0xff00ff00 :stroke 0))
(. bt :add (cwb-shape (cwb-d-rect 200 100 220 120) :fill 0xff00ff00 :stroke 0))
(. bt :snapshot)
;an eraser that is a box, that leaves a strip of a tenth by twenty of the first
(. bt :bite (path 110.0 110.0) 1.0 (path -10.0 -15.0 9.9 -15.0 9.9 15.0 -10.0 15.0))
(defq bt_strip (length (cwb-items bt_doc)))
;and of the second a strip of a twenty fifth by twenty, less than one square unit
(. bt :bite (path 210.0 110.0) 1.0 (path -10.0 -15.0 9.96 -15.0 9.96 15.0 -10.0 15.0))
(assert-list-eq "a strip of 2 square units left is a shape still, a sliver of less than one is nothing, the shape has gone from the document" '(2 1)
	(list bt_strip (length (cwb-items bt_doc))))
(. bt :undo)
(assert-eq "and undo has both back, as they were" (str (list (cwb-d-rect 100 100 120 120) (cwb-d-rect 200 100 220 120)))
	(str (map (# (elem-get %0 +cwb_d)) (cwb-items bt_doc))))

;first come first served: what one has hold of is theirs till they let go
(defq bt (Board (cwb-doc 400 300)) bt_doc (. bt :get_doc))
(. bt :add (cwb-shape (cwb-d-rect 100 100 200 200) :fill 0xff00ff00 :stroke 0))
(def bt :mode :select)
(defun bt-go (&rest events) (. bt :pointers events))
(defun bt-at () (map (const n2i) (cwb-bounds (cwb-items bt_doc))))
;a pen takes hold of the box and moves it 10
(bt-go (ptr-event 0x2000001 :pen 1 150 150)) (bt-go (ptr-event 0x2000001 :pen 1 160 150))
;another's finger goes down on it and drags: nothing
(bt-go (ptr-event 0x1000000 :touch 1 150 150)) (bt-go (ptr-event 0x1000000 :touch 1 150 250))
(assert-eq "a pen has moved the box, and another's finger on it, dragged, does nothing to it, and drags no box out" "((110 100 210 200) 0)"
	(str (list (bt-at) (. (get :bands bt) :size))))
;an eraser goes through it as it is held: it is bitten, and what is left is in the hand still, and selected
(. bt :bite (path 100.0 150.0 300.0 150.0) 10.0)
(assert-true "held, the eraser takes its bite out of it: its middle is gone, above and below are there"
	(and (not (cwb-hit bt_doc 160 150 0)) (cwb-hit bt_doc 160 120 0) (cwb-hit bt_doc 160 180 0)))
(assert-eq "it is where it was, and what is left of it is what is selected" "((110 100 210 200) 1 :t)"
	(str (list (bt-at) (length (. bt :get_selected)) (eql (str (. bt :get_selected)) (str (map (# (elem-get %0 +cwb_id)) (cwb-items bt_doc)))))))
;the pen that has it goes on moving it, from where it is, with no jump, the finger still down
(bt-go (ptr-event 0x2000001 :pen 1 180 150))
(assert-eq "the one that has it still has it, what is left of it: moved 20 more it is 20 on" "(130 100 230 200)" (str (bt-at)))
(bt-go (ptr-event 0x1000000 :touch 0 150 250)) (bt-go (ptr-event 0x2000001 :pen 0 180 150))
;an eraser that takes all of what is held: the hand has nothing, and moved it does nothing
(defq bt (Board (cwb-doc 400 300)) bt_doc (. bt :get_doc))
(. bt :add (cwb-shape (cwb-d-rect 100 100 120 120) :fill 0xff00ff00 :stroke 0))
(def bt :mode :select)
(bt-go (ptr-event 0x2000001 :pen 1 110 110))
(. bt :bite (path 110.0 110.0) 40.0)
(bt-go (ptr-event 0x2000001 :pen 1 200 200)) (bt-go (ptr-event 0x2000001 :pen 0 200 200))
(assert-eq "all of it rubbed out of the hand, there is nothing, and no box was dragged out by the hand that had it" "(0 0 0)"
	(str (list (length (cwb-items bt_doc)) (length (. bt :get_selected)) (. (get :bands bt) :size))))
;two fingers turning a thing, and an eraser through it: they go on turning what is left
(defq bt (Board (cwb-doc 400 300)) bt_doc (. bt :get_doc))
(. bt :add (cwb-shape (cwb-d-rect 100 100 200 200) :fill 0xff00ff00 :stroke 0))
(def bt :mode :select)
(bt-go (ptr-event 0x1000000 :touch 1 120 150)) (bt-go (ptr-event 0x1000001 :touch 1 180 150))
(bt-go (ptr-event 0x1000000 :touch 1 120 160)) (bt-go (ptr-event 0x1000001 :touch 1 180 140))
(defq bt_turned (bt-at))
(. bt :bite (path 150.0 60.0 150.0 240.0) 6.0)
(defq bt_bitten (bt-at))
(bt-go (ptr-event 0x1000000 :touch 1 130 160)) (bt-go (ptr-event 0x1000001 :touch 1 190 140))
(assert-eq "two fingers have turned it, the eraser has cut it in two, it has not jumped, and moved 10 on by both fingers it is 10 on, both halves"
	(str (list bt_turned (+ (first bt_turned) 10) (+ (third bt_turned) 10)))
	(str (list bt_bitten (first (bt-at)) (third (bt-at)))))

;the eraser's way is kept as it goes, and one bite of all of it is taken at a tick, or as it lifts: the hand is not kept waiting
(defq bt (Board (cwb-doc 400 300)) bt_doc (. bt :get_doc))
(. bt :add (cwb-shape (cwb-d-rect 100 100 300 200) :fill 0xff00ff00 :stroke 0))
(def bt :mode :eraser)
(defun bt-d () (cwb-get (first (cwb-items bt_doc)) :d))
(defq bt_was (bt-d))
(bt-go (ptr-event 0 :mouse +button_left 150 50)) (bt-go (ptr-event 0 :mouse +button_left 150 150)) (bt-go (ptr-event 0 :mouse +button_left 250 150))
(assert-eq "the eraser has gone down the box and along it, nothing is rubbed out yet, and its way is kept, three places, and its reach, three times the width the board draws with"
	"(:t 6 9.00000)" (str (list (eql bt_was (bt-d)) (length (first (. (get :rub_todo bt) :find 0))) (second (. (get :rub_todo bt) :find 0)))))
(. bt :tick 1000)
(assert-list-eq "at the tick the bite is taken, of all the way at once: down and along are both gone, the rest is there, and no way is kept" '(:nil :nil :t :nil)
	(cat (map (# (bt-in? bt (first %0) (second %0))) '((150 120) (200 150) (280 120))) (list (. (get :rub_todo bt) :find 0))))
(bt-go (ptr-event 0 :mouse +button_left 250 250)) (bt-go (ptr-event 0 :mouse 0 250 250))
(defq bt_lifted (bt-in? bt 250 180))
(. bt :undo)
(assert-list-eq "the rest of its way is bitten as it lifts, with no tick, and it is all one step, undone it is the box" '(:nil :t)
	(list bt_lifted (eql bt_was (bt-d))))
;a long line of many points is thinned before it is bitten: what is left has far fewer points than what it was drawn with
(defq bt (Board (cwb-doc 1200 600)) bt_doc (. bt :get_doc) bt_pts (list))
(each! (# (push bt_pts (+ 100.0 (* 0.9 (n2q (!)))) (+ 300.0 (* 100.0 (sin (* 0.05 (n2q (!)))))))) '() 0 1000)
(. bt :add (cwb-shape (board-pen-d bt_pts) :width 3 :kind :pen))
(defq bt_n (/ (length (first (second (cwb-flat (first (cwb-items bt_doc)))))) 2))
(. bt :bite (path 500.0 100.0 500.0 500.0) 8.0)
(defq bt_m (reduce (# (+ %0 (/ (length %1) 2))) (first (cwb-flat (first (cwb-items bt_doc)))) 0))
(assert-true "a line of a thousand points is drawn with nearly eight thousand, and bitten what is left has little more than half of them" (and (> bt_n 5000) (< bt_m (/ (* bt_n 6) 10))))
(assert-true "it is cut where the eraser went and there each side" (and (not (cwb-hit bt_doc 500 (+ 300 (n2i (* 100.0 (sin (* 0.05 444.0))))) 1)) (cwb-hit bt_doc 300 (+ 300 (n2i (* 100.0 (sin (* 0.05 222.2))))) 2)))

;a turned thing bitten keeps its turn: what is left is in its own space,
;with its matrix, so it lies as it did and its handles are turned as it is
(defq bt_doc (cwb-doc 400 300) bt_box (cwb-shape (cwb-d-rect -60 -20 60 20) :fill 0xff0070ff :stroke 0))
(cwb-set bt_box :m (mat3x2-mul (mat3x2-translate 200 150) (mat3x2-rot 0.5)))
(cwb-add bt_doc bt_box)
(defq bt_t (Board bt_doc) bt_m (elem-get bt_box +cwb_m))
(def bt_t :rub_mode :bite)
(. bt_t :rub_along 200 0 200 300 6.0)
(defq bt_left (cwb-items (. bt_t :get_doc)))
(assert-list-eq "bitten through, it is one thing of two rings, its turn kept, and lies either side of the bite" '(1 2 :t (:t :t :nil))
	(list (length bt_left) (length (first (cwb-flat (first bt_left)))) (eql (str (elem-get (first bt_left) +cwb_m)) (str bt_m))
		(map (# (bt-in? bt_t (first %0) (second %0))) '((160 130) (240 170) (200 150)))))
