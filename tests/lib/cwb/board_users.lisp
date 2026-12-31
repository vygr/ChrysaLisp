(report-header "Whiteboard users: who made a thing, who a device is, whose an eraser leaves alone")

(import "gui/lisp.inc")
(import "lib/cwb/board.inc")

;Chris: "students could not erase things the teacher or the other student
;had written". The teacher, the presenter, is 0 and has the mouse; touch is
;anybody, 1; a pen or an eraser is a student, each its own, unless the
;teacher made it the teacher's

(defun us-go (board &rest events) (. board :pointers events))
(defun us-users (board) (map (# (elem-get %0 +cwb_user)) (cwb-items (. board :get_doc))))
(defun us-area (board color)
	(defq sum 0.0)
	(cwb-walk (cwb-items (. board :get_doc)) +mat3x2_unity (lambda (shape m)
			(if (= (elem-get shape +cwb_fill) color)
				(setq sum (+ sum (poly-area (poly-union (cwb-mat-paths m (first (cwb-flat shape))) (list) 0)))))))
	sum)

;who a device is
(defq us (Board (cwb-doc 400 300)))
(defun us-is (id kind buttons) (. us :user_of (ptr-event id kind buttons 0 0)))
(defq us_who (list (us-is 0 :mouse 1) (us-is 0x1000003 :touch 1) (us-is 0x2000000 :pen 1) (us-is 0x3000000 :pen 1) (us-is 0x4000000 :eraser 1)))
(. us :appoint (ptr-event 0x3000000 :pen 1 0 0))
(assert-list-eq "the mouse is the teacher's, touch anybody's, each pen a student's, an eraser the teacher's, and so is a pen the teacher makes so, the first still who it was"
	(list +board_teacher +board_anybody +board_first_student (inc +board_first_student) +board_teacher +board_teacher +board_first_student)
	(push us_who (us-is 0x3000000 :pen 1) (us-is 0x2000000 :pen 0)))

;what is drawn says who drew it
(us-go us (ptr-event 0 :mouse 1 20 20)) (us-go us (ptr-event 0 :mouse 1 100 40)) (us-go us (ptr-event 0 :mouse 0 100 40))
(us-go us (ptr-event 0x2000000 :pen 1 20 100)) (us-go us (ptr-event 0x2000000 :pen 1 100 140)) (us-go us (ptr-event 0x2000000 :pen 0 100 140))
(assert-eq "a line of the mouse is the teacher's, a line of the first pen the student's"
	(str (list +board_teacher +board_first_student)) (str (us-users us)))

;an eraser leaves what another made
(defun us-board ()
	;a box of the teacher's on the left, one of the first student's on the right
	(defq doc (cwb-doc 400 300))
	(cwb-add doc (cwb-shape (cwb-d-rect 50 50 150 150) :fill 0xffff0000 :stroke 0))
	(cwb-add doc (cwb-shape (cwb-d-rect 250 50 350 150) :fill 0xff0000ff :stroke 0 :user +board_first_student))
	(defq board (Board doc))
	(def board :rub_mode :bite)
	board)
(defq us (us-board))
(. us :bite (path 100.0 100.0 300.0 100.0) 10.0 :nil +board_first_student)
(assert-list-eq "the first student's eraser drawn through both leaves the teacher's whole and bites the student's own, what is left the student's still" '(10000.0 :t :t)
	(list (us-area us 0xffff0000) (< (us-area us 0xff0000ff) 9000.0)
		(every (# (or (/= (elem-get %0 +cwb_fill) 0xff0000ff) (= (elem-get %0 +cwb_user) +board_first_student)))
			(cwb-items (. us :get_doc)))))
(defq us (us-board))
(. us :bite (path 100.0 100.0 300.0 100.0) 10.0 :nil (inc +board_first_student))
(assert-eq "another student's eraser takes nothing, of the teacher's or the first student's" (str (list 10000.0 10000.0)) (str (list (us-area us 0xffff0000) (us-area us 0xff0000ff))))

;a pen bound to rub out is that pen's user: the first student's pen with
;its barrel button, bound to the eraser by default, leaves the teacher's
;and bites the student's own
(defq us (us-board))
(us-go us (ptr-event 0x2000000 :pen 1 0 0)) (us-go us (ptr-event 0x2000000 :pen 0 0 0))
(us-go us (ptr-event 0x2000000 :pen +button_right 100 100)) (us-go us (ptr-event 0x2000000 :pen +button_right 300 100))
(us-go us (ptr-event 0x2000000 :pen 0 300 100))
(assert-list-eq "a student's pen bound to rub out leaves the teacher's, and bites the student's own" '(10000.0 :t)
	(list (us-area us 0xffff0000) (< (us-area us 0xff0000ff) 9000.0)))

;the eraser device, as a hand moves it, is the teacher's and takes from all
(defq us (us-board))
(us-go us (ptr-event 0x5000000 :eraser 1 100 100)) (us-go us (ptr-event 0x5000000 :eraser 1 300 100))
(us-go us (ptr-event 0x5000000 :eraser 0 300 100))
(assert-true "the eraser takes from the teacher's and the student's" (and (< (us-area us 0xffff0000) 9000.0) (< (us-area us 0xff0000ff) 9000.0)))

;who made a thing is kept in the file
(defq us (us-board) us_out (string-stream (cat "")))
(cwb-save (. us :get_doc) us_out)
(assert-eq "read back, each is who made it" (str (list +board_teacher +board_first_student))
	(str (map (# (elem-get %0 +cwb_user)) (cwb-items (cwb-load (string-stream (str us_out)))))))

;a tap, Chris: "a short tap for select mode toggle is really quick tap. Not
;a press and hold". On a thing it takes it in or out of select mode whatever
;the contact is bound to draw; on nothing it is a dot; held, it is a draw
(defun us-tap (board id kind x y held)
	(. board :tick (get :time board))
	(us-go board (ptr-event id kind 1 x y))
	(. board :tick (+ (get :time board) held))
	(us-go board (ptr-event id kind 0 x y)))
(defq us (us-board))
;strokes soon one after another are not put in a group as a word here
(def us :time 1000000 :auto_group 0)
(us-tap us 0x2000000 :pen 100 100 50000)
(assert-eq "a quick tap of a pen bound to draw on the teacher's box selects it, for the student, and draws nothing" (str (list (list 1) (list) 2))
	(str (list (. us :selected_by +board_first_student) (. us :selected_by +board_teacher) (length (cwb-items (. us :get_doc))))))
(us-tap us 0x2000000 :pen 102 101 50000)
(defq us_picked (list (cat (. us :get_selected))))
(us-tap us 0x2000000 :pen 100 100 50000)
(us-tap us 0x2000000 :pen 300 100 50000)
(push us_picked (cat (. us :get_selected)))
(us-tap us 0 :mouse 100 100 50000)
(def us :mode :select)
(us-go us (ptr-event 0 :mouse 1 300 100)) (us-go us (ptr-event 0 :mouse 1 320 120)) (us-go us (ptr-event 0 :mouse 0 320 120))
(assert-eq "another user's tap does not put down what the student holds, nor does their hand take it, or move it" (str (list (list 1 2) :t))
	(str (list (. us :selected_by +board_first_student) (= (us-area us 0xff0000ff) 10000.0))))
(us-tap us 0x2000000 :pen 100 100 50000)
(push us_picked (cat (. us :get_selected)))
(us-tap us 0x2000000 :pen 100 100 50000)
(assert-list-eq "a second tap takes it out of select mode, a tap on another adds that. In select mode a tap takes one out, and again adds it" '(() (1 2) (2) (2 1))
	(push us_picked (cat (. us :get_selected))))
(us-tap us 0x2000000 :pen 100 100 50000) (us-tap us 0x2000000 :pen 300 100 50000)
(def us :mode :pen)
;what a box takes is the selection of whoever dragged it, as a tap's is:
;another user's tap leaves it alone
(def us :mode :select)
(us-go us (ptr-event 0 :mouse 1 20 20)) (us-go us (ptr-event 0 :mouse 1 380 200)) (us-go us (ptr-event 0 :mouse 0 380 200))
(defq us_box (. us :selected_by +board_teacher))
(us-tap us 0x2000000 :pen 100 100 50000)
(assert-list-eq "a box the teacher drags round both is the teacher's selection, and a student's tap does not put one down" '((1 2) (1 2))
	(list us_box (. us :get_selected)))
(. us :select (list))
(def us :mode :pen)
(us-tap us 0x2000000 :pen 200 250 50000)
(us-tap us 0x2000000 :pen 300 100 400000)
(assert-eq "a tap on nothing is a dot, and so is a press and hold on the student's box, not a select"
	(str (list 4 0)) (str (list (length (cwb-items (. us :get_doc))) (length (. us :get_selected)))))

;two in flight at once, one pushed to the back and one pulled to the front.
;Chris: "pull to front and push to back, by multiple users at the same time,
;so we will have to have 2 inflight layers, back/front and the committed
;layer in the middle"
(defq us (us-board))
(us-go us (ptr-event 0 :mouse +button_right 100 100))
(us-go us (ptr-event 0x1000001 :touch 1 300 100))
(us-go us (ptr-event 0 :mouse +button_right 120 110) (ptr-event 0x1000001 :touch 1 320 110))
(assert-eq "the teacher's box, taken by the right button, is behind; the student's, by a finger, in front, and as they are moved" (str (list :t :nil)) (str (list (if (. us :back? 1) :t :nil) (if (. us :back? 2) :t :nil))))
(defq us_c (Canvas 400 300))
(. us_c :fill 0) (. us :draw_flight us_c (mat3x2) :back)
(defq us_s (memory-stream)) (pixmap-write (getf us_c +canvas_pixmap 0) us_s 32) (stream-seek us_s 0 +from_start)
(defq us_d (read-blk us_s 10000000) us_at (- (length us_d) (* 400 300 4)))
(defun us-px (x y) (get-uint us_d (+ us_at (* 4 (+ x (* y 400))))))
(assert-eq "the flight behind has the box at the back and not the one in front"
	(str (list :t :nil)) (str (list (/= 0 (us-px 140 130)) (/= 0 (us-px 340 130)))))

;the file is the committed layer, and that's that, Chris: a document has no
;layers. It is written as the one list of its items
(defq us_doc (cwb-doc 100 100))
(cwb-add us_doc (cwb-shape (cwb-d-line 0 0 10 10)))
(cwb-add us_doc (cwb-shape (cwb-d-line 5 5 20 20)))
(defq us_out (string-stream (cat "")))
(cwb-save us_doc us_out)
(assert-eq "written, it is version 1, of items, with no layers"
	(str (list :t :t :nil)) (str (list (nempty? (substr (str us_out) ":version 1")) (nempty? (substr (str us_out) ":items"))
			(nempty? (substr (str us_out) ":layers")))))
(defq us_v5 (string-stream (cat "")))
(tree-save us_v5 (. (cwb-out us_doc) :insert :version 5))
(assert-eq "a file of another version is not read" :nil (cwb-load (string-stream (str us_v5))))
