(report-header "GUI: (view-room), a view fitted to the screen's room, of its shape")

(import "gui/lisp.inc")

;room for it all: as it is
(assert-eq "room for it" "(854 480)" (str (view-room 854 480 0 100 '(0 0 1920 1080))))
;the width the limit: all of it, the height of the shape, rounded down
(assert-eq "the width the limit, all of it" "(1000 562)" (str (view-room 1706 960 0 100 '(0 0 1000 2000))))
(assert-eq "a frame border round it, all the rest" "(990 556)" (str (view-room 1366 768 10 100 '(0 0 1000 2000))))
;the height the limit: all of it, the width of the shape
(assert-eq "the height the limit, all of it" "(1066 600)" (str (view-room 1706 960 0 100 '(0 0 3000 700))))
;each its own side the limit, never past the room either way
(each (lambda (sw)
		(bind '(w h) (view-room 1706 960 0 100 (list 0 0 sw 3000)))
		(assert-true (cat "width " (str sw) " all of it") (= w sw)))
	'(999 1001 1023 1279 1365))
