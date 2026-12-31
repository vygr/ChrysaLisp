(report-header "GUI: (view-room), a view fitted to the screen's room, of its shape")

(import "gui/lisp.inc")

;as it is; the limit all of it, the other side of the shape, rounded down;
;and where what is round it is more than the screen, no less than one
(assert-list-eq "room for it, the width the limit, a frame border round it, all the rest, the height the limit, and no room at all"
	'((854 480) (1000 562) (990 556) (1066 600) (1 1))
	(list (view-room 854 480 0 100 '(0 0 1920 1080)) (view-room 1706 960 0 100 '(0 0 1000 2000)) (view-room 1366 768 10 100 '(0 0 1000 2000))
		(view-room 1706 960 0 100 '(0 0 3000 700)) (view-room 854 480 200 100 '(0 0 100 50))))
;the side that is the limit is all the room there is, never one short
(assert-list-eq "a width of an odd size, all of it" '(999 1001 1365) (map (# (first (view-room 1706 960 0 100 (list 0 0 %0 3000)))) '(999 1001 1365)))
