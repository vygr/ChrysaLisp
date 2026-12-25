(report-header "Worlds: the jumps of its levels, of one way and of two, and the levels of a middling stack, that the bot goes on gravel and in the wet")

(import "./worlds.inc")
(import "apps/demos/worlds/look.inc")

(ws-stack-right 3)
(ws-plays '(2 3) '(3 3))

;a jump that sends back is there both ways, each to where the other is, and
;the two are of a colour
(defq ws_pairs 0 ws_singles 0 ws_wrong 0)
(each (lambda ((board &rest &ignore)) (task-slice)
		(defq on (board-on board) colours (look-jumps (elem-get board +board_items)))
		(each (lambda (item colour)
				(when (and colour (/= (elem-get item +item_to) (elem-get item +item_cell)))
					(defq back (elem-get on (elem-get item +item_to)))
					(cond
						((not back) (++ ws_singles))
						((and (= (first back) (first item)) (= (elem-get back +item_to) (elem-get item +item_cell)) (= (elem-get back +item_there) (elem-get item +item_world))
								(eql colour (elem-get colours (find back (elem-get board +board_items))))) (++ ws_pairs))
						((++ ws_wrong)))))
			(elem-get board +board_items) colours))
	(cat (ws-stack 2) (ws-stack 3)))
(assert-list-eq "jumps of one way and of two, none to any other thing" (list :t :t 0) (list (> ws_pairs 0) (> ws_singles 0) ws_wrong))
