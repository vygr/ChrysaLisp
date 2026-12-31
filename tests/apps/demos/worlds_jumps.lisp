(report-header "Worlds: the levels of a middling stack, that the bot goes on gravel, their jumps, of one way and of two, and where the black ball lives in them")

(import "./worlds.inc")
(import "apps/demos/worlds/look.inc")
(import "apps/demos/worlds/foe.inc")

(ws-plays '(2 3))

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
	(ws-stack 3))
(assert-list-eq "jumps of one way and of two, none to any other thing" (list :t :t 0) (list (> ws_pairs 0) (> ws_singles 0) ws_wrong))

;where the black ball lives: none for a beginner; on a cell with nothing on
;it, some way from the start; and some of them may come across
(defq ws_all (map (const first) (ws-stack 3)) ws_homes (map (# (foe-lair %0 3)) ws_all))
(assert-list-eq "the black ball's homes" '() (ws-amiss
	"none in an easy level" :t (notany (# (foe-lair %0 2)) ws_all)
	"in most of a harder stack" :t (>= (length (filter (const identity) ws_homes)) (/ +board_levels 2))
	"each has nothing on it" :t (every (# (or (not %1) (not (board-used? %0 (second %1))))) ws_all ws_homes)
	"some may come across and some not" :t (< 0 (length (filter (# (foe-super? %0 4)) ws_all)) (length ws_all))
	"none that may in an easier level" :t (notany (# (foe-super? %0 2)) ws_all)))
