(report-header "onslaught: how the bot finds its way over a map")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/onslaught.lisp")

;a map of a battle: a floor the length of it at row 10 with a gap in it at
;20 to 22, another at row 6 over a part of it, 40 to 60, and a ladder of two
;tiles from the one to the other at 45. A man is two tiles wide, and is
;where his left foot is and the row under his feet
(defq land (apply (const cat) (map! (lambda ()
				(defq col (% (!) +map_width) row (/ (!) +map_width))
				(char (cond
						((and (<= 45 col 46) (<= 6 row 9)) +fmap_climb)
						((and (= row 10) (not (<= 20 col 22))) +fmap_stand)
						((and (= row 6) (<= 40 col 60)) +fmap_stand)
						(0)))) '() 0 (* +map_width +map_height)))
	os_left +fkey_left os_right +fkey_right os_up +fkey_up os_down +fkey_down)

(test-cases
	(land-flags 5 10) +fmap_stand
	(land-flags 45 9) +fmap_climb
	(land-flags 5 9) 0
	;off the map is solid
	(map (# (land-flags %0 %1)) '(-1 128 5 5) '(5 5 -1 16)) (map! (const (# +fmap_stand)) '() 0 4)
	;one foot is enough, and a ladder will hold him, but is no floor
	(map (# (if (supported? %0 10) :t)) '(18 19 20 21 22)) '(:t :t :nil :nil :t)
	(list (if (supported? 45 8) :t) (if (solid? 45 8) :t) (if (solid? 45 10) :t)) '(:t :nil :t)
	;he climbs with both feet on it
	(map (# (if (ladder? %0 8) :t)) '(44 45 46)) '(:nil :t :nil)
	(list (bot-toward 0 10) (bot-toward 10 0)) (list os_right os_left)

	;on a floor he walks, off the end of the map he does not
	(bot-moves 5 10) (list (list 4 10 os_left) (list 6 10 os_right))
	(bot-moves 0 10) (list (list 1 10 os_right))
	(bot-moves 126 10) (list (list 125 10 os_left))
	;at the gap he falls to the bottom, or jumps it, a key in a list
	(bot-moves 19 10) (list (list 18 10 os_left) (list 20 16 os_right) (list 22 10 (list os_right)))
	;at a ladder he goes up it, on it down too
	(bot-moves 45 10) (list (list 44 10 os_left) (list 46 10 os_right) (list 45 9 os_up))
	(last (bot-moves 45 8)) (list 45 9 os_down))

;a way from one floor to the other, found back from where it ends: it is gone
;along a move at a time, each one there is, till it says that is it
(defq os_route (bot-route 60 6) os_col 5 os_row 10 os_steps 0 os_keys (list))
(while (and (< (++ os_steps) 200) (list? (defq os_to (some (# (if (eql (str (third %0)) (str (elem-get os_route (+ os_col (* os_row 127))))) %0))
					(bot-moves os_col os_row)))))
	(bind '(os_col os_row os_move) os_to)
	(push os_keys (str os_move)))
(assert-list-eq "the way ends at the goal, a foot on it" '(59 6 :t)
	(list os_col os_row (elem-get os_route (+ os_col (* os_row 127)))))
;5 to 19, over the gap to 22, on to 45, up 4 rows and on to 59, one move each
(assert-eq "and there is none shorter" (+ 14 1 23 4 14) (length os_keys))
(assert-list-eq "a jump and the ladder are of it" '(1 4)
	(list (length (filter (# (starts-with "(" %0)) os_keys)) (length (filter (# (eql %0 (str os_up))) os_keys))))

;the map of the campaign, 16 by 16, all plain but for an enemy at 6 5
(defq os_tiles (map! (# (if (= (!) (+ 6 (* 5 16))) +frm_campain_enemy +frm_campain_forest)) '() 0 256))
(defun os-map (x y &optional back)
	(bot-map (scatter (Lmap) :location (list x y) :back (ifn back '(-1 -1)) :map os_tiles)))
(test-cases
	(os-map 6 5) +fkey_keya
	(list (os-map 5 5) (os-map 7 5) (os-map 6 4) (os-map 6 6)) (list os_right os_left os_down os_up)
	;with only the way back open, that
	(os-map 5 5 '(5 4)) os_up
	;in a corner with no enemy by it, one of the two ways there are
	(if (find (os-map 0 0) (list os_right os_down)) :t) :t
	(map (# (if (enemy-tile? %0) :t)) (list +frm_campain_plague +frm_campain_enemy +frm_campain_player +frm_campain_mountain :nil))
	'(:t :t :nil :nil :nil))

;a key is let go of every other tick, as it is the letting go that is seen
(defun os-keys (tick &rest props)
	(bot-keys (reduce (lambda (state (k v)) (. state :insert k v)) (partition props 2) (Lmap)) tick))
(test-cases
	(list (os-keys 0 :state :title) (os-keys 1 :state :title)) (list +fkey_keya 0)
	(list (os-keys 0 :state :menu :menu +menu_start) (os-keys 0 :state :menu :menu +menu_mode)
		(os-keys 1 :state :menu :menu +menu_start)) (list +fkey_keya os_up 0)
	(list (os-keys 0 :state :hiscore :letter "A") (os-keys 0 :state :hiscore :letter "]")) (list os_right +fkey_keya)
	;a map that is not there yet
	(os-keys 0 :state :map :map '()) 0
	(os-keys 0 :state :battle_won) 0)
