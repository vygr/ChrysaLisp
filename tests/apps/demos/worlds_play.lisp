(report-header "Worlds: every level of a stack gone through by the bot, a ball rolled, however it feels")

(import "apps/demos/worlds/make.inc")
(import "apps/demos/worlds/bot.inc")

;the stack of each grade, made the once
(defq ws_stacks (map! (# (board-stack "first light" (!))) '() 0 (length *board_grades*)))

;the ball itself, tilted, switched and its powers used by the bot, goes the
;way found in every level, however the level feels, each feel in the stacks
;of two grades
(each (lambda (feel ws_feel)
		(test-note ws_feel)
		(each (lambda (grade)
				(assert-list-eq (cat "the bot plays them all in " ws_feel ", grade " (str grade)) (map! (lambda () :t) '() 0 +board_levels)
					(map (lambda (made)
							(task-slice)
							(bot-play (first made) feel (elem-get (elem-get made +made_solved) +solved_route) +double_1))
						(elem-get ws_stacks grade))))
			(list (!) (inc (!)))))
	*feels* '("wood" "water" "gravel" "wet"))
