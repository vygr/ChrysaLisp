(report-header "Worlds: the levels of a stack made of its name, each with a way through both its worlds, and the solver's answers on boards that are known")

(import "./worlds.inc")
(import "apps/demos/worlds/asked.inc")
(import "apps/demos/worlds/look.inc")

;five cells in a row, the ball at one end and the hole at the other; of
;two ways as short it is the one that rolls first
(assert-eq "a row is rolled along" "EEEE" (ws-steps (ws-board 5 1 0 4 '() 0)))
(assert-eq "a wall of the world not seen lets it by" "EEEE" (ws-steps (ws-board 5 1 0 4 '() 0 (list 1 +go_east +side_dark))))
(defq ws_trap (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 0)))
(assert-eq "a trap is gone by in the other world" "ExEEE" (ws-steps ws_trap))
(assert-eq "and not in its own" "-" (ws-steps ws_trap :nil +seek_alone))
(assert-eq "a trap in each, a switch between them" "xEExEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark)) 0)))
(assert-eq "two side by side, by a switch onto the first" "xExEEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 2 +side_dark)) 0)))
(assert-eq "an enemy is no way through" "-" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_enemy 2 +side_both)) 0)))
(assert-eq "but may be dodged" "EEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_enemy 2 +side_both)) 0) :nil +seek_dodge))

;speed is had in the dark, used in the light, over a gap taken at a run
(defq ws_gap (board-item +trick_gap 3 +side_both) ws_speed (board-item +trick_speed 1 +side_dark :nil 1)
	ws_leap (ws-dark (ws-board 6 1 0 5 (list ws_speed ws_gap) 0)) ws_blown (ws-board 6 1 0 5 (list ws_speed ws_gap (board-item +trick_wind 2 +side_dark +go_west)) 0))
(assert-eq "a gap with no speed" "-" (ws-steps (ws-board 6 1 0 5 (list ws_gap) 0)))
(defq ws_glued (# (ws-dark (ws-board 6 1 0 5 (list ws_speed ws_gap (board-item +trick_glue 2 %0)) 0))))
(assert-eq "glue before a gap is no place for a run" "-" (ws-steps (ws_glued +side_both)))
(assert-eq "in the one world only, it is made in the other" "ExEEE" (ws-steps (ws_glued +side_light)))
(assert-eq "glue lets a ball by" "EEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_glue 2 +side_both)) 0)))
(assert-true "at a crawl" (progn
	;how many steps a tilt takes to go two cells, with and without
	(defq took (lambda (items)
		(defq try (Roll (ws-board 5 1 0 4 items 0) (first *feels*)) n 0)
		(while (< (first (. try :place)) (const (n2d 2.5))) (++ n) (. try :step +roll_dt +double_1 +double_0))
		n))
	(> (took (list (board-item +trick_glue 1 +side_light))) (* 2 (took '())))))
(assert-eq "a wind against it is gone through" "EEEE" (ws-steps (ws-board 5 1 0 4 (list (board-item +trick_wind 2 +side_light +go_west)) 0)))
(assert-eq "speed taken in the dark" 5 (length (ws-steps ws_leap)))
(assert-eq "a wind against the run in the dark, so back to the light for it" 6 (length (ws-steps ws_blown)))
(assert-eq "no run at it from a stand next to it" "-" (ws-steps (ws-board 3 1 0 2 (list (board-item +trick_gap 1 +side_both)) 0) (nums 0 +side_light 1 0 0 0 0 0)))
(assert-eq "weight goes through a weak wall" "EE"
	(ws-steps (ws-board 3 1 0 2 '() 0 (list 0 +go_east (bit-mask +side_both +side_weak))) (nums 0 +side_light 0 1 0 0 0 0)))

;what the ball weighs, 1, 0 or -1: a pad that has no uses takes hold there
;and then, and each a step, no further than either end
(defq ws_weak (bit-mask +side_both +side_weak) ws_weighs (# (board-item %0 %1 +side_both :nil %2))
	ws_door (# (ws-board 6 1 0 5 (cat %0 (list (board-item +trick_trapdoor 3 +side_both))) 0)))
(assert-list-eq "a step heavier, or lighter, and no more" '(1 1 0 -1 -1) (progn
	(defq play (board-start ws_trap))
	(map (# (elem-get (play-weigh play %0) +play_weight)) (list +trick_heavy +trick_heavy +trick_light +trick_light +trick_light))))
(assert-list-eq "a use of one by a ball that is so already is wasted" '(:t :t :nil 1) (progn
	(defq try (Roll (ws-board 5 1 0 4 '() 0) (first *feels*)))
	(elem-set (. try :play) 0 0)
	(elem-set (get :play try) (play-power +trick_heavy) 2)
	(list (. try :use +trick_heavy) (. try :use +trick_heavy) (. try :use +trick_heavy) (. try :weight))))
(assert-list-eq "a trapdoor bears a ball that is light, by a use or by the pad" '("-" "EEEEE" "EEEEE" "-")
	(map (# (ws-steps (ws_door %0))) (list '() (list (ws_weighs +trick_light 1 1)) (list (ws_weighs +trick_light 1 0)) (list (ws_weighs +trick_light 1 0) (ws_weighs +trick_heavy 2 0)))))
(assert-list-eq "a cracked wall is broken by a pad that takes hold, and not once it is undone" '("EEEE" "-")
	(map (# (ws-steps (ws-board 5 1 0 4 %0 0 (list 2 +go_east ws_weak)))) (list (list (ws_weighs +trick_heavy 1 0)) (list (ws_weighs +trick_heavy 1 0) (ws_weighs +trick_light 2 0)))))
(assert-list-eq "a bridge and a spring have no heavy ball, a tunnel no light one" '(("EEEE" "-" "EEEE") ("EEEE" "-" "EEEE") ("EEEE" "EEEE" "-"))
	(map (lambda (trick) (map (lambda (pads) (ws-steps (ws-board 6 1 0 5 (cat pads (list (board-item trick 2 +side_both :nil 0 3 +side_light))) 0 (list 2 +go_east +side_both))))
			(list '() (list (ws_weighs +trick_heavy 1 0)) (list (ws_weighs +trick_light 1 0)))))
		(list +trick_bridge +trick_spring +trick_tunnel)))
(assert-list-eq "the bot does each, with the real ball" '(:t :t :t) (map (# (bot-play %0 (first *feels*) (first (board-solve %0 (board-start %0)))))
	(list (ws_door (list (ws_weighs +trick_light 1 1))) (ws_door (list (ws_weighs +trick_light 1 0))) (ws-board 5 1 0 4 (list (ws_weighs +trick_heavy 1 1)) 0 (list 2 +go_east ws_weak)))))
(assert-true "a heavy ball is slower to get going, a light one quicker" (progn
	(defq far (map (lambda (weight)
			(defq try (Roll (ws-board 5 1 0 4 '() 0) (first *feels*)))
			(elem-set (get :play try) +play_weight weight)
			(times 60 (. try :step +roll_dt +double_1 +double_0))
			(first (. try :place))) '(1 0 -1)))
	(< (first far) (second far) (third far))))
(assert-list-eq "a pad works the once, and that is kept with the try" '(1 1 1) (progn
	(defq board (ws-board 5 1 0 4 (list (ws_weighs +trick_speed 2 1)) 0) try (Roll board (first *feels*)) more (Roll board (first *feels*))
		used (lambda (try) (each (# (times 420 (. try :step +roll_dt %0 +double_0))) (list +double_1/2 (neg +double_1/2) +double_1/2)) (. try :uses +trick_speed))
		one (used try))
	(. more :resume (. try :kept))
	(list one (length (. try :spent)) (used more))))

;a long furnace is no way for a light ball, a use of a weight or a balloon
;before it is; and what a ball weighs is how soon it is hot, on any floor
(defq ws_hot (lambda (long &rest pads) (ws-board 7 1 0 6 (cat pads (map! (# (board-item +trick_furnace %0 +side_both :nil long)) (list '(2 3 4 5)) 0 long)) 0)))
(assert-list-eq "a light ball goes through a short furnace, a long one only as it is" '("EEEEEE" "-" "EEEEEE" "EEEEEE")
	(map (const ws-steps) (list (ws_hot 3 (ws_weighs +trick_light 1 0)) (ws_hot 4 (ws_weighs +trick_light 1 0)) (ws_hot 4 (ws_weighs +trick_light 1 1)) (ws_hot 4))))
(assert-eq "a use of a weight before a long furnace" :t (bot-play (ws_hot 4 (ws_weighs +trick_heavy 0 1)) (first *feels*) '(1 1 1 1 1 1)))
(assert-list-eq "a light ball that goes on is melted in a long one on every floor, and in a short one on none" '(:t :t)
	(map (lambda (long want)
		(every (lambda (feel)
			(defq board (ws_hot long) try (Roll board feel) bot (Bot board try '(1 1 1 1 1 1)) out :nil)
			(elem-set (get :play try) +play_weight -1)
			(until out (bind '(x z) (. bot :lean)) (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt)))
			(eql want (eql out :t))) *feels*)) '(3 4) '(:t :nil)))
(assert-list-eq "a crusher is stopped by a heavy ball, that is then as it was, and crushes any other" '((:t :nil 0) (:nil :t 0) (:nil :t -1))
	(map (lambda (weight)
		(defq try (Roll (ws-board 5 1 0 4 (list (board-item +trick_crusher 2 +side_light +go_east)) 0) (first *feels*)) said (list))
		(elem-set (get :play try) +play_weight weight)
		;in its middle as it is open, and there as it shuts
		(elem-set (get :place try) 0 (+ +double_2 +double_1/2))
		(until (or (find +said_braced said) (find +said_lost said) (> (get :clock try) +double_4)) (setq said (. try :step +roll_dt +double_0 +double_0)))
		(list (if (find +said_braced said) :t) (if (find +said_lost said) :t) (. try :weight))) '(1 0 -1)))

;a wall across the row, gone past by a jump, in one world or into the other
(defq ws_across (list 2 +go_east +side_both))
(assert-eq "a jump to another cell" "EEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_light)) 0 ws_across)))
(assert-eq "a jump there and into the other world, past a trap of this one" "EEE"
	(ws-steps (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_dark) (board-item +trick_trap 3 +side_light)) 0 ws_across))))
(assert-eq "a jump onto a trap is no way" "-"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_both :nil 0 3 +side_dark) (board-item +trick_trap 3 +side_dark)) 0 ws_across)))
(assert-eq "two jumps to each other do not go round" "EEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_light) (board-item +trick_jump 3 +side_light :nil 0 2 +side_light)) 0 ws_across)))

;switches run out, and more are had; the state of play is what is asked of
(assert-eq "one switch is enough for one trap" "ExEEE" (ws-steps (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1))))
(defq ws_one (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark)) 1))
(assert-eq "and not for two" "-" (ws-steps ws_one))
(assert-eq "one that fills them is" "xEExEE"
	(ws-steps (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_light) (board-item +trick_trap 3 +side_dark) (board-item +trick_fill 2 +side_dark)) 1)))
(defq ws_tunnel (list (board-item +trick_tunnel 2 +side_light :nil 0 4 +side_light) (board-item +trick_tunnel 4 +side_light :nil 0 2 +side_light)))
(assert-eq "a tunnel goes by a wall" "EEEE" (ws-steps (ws-board 7 1 0 6 ws_tunnel 0 ws_across)))
(assert-eq "of the other world, only from there" "EExEE"
	(ws-steps (ws-board 7 1 0 6 (map (# (elem-set (cat %0) +item_world +side_dark)) (list (first ws_tunnel))) 1 ws_across)))
(defq ws_bridge (map (# (elem-set (cat %0) +item_trick +trick_bridge)) ws_tunnel))
(assert-eq "and so does a bridge" "EEEE" (ws-steps (ws-board 7 1 0 6 ws_bridge 0 ws_across)))
(assert-eq "a spring flings it over a wall" "EEEE"
	(ws-steps (ws-board 7 1 0 6 (list (board-item +trick_spring 2 +side_light +go_east 0 4 +side_light)) 0 ws_across)))
(assert-eq "and is not to be come back by" "-"
	(ws-steps (ws-board 7 1 6 0 (list (board-item +trick_spring 2 +side_light +go_east 0 4 +side_light)) 0 ws_across)))
(assert-eq "a jump to where it is, in the other world, is a switch for none" "EEEE"
	(ws-steps (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_jump 1 +side_light :nil 0 1 +side_dark) (board-item +trick_trap 2 +side_light)) 1))))
(assert-true "a try with a switch left is not lost" (not (board-lost? (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1)) (nums 1 +side_light 0 0 0 1 0 0))))
(assert-true "with it wasted, it is" (board-lost? (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 1 +side_light 0 0 0 0 0 0)))
(assert-true "past the trap, it is not" (not (board-lost? (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 3 +side_light 0 0 0 0 0 0))))
(assert-eq "the states with no way are counted" 0 (elem-get (board-solve ws_leap (board-start ws_leap) +seek_all) +solved_stuck))
(assert-true "a use that can be wasted for good leaves some" (> (elem-get (board-solve ws_one (board-start ws_one) +seek_all) +solved_stuck) 0))
;the shortest way, by the fewest states there are to look at, is that with all
;of them found
(assert-true "the short search has the way the long one has"
	(every (# (eql (str (first (board-solve %0 (board-start %0)))) (str (first (board-solve %0 (board-start %0) +seek_all)))))
		(cat (list ws_leap ws_one) (map (const first) (ws-stack 1)))))

(each (const ws-stack-right) (list 0 1 2))
(assert-list-eq "the first level of all is the same in both worlds, and no other is" (list :t :nil :nil :nil)
	(map! (# (if (board-alike? (first %0)) :t)) (list (cat (slice (ws-stack 0) 0 3) (ws-stack 1))) 0 4))
(assert-list-eq "a grade past the last is the last" (board-plan (dec (length *board_grades*)) 3) (board-plan 99 3))

;what is not done right is not let by: a gap with no speed, and a trap
(defun ws-roll (board want)
	; (ws-roll board want) -> :nil | said
	;a ball rolled east at a full tilt for ten seconds, the first said that
	;is wanted
	(defq try (Roll board (first *feels*)) out :nil)
	(times 1200 (unless out (setq out (some (# (if (find %0 want) %0)) (. try :step +roll_dt +double_1 +double_0)))))
	out)
(assert-eq "a ball rolled along a row goes in the hole" +said_won (ws-roll (ws-board 5 1 0 4 '() 0) (list +said_won +said_lost)))
;the hole is open in one world, and has a lid on it in the other, and there is no
;switch of worlds on that, so the way has it before
(assert-eq "the ball goes over the lid of a hole" :nil (ws-roll (ws-dark (ws-board 5 1 0 4 '() 0)) (list +said_won +said_lost)))
(assert-eq "a switch is a step of the way, and not the last where that would be shorter" "EEExE" (ws-steps (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_trap 1 +side_dark) (board-item +trick_trap 3 +side_dark)) 0 (list 2 +go_east +side_dark)))))
(assert-list-eq "there is no switch on the lid, and one beside it" '(:nil :t) (progn
	(defq try (Roll (ws-dark (ws-board 5 1 0 4 '() 0)) (first *feels*)))
	(times 600 (. try :step +roll_dt +double_1 +double_0))
	(times 240 (. try :step +roll_dt +double_0 +double_0))
	(map (# (elem-set (get :place try) 0 (n2d %0)) (. try :switch)) '(4.5 3.5))))
(assert-list-eq "with no switch left on a lid there is no way, and with one there is, off it" '(:t :nil) (map (lambda (flips)
	(defq board (ws-dark (ws-board 5 1 0 4 '() 1)))
	(board-lost? board (elem-set (elem-set (board-start board) +play_cell 4) +play_flips flips))) '(0 1)))
(assert-list-eq "a wall holds the ball in its own world, not in the other, and one of steel in both" (list +said_won :nil :nil :nil)
	(map (lambda ((side flip))
			(defq try (Roll (ws-board 5 1 0 4 '() 0 (list 1 +go_east side)) (first *feels*)) out :nil)
			(if flip (. try :switch))
			(times 1200 (unless out (setq out (some (# (if (= %0 +said_won) %0)) (. try :step +roll_dt +double_1 +double_0)))))
			out)
		(list (list +side_dark :nil) (list +side_dark :t) (list (bit-mask +side_light +side_dark +side_steel) :nil) (list (bit-mask +side_light +side_dark +side_steel) :t))))
(assert-eq "a gap with no speed is fallen in" +said_lost (ws-roll (ws-board 5 1 0 4 (list (board-item +trick_gap 2 +side_both)) 0) (list +said_won +said_lost)))
(assert-eq "a trap ends a try" +said_lost (ws-roll ws_trap (list +said_won +said_lost)))
(defun ws-time (board feel)
	; (ws-time board feel) -> num
	;how many steps a ball takes to roll east into the hole at a full tilt,
	;-1 not in thirty seconds
	(defq try (Roll board feel) out -1)
	(times 3600 (and (= out -1) (find +said_won (. try :step +roll_dt +double_1 +double_0)) (setq out (!))))
	out)
(defq ws_wind (lambda (way) (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_light way) (board-item +trick_wind 3 +side_light way)) 0)))
(assert-list-eq "a wind speeds what goes with it and slows what goes against it, and lets it by" (map (lambda (&ignore) :t) *feels*)
	(map (lambda (feel)
			(bind '(with none against) (map (# (ws-time %0 feel)) (list (ws_wind +go_east) (ws-board 6 1 0 5 '() 0) (ws_wind +go_west))))
			(if (< 0 with none against) :t (list with none against))) *feels*))
(assert-list-eq "a wind blows a ball its way with no tilt" (list "N" "E" "S" "W")
	(map (lambda (way)
			(defq try (Roll (ws-board 3 3 4 0 (list (board-item +trick_wind 4 +side_light way)) 0) (first *feels*)))
			(times 60 (. try :step +roll_dt +double_0 +double_0))
			(bind '(x & z) (. try :place))
			(setq x (n2i (* (- x (const (n2d 1.5))) (const (n2d 100)))) z (n2i (* (- z (const (n2d 1.5))) (const (n2d 100)))))
			(cond ((< z 0 ) (if (= x 0) "N" "?")) ((> z 0) (if (= x 0) "S" "?")) ((> x 0) "E") ((< x 0) "W") ("none")))
		(list +go_north +go_east +go_south +go_west)))
(assert-list-eq "a run at a gap with a wind against it does not clear it" (map (lambda (&ignore) +said_lost) *feels*)
	(map (lambda (feel)
			(defq try (Roll (ws-board 6 1 0 5 (list (board-item +trick_speed 1 +side_light :nil 1) (board-item +trick_wind 2 +side_light +go_west) (board-item +trick_gap 3 +side_both)) 0) feel) out :nil)
			(times 3600 (unless out
				(if (> (. try :uses +trick_speed) 0) (. try :use +trick_speed))
				(setq out (some (# (if (find %0 (list +said_won +said_lost)) %0)) (. try :step +roll_dt +double_1 +double_0)))))
			out) *feels*))
(defq ws_throw (# (ws-board 5 5 %0 24 (list (board-item +trick_wind %0 +side_light %1) (board-item +trick_gap (cell-by 5 %1 %0) +side_both)) 0)))
(assert-list-eq "an arrow before a pit throws the ball over it, whatever its tilt, with no power" '(2 2 2 2 2 2 2 2)
	(map (lambda ((lean way))
			(defq try (Roll (ws_throw 12 way) (first *feels*)) to (cell-by 5 way (cell-by 5 way 12)) said (list))
			(times 90 (each (# (push said %0)) (. try :step +roll_dt (n2d (* lean (elem-get '(0 1 0 -1) way))) (n2d (* lean (elem-get '(-1 0 1 0) way))))))
			(+ (if (find +said_leapt said) 1 0) (if (and (= (. try :cell) to) (not (find +said_lost said))) 1 0)))
		(list (list 0 +go_north) (list 0 +go_east) (list 0 +go_south) (list 0 +go_west) (list -1 +go_north) (list -1 +go_east) (list -1 +go_south) (list -1 +go_west))))
(assert-eq "not in the other world" +said_lost (ws-roll (ws-board 5 1 0 4 (list (board-item +trick_wind 1 +side_dark +go_east) (board-item +trick_gap 2 +side_both)) 0) (list +said_lost +said_won)))
(assert-eq "it is a way for the solver, with no speed" "EEEE"
	(ws-steps (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_light +go_east) (board-item +trick_gap 3 +side_both)) 0)))
(assert-eq "but by a switch where its world is not the one it is in" "EExEE"
	(ws-steps (ws-dark (ws-board 6 1 0 5 (list (board-item +trick_wind 2 +side_dark +go_east) (board-item +trick_gap 3 +side_both)) 0))))
(defq ws_out (lambda (items)
	;how fast the ball is, along the row, as it comes out of a tunnel
	(defq try (Roll (ws-board 7 1 0 6 (cat ws_tunnel items) 0 ws_across) (first *feels*)))
	(until (find +said_jumped (. try :step +roll_dt +double_1 +double_0)))
	(list (. try :cell) (first (. try :vel)))))
(assert-true "the ball rolls out of a tunnel on the way it went in" (progn (bind '(cell fast) (ws_out '())) (and (= cell 4) (> fast +double_0))))
(assert-list-eq "but not at a trap" (list 4 +double_0) (ws_out (list (board-item +trick_trap 5 +side_light))))
(assert-list-eq "each spring made is by a wall of its world, and flings the way it points, two cells or three" (list :t :t)
	(progn
		(defq flings 0 right :t)
		(each (lambda (made)
				(defq board (first made) w (first board))
				(each (lambda ((trick cell world way uses to there))
						(when (= trick +trick_spring)
							(++ flings)
							(defq on (cell-by w way (cell-by w way cell)))
							(unless (and (= world there) (wall-stops? (elem-get board +board_walls) cell way world) (or (= to on) (= to (cell-by w way on))))
								(setq right :nil))))
					(elem-get board +board_items)))
			(cat (ws-stack 1 "alpha") (ws-stack 2 "bravo")))
		(list (> flings 1) right)))
(assert-list-eq "each flipper made has a clear run of its world, three cells or more, to where it bats to" (list :t :t)
	(progn
		(defq bats 0 right :t)
		(each (lambda (made)
				(defq board (first made) w (first board) walls (elem-get board +board_walls))
				(each (lambda ((trick cell world way uses to there))
						(when (= trick +trick_flipper)
							(++ bats)
							(defq n 0 at cell)
							(while (and (< n 6) (/= at to) (not (wall-stops? walls at way world))) (++ n) (setq at (cell-by w way at)))
							(unless (and (= at to) (>= n 3) (= world there)) (setq right :nil))))
					(elem-get board +board_items)))
			(cat (ws-stack 1 "alpha") (ws-stack 2 "bravo")))
		(list (> bats 5) right)))
(assert-list-eq "its bat goes up at once, and back" (list +double_0 +double_0 +double_1 +double_0)
	(map (# (bat-swung (list 5 +double_1) (first %0) (second %0)))
		(map (# (list (first %0) (n2d (second %0)))) '((4 1.06) (5 0.5) (5 1.06) (5 2.0)))))
;a crusher is floor to the solver, and to a ball that goes in as it opens;
;one in it as it shuts is lost, and one that comes to it shut is held off
(defq ws_crusher (ws-board 5 1 0 4 (list (board-item +trick_crusher 2 +side_light +go_east)) 0) ws_in (+ +double_2 +double_1/2))
(assert-eq "a crusher is gone through" "EEEE" (ws-steps ws_crusher))
(defun ws-crush (at secs lean)
	; (ws-crush at secs lean) -> (lost x)
	;the ball put so far along the row, and the box leant for so long: is it
	;lost, and where it is
	(defq try (Roll ws_crusher (first *feels*)) lost :nil)
	(set try :clock (- +crush_every (* +crush_every (/ (n2d (% (* 2 7) 10)) +double_10))))
	(elem-set (. try :place) 0 at)
	(times (n2i (/ secs +roll_dt)) (unless lost (setq lost (find +said_lost (. try :step +roll_dt lean +double_0)))))
	(list (if lost :t) (first (. try :place))))
(assert-list-eq "a ball in one as it shuts is lost, and one by it is not" '(:t :nil)
	(list (first (ws-crush ws_in +double_3 +double_0)) (first (ws-crush (- ws_in +double_1) +double_3 +double_0))))
(assert-true "one that comes to it shut is held off till it opens" (progn
	(bind '(lost x) (ws-crush (const (n2d 1.2)) (const (n2d 2.9)) (const (n2d 0.12))))
	(and (not lost) (< x (const (n2d 2.2))))))
(assert-true "one switched on to it is not crushed" (progn
	(defq try (Roll (elem-set (cat ws_crusher) +board_world +side_dark) (first *feels*)) lost :nil)
	(elem-set (. try :place) 0 ws_in)
	(. try :switch)
	(times 1000 (if (find +said_lost (. try :step +roll_dt +double_0 +double_0)) (setq lost :t)))
	(not lost)))
(assert-eq "the bot waits for it, from any time of it" 12 (length (filter (lambda (i)
	(defq try (Roll ws_crusher (first *feels*)) bot (Bot ws_crusher try (list 1 1 1 1)) out :nil)
	(set try :clock (* (n2d i) (const (n2d 0.3))))
	(until out (bind '(x z) (. bot :lean)) (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt)))
	(eql out :t)) (map! (const !) '() 0 12))))
(defq ws_laser (ws-board 5 1 0 4 (list (board-item +trick_laser 2 +side_light +go_east)) 0))
(assert-list-eq "a ball is burnt in a beam that is lit, not by it, nor in one that is out" '(:t :nil :nil)
	(map (lambda ((at secs))
			(defq try (Roll ws_laser (first *feels*)))
			;so far into the round of that one
			(set try :clock (- (+ (n2d secs) +laser_every) (timed-at 2 +double_0 +laser_every)))
			(elem-set (. try :place) 0 (n2d at))
			(if (find +said_lost (. try :step +roll_dt +double_0 +double_0)) :t))
		'((2.5 2.5) (2.1 2.5) (2.5 1.0))))
(defq ws_furnace (ws-board 6 1 0 5 (list (board-item +trick_furnace 1 +side_light) (board-item +trick_furnace 2 +side_light) (board-item +trick_furnace 3 +side_light)) 0))
(assert-eq "a furnace is gone through" "EEEEE" (ws-steps ws_furnace))
(defun ws-heat (board lean secs)
	; (ws-heat board lean secs) -> (lost heat most)
	;the ball put in the furnace and leant for so long: did it melt, how hot
	;it is then, and how hot it was at the most
	(defq try (Roll board (first *feels*)) lost :nil most +double_0)
	(elem-set (. try :place) 0 (+ +double_1 +double_1/2))
	(times (n2i (* (n2d secs) (const (n2d +roll_rate))))
		(unless lost (setq lost (find +said_lost (. try :step +roll_dt (n2d lean) +double_0)) most (max most (. try :heat)))))
	(list (if lost :t) (. try :heat) most))
(assert-true "a ball that hangs about in a furnace melts, no sooner than it should" (progn
	(and (first (ws-heat ws_furnace 0 4.6)) (not (first (ws-heat ws_furnace 0 4.3))))))
(assert-true "one that keeps rolling is hot, and cools once it is out" (progn
	(bind '(lost heat most) (ws-heat ws_furnace 0.8 8))
	(and (not lost) (= heat +double_0) (> most +double_1/10))))
(assert-list-eq "one is not hot in the other world" (list :nil +double_0 +double_0)
	(ws-heat (elem-set (cat ws_furnace) +board_world +side_dark) 0 7))
(assert-list-eq "each furnace made is of two cells or more, one next to another in the one world" (list :t :t)
	(progn
		(defq many 0 right :t)
		(each (lambda (made)
				(defq board (first made) w (first board) hot (filter (# (= (first %0) +trick_furnace)) (elem-get board +board_items)))
				(each (lambda ((& cell world &ignore))
						(++ many)
						(unless (some (# (and (= world (elem-get %0 +item_world)) (find (abs (- cell (elem-get %0 +item_cell))) (list 1 w)))) hot) (setq right :nil)))
					hot))
			(cat (ws-stack 2 "alpha") (ws-stack 3 "bravo")))
		(list (> many 5) right)))
;a slope and a chute are floor to the solver, and end no try: they pull at
;the ball, and what it rolls off into does
(defun ws-lean (trick way)
	; (ws-lean trick way) -> board
	;a passage along the top of a board of two rows, two cells of it leaning,
	;and a pit below the first of those, open to it
	(defq board (ws-board 6 2 0 5 (list (board-item trick 2 +side_light way) (board-item trick 3 +side_light way) (board-item +trick_gap 8 +side_both)) 0))
	(each (# (wall-set (elem-get board +board_walls) 6 %0 +go_south (if (= %0 2) 0 +side_both))) '(0 1 2 3 4 5))
	board)
(defun ws-leant (board cell lean_x lean_z secs)
	; (ws-leant board cell lean_x lean_z secs) -> :t | cell
	;the ball put on a cell and leant for so long: :t if it was lost, or the
	;cell it is in then
	(defq try (Roll board (first *feels*)) lost :nil)
	(bind '(x & z) (roll-at 6 cell))
	(elem-set (. try :place) 0 x)
	(elem-set (. try :place) 2 z)
	(times (n2i (* (n2d secs) (const (n2d +roll_rate))))
		(unless lost (setq lost (find +said_lost (. try :step +roll_dt (n2d lean_x) (n2d lean_z))))))
	(if lost :t (. try :cell)))
(assert-eq "a slope is gone along" "EEEEE" (ws-steps (ws-lean +trick_slope +go_south)))
(assert-list-eq "a ball whose middle is over a pit is on its lip, and is tipped in, with no tilt or half of one back" '(:nil :t :t :t)
	(cat (map (lambda (z)
			(defq try (Roll (ws-lean +trick_slope +go_south) (first *feels*)))
			(elem-set (. try :place) 0 (first (roll-at 6 2)))
			(elem-set (. try :place) 2 z)
			(if (. try :lip?) :t :nil)) (list (const (n2d 0.95)) (const (n2d 1.05))))
		(map (lambda (lean) (eql :t (ws-leant (ws-lean +trick_slope +go_south) 2 0 lean 3))) '(0 -0.5))))
(assert-list-eq "a switch or a pick up on the lip of a pit is no leap" '(:nil :nil) (progn
	(defq ws_pit (ws-lean +trick_slope +go_south) play (elem-set (board-start ws_pit) +play_cell 8))
	(map (# (third (first (bot-cells ws_pit play (list %0) +double_0)))) (list +go_flip +go_here))))
(assert-eq "a ball left on a slope rolls off it into the pit" :t (ws-leant (ws-lean +trick_slope +go_south) 2 0 0 4))
(assert-eq "one that is leant against it stays" 2 (ws-leant (ws-lean +trick_slope +go_south) 2 0 -0.8 4))
(assert-eq "it goes in a second and a third, if it is let go" :t (ws-leant (ws-lean +trick_slope +go_south) 2 0 0 1.3))
(assert-eq "it is gone along with two keys held, one along it and one against it" 3 (ws-leant (ws-lean +trick_slope +go_south) 2 1 -1 0.8))
(assert-eq "it leans in its own world alone" 2 (ws-leant (elem-set (ws-lean +trick_slope +go_south) +board_world +side_dark) 2 0 0 4))
(assert-true "a slope with nothing by it ends no try" (nql :t (ws-leant (ws-lean +trick_slope +go_south) 3 0 0 4)))
(defun ws-ramp (feel from lean foot tenths)
	; (ws-ramp feel from lean foot tenths) -> (x speed)
	;a ball put so many hundredths of a cell along a passage, a chute of two
	;cells its third and fourth, leant so on it and so past it for so many
	;tenths of a second: how far it is then, hundredths, and the most of the
	;speed of a whole tilt it had come to down it, hundredths
	(defq try (Roll (ws-board 9 1 0 8 (list (board-item +trick_chute 2 +side_light +go_east) (board-item +trick_chute 3 +side_light +go_east)) 0) (elem-get *feels* feel))
		at (. try :place) most +double_0 hundred (* +double_10 +double_10))
	(elem-set at 0 (/ (n2d from) hundred))
	(times (* tenths 12)
		(. try :step +roll_dt (n2d (if (>= (first at) +double_4) foot lean)) +double_0)
		(setq most (max most (/ (first (. try :vel)) (. try :top)))))
	(list (n2i (* hundred (first at))) (n2i (* hundred most))))
(assert-true "a chute takes a ball to its full speed with no tilt, and on over the edge of what is past its foot" (progn
	(bind '(x most) (ws-ramp 0 242 0 0 30)) (and (> x 500) (<= 95 most 100))))
(assert-list-eq "one that is braked at its foot, or on ice on it too, is stopped there" '(:t :t)
	(map (lambda ((feel lean)) (every (# (< (first (ws-ramp feel 242 lean -1 %0)) 500)) '(10 12 14 16 18 20))) '((0 0) (3 -0.5))))
(assert-list-eq "a whole tilt climbs one, slowly, and less does not" '(:t :t :t)
	(list (> (first (ws-ramp 0 430 -1 -1 20)) 240) (< (first (ws-ramp 0 430 -1 -1 40)) 240) (> (first (ws-ramp 0 430 -0.7 -0.7 60)) 300)))
(assert-true "a ball let go on a chute runs down it" (>= (ws-leant (ws-lean +trick_chute +go_east) 3 0 0 2) 4))
(assert-list-eq "a chute goes up to its top, and down to the floor" (list +double_0 :t +double_0)
	(list (chute-high +double_0 +double_2) (> (chute-high +chute_rise +double_2) (chute-high +double_1 +double_2)) (chute-high +double_2 +double_2)))
(assert-list-eq "a slope and a chute have a floor, whole triangles, in their own world alone" '((0 :t 0) (0 :t 0))
	(map (lambda (trick)
			(defq board (ws-lean trick (if (= trick +trick_slope) +go_south +go_east)) there (length (shape-slopes board +side_light)))
			(list (% there 27) (> there 0) (length (shape-slopes board +side_dark))))
		(list +trick_slope +trick_chute)))
(assert-list-eq "each slope and chute made is of two cells or more that lean the one way, in one world" (list :t :t :t)
	(progn
		(defq slopes 0 chutes 0 right :t)
		(each (lambda (made)
				(defq board (first made) w (first board) leant (filter (# (<= +trick_slope (first %0) +trick_chute)) (elem-get board +board_items)))
				(each (lambda ((trick cell world way &ignore))
						(if (= trick +trick_slope) (++ slopes) (++ chutes))
						(unless (some (# (and (= trick (first %0)) (= world (elem-get %0 +item_world)) (= way (elem-get %0 +item_way)) (find (abs (- cell (elem-get %0 +item_cell))) (list 1 w)))) leant) (setq right :nil)))
					leant))
			(cat (ws-stack 2 "alpha") (ws-stack 2 "bravo")))
		(list (> slopes 20) (> chutes 4) right)))
(assert-eq "the bot waits for a laser, from any time of it" 12 (length (filter (lambda (i)
	(defq try (Roll ws_laser (first *feels*)) bot (Bot ws_laser try (list 1 1 1 1)) out :nil)
	(set try :clock (* (n2d i) (const (n2d 0.3))))
	(until out (bind '(x z) (. bot :lean)) (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt)))
	(eql out :t)) (map! (const !) '() 0 12))))
(assert-list-eq "each crusher and laser made is where its world lets the ball by, a crusher with a wall down both sides" (list :t :t)
	(progn
		(defq many 0 right :t)
		(each (lambda (made)
				(defq board (first made) walls (elem-get board +board_walls))
				(each (lambda ((trick cell world way &ignore))
						(when (<= +trick_crusher trick +trick_laser)
							(++ many)
							(unless (and (or (= trick +trick_laser) (and (wall-stops? walls cell (way-right way) world) (wall-stops? walls cell (way-left way) world)))
									(not (wall-stops? walls cell way world)) (not (wall-stops? walls cell (way-back way) world)))
								(setq right :nil))))
					(elem-get board +board_items)))
			(cat (ws-stack 2 "alpha") (ws-stack 2 "bravo")))
		(list (> many 5) right)))
(assert-list-eq "a ball sent elsewhere knows what sent it, with nothing where it has come to" (list +trick_jump +trick_spring +trick_flipper)
	(map (lambda (trick)
			(defq try (Roll (ws-board 7 1 0 6 (list (board-item trick 2 +side_light +go_east 0 4 +side_light)) 0) (first *feels*)) sent :nil)
			(times 1000 (unless sent (if (find +said_jumped (. try :step +roll_dt +double_1/2 +double_0)) (setq sent (. try :sent)))))
			sent)
		(list +trick_jump +trick_spring +trick_flipper)))
(assert-true "it rolls on off a bridge" (progn
	(defq ws_tunnel ws_bridge)
	(bind '(cell fast) (ws_out '())) (and (= cell 4) (> fast +double_0))))
(assert-eq "a jump is taken" +said_jumped
	(ws-roll (ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_light :nil 0 3 +side_dark)) 0 ws_across) (list +said_jumped)))
(assert-true "a feel that goes slower is slower" (< (. (Roll ws_trap (elem-get *feels* +feels_water)) :top) (. (Roll ws_trap (elem-get *feels* +feels_wood)) :top)))
(assert-eq "a name makes the one stack" (str (board-stack "First  Light")) (str (ws-stack 0)))
(assert-true "and another name another" (nql (str (first (board-stack "worlds"))) (str (first (ws-stack 0)))))

;a board not done: closed as it is, and not if what is yet to come may join
;the two sides of its wall, but then not if they are of no one group
(assert-list-eq "what may be joined yet is not taken for closed" (list :nil :t :nil)
	(map (# (board-open? (ws-board 5 1 0 4 '() 0 ws_across) %0)) (list :nil (nums 0 0 0 0 0) (nums 0 0 0 1 1))))
(assert-eq "what may have a way through, by its walls, is not one that has none, and one shut in both worlds is" (list :t :nil :t)
	(map (const board-open?) (list (first (elem-get (ws-stack 1) 4)) (ws-board 5 1 0 4 '() 0 ws_across)
		;but a jump goes by it, that is come upon by a switch
		(ws-board 5 1 0 4 (list (board-item +trick_jump 2 +side_dark :nil 0 3 +side_dark)) 0 ws_across))))

;what a child is asked for, and its answers, as strings
(defq ws_stack (ws-stack 1) ws_made (elem-get ws_stack 6) ws_level (asked-done (ask-level 3 "first light" 1 6)))
(assert-list-eq "an answer has the number of what was asked for" (list +want_level 3) (list (getf ws_level +answer_want) (getf ws_level +answer_num)))
(defun ws-flat (made)
	; (ws-flat made) -> str
	;a level made as text, a list of numbers and a vector of them the same
	(bind '(board (route &rest solved) switched) made)
	(str (map (# (if (num? %0) %0 (map (# (if (num? %0) %0 (map (const identity) %0))) %0))) board) (map (const identity) route) solved switched))
(assert-eq "a level a child makes is that of the stack" (ws-flat ws_made) (ws-flat (second (answer-level ws_level))))
(assert-eq "and so is its first" (ws-flat (first ws_stack)) (ws-flat (second (answer-level (asked-done (ask-level 3 "first light" 1 0))))))
;a level is known again by its mark, and no other has it
(assert-eq "a level made again has the same mark" (board-mark (first (first ws_stack))) (board-mark (first (second (answer-level (asked-done (ask-level 3 "first light" 1 0)))))))
(assert-eq "and each of a stack its own" +board_levels (length (usort (map (# (board-mark (first %0))) ws_stack) (const -))))
;the hole is one of the cells furthest across the board from the start, for
;no name near it
(assert-list-eq "no hole is near its start" '()
	(filter (lambda (name)
			(some (lambda ((from to &ignore))
					(defq w (elem-get (board-plan 4 0) +plan_span) apart (# (+ (abs (- (% %0 w) (% %1 w))) (abs (- (/ %0 w) (/ %1 w))))))
					(> (length (filter (# (> (apart %0 from) (apart to from))) (map! (const !) '() 0 (* w w)))) (/ (* w w) 5)))
				(stack-plan name 4)))
		'("albert" "bravo" "flynn" "first light")))
(defq ws_way (answer-way (asked-done (ask-solve 4 (first ws_made) (board-start (first ws_made))))))
(assert-true "a child's way through is one" (and (not (first ws_way)) (eql :t (ws-replay (first ws_made) (second ws_way)))))
(assert-list-eq "a try that is lost is, and has no way" (list :t :nil)
	(answer-way (asked-done (ask-solve 4 (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) (nums 1 +side_light 0 0 0 0 0 0)))))

;a wall and the box's edge are seen from the side as well as from over: the
;upright faces of a level one cell deep with a wall across it, by the way
;they face, each where it is
(import "apps/demos/worlds/shape.inc")
;the looks of a stack's levels: never one twice in a level, nor in the next,
;nor again till all have been; but a new player's first is the box
(each (lambda (grade)
		(defq ws_looks (map! (# (board-looks "first light" grade (!) 12)) '() 0 +board_levels) ws_from (if (= grade 0) 1 0))
		(assert-true (cat "grade " (str grade) ", the two worlds of a level never look the same")
			(not (some! (# (= (first %0) (second %0))) (list ws_looks) :t ws_from -1)))
		(assert-true (cat "grade " (str grade) ", nor as those of the level before")
			(every (# (notany (lambda (look) (find look %1)) %0)) (slice ws_looks ws_from -2) (slice ws_looks (inc ws_from) -1)))
		;as they are dealt, a new player's first level the one look
		(defq ws_dealt (reduce (const cat) ws_looks (list)) ws_dealt (if (= grade 0) (rest ws_dealt) ws_dealt))
		(assert-list-eq (cat "grade " (str grade) ", none comes again till all have been, and again") (list 12 (- (length ws_dealt) 12))
			(map (lambda (from) (length (reduce! (# (if (find %1 %0) %0 (push %0 %1))) (list ws_dealt) (list) from (min (+ from 12) (length ws_dealt))))) '(0 12))))
	'(0 1 2 3 4))
(assert-list-eq "a new player's first level is the box, both of its worlds" '(0 0) (board-looks "albert" 0 0 12))

;the arrows of a slope are over its floor, all of each, at its ends too,
;where the floor comes up from nothing and is not flat: each corner and the
;middle of every triangle of brass, above the floor there
(defun ws-triangles (mesh skin)
	; (ws-triangles mesh skin) -> ((a b c) ...)
	;those of a mesh of a skin, their corners (x y z)
	(filter (const identity) (map! (lambda ()
			(defq at (* (!) 27))
			(if (= (n2i (elem-get mesh (+ at 6))) skin)
				(map (# (map! (const n2d) (list mesh) (+ at (* %0 9)) (+ at (* %0 9) 3))) '(0 1 2)))) '() 0 (/ (length mesh) 27))))
(defun ws-floor-high (floor x z)
	; (ws-floor-high floor x z) -> y
	;how high the highest of some triangles is there, far down if none is
	(reduce (lambda (high ((ax ay az) (bx by bz) (cx cy cz)))
			(defq area (- (* (- bx ax) (- cz az)) (* (- cx ax) (- bz az))))
			(when (/= area +double_0)
				(defq v (/ (- (* (- x ax) (- cz az)) (* (- cx ax) (- z az))) area) w (/ (- (* (- bx ax) (- z az)) (* (- x ax) (- bz az))) area) y (+ ay (* v (- by ay)) (* w (- cy ay))))
				(and (>= v +double_0) (>= w +double_0) (<= (+ v w) +double_1) (setq high (max high y))))
			high) floor (const (n2d -1000))))
(assert-list-eq "the arrows of a slope and a chute are over their floor" '(:t :t) (map (lambda (trick)
		(defq mesh (shape-slopes (ws-lean trick (if (= trick +trick_slope) +go_south +go_east)) +side_light) floor (ws-triangles mesh +skin_floor) brass (ws-triangles mesh +skin_gold))
		(and (nempty? brass) (every (lambda (corners)
				(every (lambda ((x y z)) (> y (ws-floor-high floor x z)))
					(cat corners (list (map (# (/ (+ %0 %1 %2) +double_3)) (first corners) (second corners) (third corners))))))
			brass)))
	(list +trick_slope +trick_chute)))

;the lamps of each world of a level are on posts that are there in it, and
;no two of them near; the two worlds have not the same ones, but where they
;are the same themselves; and one world's are out before the other's are lit
(import "apps/demos/worlds/look.inc")
(assert-true "a lamp is on a post of its world, inside the box, away from the others" (every (lambda (made)
		(defq board (first made) w (first board) walls (elem-get board +board_walls))
		(every (lambda (world)
				(defq lamps (map (# (map (const n2i) %0)) (look-lamps board world)))
				(and (< 0 (length lamps) 9)
					(every (lambda ((x z))
							(and (< 0 x w) (< 0 z w)
								(or (wall-stops? walls (+ (* z w) x) +go_north world) (wall-stops? walls (+ (* z w) x) +go_west world)
									(wall-stops? walls (+ (* (dec z) w) x -1) +go_south world) (wall-stops? walls (+ (* (dec z) w) x -1) +go_east world))
								(= 1 (length (filter (lambda ((ox oz)) (< (+ (* (- x ox) (- x ox)) (* (- z oz) (- z oz))) 8)) lamps)))))
						lamps)))
			(list +side_light +side_dark)))
	(ws-stack 1)))
(assert-true "each world has its own" (every (# (nql (str (look-lamps (first %0) +side_light)) (str (look-lamps (first %0) +side_dark)))) (ws-stack 1)))
(defq ws_same (first (first (board-stack "albert" 0))))
(assert-eq "but where the two are the same" (str (look-lamps ws_same +side_light)) (str (look-lamps ws_same +side_dark)))
(defq ws_lamps (elem-set (elem-set (fill (list) (inc +level_lamps) :nil) +level_lamps '((:day) (:night))) +level_alike :nil))
(assert-eq "by day the light world's" (str (list '(:day) +double_1)) (str (look-lamps-lit ws_lamps +double_0)))
(assert-eq "by night the dark world's" (str (list '(:night) +double_1)) (str (look-lamps-lit ws_lamps +double_1)))
(assert-eq "half way none" +double_0 (second (look-lamps-lit ws_lamps +double_1/2)))
(assert-eq "and all along where they are the same" (str (list '(:day) +double_1)) (str (look-lamps-lit (elem-set ws_lamps +level_alike :t) +double_1/2)))

;a magnet lets go of no ball in its own world, however fast it came, and
;does nothing in the other
(defq ws_magnet (# (ws-board 6 1 0 5 (list (board-item +trick_magnet 3 %0)) 0)))
(assert-eq "there is no way by a magnet in both worlds" "-" (ws-steps (ws_magnet +side_both)))
(assert-eq "one in the one world is a switch more" 6 (length (ws-steps (ws-dark (ws_magnet +side_light)))))
(assert-eq "and none if it is in the other" "EEEEE" (ws-steps (ws_magnet +side_dark)))
(defq ws_held (lambda (feel fast)
	;the cell a ball leant along the row is on in the end, is it held, and
	;where it is once it has been to the other world
	(defq try (Roll (elem-set (ws_magnet +side_light) +board_items (list (board-item +trick_speed 1 +side_light :nil 1) (board-item +trick_magnet 3 +side_light))) feel) used (not fast))
	(times 1200
		(or used (setq used (. try :use +trick_speed)))
		(. try :step +roll_dt +double_1 +double_0))
	(defq was (list (. try :cell) (. try :held?)))
	(. try :switch)
	(times 1200 (. try :step +roll_dt +double_1 +double_0))
	(cat was (list (. try :cell) (. try :held?)))))
(assert-list-eq "a magnet holds the ball, fast or slow, whatever it rolls on, till a switch" '()
	(reduce (lambda (out feel) (reduce (lambda (out fast) (defq got (ws_held feel fast)) (if (eql (str got) (str (list 3 :t 5 :nil))) out (push out got))) (list :t :nil) out)) *feels* (list)))

;a row of them, one in the one world and the next in the other: each switch
;that has one let go is to the world of the next, so it takes as many as
;there are, and with one too few there is no way
(defq ws_row (# (ws-board 7 1 0 6 (map! (# (board-item +trick_magnet %0 (if (= (% (!) 2) 0) +side_light +side_dark))) (list '(2 3 4))) %0)))
(assert-list-eq "a row of three magnets takes three switches, and no fewer will do" '(9 9 1)
	(map (# (length (ws-steps (ws-dark (ws_row %0))))) '(0 3 2)))
(assert-true "some levels have a row of magnets, each next to one in the other world" (some (lambda (made)
		(defq board (first made) w (first board) all (filter (# (= (first %0) +trick_magnet)) (elem-get board +board_items))
			by (lambda (item) (filter (# (and (/= (third %0) (third item)) (= 1 (+ (abs (- (% (second %0) w) (% (second item) w))) (abs (- (/ (second %0) w) (/ (second item) w))))))) all)))
		(some (# (= (length (by %0)) 2)) all))
	(ws-stack 2)))

;water: it goes the way the box is tilted, comes back as it is not, and is
;still again; and it takes a ball at rest along a run, never across it, and
;only in a level that has some
(assert-list-eq "which ways the cells of a passage and of a square are open" '(1 1 1 3 3 3 3)
	(cat (map! (# (roll-open (elem-get (ws-board 3 1 0 2 '() 0) +board_walls) (!) +side_light)) '() 0 3)
		(map! (# (roll-open (elem-get (ws-board 2 2 0 3 '() 0) +board_walls) (!) +side_light)) '() 0 4)))
(assert-list-eq "water goes with a tilt, however hard, comes back, and is still" '(:t :t :t :t) (progn
	(defq try (Roll (ws-board 5 1 0 4 '() 0) (elem-get *feels* +feels_water)) more (Roll (ws-board 5 1 0 4 '() 0) (elem-get *feels* +feels_water))
		ws_tilt (lambda (try secs lean) (times (* secs +roll_rate) (. try :slosh +roll_dt (n2d lean) +double_0)) (cat (get :wash try))))
	(bind '(gone &ignore) (ws_tilt try 1 1))
	(defq hard (ws_tilt more 1 9))
	(bind '(& & back &ignore) (ws_tilt try 1 0))
	(bind '(left & slow &ignore) (ws_tilt try 12 0))
	(list (> gone +double_1/4) (< (abs (- gone (first hard))) (const (n2d 0.002))) (< back +double_0) (< (+ (abs left) (abs slow)) (const (n2d 0.02))))))
(assert-list-eq "how far the water of a cell can run, to the walls" '((0 4 0 0) (0 1 0 1))
	(list (roll-run (elem-get (ws-board 5 1 0 4 '() 0) +board_walls) 5 2 +side_light) (roll-run (elem-get (ws-board 2 2 0 3 '() 0) +board_walls) 2 3 +side_light)))
(assert-list-eq "it heaps up at the end it comes to, as much less at the one it goes from, and across a passage too" '(:t :t :t :t) (progn
	(defq run '(0 4 0 0) at (lambda (x z) (roll-heap run (n2d x) (n2d z))))
	(bind '((west north) (mid &ignore) (east south)) (list (at 0 0) (roll-heap run (const (n2d 2.5)) +double_1/2) (at 5 1)))
	(list (= mid +double_0) (= east (neg west)) (> east south) (= south (neg north)))))
(assert-list-eq "a ball in it is deeper where it has heaped up, in none of it not" '(:t :t :t) (map (lambda ((feel cell more?))
		(defq try (Roll (ws-board 5 1 cell 2 '() 0) (elem-get *feels* feel)))
		(elem-set (get :wash try) 0 +double_1)
		(more? (. try :deep) +double_0))
	(list (list +feels_water 4 >) (list +feels_water 0 <) (list +feels_wood 4 =))))
;a run of three rows down one side of a board, a passage open to its foot, and
;a room open to neither: with it all the way south the foot gives some to the
;passage, the more the nearer, the room has what it had, and there is as much
(assert-list-eq "a passage open to the foot of a run has some of what heaps up there" '(:t :t :t :t)
	(progn
		(defq more (map (const second) (roll-share (elem-get (ws-board 3 3 0 8 '() 0
				(list 0 +go_east +side_both) (list 3 +go_east +side_both) (list 4 +go_south +side_both) (list 5 +go_south +side_both)) +board_walls) 3 3 +side_light))
			sum (reduce (const +) more +double_0))
		(list (< (elem-get more 6) +double_0) (> (elem-get more 7) (elem-get more 8) +double_0)
			(every (# (= (elem-get more %0) +double_0)) '(1 2 4 5)) (< (abs sum) +double_1/10))))
;its top: the middle of a side between two cells that are open to each other
;is as high in the one as in the other, so there is no step in it, and there
;is none over a pit
(defun ws-tops (board)
	; (ws-tops board) -> (steps corners)
	(defq w (first board) walls (elem-get board +board_walls) tops (Fmap 101) steps 0 corners (partition (nums-convert (shape-water board +side_light) (doubles)) 9))
	(each (lambda (tri)
			(defq cell (+ (* (n2i (/ (reduce (# (+ %0 (third %1))) tri +double_0) +double_3)) w) (n2i (/ (reduce (# (+ %0 (first %1))) tri +double_0) +double_3))))
			(each (lambda ((x & z & & & east south &))
					(when (and (= x (floor x)) (= (- z (floor z)) +double_1/2) (not (wall-stops? walls cell (if (= (n2i x) (% cell w)) +go_west +go_east) +side_light)))
						(defq key (+ (* (n2i (* z +double_2)) 100) (n2i x)) was (. tops :find key))
						(if was (if (> (+ (abs (- (first was) east)) (abs (- (second was) south))) (const (n2d 0.0005))) (++ steps)) (. tops :insert key (list east south)))))
				tri))
		(partition corners 3))
	(list steps (length corners)))
(assert-list-eq "the water's top goes from cell to cell with no step in it" (list 0 (+ (* 5 24) (* 48 4 6)) 0)
	(cat (ws-tops (ws-board 6 1 0 5 '() 0)) (list (reduce (# (+ %0 (first (ws-tops (first %1))))) (ws-stack 2) 0))))
;a cell shut all round keeps its water however
;the box is tilted, at the walls' faces, even as it swings back past where it
;would come to rest: it was dry to its middle by a passage that was full
(assert-true "the water of a cell shut in is never dry" (progn
	(defq try (Roll (ws-board 5 1 0 4 '() 0) (elem-get *feels* +feels_water)) most +double_0 run (roll-run (elem-get (ws-board 1 1 0 0 '() 0) +board_walls) 1 0 +side_light))
	;as hard as it can be swung: held over one way, and then the other
	(times 600 (. try :slosh +roll_dt (if (< (!) 300) +double_-1 +double_1) +double_0) (setq most (max most (first (get :wash try)))))
	(defq heap (abs (first (roll-heap run +wall_half +double_1/2))))
	(and (= heap (abs (second (roll-heap run +double_1/2 +wall_half)))) (> most +double_1) (> (const (n2d 0.17)) (* (const (n2d 0.32)) heap most)))))
(assert-true "a longer run heaps up more, to the most" (progn
	(defq ends (map (# (second (roll-heap (list 0 0 0 (dec %0)) +double_1/2 (n2d %0)))) '(1 2 3 4)))
	(and (every (const <) ends (rest ends)) (= (last ends) (second (roll-heap '(0 0 0 7) +double_1/2 +double_8))))))
;a gate across a passage leaks: the water is as it is with none there, and so
;is what is felt of it, shut or open; it stops the ball no less
(defq ws_gated (ws-board 6 1 0 5 '() 0 (list 2 +go_east (wall-gate 0))))
(assert-true "the water goes through a gate" (every (const eql) (shape-water ws_gated +side_light) (shape-water (ws-board 6 1 0 5 '() 0) +side_light)))
(assert-true "a gate keeps no water in, and a wall does" (and (not (water-stops? (elem-get ws_gated +board_walls) 2 +go_east +side_light))
	(wall-stops? (elem-get ws_gated +board_walls) 2 +go_east +side_light) (water-stops? (elem-get ws_gated +board_walls) 2 +go_north +side_light)))
(assert-true "a ball by a gate is as deep as one with none by it" (apply (const =) (map (lambda (board)
	(defq try (Roll (elem-set (cat board) +board_start 3) (elem-get *feels* +feels_water)))
	(elem-set (get :wash try) 0 +double_1)
	(. try :deep)) (list ws_gated (ws-board 6 1 0 5 '() 0)))))
;a very little, a little, and all but that
(defq +ws_near (n2d 0.001) +ws_hair (n2d 0.01) +ws_past (- +double_1 +ws_hair))
;the hole's cell is as full as the one next to it till its rim, where all of it goes
(assert-true "water stands up to the rim of the hole, and falls there" (progn
	(defq far (# (- (sqrt (+ (* (- (first %0) (const (n2d 5.5))) (- (first %0) (const (n2d 5.5)))) (* (- (third %0) +double_1/2) (- (third %0) +double_1/2)))) +roll_hole)))
	(every (lambda (corner)
			(defq off (far corner))
			(cond ((> off (const (n2d 0.11))) (= (second corner) +double_0)) ((< off +ws_near) (= (second corner) +double_-1)) (:t)))
		(filter (# (> (first %0) +double_5)) (partition (nums-convert (shape-water (ws-board 6 1 0 5 '() 0) +side_light) (doubles)) 9)))))

;the hole's sides begin where its rim ends: no part of the one is in the
;same place as the other, which would flicker
(assert-true "the hole's side is not behind its rim" (progn
	(defq corners (partition (nums-convert (shape-floor (ws-board 3 1 0 2 '() 0)) (doubles)) 9)
		highs (lambda (skin) (map (const second) (filter (# (= (elem-get %0 6) (n2d skin))) corners)))
		side (reduce (const max) (highs +skin_pit) +double_-9) rim (reduce (const min) (highs +skin_silver) +double_9))
	(and (< side +double_0) (= side rim))))
;the light on a slope: each piece of its floor faces the way it lies, at
;the ends of it too, where it comes up along the passage, and none has a puddle
(defun ws-faced (board)
	; (ws-faced board) -> (least pieces dry)
	;how near the way out of a corner is to the way its piece lies, the least
	;there is, how many corners, and is each marked as one with something on it
	(defq least +double_1 dry :t corners (filter (# (= (elem-get %0 6) (const (n2d +skin_floor)))) (partition (nums-convert (shape-slopes board +side_light) (doubles)) 9)))
	(each (lambda ((a b c))
			(defq at (slice a 0 3) lies (vec-norm (vec-cross-3d (nums-sub (slice c 0 3) at) (nums-sub (slice b 0 3) at))))
			(setq least (min least (abs (nums-dot lies (slice a 3 6)))))
			(if (/= (last a) +double_1/4) (setq dry :nil)))
		(partition corners 3))
	(list least (length corners) dry))
(assert-list-eq "a slope's floor is lit as it lies, its ends too" '(:t :t :t) (progn
	(bind '(least many dry) (ws-faced (ws-board 5 1 0 4 (list (board-item +trick_slope 2 +side_light +go_south)) 0)))
	(list (> least (const (n2d 0.98))) (> many 0) dry)))
;over a slope or a chute it is as deep as it is there: the floor under each
;corner is that the ball is on, up to near its top, and 0 off it
(assert-list-eq "the water's top knows the floor under it, a slope's and a chute's" '((:t :t :t) (:t :t :t)) (map (lambda (trick)
		(defq board (ws-board 5 1 0 4 (map (# (board-item trick %0 +side_light +go_east)) '(1 2)) 0) on (board-on board)
			corners (partition (nums-convert (shape-water board +side_light) (doubles)) 9))
		(list (> (reduce (# (max %0 (second %1))) corners +double_0) +double_1/4)
			(every (lambda ((x y &ignore)) (or (< +ws_past x (+ +double_3 +ws_hair)) (<= y +double_0))) corners)
			(every (lambda ((x y z &ignore))
					(or (not (< (+ +double_1 +ws_hair) x (- +double_3 +ws_hair))) (not (< +ws_hair z +ws_past)) (= x +double_2)
						(< (abs (- y (second (slope-at 5 on (list x +double_0 z) +side_light)))) +ws_near)))
				corners)))
	(list +trick_slope +trick_chute)))
(assert-list-eq "it has gone at the rim of the hole and the side of a pit, but not past a wall, and is all there half a cell off" '((:t :t :t) (:t :nil :t)) (map (lambda (wall)
		(defq board (ws-board 5 1 0 4 (list (board-item +trick_gap 2 +side_both)) 0 (list 1 +go_east wall))
			corners (partition (nums-convert (shape-water board +side_light) (doubles)) 9)
			across (# (filter (lambda ((x &ignore)) (< (abs (- x %0)) +ws_near)) corners))
			gone? (# (and (nempty? %0) (every (lambda ((x y &ignore)) (= y +double_-1)) %0))))
		(list (gone? (filter (lambda ((x y z &ignore)) (< (abs (- (vec-length (doubles (- x (const (n2d 4.5))) (- z +double_1/2))) +roll_hole)) +ws_near)) corners))
			(gone? (across +double_2)) (every (lambda ((x y &ignore)) (= y +double_0)) (across (- +double_2 +double_1/2)))))
	(list 0 +side_both)))
(assert-list-eq "it takes a ball along a passage, not across, and none where there is none" '(:t :nil :nil)
	(map (lambda ((feel i))
			(defq try (Roll (ws-board 5 1 2 4 '() 0) (elem-get *feels* feel)) at (cat (. try :place)))
			(elem-set (get :wash try) i +double_1)
			(times 30 (. try :step +roll_dt +double_0 +double_0))
			(> (roll-far at (. try :place)) (const (n2d 0.02))))
		(list (list +feels_water 2) (list +feels_water 3) (list +feels_wood 2))))

;pits: more of them the higher the grade, in both worlds, and none a ball
;just come down could roll into from the start, no wall between in a world
(assert-true "a level has as many pits as it is to have, and none open to its start" (every (lambda (grade)
		(some! (lambda (made)
				(defq board (first made) w (first board))
				(enum-bind +board board start walls)
				(defq pits (filter (# (= (first %0) +trick_gap)) (elem-get board +board_items)))
				(and (>= (length pits) (elem-get (board-plan grade (!)) +plan_pits))
					(every (# (= (elem-get %0 +item_world) +side_both)) pits)
					(every (lambda (way)
							(or (>= (logand (wall-at walls start way) +side_both) +side_both)
								(not (some (# (= (elem-get %0 +item_cell) (cell-by w way start))) pits))))
						(list +go_north +go_east +go_south +go_west))))
			(list (ws-stack grade)) :t))
	'(0 1 2)))

;the roofs of a level: over passages, walls down both sides, none across, in
;one world; and what is hidden under one, that its sign tells of, never does
;harm, nor is what is to be found, or sends the ball away
(assert-true "a level has a roof over a passage, and it hides nothing that harms, but says it hides something" (every (lambda (made)
		(defq board (first made) w (first board) walls (elem-get board +board_walls) on (board-on board) roofs (board-roofs board) all (list))
		(and (nempty? roofs)
			(every (lambda ((world cell step long hides))
					(defq way (if (= step 1) +go_east +go_south) hidden (list) mine (map! (# (+ cell (* step (!)))) '() 0 long))
					(each (# (and (defq item (elem-get on %0)) (bits? (elem-get item +item_world) world) (push hidden item))) mine)
					(defq apart (notany (# (find %0 all)) mine) all (cat all mine))
					(and apart (<= 2 long 4) (= (length hidden) (if hides (max 1 (length hidden)) 0)) (not (find (elem-get board +board_start) mine)) (not (find (elem-get board +board_hole) mine))
						(every (# (find (first %0) (list +trick_speed +trick_heavy +trick_fill +trick_drain +trick_help))) hidden)
						(every (# (and (wall-stops? walls %0 (way-right way) world) (wall-stops? walls %0 (way-left way) world))) mine)
						(some! (# (not (wall-stops? walls %0 way world))) (list mine) :t 0 -2)))
				roofs)))
	(ws-stack 2)))

;a bridge is on the floor at its ends, over the walls between, the same from
;either end, and what rolls on it never in it
(assert-list-eq "a bridge is as high" (list :t :t :t :t)
	(progn (defq long +double_4)
		(list (= (bridge-rise +double_0 long) (bridge-rise long long) +double_0)
			(every (# (> (bridge-rise (n2d %0) long) +shape_wall)) (list 0.44 1 2 3 3.55))
			(every (# (< (abs (- (bridge-rise (n2d %0) long) (bridge-rise (- long (n2d %0)) long))) +ws_near)) (list 0.2 0.5 1.3))
			(every (# (>= (bridge-ride (n2d %0) long) (bridge-rise (n2d %0) long))) (list 0 0.2 0.44 2 3.7)))))

(defun ws-uprights (mesh skin)
	(defq out (list))
	(each (lambda ((x y z nx ny nz part &ignore))
			(and (= part skin) (< (abs (n2d ny)) +double_1/2) (not (find (defq way (str (list (n2i (* (n2d nx) +double_2)) (n2i (* (n2d nz) +double_2))))) out)) (push out way)))
		(partition mesh 9))
	(length out))
;a wall is closed all round, and its ends are in what it goes between: they
;were open, and seen into past a post or by the frame
(defq ws_wall (shape-walls (ws-board 2 1 0 1 '() 0 (list 0 +go_east +side_both)) +side_both) ws_ends (map (# (n2d (third %0))) (partition ws_wall 9)))
(assert-eq "a wall has all four sides" 4 (ws-uprights ws_wall (n2f +skin_wall)))
(assert-true "and goes into the frame at both ends" (and (< (reduce (const min) ws_ends) +wall_half) (> (reduce (const max) ws_ends) (- +double_1 +wall_half))))
(assert-eq "as a gate does" 4 (ws-uprights (shape-gate) (n2f +skin_steel)))
;every shape the app makes as it starts is made, whole triangles of corners
;of nine numbers
(assert-list-eq "the things of a level are made" (map! (lambda () :t) '() 0 12)
	(map (# (and (nempty? %0) (= (% (length %0) 27) 0)))
		(list (shape-ball) (shape-puck) (shape-weak) (shape-gate) (shape-bat) (shape-jaw) (shape-ram) (shape-plate) (shape-ray) (shape-emitters) (shape-foot) (shape-lid))))
;what is seen in a pit is the sides of it that face in: they faced out, and
;the room was seen past them
(assert-list-eq "the sides of a pit face into it" (map! (lambda () :t) '() 0 24)
	(reduce (lambda (out (x y z nx ny nz part &ignore))
			(bind '(x z nx nz) (map (const n2d) (list x z nx nz)))
			(if (and (= part (n2f +skin_pit)) (= (n2d ny) +double_0) (<= +double_1 x +double_2))
				(push out (> (+ (* nx (- +double_1 (- x +double_1/2))) (* nz (- +double_1/2 z))) +double_0)) out))
		(partition (shape-floor (ws-board 3 1 0 2 (list (board-item +trick_gap 1 +side_both)) 0)) 9) (list)))
(assert-eq "the box's edge has all four sides" 4 (ws-uprights (shape-floor (ws-board 2 2 0 1 '() 0)) (n2f +skin_frame)))

;a ball rolled into a wall knocks on it, by what it is made of, and one
;rolling along a wall does not
(defun ws-knock (side lean_x lean_z)
	(defq try (Roll (ws-board 5 1 0 4 '() 0 (list 1 +go_east side)) (first *feels*)) out (list))
	(times 240 (. try :step +roll_dt lean_x lean_z) (if (defq knock (. try :knocked)) (push out (second knock))))
	(sort (reduce (# (if (find %1 %0) %0 (push %0 %1))) out (list))))
(defq ws_steel (bit-mask +side_light +side_dark +side_steel))
(assert-list-eq "a wall is knocked on" (list +side_light) (ws-knock +side_light +double_1 +double_0))
(assert-list-eq "and one of steel as steel" (list ws_steel) (ws-knock ws_steel +double_1 +double_0))
(assert-eq "a wall of the other world is not" :nil (find +side_dark (ws-knock +side_dark +double_1 +double_0)))
(assert-list-eq "a ball held to a wall is quiet" '() (progn
	(defq try (Roll (ws-board 5 1 0 4 '() 0) (first *feels*)) out (list))
	(times 60 (. try :step +roll_dt +double_0 +double_1))
	(. try :knocked)
	(times 120 (. try :step +roll_dt +double_1/4 +double_1) (if (defq knock (. try :knocked)) (push out knock)))
	out))

;what may happen has a row each, and every sound of one is there to load
(import "apps/demos/worlds/happen.inc")
(assert-eq "each thing that happens has its row" +hap_size (length *happens*))
(assert-eq "and each floor" +floor_size (length *floors*))
(assert-true "what is said of one is a title and its words" (every (# (eql (empty? (first %0)) (empty? (second %0)))) *happens*))
(assert-true "what ends a try is said" (every (const happen-told) (list +hap_trap +hap_enemy +hap_gap +hap_stuck)))
;all of it said to no audio service, or to one: begun, each heard, the
;ball rolled, blown, knocked and stopped, and ended
(assert-list-eq "a wall is known by its knock" (list +hap_wood +hap_steel +hap_weak) (progn
	(happen-start)
	(each (lambda (&ignore) (happen-heard (!) +double_0 +ws_near)) *happens*)
	(each (lambda (&ignore) (happen-roll (!) +double_1/10 :t +double_0) (happen-roll (!) +double_0 :nil +double_0)) *floors*)
	(each (# (happen-heat %0 +double_0)) (list +double_1/10 +double_1/2 +double_0))
	(each (lambda (&ignore) (happen-around (!) +double_1/10) (happen-around +floor_wood)) *floors*)
	(defq out (map (# (happen-knock (const (n2d 0.01)) %0 +double_0)) (list +side_light (bit-mask +side_both +side_steel) (bit-mask +side_both +side_weak))))
	(happen-end)
	out))
;three cells of tiles, two to a cell, have five joints, wood none
(defun ws-joints (floor)
	(setq happen_piece :nil)
	(length (filter (# (happen-joint? floor (doubles (/ (n2d %0) (const (n2d 64))) +double_0 +double_0))) (map! (const !) '() 0 192))))
(assert-eq "each joint of the tiles is gone over once" 5 (ws-joints +floor_tile))
(assert-eq "and wood has none" 0 (ws-joints +floor_wood))
;the cells of one with puddles, where it rains: 0, 5 and 8 of the first
;eleven have one, by the rule of it, each gone into once
(assert-eq "a puddle is gone into once" 3 (progn
	(setq happen_piece :nil)
	(length (filter (# (happen-joint? +floor_rain (doubles (/ (n2d %0) (const (n2d 16))) +double_0 +double_1/2))) (map! (const !) '() 0 176)))))
(assert-list-eq "a cell with something on it, the start and the hole are used, the rest not, and have no puddle" '((:t :nil :t :nil :t) :nil)
	(progn (setq happen_piece "out")
		(list (map (# (if (board-used? (ws-board 5 1 0 4 (list (board-item +trick_glue 2 +side_light)) 0) %0) :t)) '(0 1 2 3 4))
			(if (happen-joint? +floor_rain (doubles +double_1/2 +double_0 +double_1/2) :t) :t))))
;what flies up, ./puff.inc: every floor has a line, and every line is of a
;kind there is; as many of them for a way rolled a bit at a time as at once,
;and none of any by the time they are old
(import "apps/demos/worlds/puff.inc")
(assert-list-eq "a line for each floor, each kind whole" '(:t :t :t) (list (= (length *floors*) (length *puff_floors*))
	(every (# (= (length %0) (inc +puffed_soft))) *puffs*) (every (lambda ((& (kind &ignore))) (< -1 kind (length *puffs*))) (partition *puff_haps* 2))))
(assert-list-eq "a cell of the moon at once and a hundredth at a time, and wood" '(:t (0 0)) (progn
	(defq all (second (puff-roll +floor_dust +double_1 +double_0)) bits 0 part +double_0)
	(times 100 (bind '(& many left) (puff-roll +floor_dust (const (/ +double_1 (n2d 100))) part)) (setq part left bits (+ bits many)))
	(list (<= -1 (- all bits) 1) (slice (puff-roll +floor_wood +double_1 +double_0) 0 2))))
(assert-list-eq "they fly, and are gone" '(12 1 0) (progn
	(defq ws_puffs (puff-start 8) at (doubles +double_1 +double_1/4 +double_1))
	(puff-burst ws_puffs +puff_snow 12 at (doubles +double_1 +double_0 +double_0) +double_1 +double_0)
	(list (. (elem-get ws_puffs +puff_snow) :count) (length (puff-draws ws_puffs +double_1/10 '() +double_1 '() '()))
		(length (puff-draws ws_puffs +double_9 '() +double_1 '() '())))))
;what a ball leaves on a slope and what it throws up there is over its floor
(defq ws_try (Roll (ws-lean +trick_slope +go_south) (first *feels*)) ws_mid (roll-at 6 3))
(elem-set (. ws_try :place) 0 (first ws_mid))
(elem-set (. ws_try :place) 2 (third ws_mid))
(assert-eq "a ball on a slope stands as high as it" (+ (second (. ws_try :place)) (second (. ws_try :slope))) (second (. ws_try :stands)))
(assert-true "and that is over the floor there is without" (> (second (. ws_try :stands)) (+ +ball_radius +double_1/10)))
(assert-eq "where it is, is as it was" +ball_radius (second (. ws_try :place)))
(assert-list-eq "what is thrown up starts at the floor under the ball" (list :t :t)
	(map (lambda (at)
			(defq ws_puffs (puff-start 8))
			(puff-burst ws_puffs +puff_snow 1 at (doubles +double_1 +double_0 +double_0) +double_1 +double_0)
			(< (abs (- (n2d (second (second (first (first (puff-draws ws_puffs +double_0 '() +double_1 '() '())))))) (- (second at) +ball_radius))) +double_1/20))
		(list (. ws_try :place) (. ws_try :stands))))
(assert-true "the ball rolled over the tiles, each of them heard or not" (progn
	(happen-start)
	(each (# (happen-roll +floor_tile +double_1/2 :nil +double_0 (doubles (n2d %0) +double_0 +double_0))) (list 0 1 2))
	(happen-end) :t))

;a switch forced by a wall, onto a trap not to be seen: asleep till the
;ball is off it, for the solver as for the ball
(defq ws_asleep (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 0 (list 2 +go_east +side_dark)))
(assert-eq "a trap switched onto is rolled off" "ExExEE" (ws-steps ws_asleep))
(assert-eq "the bot does it" :t (bot-play ws_asleep (first *feels*) (first (board-solve ws_asleep (board-start ws_asleep)))))
(assert-true "a ball on one is not lost" (not (board-lost? ws_asleep (nums 2 +side_light 0 0 0 0 0 0))))
(assert-list-eq "stood on it is safe, rolled off and back on it is not" (list :nil :t :nil +said_lost) (progn
	(defq try (Roll ws_asleep (first *feels*)) go (lambda (n lean) (defq out :nil) (times n (setq out (ifn out (some (# (if (= %0 +said_lost) %0)) (. try :step +roll_dt lean +double_0))))) out))
	(. try :switch)
	(until (>= (first (. try :place)) (const (n2d 2.4))) (go 1 +double_1))
	(nums-scale (. try :vel) +double_0 (. try :vel))
	(until (. try :ready?) (go 1 +double_0))
	(. try :switch)
	(list (go 240 +double_0) (. try :spared?) (progn (until (>= (first (. try :place)) (const (n2d 3.1))) (go 1 +double_1)) (if (. try :spared?) :t)) (go 480 +double_-1))))

;a try kept and gone on with: where the ball was, its world, its powers and
;switches, a power that was running still to be used
(assert-list-eq "a try goes on from where it was kept" (list :t :t :nil :nil) (progn
	(defq board (ws-board 5 1 0 4 (list (board-item +trick_speed 1 +side_light :nil 2)) 3) try (Roll board (first *feels*)) more (Roll board (first *feels*)))
	(until (>= (first (. try :place)) (const (n2d 2.3))) (. try :step +roll_dt +double_1 +double_0))
	(. try :use +trick_speed)
	(. try :switch)
	(defq kept (. try :kept))
	(. more :resume kept)
	(list (eql (str (. more :play)) (str (nums 2 +side_dark 2 0 0 2 0 0))) (< (roll-far (. more :place) (. try :place)) (const (n2d 0.002)))
		(. (Roll board (first *feels*)) :resume '()) (. (Roll board (first *feels*)) :resume '(99000 500 1 0 0 0 0 0 0 0)))))

;so rough, the bot knocks on the walls it comes to at a corner
(defun ws-knocks (made rough)
	(defq board (first made) try (Roll board (first *feels*)) bot (Bot board try (elem-get (elem-get made +made_solved) +solved_route) rough) out :nil knocks 0)
	(until out
		(task-slice)
		(bind '(x z) (. bot :lean))
		(setq out (. bot :on (. try :step +roll_dt x z) +roll_dt))
		(if (. try :knocked) (setq knocks (inc knocks))))
	knocks)
(defq ws_few (slice (ws-stack 1) 0 5))
(assert-true "a rough bot knocks on more walls than one not" (> (reduce (# (+ %0 (ws-knocks %1 +double_1))) ws_few 0) (+ 3 (reduce (# (+ %0 (ws-knocks %1 :nil))) ws_few 0))))

;no two pads on a cell, and none that blows has a wall ahead of it
(assert-list-eq "a wind blows somewhere, and a cell has one thing" '() (cat (ws-pads-wrong 0) (ws-pads-wrong 2)))

;a gate shut in both worlds, till its key is come to in the one it is in
(defq ws_gates (ws-dark (ws-board 5 2 1 4 (list (board-item +trick_key 0 +side_dark 0)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both))))
(assert-eq "a wall's bits have the gates' from there up" (<< 1 +gate_shift) +side_gate_a)
(assert-eq "a gate is opened by its key, in the other world" 6 (length (ws-steps ws_gates)))
(assert-eq "and not by that of another" "-" (ws-steps (ws-board 5 2 1 4 (list (board-item +trick_key 0 +side_dark 1)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both))))
(assert-eq "nor in the world the key is not in" "-" (ws-steps ws_gates :nil +seek_alone))
(assert-list-eq "open, it goes down, whatever the ball does" (list +double_0 +double_1) (progn
	(defq try (Roll ws_gates (first *feels*)) gate (first (get :gates try)))
	(elem-set gate +gate_down +double_0)
	(defq was (elem-get gate +gate_down))
	(times 600 (. try :slosh +roll_dt +double_0 +double_0))
	(list was (elem-get gate +gate_down))))
(assert-eq "open already it is gone by" "EExE" (ws-steps ws_gates (nums 1 +side_light 0 0 0 0 1 0)))
(assert-eq "the way there goes through" :t (ws-replay ws_gates (first (board-solve ws_gates (board-start ws_gates)))))
(assert-eq "the bot does it" :t (bot-play ws_gates (first *feels*) (first (board-solve ws_gates (board-start ws_gates))) +double_1))
(assert-list-eq "the ball is held by it, opens it once, and is let by, and so when gone on with" (list (wall-gate 0) (list +said_opened) :t :t) (progn
	(defq try (Roll ws_gates (first *feels*)) more (Roll ws_gates (first *feels*)) ws_rolled (lambda (try n lean) (defq out (list)) (times n (setq out (cat out (. try :step +roll_dt lean +double_0)))) out))
	(ws_rolled try 240 +double_1)
	(defq knock (second (. try :knocked)))
	(. try :switch)
	(defq opened (filter (# (= %0 +said_opened)) (ws_rolled try 600 +double_-1)) kept (. try :kept))
	(. more :resume kept)
	(list knock opened (if (find +said_won (ws_rolled try 600 +double_1)) :t) (if (find +said_won (ws_rolled more 600 +double_1)) :t))))
(assert-list-eq "the levels of a stack have gates, and each its key" '() (ws-keys-wrong 1))
(assert-true "all but the first stack have one from the first level" (every (# (some (# (>= %0 +side_gate_a)) (elem-get (first %0) +board_walls))) (ws-stack 1)))
(assert-list-eq "the bot has what it switches onto before it goes on" (map (lambda (&ignore) :t) *feels*)
	(map (lambda (feel)
			(defq board (ws-dark (ws-board 5 2 6 4 (list (board-item +trick_key 5 +side_dark 0)) 0 (list 2 +go_east (wall-gate 0)) (list 7 +go_east +side_both))))
			(bot-play board feel (list +go_west +go_flip +go_north +go_east +go_east +go_east +go_east) +double_1)) *feels*))

(assert-list-eq "nor is one that a crusher makes light enough, or a pad gone round at a corner, or a leap from a stand" '(:nil :nil :nil :nil :t)
	(progn
		(defq crushed (ws-board 7 1 0 6 (list (board-item +trick_crusher 1 +side_both +go_east) (board-item +trick_bridge 3 +side_both :nil 0 4 +side_light)) 0 (list 3 +go_east +side_both))
			;heavy taken at the turn, no bridge has it, but it may be gone round
			turned (# (ws-board 5 2 0 9 (list (board-item +trick_heavy 1 +side_both) (board-item +trick_bridge 7 +side_both :nil 0 8 +side_light)) 0 (list 7 +go_east +side_both) (list 1 +go_east +side_both) (list 0 +go_south +side_both) (list 7 +go_north +side_both) (list 6 +go_west %0)))
			leapt (ws-board 3 1 0 2 (list (board-item +trick_gap 1 +side_both)) 0))
		(list (board-lost? crushed (nums 0 +side_light 0 0 0 0 0 1) :t)
			(board-lost? (turned 0) (nums 0 +side_light 0 0 0 0 0 0) :t)
			(board-lost? (turned 0) (nums 1 +side_light 0 0 0 0 0 0))
			(board-lost? leapt (nums 0 +side_light 1 0 0 0 0 0) :t)
			;but had already it is lost
			(board-lost? (turned 0) (nums 1 +side_light 0 0 0 0 0 1) :t))))
(assert-list-eq "between two walls none is gone by, and what holds it holds it" '(:t :t :nil :t)
	(progn
		(defq on_way (ws-board 5 1 0 4 (list (board-item +trick_trap 2 +side_light)) 1) held (# (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_magnet 2 +side_light)) 1))))
		(list (board-lost? on_way (nums 1 +side_light 0 0 0 0 0 0)) (board-lost? (held) (nums 2 +side_light 0 0 0 0 0 0) :t)
			(board-lost? (held) (nums 2 +side_light 0 0 0 1 0 0) :t) (board-lost? (held) (nums 0 +side_light 0 0 0 0 0 0) :t))))

;what is under the ball when a try is kept is as it was when gone on with:
;a pad not come to the middle of is still to be had, one that was is not
;had again; and one that takes a switch is not taken as had twice
(assert-list-eq "a pad is had once, kept before it or after" '((1 1) (1 1)) (map (lambda (far)
		(defq board (ws-board 5 1 0 4 (list (board-item +trick_drain 2 +side_light)) 2) try (Roll board (first *feels*)) more (Roll board (first *feels*)) n 0)
		(until (>= (first (. try :place)) far) (. try :step +roll_dt +double_1 +double_0))
		(. more :resume (. try :kept))
		(map (lambda (roll) (times 600 (. roll :step +roll_dt +double_1/4 +double_0)) (elem-get (. roll :play) +play_flips)) (list try more)))
	(map (const n2d) '(2.1 2.7))))
(defq ws_drained (ws-dark (ws-board 5 1 0 4 (list (board-item +trick_drain 1 +side_light) (board-item +trick_trap 2 +side_light)) 2)))
(assert-true "a switch gone is not counted twice" (nor (board-lost? ws_drained (nums 1 +side_light 0 0 0 1 0 0) :t) (board-lost? ws_drained (nums 1 +side_light 0 0 0 1 0 0))))
(assert-true "with none left it is lost" (board-lost? ws_drained (nums 1 +side_light 0 0 0 0 0 0) :t))

;most of the levels whose switches run out can't be done with no pad that
;fills them
(assert-true "a plus must be gone for" (>= (length (filter (lambda (made)
		(defq bare (cat (first made)))
		(elem-set bare +board_items (filter (# (/= (first %0) +trick_fill)) (elem-get bare +board_items)))
		(not (first (board-solve bare (board-start bare)))))
	(cat (slice (ws-stack 0) +board_hard -1) (slice (ws-stack 2) +board_hard -1)))) (- +board_levels +board_hard)))

;a help is earned once, however often its pad is come to and by a try after
;this one, and is nothing to a way through
(defq ws_help (ws-board 5 1 0 4 (list (board-item +trick_help 2 +side_light)) 0))
(assert-list-eq "a help is had once, tries after it too" '(1 0 0) (progn
	(defq helped (list) over (lambda (try)
		(length (filter (# (= %0 +said_helped)) (cat (ws_rolled try 300 +double_1/2) (ws_rolled try 600 (neg +double_1/2)))))))
	(defq try (Roll ws_help (first *feels*) helped) one (over try) two (over try))
	(list one two (over (Roll ws_help (first *feels*) (get :helped try))))))
(assert-eq "a help is nothing to a way through" "EEEE" (ws-steps ws_help))
(assert-true "a help in every level but the first of all" (every (lambda (grade)
		(every (lambda (made) (some (# (= (first %0) +trick_help)) (elem-get (first made) +board_items))) (if (= grade 0) (rest (ws-stack grade)) (ws-stack grade))))
	'(0 2)))

;a way from a cell whose pad is still to be had begins with having it, and
;the bot does: it went off with no speed, and into the pit
(defq ws_edge (ws-board 6 1 0 5 (list (board-item +trick_speed 1 +side_light :nil 1) (board-item +trick_gap 3 +side_both)) 0) ws_on (nums 1 +side_light 0 0 0 0 0 0))
(assert-list-eq "a pad had first" (list +go_here +go_east +go_east +go_east) (board-left ws_edge ws_on))
(assert-true "and the leap made" (progn
	(defq try (Roll ws_edge (first *feels*)) out :nil)
	(. try :resume '(1100 500 1 0 0 0 0 0 0 0))
	(defq bot (Bot ws_edge try (board-left ws_edge (. try :play)) +double_0))
	(until out (bind '(x z) (. bot :lean)) (setq out (. bot :on (. try :step +roll_dt x z) +roll_dt)))
	(eql out :t)))

;a cracked wall goes wherever along it a ball that is heavy is against it:
;off to a side of its middle it stood, and the use was gone
(defq ws_cracked_wide (ws-board 3 2 4 0 (list) 0 (list 4 +go_north (bit-mask +side_both +side_weak))))
(assert-list-eq "a cracked wall breaks all along" '(:t :t :t :t :t) (map (lambda (x)
		(defq try (Roll ws_cracked_wide (first *feels*)))
		(. try :resume (list x 1500 1 0 1 0 0 0 0 0))
		(. try :use +trick_heavy)
		(defq out :nil)
		(times 300 (if (find +said_broke (. try :step +roll_dt +double_0 +double_-1)) (setq out :t)))
		(and out (= (. try :cell) 1)))
	'(1290 1350 1500 1650 1710)))
(assert-true "however long the weight has been on" (progn
	(defq try (Roll ws_cracked_wide (first *feels*)) out (list))
	(. try :resume '(1500 1500 1 0 1 0 0 0 0 0))
	(. try :use +trick_heavy)
	(times 3600 (. try :step +roll_dt +double_0 +double_0))
	(defq still (elem-get (. try :play) +play_weight))
	(times 300 (setq out (cat out (. try :step +roll_dt +double_0 +double_-1))))
	(and (= still 1) (find +said_broke out))))
;a way against the arrows of a pad, and one round with none
(defq ws_wind (list (board-item +trick_wind 1 +side_light +go_west))
	ws_against (ws-board 3 1 0 2 ws_wind 0) ws_round (ws-board 3 2 0 2 ws_wind 0))
(assert-eq "steps against a wind are counted, on to it and off" 2 (elem-get (board-solve ws_against (board-start ws_against)) +solved_against))
(assert-list-eq "it is gone against one if that is all there is" (list +go_east +go_east)
	(elem-get (board-solve ws_against (board-start ws_against) +seek_alone) +solved_route))
(assert-eq "none is gone against one if it need not be" :nil (elem-get (board-solve ws_against (board-start ws_against) (+ +seek_with +seek_alone)) +solved_route))
(assert-list-eq "the way round is, by a switch" (list +go_flip +go_east +go_east) (board-left (ws-dark ws_against) (board-start ws_against)))
(assert-list-eq "and with none" (list +go_south +go_east +go_east +go_north)
	(elem-get (board-solve ws_round (board-start ws_round) (+ +seek_with +seek_alone)) +solved_route))
(assert-true "no level's own way goes against one" (every (# (= (elem-get (second %0) +solved_against) 0)) (cat (ws-stack 1 "first light 4") (ws-stack 2))))
;what goes over a thing from an eye is on the line from it to there
(assert-list-eq "a hair nearer the eye, along the way it is seen" (list 1000 :t 5000) (progn
	(defq m (look-nearer (look-model +double_1 +double_1 +double_5) (doubles +double_1 (const (n2d 4000)) +double_5)))
	(list (n2i (* (elem-get m 3) (const (n2d 1000)))) (< +double_2 (elem-get m 7) +double_4) (n2i (* (elem-get m 11) (const (n2d 1000)))))))
;walls of jelly lean as the box does and come to rest, shake at a knock, and
;give back more of it than wood
(defun ws-bounce (feel)
	; (ws-bounce feel) -> (try left)
	;a ball run into the end of a row, and the most speed it has after
	(defq try (Roll (ws-board 3 1 0 1 '() 0) (elem-get *feels* feel)) left +double_0)
	(elem-set (. try :vel) 0 +double_-2)
	(times 40 (. try :step +roll_dt +double_0 +double_0) (setq left (max left (first (. try :vel)))))
	(list try left))
(assert-true "a ball comes back off jelly faster than off wood" (> (second (ws-bounce +feels_jelly)) (* +double_2 (second (ws-bounce +feels_wood)))))
(assert-true "the walls shake at a knock, where it was, and are still again" (progn
	(defq try (first (ws-bounce +feels_jelly)) shook (vec-length (get :wobble try)) hard (abs (third (get :jolt try))))
	(times 1200 (. try :step +roll_dt +double_0 +double_0))
	(and (> shook +double_1/10) (> hard +double_1/4) (< (vec-length (get :wobble try)) (const (n2d 0.01))))))
(assert-true "and lean as the box does" (progn
	(defq try (Roll (ws-board 3 1 0 1 '() 0) (elem-get *feels* +feels_jelly)))
	(times 1200 (. try :step +roll_dt +double_1 +double_0))
	(< +double_1/20 (first (get :wobble try)) +double_1/8)))

;a globe: its snow comes down if the box is held at a tilt, however far, and
;is kept up if it is rocked; most of it flies as a try begins
(defun ws-snow (steps)
	; (ws-snow steps) -> double
	;how much flies after ten seconds, the tilt the other way every so many steps
	(defq try (Roll (ws-board 3 1 0 1 '() 0) (first *feels*)) began (elem-get (get :flurry try) 4) step 0)
	(times 1200
		(. try :slosh +roll_dt (if (= (% (/ step steps) 2) 0) +double_1 +double_-1) +double_0)
		(++ step))
	(list began (elem-get (get :flurry try) 4)))
(bind '((ws_began ws_held) (& ws_rocked)) (list (ws-snow 2000) (ws-snow 90)))
(assert-true "the snow of a globe flies as a try begins, and settles if it is held" (> ws_began +double_1/2 +double_1/4 ws_held))
(assert-true "and flies if it is rocked" (> ws_rocked +double_1/2))
(defq ws_flakes (nums-convert (shape-flakes (ws-board 3 3 0 8 (list (board-item +trick_gap 4 +side_both)) 0)) (doubles)))
(assert-eq "so many to a cell, but for a pit and the hole" (* 7 +shape_flakes 6 9) (length ws_flakes))
(assert-true "and none over those" (notany (lambda ((x & z &ignore)) (find (+ (n2i x) (* 3 (n2i z))) '(4 8))) (partition ws_flakes 9)))
(setq happen_note 0)
(defq ws_tune (map (lambda (&ignore) (happen-note happen_knocked)) (str-alloc 11)))
(assert-true "a wall of it has the next note of a tune each time" (and (not (some! (# (/= %0 (first ws_tune))) (list ws_tune) :nil 0 7)) (> (elem-get ws_tune 7) (first ws_tune) (elem-get ws_tune 8)) (= (elem-get ws_tune 8) +double_1)))
(assert-eq "and its first after a while" (first *carol*) (happen-note (+ happen_knocked 10000000)))

;a grid: the light its walls throw is one piece for a straight of them,
;however long, in the worlds they are in, and steel throws none
(defun ws-spill (side world)
	; (ws-spill side world) -> pieces
	;of a board with a straight of two walls of such +side bits, and one by
	;itself across it
	(/ (length (shape-spill (ws-board 3 3 0 8 '() 0 (list 0 +go_south side) (list 1 +go_south side) (list 5 +go_east 0) (list 4 +go_east side)) world)) 6 9))
(assert-list-eq "the light by a straight of walls is one piece, in its own world, of no steel" '(2 0 2 0)
	(list (ws-spill +side_light +side_light) (ws-spill +side_light +side_dark) (ws-spill +side_both +side_dark) (ws-spill (+ +side_both +side_steel) +side_light)))

;the light a ball leaves: places so far apart, joined but where it jumped, a
;piece for each two that are and one to the ball, and none that is too old
(import "apps/demos/worlds/trail.inc")
(defun ws-trail (places)
	; (ws-trail places) -> trail
	;of a ball at each place east, hundredths, one after another a tenth of a second apart
	(defq trail (list))
	(each (lambda (x) (setq trail (trail-on trail (doubles (/ (n2d x) (* +double_10 +double_10)) +double_0 +double_1) (/ (n2d (!)) +double_10)))) places)
	trail)
(defq ws_way (ws-trail '(0 2 4 6 12 112 118)))
(assert-list-eq "a place each time it has gone far enough, joined but where it jumped" '(:nil :t :t :nil :t) (map (const last) ws_way))
(defq ws_at (doubles (const (n2d 1.2)) +double_0 +double_1))
(assert-eq "a piece for each two that are joined, and one to the ball" (* 4 18) (length (trail-pieces ws_way ws_at +double_1)))
(assert-eq "none to a ball that has jumped" (* 3 18) (length (trail-pieces ws_way (doubles +double_4 +double_0 +double_1) +double_1)))
(assert-eq "what is too old is let go of" 0 (length (trail-on ws_way ws_at +double_10)))
(assert-list-eq "a ball that turns back over it leaves all of it" '(11 1)
	(progn (defq all (ws-trail '(0 10 20 30 40 50 40 30 20 10 0))) (list (length all) (length (filter (# (not (last %0))) all)))))
(assert-list-eq "a corner is rounded off, and its ends are where they were" '(:t :t :t)
	(progn (defq ws_way (list)) (each (lambda ((x z)) (setq ws_way (trail-on ws_way (doubles (/ (n2d x) +double_10) +double_0 (/ (n2d z) +double_10)) +double_0))) '((0 0) (1 0) (2 0) (3 0) (3 1) (3 2) (3 3)))
		(defq corner (elem-get ws_way 3))
		(list (< (first corner) (const (n2d 0.29))) (> (third corner) +double_0) (= (first (first ws_way)) (third (first ws_way)) +double_0))))
(assert-list-eq "it is no longer than it is to be, however fast the ball, and all of it is left at the ball" '(:t :t :t)
	(progn (defq ws_way (list) k -1) (while (< (++ k) 60) (setq ws_way (trail-on ws_way (doubles (/ (n2d k) +double_10) +double_0 +double_0) +double_0)))
		(defq end (last ws_way))
		(list (<= 39 (length ws_way) 42) (< +double_0 (trail-rest (first ws_way) +double_0 (elem-get end +trailed_gone)) +double_1/20) (= (trail-rest end +double_0 (elem-get end +trailed_gone)) +double_1))))
(assert-list-eq "it goes down as the ball does, keeps its side as it does, and is held square to its way" '(:t :t :t)
	(progn (defq ws_way (list)) (each (lambda ((x y)) (setq ws_way (trail-on ws_way (doubles (/ (n2d x) +double_10) (/ (n2d y) +double_10) +double_0) +double_0))) '((0 0) (1 0) (2 0) (2 -1) (2 -2) (2 -3)))
		(defq all (trail-pieces ws_way (doubles +double_1/5 (/ +double_-3 +double_10) +double_0) +double_0))
		(list (< (second (last ws_way)) (neg +double_1/5)) (every (# (= (elem-get %0 10) +float_0)) (partition all 18))
			;level, its up is up, and down, ahead
			(and (= (elem-get all 13) +float_1) (> (elem-get all -4) (const (n2f 0.99)))))))
(assert-list-eq "it comes out of nothing where it begins, and after a jump" '(:t :t :t :t)
	(progn (defq all (partition (trail-pieces (ws-trail '(0 10 20 30 200 210 220)) (doubles (const (n2d 2.3)) +double_0 +double_1) (const (n2d 0.7))) 18))
		(list (= (elem-get (first all) 3) +float_0) (> (elem-get (first all) 7) +float_0) (= (elem-get (elem-get all 3) 3) +float_0)
			;short, and whole at the ball
			(progn (defq all (trail-pieces (ws-trail '(0 10 20)) (doubles (/ +double_3 +double_10) +double_0 +double_1) +double_1/5)) (> (elem-get all (- (length all) 11)) (const (n2f 0.99)))))))
