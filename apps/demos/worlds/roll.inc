;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the ball of Worlds rolled over a level, ./board.inc: a try at it, by the
; same rules as ./solve.inc finds the way through one by, with a ball that
; has a weight and a speed, on lib/physics
;
; The board is tilted and the walls stay where they are: it is the pull on
; the ball that leans, and the picture with it. A cell is 1 across, x east
; and z south from the board's corner, y up.
;
;	(defq try (Roll board (elem-get *feels* +feels_wood)))
;	(. try :step dt lean_x lean_z)	-> (said ...)
;	(. try :switch)
;	(. try :use +trick_speed)
;	(. try :play)	the state of play, to ask (board-lost?) of
;
; How it rolls is a level's feel, wood, water, gravel, how hard a tilt pulls
; it and how what it is in drags on it. All the rest is made of the speed
; that takes it to, so whatever can be done in one can be done in another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "./board.inc")

;a feel: how fast a full tilt makes the ball go faster, cells a second a
;second, and the share of its speed it loses a second, and how hard the water
;it is in takes it along, 0 for none, and how much of its speed it keeps
;off a wall; and those there are
(enums +feel 0
	(enum pull drag wash bounce))
(enums +feels 0
	(enum wood water gravel wet moon jelly))
;what a wall that is not of jelly gives back
(defq +feel_off_wall +double_1/10
	*feels* (list (list +double_4 +double_2 +double_0 +feel_off_wall) (list +double_4 (const (n2d 2.6)) +double_1 +feel_off_wall) (list +double_4 (const (n2d 2.6)) +double_0 +feel_off_wall) (list +double_4 (const (n2d 1.2)) +double_0 +feel_off_wall) (list (const (n2d 2.7)) (const (n2d 1.3)) +double_0 +feel_off_wall)
		(list +double_4 +double_2 +double_0 (const (n2d 0.7))))
	;how big the ball is, half how thick a wall is and how high
	+ball_radius (n2d 0.22) +roll_hole (n2d 0.34) +wall_half (n2d 0.06) +wall_up (n2d 0.25)
	;a crusher: how long it is from one time it shuts to the next, seconds,
	;and of that how long it is open, shutting, shut and opening
	+crush_every (n2d 3.6) +crush_open (n2d 2.2) +crush_shuts (n2d 0.07) +crush_shut (n2d 0.75)
	;a laser: how long from one time it is lit to the next, and of that how
	;long it is out
	+laser_every (n2d 3.4) +laser_out (n2d 2.2)
	;a furnace: how long a ball is in one till it melts, and one near that
	;is out of it till it is cold, seconds
	+heat_up (n2d 4.5) +heat_down (n2d 4)
	;and how far a light one rolls in a long one, cells, whatever the floor
	+heat_far (n2d 3.5)
	;a slope: how high its floor is by the wall it leans from, down to none
	;by the one across from it; how far those are from the middle of it; and
	;how hard it pulls, of what a tilt does: it is to be leant against all
	;the way along, and with two keys held, one along it and one against it,
	;0.707 of a tilt each, a ball goes straight and no more
	+slope_high (n2d 0.3) +slope_wall (n2d 0.44) +slope_pull (n2d 0.7)
	;a chute: how high the top of it is, how far on that is; how hard it
	;pulls back what climbs it, from either end, so a whole tilt does so
	;slowly; and how hard it pulls what runs down it, as that begins to, and
	;less the faster it goes, to 1 at the speed a whole tilt takes it to, that
	;it so comes to with no tilt at all
	+chute_high (n2d 0.34) +chute_rise (n2d 0.375) +chute_climb (n2d 0.75) +chute_run +double_2
	;how far it rolls on from the foot of one at that speed, with no tilt, at
	;least, cells: over the edge of what is past the next cell
	+chute_on (n2d 1.3)
	;how many steps a second it goes in, and the longest, a second's part
	+roll_rate 120 +roll_dt (/ +double_1 (n2d +roll_rate)))

(bits +type 0
	(bit ball light dark foe))
;how a ball of a weight goes, *weighs*
(enums +weigh 0
	(enum quick slope climb wind glue mass heat))
;a weak wall: its cell, its way, where it is, and the cell the ball broke it
;from, :nil while it stands
(enums +weak 0
	(enum cell way at gone))
;a gate: its cell, its way, where it is, its bit of +play_open, and how far
;down it has gone, 0 to 1, :nil if it is shut
(enums +gate 0
	(enum cell way at key down))
;what a tilt sends, (roll-spring): how far it has gone each way, and how
;fast it goes; and after that a globe's snow, (roll-flurry): how much of it
;flies, 0 to 1, and how far round it has gone
(enums +sway 0
	(enum east south fast_east fast_south))
(enums +snow +sway_size
	(enum up round))

;module
(env-push)

(defq ;what a ball weighs changes how it goes, a +weigh row for a light one, one
	;as it is and a heavy one: how quick it is to get going and to stop, of
	;what one as it is does, its most speed the same; how hard a slope pulls
	;it and a chute pulls back what climbs, of its own tilt; how hard a wind
	;takes it and glue holds it; its mass, for the black ball that shoves it;
	;and how fast it gets hot, and cools
	*weighs* (list (list (const (n2d 1.4)) (const (n2d 0.45)) (const (n2d 0.45)) (const (n2d 1.6)) (const (n2d 0.6)) (const (n2d 0.4)) (const (n2d 1.3)))
		(list +double_1 +slope_pull +chute_climb +double_1 +double_1 +double_1 +double_1)
		(list (const (n2d 0.65)) (const (n2d 0.9)) (const (n2d 1.15)) +double_1/4 (const (n2d 1.1)) +double_4 +double_1/2))
	;how far along its passage, each way from its middle, a crusher has a
	;ball as it shuts, and holds one off that comes to it shut
	+crush_reach (n2d 0.38) +crush_off (n2d 0.44)
	;how far shut one is that a heavy ball has stopped
	+crush_braced (n2d 0.3)
	;how near a beam of a laser the middle of the ball is as it touches it
	+laser_touch (n2d 0.2)
	;the way of the board each +go is, across and down
	*roll_ways* '((0 -1) (1 0) (0 1) (-1 0))
	;how near the middle of a cell the ball is to go in a hole there; to have
	;any other thing there, on it, or as near as it comes, a ball along a
	;wall no nearer than 0.22; how far off to have it again, and how far off
	;a wind blows
	+roll_near (n2d 0.3) +roll_pass (n2d 0.25) +roll_on (n2d 0.05) +roll_off (n2d 0.45) +roll_blow (n2d 0.38)
	;a boost of speed, how many times the pull, how fast it must go to leap a
	;gap, of the most it goes with none, how fast it is thrown over one, how
	;far into a gap it has fallen,
	;and how long it runs, in the time a cell takes at that most
	+roll_boost (n2d 4) +roll_leap (n2d 1.1) +roll_hurl (n2d 1.6) +roll_edge (n2d 0.12) +roll_runs (n2d 8)
	;how fast it lands, of that most, and what is no speed to divide by
	+roll_land (n2d 0.4) +roll_still (n2d 0.001)
	;how much it bounces off a wall
	+roll_bounce (n2d 0.3)
	;a wind's push, of the pull, a kick along it, and against a tilt the
	;other way near all of that, so it is got by at a crawl; and how long a
	;switch is before the next
	+roll_wind (n2d 2.4) +roll_against (n2d 0.9) +roll_switch (n2d 0.8)
	;how much of its speed what it is too heavy or too light for sends it
	;back with
	+roll_refused (n2d -0.6)
	;how far from the middle of its cell glue goes, and the share of its
	;speed a ball in it loses a second, over what it does anyway
	+roll_glue (n2d 0.4) +roll_stuck (n2d 8)
	;how far off the middle of its cell a magnet has hold of the ball, how
	;hard it draws it there, a cell off, and how much of its speed that takes,
	;a second; and how hard it draws one in a cell next to it, of the pull
	+roll_hold (n2d 0.45) +roll_draw (n2d 80) +roll_damp (n2d 16) +roll_near_by (n2d 0.3)
	;how fast it rolls out of a tunnel, or off a bridge, cells a second
	+roll_out (n2d 0.8)
	;how near a weak wall a heavy ball goes through it, and how far off it
	;stands again
	+roll_touch (n2d 0.32) +roll_clear (n2d 0.6)
	;the water of a level, one swell across and one down: how hard a full
	;tilt sends it, cells a second a second, how hard it comes back for each
	;cell it has gone, and the share of its speed it loses a second. It is
	;for show: it goes to and fro a time or two, in three seconds each
	+roll_swell (n2d 4) +roll_ebb (n2d 5) +roll_calm (n2d 0.9)
	;the walls of a level of jelly, all of them one spring, for show too: how
	;hard a full tilt pushes their tops, how hard they come back for each
	;cell they have gone, the share of their speed they lose a second, and
	;how much of its speed a ball that knocks on one gives them
	+roll_push (n2d 13) +roll_back (n2d 150) +roll_settle (n2d 3.4) +roll_shove (n2d 0.45)
	;the snow of a globe: how hard the box's tilt pushes what flies, how
	;hard it comes back and slows, how much of what lies is shaken up by how
	;fast it goes, squared, how much of what flies comes down, each a
	;second, and how fast it goes round, at rest and when all of it flies
	+flurry_push +double_3 +flurry_back +double_2 +flurry_calm +double_2
	+flurry_shake (n2d 0.8) +flurry_fall (n2d 0.24) +flurry_round +double_1/2 +flurry_whirl (n2d 2.2)
	;how much more it drags on a ball where it has heaped up, for each of
	;(:deep): a bit, the ball does not drown
	+roll_deep +double_1/2
	;how high it heaps up at the ends of a run for each cell that is long,
	;and the most: its top leans as much in a short one as in a long, so what
	;is in a cell shut all round only leans, and is not dry by a full one
	+roll_heap_cell (n2d 0.35) +roll_heap_most (n2d 1.3)
	;how hard what heaps up is shared with the cells it is open to, and
	;how many times over
	+roll_share +double_3 +roll_shares 16
	;how much of its most speed a knock takes from it, the least that is one:
	;more than a tilt does in a step, or a wall it rolls along
	+roll_knock (n2d 0.12)
	;what a place is kept in, parts of a cell
	+roll_kept (n2d 1000)
	;how long a gate takes to go down, seconds
	+roll_sink (n2d 0.7))

(defun timed-at (cell seconds every)
	; (timed-at cell seconds every) -> double
	;how far a crusher or a laser on a cell is into its round, of so many
	;seconds, that long into a try: not all at the one time
	(defq at (+ seconds (* every (/ (n2d (% (* cell 7) 10)) +double_10))))
	(- at (* every (n2d (n2i (/ at every))))))

(defun crush-shut (cell seconds)
	; (crush-shut cell seconds) -> double
	;how far shut it is, 0 open to 1: a start of it a while before it shuts,
	;then all at once, and slowly open
	(defq at (- (timed-at cell seconds +crush_every) +crush_open))
	(cond
		((< at (const (n2d -0.45))) +double_0)
		((< at +double_0) (* (const (n2d 0.12)) (- +double_1 (/ (abs (+ at (const (n2d 0.225)))) (const (n2d 0.225))))))
		((< at +crush_shuts) (/ at +crush_shuts))
		((< at (const (+ +crush_shuts +crush_shut))) +double_1)
		((max +double_0 (- +double_1 (/ (- at (const (+ +crush_shuts +crush_shut))) (const (- +crush_every +crush_open +crush_shuts +crush_shut))))))))

(defun laser-lit (cell seconds)
	; (laser-lit cell seconds) -> double
	;how bright a laser is, 0 out to 1: a flicker for a while before it is lit
	(defq at (- (timed-at cell seconds +laser_every) +laser_out))
	(cond
		((>= at +double_0) +double_1)
		((< at (const (n2d -0.45))) +double_0)
		((* (const (n2d 0.15)) (+ +double_1 (sin (* at (const (n2d 60)))))))))

(defun timed-left (trick cell seconds)
	; (timed-left trick cell seconds) -> double
	;how long a ball may still go through a crusher or a laser, seconds, less
	;than 0 while it may not
	(if (= trick +trick_crusher)
		(- +crush_open (timed-at cell seconds +crush_every))
		(- +laser_out (timed-at cell seconds +laser_every))))

(defun roll-at (w cell)
	; (roll-at w cell) -> doubles
	;the middle of a cell, where the ball's is on it
	(doubles (+ (n2d (% cell w)) +double_1/2) +ball_radius (+ (n2d (/ cell w)) +double_1/2)))

(defun roll-edge (w cell way)
	; (roll-edge w cell way) -> doubles
	;the middle of a side of a cell
	(defq at (roll-at w cell))
	(case way
		(+go_north (elem-set at 2 (- (third at) +double_1/2)))
		(+go_east (elem-set at 0 (+ (first at) +double_1/2)))
		(+go_south (elem-set at 2 (+ (third at) +double_1/2)))
		(:t (elem-set at 0 (- (first at) +double_1/2))))
	at)

(defun water-stops? (walls cell way world)
	; (water-stops? walls cell way world) -> :t | :nil
	;is there a wall there in that world that keeps water in: a gate does
	;not, it leaks, so the water of a level is the one water, up or down
	(wall-stops? walls cell way world (const (dec (<< 1 +gates_most)))))

(defun roll-run (walls w cell world)
	; (roll-run walls w cell world) -> (west east north south)
	;how far the water of a cell can run in a world, the last column each way
	;and the last row
	(map (lambda (way step)
			(defq at cell)
			(until (water-stops? walls at way world) (setq at (+ at step)))
			(if (= (abs step) 1) (% at w) (/ at w)))
		(list +go_west +go_east +go_north +go_south) (list -1 1 (neg w) w)))

(defun roll-heap (run x z)
	; (roll-heap run x z) -> (east south)
	;how much the water heaps up at a place of a run, (roll-run), as it goes
	;all the way east, or south: below 0 at the end it goes from, 0 in the
	;middle, and as much over it at the wall it comes to
	(bind '(west east north south) run)
	(map (lambda (from to at)
			(defq long (n2d (- to from -1)))
			(* (min +roll_heap_most (* +roll_heap_cell long)) (- (/ (* +double_2 (- at (n2d from))) long) +double_1)))
		(list west north) (list east south) (list x z)))

(defun roll-share (walls w h world)
	; (roll-share walls w h world) -> ((east south) ...)
	;how much more the water heaps up in each cell than its own run has it,
	;(roll-heap), as it goes all the way east, or south: where a run is open
	;to one at its side that is higher there, or lower, some of it goes over,
	;to some cells along, so none is dry by one that is full. What one has
	;more others have less, there is as much of it as there was, or all but
	(defq cells (map! (const !) '() 0 (* w h)) middles (map (# (roll-heap (roll-run walls w %0 world) (+ (n2d (% %0 w)) +double_1/2) (+ (n2d (/ %0 w)) +double_1/2))) cells)
		;the cells each is open to, and is it one east or west of it
		nears (map (lambda (cell) (reduce! (lambda (out way step)
			(if (water-stops? walls cell way world) out (push out (list (+ cell step) (= (abs step) 1)))))
			(list (list +go_west +go_east +go_north +go_south) (list -1 1 (neg w) w)) (list))) cells))
	(bind '(east south) (map (lambda (axis)
			(defq mids (map (# (elem-get %0 axis)) middles) more (map (lambda (&ignore) +double_0) cells)
				;what comes over the sides, once, and what each is over all of them
				step_in (map (lambda (cell near) (reduce (lambda (sum (by along)) (if (eql along (= axis 0)) sum (+ sum (- (elem-get mids by) (elem-get mids cell))))) near +double_0)) cells nears)
				part (map (# (/ +roll_share (+ +double_1 (* +roll_share (n2d (length %0)))))) nears))
			(times +roll_shares (setq more (map (lambda (near in k)
				(* k (+ in (reduce (# (+ %0 (elem-get more (first %1)))) near +double_0)))) nears step_in part)))
			more) '(0 1)))
	(map (const list) east south))

(defun roll-open (walls cell world)
	; (roll-open walls cell world) -> num
	;which ways a cell is open in a world, so which ways water runs in it,
	;+open bits
	(defq open? (# (not (water-stops? walls cell %0 world))))
	(+ (if (or (open? +go_east) (open? +go_west)) +open_across 0) (if (or (open? +go_north) (open? +go_south)) +open_down 0)))

(defun roll-meets (side)
	; (roll-meets side) -> +type bits
	;the walls of a world, or of both
	(+ (if (bits? side +side_light) +type_light 0) (if (bits? side +side_dark) +type_dark 0)))

(defun roll-against (place at way)
	; (roll-against place at way) -> :nil | :t
	;is a ball at a place up against the wall of a side of a cell that way,
	;at its middle, (roll-edge), or anywhere along it
	(defq x (abs (- (first place) (first at))) z (abs (- (third place) (third at))))
	(if (or (= way +go_north) (= way +go_south))
		(and (< z +roll_touch) (< x +double_1/2))
		(and (< x +roll_touch) (< z +double_1/2))))

(defun roll-fix (world w cell way group side)
	; (roll-fix world w cell way group side)
	;a wall on a side of a cell, a fixed box as long as the cell and its
	;ends, of the worlds of side
	(defq long (+ +double_1/2 +wall_half) across (or (= way +go_north) (= way +go_south)))
	(. world :fix group :wall (roll-edge w cell way)
		(list :box (if across long +wall_half) +wall_up (if across +wall_half long)) :type (roll-meets side)))

(defun roll-spring (at dt leans push back calm)
	; (roll-spring at dt leans push back calm)
	;what is pushed east and south, and comes back, on by dt seconds: at how
	;far it has gone each way, and how fast it goes
	(each (lambda (i lean)
			(defq j (+ i +sway_fast_east) fast (elem-get at j))
			(setq fast (+ fast (* dt (- (* lean push) (* (elem-get at i) back) (* fast calm)))))
			(elem-set at j fast)
			(elem-set at i (+ (elem-get at i) (* dt fast))))
		(list +sway_east +sway_south) leans))

(defun roll-flurry (at dt leans)
	; (roll-flurry at dt leans)
	;the snow of a globe on by dt seconds: shaken up by how fast it is sent
	;to a side, so by a box that is tilted another way, and not by one held
	;at a tilt, and down again in its own time
	(roll-spring at dt leans +flurry_push +flurry_back +flurry_calm)
	(bind '(& & east south up round) at)
	(elem-set at +snow_up (max +double_0 (min +double_1 (+ up (* dt (- (* +flurry_shake (+ (* east east) (* south south)) (- +double_1 up)) (* up +flurry_fall)))))))
	(elem-set at +snow_round (+ round (* dt (+ +flurry_round (* up +flurry_whirl))))))

(defun roll-far (a b)
	; (roll-far a b) -> double
	;how far apart two places are, across the board
	(defq x (- (first a) (first b)) z (- (third a) (third b)))
	(sqrt (+ (* x x) (* z z))))

(defun slope-high (much over)
	; (slope-high much over) -> y
	;how high the floor of a slope is so far over to its low side from the
	;middle, there being so much of it, 0 where it begins to 1
	(* much +slope_high (max +double_0 (min +double_1 (/ (- +slope_wall over) (const (* +double_2 +slope_wall)))))))

(defun slope-runs (w on cell world way)
	; (slope-runs w on cell world way) -> num
	;how many cells that way from one that is of a slope or a chute are of the
	;same one
	(defq item (play-slope on cell world) count 0)
	(while (and (defq next (play-slope on (setq cell (cell-by w way cell)) world)) (= (first next) (first item)) (= (elem-get next +item_way) (elem-get item +item_way)))
		(++ count))
	count)

(defun slope-much (w on cell world along)
	; (slope-much w on cell world along) -> much
	;how much of a slope there is so far along a cell of it from the middle:
	;it comes up over the half of a cell at either end
	(defq way (elem-get (play-slope on cell world) +item_way))
	(max +double_0 (min +double_1
		(if (= (slope-runs w on cell world (way-left way)) 0) (+ +double_1 (* +double_2 along)) +double_1)
		(if (= (slope-runs w on cell world (way-right way)) 0) (- +double_1 (* +double_2 along)) +double_1))))

(defun chute-high (s long)
	; (chute-high s long) -> y
	;how high a chute so many cells long is so far along it
	(if (< s +chute_rise) (* +chute_high (/ (max +double_0 s) +chute_rise))
		(* +chute_high (/ (max +double_0 (- long s)) (- long +chute_rise)))))

(defun slope-at (w on place world)
	; (slope-at w on place world) -> :nil | (way high hard)
	;the slope or the chute a place of a board is on in a world: which way it
	;leans, how high the floor is there, and how hard it pulls that way, of
	;what a tilt does
	(defq cell (+ (* w (n2i (third place))) (n2i (first place))))
	(when (defq item (play-slope on cell world))
		(defq way (elem-get item +item_way) mid (roll-at w cell) x (- (first place) (first mid)) z (- (third place) (third mid))
			by (lambda (way) (bind '(wx wz) (elem-get *roll_ways* way)) (+ (* x (n2d wx)) (* z (n2d wz)))) over (by way))
		(cond
			((= (first item) +trick_slope)
				(defq much (slope-much w on cell world (by (way-right way))))
				(list way (slope-high much over) (* +slope_pull much)))
			(:t (defq back (slope-runs w on cell world (way-back way)) s (+ (n2d back) over +double_1/2))
				(list way (chute-high s (n2d (+ back 1 (slope-runs w on cell world way)))) (if (< s +chute_rise) (neg +chute_climb) +chute_climb))))))

(defun slope-up (place slope)
	; (slope-up place slope) -> place
	;where what rolls at a place is seen, up by the slope it is on, (slope-at)
	(defq at (cat place))
	(if slope (elem-set at 1 (+ (second at) (second slope))))
	at)

(defclass Roll (board feel &optional helped) :nil
	; (Roll board feel [helped]) -> roll
	;a try at a level, its ball at its start, helped the cells whose help was
	;had by a try before it, each to be had the once
	(enum-bind +board board w h start walls)
	(enum-bind +feel feel pull drag wash bounce)
	(defq physics (Physics (doubles +double_0 +double_0 +double_0) +double_1) place (roll-at w start) vel (doubles +double_0 +double_0 +double_0)
		weaks (list) gates (list))
	;every wall the once, a weak one and a gate a group of its own, to be
	;taken away
	(each! (lambda ()
			(defq cell (!))
			(each (lambda (way)
					(defq val (wall-at walls cell way))
					(cond
						((= val 0))
						((bits? val +side_weak)
							(push weaks (list cell way (roll-edge w cell way) :nil))
							(roll-fix physics w cell way (+ (* cell +ways) way) val))
						((>= val +side_gate_a)
							(push gates (list cell way (roll-edge w cell way) (>> val +gate_shift) :nil))
							(roll-fix physics w cell way (+ (* cell +ways) way) val))
						((roll-fix physics w cell way :walls val))))
				(cat (list +go_north +go_west) (if (= (% (inc cell) w) 0) (list +go_east) '()) (if (>= cell (* w (dec h))) (list +go_south) '()))))
		'() 0 (* w h))
	(. physics :ground :bounce bounce)
	(def this :clock +double_0 :crushed -1 :braced -1 :dropped -1 :sent :nil :batted '(-1) :board board :physics physics :place place :vel vel :on (board-on board) :weaks weaks
		;the crushers and the lasers, things of the board
		:timed (filter (# (item-is? %0 +trait_timed)) (elem-get board +board_items))
		;each gate, a +gate, and each weak wall, a +weak
		:gates gates :play (board-start board) :pull pull :drag drag :top (/ pull drag)
		;the speed that is running, seconds left, how long till a switch, and
		;the cells of the pads that are spent
		:fast +double_0 :rest +double_0 :spent (list)
		;the cell whose thing has been had, till the ball is off it, is it
		;over a gap, has it come against a wind, and how far off the middle
		;of its cell it was
		:had -1 :helped (ifn helped (list))
		;the cell of what would end the try, had it been rolled onto, and is
		;asleep till the ball is off it, -1 none
		:spared -1
		:aloft :nil :slowed :nil :far +double_1
		;the way of the chute it ran down last, and the cell at its foot, -1
		;while it is on it yet
		:foot_way :nil :foot -1
		;the water: how far it has gone east and south and how fast it goes,
		;and how hard it takes the ball along in the one world and the other
		:wash (doubles +double_0 +double_0 +double_0 +double_0) :washes (list wash wash) :run_key :nil :run :nil :shared_of :nil :shared :nil
		;is it on a cell that throws it over the gap next to it, or over that
		;gap from there
		:thrown :nil
		;the tops of walls of jelly: how far they lean east and south and how
		;fast they go; and the last knock, where it was, which way it went
		;and how hard, 0 to 1, and when
		:wobble (doubles +double_0 +double_0 +double_0 +double_0) :jolt (doubles +double_0 +double_0 +double_0 +double_0) :jolted +double_0
		;the snow of a globe: how far what flies has gone east and south, how
		;fast it goes, how much of it flies, 0 to 1, most of it as a try
		;begins, and how far round it has gone
		:flurry (doubles +double_0 +double_0 +double_0 +double_0 (const (n2d 0.9)) +double_0)
		;how hot it is, 0 cold to 1 melted
		:heat +double_0
		;the hardest knock since it was last asked, (:knocked), and is it in
		;a wind, in glue, or held by a magnet
		:knock :nil :blown :nil :glued :nil :held :nil
		;the black ball, ./foe.inc's, if there is one here
		:foe :nil
		:ball (. physics :add :ball place (list :sphere +ball_radius) :type +type_ball :mask (+ +type_foe (roll-meets (elem-get board +board_world))) :vel vel :bounce bounce :drag drag))

	(defmethod :place () (get :place this))
	(defmethod :vel () (get :vel this))
	(defmethod :world () (second (get :play this)))
	(defmethod :top () (get :top this))
	(defmethod :thrown? () (and (get :thrown this) (get :blown this)))
	(defmethod :uses (trick)
		; (. roll :uses trick) -> num
		;the uses left of a power
		(elem-get (get :play this) (play-power trick)))
	(defmethod :running (trick)
		; (. roll :running trick) -> double
		;how much of a power that is running is left, 1 all of it to 0. Speed
		;runs out; a ball is all of heavy, or light, or none of it
		(case trick
			(+trick_speed (/ (get :fast this) (/ +roll_runs (get :top this))))
			(:t (if (= (. this :weight) (if (= trick +trick_heavy) 1 -1)) +double_1 +double_0))))
	(defmethod :weight ()
		; (. roll :weight) -> num
		;1 heavy, 0 as it is, -1 light
		(elem-get (get :play this) +play_weight))
	(defmethod :spent () (get :spent this))
	(defmethod :board_left ()
		; (. roll :board_left) -> board
		;the level with none of the pads that are spent
		(board-less (get :board this) (get :spent this)))
	(defmethod :pull ()
		; (. roll :pull) -> double
		;how hard all of a tilt pulls the ball, as it is
		(* (get :pull this) (. this :weigh +weigh_quick)))
	(defmethod :weigh (field)
		; (. roll :weigh field) -> double
		;how a ball of its weight goes, a +weigh
		(elem-get (elem-get *weighs* (inc (. this :weight))) field))
	(defmethod :ready? () (<= (get :rest this) +double_0))

	(defmethod :blown? () (get :blown this))
	(defmethod :glued? () (get :glued this))
	(defmethod :held? () (get :held this))
	(defmethod :heat () (get :heat this))
	(defmethod :aloft? () (get :aloft this))
	(defmethod :lip? ()
		; (. roll :lip?) -> :t | :nil
		;is it on the lip of a pit, its middle over it: in a moment it is off it
		;or in it, and till then there is no way to ask for from there
		(and (not (get :aloft this)) (gap-at? (get :on this) (. this :cell))))
	;what last sent it elsewhere, a +trick: where it has come to may have
	;nothing on it, or another thing
	(defmethod :sent () (get :sent this))

	(defmethod :knocked ()
		; (. roll :knocked) -> :nil | (hard side)
		;the hardest knock against a wall since this was last asked: how much
		;of its most speed it took, and that wall's +side bits, 0 if a post
		(defq out (get :knock this))
		(set this :knock :nil)
		out)

	(defmethod :hit (was)
		; (. roll :hit was)
		;is what has become of its speed, from what it was, a knock
		(defq vel (get :vel this) x (- (first vel) (first was)) z (- (third vel) (third was))
			hard (/ (sqrt (+ (* x x) (* z z))) (get :top this)) last_one (get :knock this))
		;the black ball against it is no wall
		(when (and (> hard +roll_knock) (get :foe this) (. (get :foe this) :touches? this))
			(. (get :foe this) :shoved)
			(setq hard +double_0))
		(when (> hard +roll_knock)
			(defq place (get :place this) wobble (get :wobble this) top (get :top this))
			(set this :jolt (doubles (first place) (third place) (neg (/ x top)) (neg (/ z top))) :jolted (get :clock this))
			(elem-set wobble +sway_fast_east (- (elem-get wobble +sway_fast_east) (* x +roll_shove)))
			(elem-set wobble +sway_fast_south (- (elem-get wobble +sway_fast_south) (* z +roll_shove))))
		(and (> hard +roll_knock) (or (not last_one) (> hard (first last_one)))
			;the wall is the other way from where it was sent
			(set this :knock (list hard (wall-at (elem-get (get :board this) +board_walls) (. this :cell)
				(if (> (abs x) (abs z)) (if (> x +double_0) +go_west +go_east) (if (> z +double_0) +go_north +go_south)))))))

	(defmethod :cell ()
		; (. roll :cell) -> cell
		;the cell the ball is over
		(defq at (get :place this))
		(+ (* (n2i (third at)) (first (get :board this))) (n2i (first at))))

	(defmethod :play ()
		; (. roll :play) -> play
		;the state of play, a power that is running still to be used, and so
		;is the weight that broke a wall till the ball is through it
		(defq cell (. this :cell) play (elem-set (cat (get :play this)) +play_cell cell) speed (play-power +trick_speed))
		(if (some (# (eql (elem-get %0 +weak_gone) cell)) (get :weaks this)) (elem-set play +play_weight 1))
		(if (> (get :fast this) +double_0) (elem-set play speed (inc (elem-get play speed))))
		play)

	(defmethod :had? ()
		; (. roll :had?) -> :t | :nil
		;has what is under the ball been had, or is it asleep
		(defq cell (. this :cell))
		(or (= cell (get :had this)) (= cell (get :spared this))))

	(defmethod :kept ()
		; (. roll :kept) -> (num ...)
		;the try as numbers, to go on with another time, (:resume): where the
		;ball is, thousandths of a cell, the state of play but its cell, and 1
		;if what is under it has been had, else 0, and the cells of the pads
		;that are spent; none of it while the ball
		;is over a gap
		(defq place (get :place this) item (elem-get (get :on this) (. this :cell)))
		(if (or (get :aloft this) (and item (= (first item) +trick_gap))) '()
			(cat (list (n2i (* (first place) +roll_kept)) (n2i (* (third place) +roll_kept))) (rest (reduce (const push) (. this :play) (list))) (list (if (. this :had?) 1 0)) (get :spent this))))

	(defmethod :resume (kept)
		; (. roll :resume kept) -> :nil | :t
		;gone on with from where one of the same level was, (:kept), :nil and
		;nothing done if that is none or no place on it
		(bind '(w h &ignore) (get :board this))
		(when (>= (length kept) (+ +play_size 2))
			(bind '(x z &ignore) kept)
			(when (and (< 0 x (* w 1000)) (< 0 z (* h 1000)))
				(defq place (get :place this))
				(elem-set place 0 (/ (n2d x) +roll_kept))
				(elem-set place 2 (/ (n2d z) +roll_kept))
				(defq cell (. this :cell) play (reduce! (const push) (list kept) (nums cell) 2 (inc +play_size)) had (= (elem-get kept (inc +play_size)) 1))
				(. this :spend (filter! (# (< -1 %0 (* w h))) kept (+ +play_size 2) -1))
				(set this :play play :had (if had cell -1) :spared (if (play-spared? (get :on this) play) cell -1))
				(. this :meet)
				(. this :unlock +double_1)
				:t)))

	(defmethod :use (trick)
		; (. roll :use trick) -> :nil | :t
		;a power begun, one of its uses gone, :nil if there is none, or it is
		;speed that is running already. One of a weight takes hold, though the
		;ball is no more than heavy nor less than light: it may be wasted
		(defq left (. this :uses trick))
		(when (and (> left 0) (or (/= trick +trick_speed) (<= (get :fast this) +double_0)))
			(elem-set (get :play this) (play-power trick) (dec left))
			(if (= trick +trick_speed)
				(set this :fast (/ +roll_runs (get :top this)))
				(play-weigh (get :play this) trick))
			:t))

	(defmethod :spend (cells)
		; (. roll :spend cells)
		;the pads on those cells are spent, till the try is over
		(each (# (push (get :spent this) %0) (elem-set (get :on this) %0 :nil)) cells))

	(defmethod :switch ()
		; (. roll :switch) -> :nil | :t
		;the other world, :nil if it is too soon, there is no switch left, or it
		;is on the lid of the hole
		(defq counted (> (elem-get (get :board this) +board_flips) 0) play (get :play this) flips (elem-get play +play_flips))
		(when (and (. this :ready?) (board-flips? (get :board this) (. this :cell)) (or (not counted) (> flips 0)))
			(elem-set play +play_world (world-other (second play)))
			(. this :meet)
			(elem-set play +play_flips (max 0 (dec flips)))
			(set this :rest +roll_switch :had -1 :spared (if (play-spared? (get :on this) (elem-set play +play_cell (. this :cell))) (. this :cell) -1))
			:t))

	(defmethod :due? ()
		; (. roll :due?) -> :t | :nil
		;is there a thing under the ball that it has not had yet
		(defq cell (. this :cell) item (elem-get (get :on this) cell))
		(and item (not (item-is? item +trait_floor)) (/= (get :had this) cell) (/= (get :spared this) cell) (bits? (elem-get item +item_world) (. this :world))))

	(defmethod :danger? ()
		; (. roll :danger?) -> :t | :nil
		;is it on the cell of what will end the try, not come to its middle
		(and (. this :due?) (item-is? (defq item (elem-get (get :on this) (. this :cell))) +trait_ends)
			(nand (= (first item) +trick_trapdoor) (< (. this :weight) 0))))

	(defmethod :spared? ()
		; (. roll :spared?) -> :t | :nil
		;is the ball on what is asleep
		(/= (get :spared this) -1))

	(defmethod :unlock (down)
		; (. roll :unlock down)
		;the gates that are open in its state of play and were not let by,
		;so far down as they begin
		(defq open (elem-get (get :play this) +play_open))
		(each (lambda (gate)
				(enum-bind +gate gate cell way key)
				(when (and (not (elem-get gate +gate_down)) (bits? open key))
					(. (get :physics this) :unfix (+ (* cell +ways) way))
					(elem-set gate +gate_down down)))
			(get :gates this)))

	(defmethod :meet ()
		; (. roll :meet)
		;the ball stopped by the walls of the world it is in, no others
		(. (get :physics this) :mask (get :ball this) (+ +type_foe (roll-meets (. this :world)))))

	(defmethod :out (from to)
		; (. roll :out from to) -> :nil | way
		;which way the ball rolls out of a tunnel's mouth, on as it went in,
		;or off a bridge, or flung or batted, on as that goes, or :nil, it stops there, for a wall
		;or what is no place to be rolled to
		(bind '(x & z) (get :vel this))
		(defq w (first (get :board this)) walls (elem-get (get :board this) +board_walls))
		(when (item-is? (elem-get (get :on this) from) +trait_straight)
			(setq x (n2d (- (% to w) (% from w))) z (n2d (- (/ to w) (/ from w)))))
		(defq way (if (> (abs x) (abs z)) (if (> x +double_0) +go_east +go_west) (if (> z +double_0) +go_south +go_north)))
		(unless (or (wall-stops? walls to way (. this :world))
				(and (defq item (elem-get (get :on this) (cell-by w way to))) (or (= (first item) +trick_gap) (item-is? item +trait_ends)))
				(trick-at? +trick_magnet (get :on this) (cell-by w way to) (. this :world)))
			way))

	(defmethod :have (cell)
		; (. roll :have cell) -> :nil | said
		;what is on the cell the ball has come to done, and the ball put
		;where a jump has sent it
		(defq play (elem-set (get :play this) +play_cell cell) had (list) said (play-come (get :board this) (get :on this) play had))
		(set this :had cell)
		(. this :spend had)
		;what does nothing for it, for what it weighs, sends it back
		(if (eql said +said_refused) (nums-scale (get :vel this) +roll_refused (get :vel this)))
		(when (eql said +said_helped)
			(if (find cell (get :helped this)) (setq said :nil) (push (get :helped this) cell)))
		(. this :unlock +double_0)
		(when (eql said +said_jumped)
			(set this :sent (first (elem-get (get :on this) cell)))
			(defq to (first play) at (roll-at (first (get :board this)) to) place (get :place this) vel (get :vel this))
			(defq way (if (/= (first (elem-get (get :on this) cell)) +trick_jump) (. this :out cell to)))
			(elem-set place 0 (first at))
			(elem-set place 2 (third at))
			(nums-sub vel vel vel)
			(when way
				(bind '(x z) (elem-get *roll_ways* way))
				(elem-set vel 0 (* +roll_out (n2d x)))
				(elem-set vel 2 (* +roll_out (n2d z))))
			(. this :meet)
			;what is there is had, not taken again till it is come back to
			(set this :had to))
		said)

	(defmethod :drawn ()
		; (. roll :drawn) -> (dx dz)
		;which way a magnet draws the ball, and is it held: how far off the
		;middle of its cell it is if it is, else a cell's length at most towards those
		;next to it with no wall between, 0 0 if none
		(defq board (get :board this) w (first board) walls (elem-get board +board_walls) on (get :on this) place (get :place this)
			cell (. this :cell) world (. this :world) x +double_0 z +double_0
			to (# (defq mid (roll-at w %0)) (list (- (first mid) (first place)) (- (third mid) (third place)))))
		(set this :held (and (trick-at? +trick_magnet on cell world) (< (roll-far place (roll-at w cell)) +roll_hold)))
		(cond
			((get :held this) (to cell))
			(:t (each (lambda (way)
						(unless (wall-stops? walls cell way world)
							(when (trick-at? +trick_magnet on (defq by (cell-by w way cell)) world)
								(bind '(dx dz) (to by))
								(setq x (+ x (max +double_-1 (min +double_1 dx))) z (+ z (max +double_-1 (min +double_1 dz)))))))
					(list +go_north +go_east +go_south +go_west))
				(list x z))))

	(defmethod :shut (cell)
		; (. roll :shut cell) -> double
		;how far shut the crusher on a cell is, 0 one that is asleep, and no
		;further than the ball that stopped it
		(cond
			((= cell (get :spared this)) +double_0)
			((defq shut (crush-shut cell (get :clock this)))
				(if (= cell (get :braced this)) (min shut +crush_braced) shut))))

	(defmethod :crush (dt)
		; (. roll :crush dt) -> :nil | said
		;dt more seconds gone by for the crushers: a ball in one as it shuts
		;is lost, but a heavy one that stops it, the once, and is as it was
		;before it was heavy; and one that comes to it shut is held off
		(defq cell (. this :cell) was (get :clock this) now (+ was dt))
		(set this :clock now)
		;opened again, it is a crusher like any other
		(and (/= (defq braced (get :braced this)) -1) (= (crush-shut braced now) +double_0) (set this :braced -1))
		(when (and (/= cell (get :spared this)) (/= cell (get :braced this)) (not (get :aloft this)) (eql (play-timed? (get :on this) cell (. this :world)) +trick_crusher)
				(> (crush-shut cell now) +double_1/2))
			(defq place (get :place this) vel (get :vel this) i (if (= (elem-get (elem-get (get :on this) cell) +item_way) +go_north) 2 0)
				mid (elem-get (roll-at (first (get :board this)) cell) i) off (- (elem-get place i) mid) side (if (< off +double_0) +double_-1 +double_1))
			(cond
				((< (abs off) +crush_reach)
					(when (<= (crush-shut cell was) +double_1/2)
						(cond
							((> (. this :weight) 0)
								(elem-set (get :play this) +play_weight 0)
								(set this :braced cell)
								+said_braced)
							(:t (set this :crushed cell)
								+said_lost))))
				((< (abs off) +crush_off)
					(elem-set place i (+ mid (* side +crush_off)))
					(defq fast (* side (elem-get vel i)))
					(when (< fast +double_0)
						(set this :knock (list (/ (abs fast) (get :top this)) +side_steel))
						(elem-set vel i (* side (abs fast) +roll_bounce)))
					:nil))))

	(defmethod :lit (cell)
		; (. roll :lit cell) -> double
		;how bright the laser on a cell is, 0 one that is asleep
		(if (= cell (get :spared this)) +double_0 (laser-lit cell (get :clock this))))

	(defmethod :burn ()
		; (. roll :burn) -> :nil | said
		;lost if it touches a beam of a laser that is lit: they go from corner
		;to corner of its cell
		(defq cell (. this :cell))
		(when (and (eql (play-timed? (get :on this) cell (. this :world)) +trick_laser)
				(not (get :aloft this)) (/= cell (get :spared this)))
			(defq place (get :place this) mid (roll-at (first (get :board this)) cell) x (- (first place) (first mid)) z (- (third place) (third mid)))
			(and (> (. this :lit cell) +double_1/2) (< (* (min (abs (- x z)) (abs (+ x z))) (const (sqrt +double_1/2))) +laser_touch)
				+said_lost)))

	(defmethod :slope ()
		; (. roll :slope) -> :nil | (way high hard)
		;the slope or the chute the ball is on, (slope-at)
		(unless (get :aloft this) (slope-at (first (get :board this)) (get :on this) (get :place this) (. this :world))))

	(defmethod :stands ()
		; (. roll :stands) -> place
		;where the ball is seen, as high as what it is on, (slope-up)
		(slope-up (get :place this) (. this :slope)))

	(defmethod :slid ()
		; (. roll :slid) -> (ax az)
		;how hard what the ball is on pulls it down, 0 0 if it is level: a
		;chute the more if it runs down it, and the lip of a pit, that its
		;middle is over, in as a slope does, so it hangs on none
		(defq place (get :place this) w (first (get :board this)) cell (. this :cell))
		(cond
			((defq slope (. this :slope))
				(bind '(way & hard) slope)
				(bind '(x z) (map (const n2d) (elem-get *roll_ways* way)))
				(defq vel (get :vel this) down (/ (+ (* x (first vel)) (* z (third vel))) (get :top this)))
				(and (= (first (play-slope (get :on this) cell (. this :world))) +trick_chute) (> hard +double_0) (> down +double_0)
					(progn (setq hard (- +chute_run (* down (const (- +chute_run +double_1)))))
						(set this :foot_way way :foot -1)))
				(cond
					((= (first (play-slope (get :on this) cell (. this :world))) +trick_slope)
						(setq hard (* hard (/ (. this :weigh +weigh_slope) +slope_pull) (. this :weigh +weigh_quick))))
					((setq hard (* hard (. this :weigh +weigh_quick) (if (> down +double_0) +double_1 (/ (. this :weigh +weigh_climb) +chute_climb))))))
				(setq hard (* (get :pull this) hard))
				(list (* hard x) (* hard z)))
			((. this :lip?)
				(defq mid (roll-at w cell) dx (- (first mid) (first place)) dz (- (third mid) (third place))
					hard (/ (* (. this :pull) +slope_pull) (max +roll_still (sqrt (+ (* dx dx) (* dz dz))))))
				(list (* hard dx) (* hard dz)))
			;off the foot of a chute it is to get to the end of the next cell if
			;it is not braked: so much of what its floor takes of its speed is
			;made up, none where it slides as far by itself
			((and (defq way (get :foot_way this)) (find (get :foot this) (list -1 cell)))
				(set this :foot cell)
				(bind '(x z) (map (const n2d) (elem-get *roll_ways* way)))
				(defq vel (get :vel this) down (max +double_0 (+ (* x (first vel)) (* z (third vel)))) drag (* (get :drag this) (. this :weigh +weigh_quick))
					hard (* down (max +double_0 (- drag (* (. this :weigh +weigh_quick) (/ (get :top this) +chute_on))))))
				(list (* hard x) (* hard z)))
			(:t (set this :foot_way :nil)
				(list +double_0 +double_0))))

	(defmethod :warm (dt)
		; (. roll :warm dt) -> :nil | said
		;dt seconds hotter in a furnace, or cooler out of one, lost if it
		;melts. What a long one is too much for gets hot as it rolls as well,
		;so no floor is quick enough to get it through
		(defq hot (trick-at? +trick_furnace (get :on this) (. this :cell) (. this :world)) rate (* dt (. this :weigh +weigh_heat))
			by (/ rate +heat_up))
		(and hot (not (play-fits? (get :play this) (elem-get (get :on this) (. this :cell))))
			(setq by (max by (/ (* dt (vec-length (get :vel this))) +heat_far))))
		(defq heat (if (and hot (not (get :aloft this))) (+ (get :heat this) by) (max +double_0 (- (get :heat this) (/ rate +heat_down)))))
		(set this :heat heat)
		(if (>= heat +double_1) +said_lost))

	(defmethod :slosh (dt lean_x lean_z)
		; (. roll :slosh dt lean_x lean_z)
		;what goes on whatever the ball does, by dt seconds, the box tilted
		;that way, no more than all the way however hard it is asked to: the
		;water, the walls if they are of jelly, the snow, a gate that is open
		;going down, and a black ball that is lost
		(defq most (max +double_1 (sqrt (+ (* lean_x lean_x) (* lean_z lean_z)))) leans (list (/ lean_x most) (/ lean_z most)))
		(roll-spring (get :wash this) dt leans +roll_swell +roll_ebb +roll_calm)
		(roll-spring (get :wobble this) dt leans +roll_push +roll_back +roll_settle)
		(roll-flurry (get :flurry this) dt leans)
		(and (defq foe (get :foe this)) (. foe :gone) (set foe :gone_for (+ (get :gone_for foe) dt)))
		(each (# (if (defq down (elem-get %0 +gate_down)) (elem-set %0 +gate_down (min +double_1 (+ down (/ dt +roll_sink)))))) (get :gates this)))

	(defmethod :deep ()
		; (. roll :deep) -> double
		;how much more water there is where the ball is than where all of it
		;is still, about -1 to 1, 0 where there is none
		(bind '(east south &ignore) (get :wash this))
		(defq at (get :place this) world (. this :world) cell (. this :cell))
		(cond
			((= (elem-get (get :washes this) (if (= world +side_dark) 1 0)) +double_0) +double_0)
			(:t ;the run it is in is found again as it comes to another cell
				(bind '(w h start hole walls &ignore) (get :board this))
				(unless (eql (defq key (+ (* cell 4) world)) (get :run_key this))
					(unless (eql world (get :shared_of this))
						(set this :shared_of world :shared (roll-share walls w h world)))
					(set this :run_key key :run (roll-run walls w cell world)))
				(bind '(up_x up_z) (roll-heap (get :run this) (first at) (third at)))
				(bind '(more_x more_z) (elem-get (get :shared this) cell))
				(+ (* east (+ up_x more_x)) (* south (+ up_z more_z))))))

	(defmethod :taken ()
		; (. roll :taken) -> (ax az)
		;how hard the water the ball is in takes it along, 0 0 where there is
		;none, only the ways its cell is open: no harder on a heavy ball, for
		;what a tilt does to it, than on any
		(defq hard (* (. this :weigh +weigh_quick) (elem-get (get :washes this) (if (= (. this :world) +side_dark) 1 0))))
		(cond
			((= hard +double_0) (list +double_0 +double_0))
			(:t (bind '(& & east south) (get :wash this))
				(defq open (roll-open (elem-get (get :board this) +board_walls) (. this :cell) (. this :world)))
				(list (if (bits? open +open_across) (* hard east) +double_0) (if (bits? open +open_down) (* hard south) +double_0)))))

	(defmethod :lean (lean_x lean_z)
		; (. roll :lean lean_x lean_z)
		;the pull of a tilt, each way -1 to 1, and of a wind the ball is in:
		;faster along it, and slower against it, with no boost; and glue holds
		;it back whichever way it goes, with none either; and a magnet draws
		;it, and lets it lean no more than a little off once it has it
		(defq far (max +double_1 (sqrt (+ (* lean_x lean_x) (* lean_z lean_z)))) pull (/ (. this :pull) far)
			ax (* lean_x pull) az (* lean_z pull) vel (get :vel this) cell (. this :cell) world (. this :world) w (first (get :board this)) on (get :on this) item (elem-get on cell)
			boost (if (> (get :fast this) +double_0) +roll_boost +double_1) push +double_0 wx push wz push stuck push)
		(set this :blown :nil)
		(when (and item (= (first item) +trick_wind) (bits? (elem-get item +item_world) world))
			(bind '(x z) (elem-get *roll_ways* (elem-get item +item_way)))
			(setq wx (n2d x) wz (n2d z))
			(when (< (roll-far (get :place this) (roll-at w cell)) +roll_blow)
				(defq against (< (+ (* ax wx) (* az wz)) +double_0))
				(setq push (* (get :pull this) (. this :weigh +weigh_wind) (if against +roll_against +roll_wind)))
				(set this :blown :t)
				(if against (setq boost +double_1))
				;thrown, straight and to the middle, whichever way it leans
				(when (and (play-throws? w on cell world) (<= (. this :weight) 0))
					(defq place (get :place this) mid (roll-at w cell) hurl (* (get :top this) +roll_hurl) side (* hurl +double_2))
					(elem-set vel 0 (+ (* hurl wx) (* side (abs wz) (- (first mid) (first place)))))
					(elem-set vel 2 (+ (* hurl wz) (* side (abs wx) (- (third mid) (third place))))))))
		;against one it has no run at a gap that is next, as the solver has it
		(unless (and item (= (first item) +trick_gap))
			(set this :thrown (if (<= (. this :weight) 0) (play-throws? w on cell world)))
			(set this :slowed (< (+ (* (first vel) wx) (* (third vel) wz)) +double_0)))
		(set this :glued (and (trick-at? +trick_glue on cell world)
			(< (roll-far (get :place this) (roll-at w cell)) +roll_glue)))
		(if (get :glued this) (setq boost +double_1 stuck (* +roll_stuck (. this :weigh +weigh_glue)) ax (- ax (* stuck (first vel))) az (- az (* stuck (third vel)))))
		(setq ax (+ (* ax boost) (* wx push)) az (+ (* az boost) (* wz push)))
		;the water takes it along, only the ways its cell is open
		(bind '(east south) (. this :taken))
		(setq ax (+ ax east) az (+ az south))
		(bind '(down_x down_z) (. this :slid))
		(setq ax (+ ax down_x) az (+ az down_z))
		(bind '(dx dz) (. this :drawn))
		(if (get :held this)
			(setq ax (- (+ (* lean_x pull) (* dx +roll_draw)) (* +roll_damp (first vel))) az (- (+ (* lean_z pull) (* dz +roll_draw)) (* +roll_damp (third vel))))
			(setq ax (+ ax (* pull +roll_near_by dx)) az (+ az (* pull +roll_near_by dz))))
		(. (. (get :physics this) :mover) :set (get :ball this) :accel (doubles ax +double_0 az)))

	(defmethod :weak ()
		; (. roll :weak) -> :nil | said
		;a weak wall gone through by a ball that is heavy, and one gone
		;through stood up again once it is clear of it
		(defq place (get :place this) physics (get :physics this) w (first (get :board this)) said :nil)
		(each (lambda (weak)
				(enum-bind +weak weak cell way at gone)
				(defq far (roll-far place at) group (+ (* cell +ways) way))
				(cond
					(gone (when (> far +roll_clear)
						(roll-fix physics w cell way group +side_both)
						(elem-set weak +weak_gone :nil)))
					((and (> (. this :weight) 0) (roll-against place at way))
						(. physics :unfix group)
						;gone, from the cell it was broken from
						(elem-set weak +weak_gone (. this :cell))
						(elem-set (get :play this) +play_weight 0)
						(setq said +said_broke))))
			(get :weaks this))
		said)

	(defmethod :over ()
		; (. roll :over) -> :nil | said
		;the ball over a gap: over it if it came fast enough, and in it if not
		(defq place (get :place this) vel (get :vel this) cell (. this :cell) item (elem-get (get :on this) cell)
			over (and item (= (first item) +trick_gap)) speed (vec-length vel) mid (roll-at (first (get :board this)) cell))
		(cond
			((not over)
				;come down past it, most of its speed gone in the thud, so it can
				;be stopped in the cell it lands on
				(when (get :aloft this)
					(nums-scale vel (/ (* (get :top this) +roll_land) (max speed +roll_still)) vel)
					(set this :aloft :nil))
				:nil)
			((get :aloft this) :nil)
			((defq way (get :thrown this))
				;as straight and as fast as it is thrown, wherever it left from
				(bind '(x z) (elem-get *roll_ways* way))
				(elem-set vel 0 (* (get :top this) +roll_hurl (n2d x)))
				(elem-set vel 2 (* (get :top this) +roll_hurl (n2d z)))
				(set this :aloft :t :thrown :nil)
				+said_leapt)
			((and (> (get :fast this) +double_0) (<= (. this :weight) 0) (not (get :slowed this)) (>= speed (* (get :top this) +roll_leap)))
				(set this :aloft :t :fast +double_0)
				+said_leapt)
			;the edge holds it a little way in
			((< (max (abs (- (first place) (first mid))) (abs (- (third place) (third mid)))) (- +double_1/2 +roll_edge)) +said_lost)))

	(defmethod :step (dt lean_x lean_z)
		; (. roll :step dt lean_x lean_z) -> (said ...)
		;the ball rolled on dt seconds, no more than +roll_dt, with the board
		;tilted that way, and what came to be
		(defq said (list) place (get :place this) physics (get :physics this) board (get :board this) w (first board))
		(each (# (set this %0 (max +double_0 (- (get %0 this) dt)))) '(:fast :rest))
		(. this :slosh dt lean_x lean_z)
		;in the air it goes on as it was
		(. (. physics :mover) :set (get :ball this) :mass (. this :weigh +weigh_mass) :drag (if (get :aloft this) +double_0 (* (get :drag this) (. this :weigh +weigh_quick) (+ +double_1 (* +roll_deep (max +double_0 (. this :deep)))))))
		(if (get :aloft this) (. (. physics :mover) :set (get :ball this) :accel :nil) (. this :lean lean_x lean_z))
		(defq was (cat (get :vel this)) foe (get :foe this))
		(cond
			((not foe))
			((. foe :gone) (setq foe :nil))
			((. foe :lean this dt lean_x lean_z)))
		(. physics :step dt)
		(if foe (. foe :on this dt))
		(elem-set place 1 +ball_radius)
		(elem-set (get :vel this) 1 +double_0)
		(. this :hit was)
		(if (defq one (. this :weak)) (push said one))
		(if (defq one (. this :over)) (push said one))
		(if (defq one (ifn (ifn (. this :crush dt) (. this :burn)) (. this :warm dt))) (push said one))
		(defq cell (. this :cell) far (roll-far place (roll-at w cell)) item (elem-get (get :on this) cell) had (get :had this))
		(if (/= (get :spared this) cell) (set this :spared -1))
		(and (/= had -1) (or (/= had cell) (> far +roll_off)) (set this :had -1))
		;nothing under it is come to while it is in the air
		(when (and (< far +roll_near) (not (get :aloft this)))
			(if (board-out? board cell (. this :world)) (push said +said_won))
			(and item (/= (get :had this) cell) (/= (get :spared this) cell) (bits? (elem-get item +item_world) (. this :world))
				;on it, or going away from it again
				(or (< far +roll_on) (and (< far +roll_pass) (> far (get :far this))))
				(defq one (. this :have cell)) (push said one)))
		(set this :far far)
		said))

;module
(export-classes '(Roll))
(export-symbols '(slope-at slope-up slope-high slope-much slope-runs chute-high +chute_rise +slope_wall +slope_high crush-shut laser-lit timed-at timed-left roll-at roll-far water-stops? roll-open roll-run roll-heap roll-share roll-meets +roll_hold +roll_draw +roll_damp *roll_ways* *weighs*))
(env-pop)
