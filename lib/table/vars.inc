;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A table for a game of two sides, the vars of the app that is played at it
; and the numbers it goes by: what is there as it runs is the app's own, and all
; of lib/table/ goes by these names, as lib/gpu/app_view.inc does by its.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/scodes.inc")
(import "././nest/lit.inc")
(import "./sets.inc")
(import "./match.inc")

(enums +event +event_size
	(enum prev music next)
	(enum run)
	(enum new undo redo agree give_up)
	(enum first back auto on last)
	(enum white black level view smooth rays set day)
	(enum solve)
	(enum library famous open item))

;those of a game's own are after these, as many as it says, and the timer after them
(enums +select 0
	(enum main tip think_task think_reply games picker))

;who plays a side
(enums +by 0
	(enum person machine))

;the views there are: from white's chair and from black's, and, with its lines side by side, from
;straight over it
(enums +seat 0
	(enum white black over))

;an eye on its way to a view: when it began, where it was and is to be, each how far round, how far up and how
;flat, and what it saw as it began, how far across and up that was and how much; and one that leaves the view
;from straight over, how flat it was
(enums +swing 0
	(enum began was to had))
(enums +unflat 0
	(enum began was))

;a man as he is seen, what he is and where; and one on his way: known by the square he began on, what he is to
;be, from where to where, when he began and how long he takes, how high he goes, does he go over the others, and
;the places he comes down at between
(enums +stand 0
	(enum man place))
(enums +go 0
	(enum own man from to began takes high over between))

;how far round and how far up the eye is from a chair, till it is dragged to another
(defq +chair_round 0.45d +chair_up 0.62d)

(defq +sizes ''((640 480) (1024 768) (1280 960)) +small ''(640 480)
	;how many mirrors are seen, each in the one before
	+mirrors 2
	;and how deep glass is looked into as it moves, :glass of a (Lit): a set of it is near to what it is held still
	+glass_moving ''(5 2 3)
	;how all was left, the game too, and how long the machine may think of a move, by how hard it is to be
	*config* :nil
	*levels* (list (/ +second 5) +second (* 5 +second))
	;how long after a move of a game that plays itself the next is made
	+auto_time (* 2 +second)
	;how long a man takes to go to his square, and how high he goes on the way, one who leaps over others; the same of
	;one who goes to or from behind the board, over them all; and, of more than there are in a move, how long each
	;takes and how long after the one before he goes
	+glide_time 450000 +glide_high 5d +glide_leap 36d
	+glide_over_time 800000 +glide_over 85d +glide_move 2 +glide_all_time 1100000 +glide_next 30000
	;how long the picture is drawn as one that moves after what last moved in it
	+stir_time 150000
	;how long a view from straight over takes to see as an eye does, as it is turned by hand
	+unflat_time 400000
	;how far up the eye is straight over it. And how long it takes to come round to a view, how much of that is
	;its going out, and its coming in, how far round is as near either way, and how much of the lens is left, its
	;eye as much further off, as it comes to where its lines are side by side
	+over_up 1.57d +swing_time 2000000 +swing_out 0.3d +swing_half 2.5d +lens 0.42d +lens_left 0.25d +flat_off 600d
	;how far a drag of all of the picture turns the board, how low and high the eye may go, and how near and far,
	;of as far as has all of it in the frame; and how far the pointer goes, of half the picture, before it is a
	;man that is dragged
	+drag_least 0.03d
	+drag_turn 3d +eye_low 0.12d +eye_high 1.5d +eye_near 0.35d +eye_far 1.6d
	;the light of the sky, the sun's by day and by night the moon's: how wide it is, for how soft its shadows are,
	;how much higher it is than the day's own, that is low for a land, how bright each is, and where in the day the
	;first game begins, in (day-state)'s seconds; how many times slower than those it goes, a day and a night in some
	;66 minutes; and how often a picture that is held still has a ray more of it, us, so no shadow is seen to jump
	+light_wide 0.05d +sky_lift 3d +sun_gain 1.35d *moon_light* (doubles 0.24d 0.3d 0.44d) +day_first 40d +day_slow 6d +day_every 250000
	;the lamp on the table: how dark it is as it comes on, its light, near white, how far it reaches, how big it
	;is, for how soft its shadows are, and where its light, that is straight down and out, ends and is full
	+lamp_dark 0.1d *lamp_light* (doubles 1.95d 1.87d 1.72d) +lamp_far 1400d +lamp_big 16d +lamp_cone (doubles 0.06d 0.25d)
	;what there is of the room, which is all a metal has to mirror: low and high by night, how much more as the
	;lamp is on, and by day, over how much of the sky comes in, warm so that gold is not green by it
	*night_low* (doubles 0.06d 0.07d 0.1d) *night_high* (doubles 0.08d 0.1d 0.16d) *lamp_room* (doubles 0.3d 0.28d 0.24d) *day_room* (doubles 0.18d 0.13d 0.04d) +haze_in 0.65d
	;how far is seen, many times as far as the eye ever is, as on its way to see its lines side by side that is
	;further than a world in the air is seen; and the dark of the room about the table
	+far 8000d +backdrop (doubles 0.05d 0.048d 0.055d 1d))

(defq game :nil select :nil timer_at 0 id :t render :nil given 0 frame_took 0 due 0 music :nil since (pii-time) frame_last (pii-time) frames 0
	want +small size +small shown :nil zoom 1 held (list) began (pii-time)
	board :nil lit :nil set_on 0
	;the eye: how far round and up it is, how far off of what has all in the frame, and which view it is; and
	;where that is, for what it was worked out
	round_by +chair_round up_by +chair_up near_by 1d flat_by 0d unflat :nil from +seat_white swing :nil swing_by 0d fit :nil fit_of :nil
	;the chair last sat in, and how far round and up the eye is from a chair, as it was last dragged: the same
	;from either, and come back to from over the board
	seat +seat_white sat_round +chair_round sat_up +chair_up
	;how much of the way off it is to where the board is in the frame whichever way it is turned, as it comes
	;right round: once out, round, and once in, not out and in for each corner that goes by
	round_off 0d
	;how smooth it is, (Smooth), and is it moving
	smooth :nil moving :t
	;the picture moves till then, and the men that are on their way, a (+go) each,
	;and what is to be done after that, each a function that sets another going
	stir_till 0 glide :nil after (list)
	;each man as he is seen, a (+stand), by the square he began on, :nil where there was none
	stands (map! (lambda () :nil) (list) 0 +squares)
	;the game, who plays each side, how hard the machine is, and what it thinks with, and till when it does
	match :nil sides (list +by_person +by_machine) level 1 think :nil think_till :nil
	;the day as it is, (day-on), how long it has gone on here, seconds, and when that was last seen to, and when
	;a picture held still is next to have more of it
	day :nil day_at 0d day_seen (pii-time) day_due 0 sun_at :nil moon_way :nil sun :nil haze :nil above :nil daylight :nil shine :nil night 0d lamp_on :nil
	;what each side has used of its time, white's and then black's, us; what the clock shows of it, secs, and what
	;it was as the last move was made; and of a game that tells, what it was at each place in it, (pgn-used)
	used (list 0 0) clock_shows :nil clock_moved :nil timed_at :nil
	;the square that is picked, the moves that wait for the one playing to say which, and the pointer: its
	;buttons, where it was, where it was pressed, was that on the man picked already, was it on a square he may go
	;to, and is the board turned by it
	picked :nil made :nil pressed 0 pointer '(0 0) pressed_at '(0 0) again :nil aimed :nil turning :nil drag_by -1d
	;does the machine play on, (table-run-flip)
	running :t
	;does the game play itself, when its next move is due
	auto :nil auto_due 0
	;the one shown of the list of games, the file of those, and them, till when one who is asked is waited on, and
	;the file picker
	game_at :nil games_file :nil games (list) fetch_till 0 picker :nil
	;is the theme's ink a light one, (table-chairs)
	ink_light 0)
