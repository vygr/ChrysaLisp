;Telemetry: the runs of the mesh watched as they go, as a pit's monitor,
;each a *Telemetry service, lib/task/watch.inc, on any machine: a tab for
;a training, of Drive's drivers, Robots' crew or Worlds' bot, whoever started it, and
;a tab each Drive that runs, what its game shows. The runs are looked for
;every few seconds, the tabs made and taken out with them; the training
;heard as long as it is there, a Drive while its tab is shown; all a run
;said before is told again as it is joined, then the rest as it goes. The
;record of each training is kept here too, telemetry.tre in the user's home, and
;shown as the app opens, a training going or not, (record-add).
;
;A race it runs is shown as a timing screen is: the circuit, its laps and
;the clock; Drive's own map of it, lib/nav/race_plan.inc, each car a dot on it
;moving smoothly between the four frames a second it is told; the tower, each car by its place, its
;gap, its last and best laps, the fastest of the race marked; a car looked
;at, chosen by its button or its row, its readouts and the traces of its
;last minute, speed, braking, what its driver asks and where it is across
;the road; and the result when it is done.
;
;A training it runs, drivers learning by racing, PPO: each driver
;in a row, a chart of each one's mean a step with each race a dot as it
;lands, and one of each one's gain at each measure, lib/motion, eased; the
;best network so far, nn-view; and the pace of it.
(defq *app_root* (path-to-file))
;debug options
(case :nil
(0 (import "lib/debug/frames.inc")))
(import "lib/consts/numbers.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/task/watch.inc")
(import "./race.inc")
(import "./record.inc")
(import "apps/demos/drive/livery.inc")

;the most cars of a race, the most candidates shown, and the rows shown
;of the exchange's roster and of those offered, and of the brains of Robots,
;those of its crew and those to be had
(defq +cars_most 12 +rows 12 +roster_rows 16 +offer_rows 16 +squad_rows 12 +brain_rows 28)

(enums +event +event_size
	(enum start stop clear tab)
	;a car's button, a row of the tower, a row of the training table, its
	;driver's network shown, (net-show), a row of the exchange's roster
	;and of those offered, and its buttons, (drivers.inc)
	(erange car +cars_most) (erange row +cars_most) (erange cand +rows)
	(erange roster +roster_rows) (erange offer +offer_rows)
	(enum add up down remove delete)
	;a row of the brains of Robots' crew and of those to be had, and their
	;buttons, (brains.inc)
	(erange squad +squad_rows) (erange brain +brain_rows)
	(enum brain_keep brain_use brain_best brain_drop))

(enums +select 0
	(enum main tip timer train peer offer fetch))

;a picture's place, of *panes*: its backdrop, its canvas and how big that
;is, and whether it is clear, in front of another
(enums +picture 0
	(enum back canvas w h front))
;a candidate of the training, of cands: its shape and network, its mean
;places, ((step mean) ...), its last (mean low high) and its last gain,
;:in, :best or :dropped, its colour, the one it was copied from if any,
;its steps before the run was started, which chart it is on, and the one
;dropped for it, whose colour and chart it took, if any; and the charts,
;the first and the second of a colour
(enums +trainee 0
	(enum hp description means last gain state colour from learnt chart before))
(enums +chart 0
	(enum mean seats))
;a line of theirs, (charts-show), as a Chart takes it, then its chart
(enums +plotted 0
	(enum id colour points faint chart))
;a tab of a race, of race_tabs: its run, a +watch_run, its mbox :nil one
;ended, its page, the mailbox and the reader it is heard by, and its
;race's state as it is held when not shown, (race-state)
(enums +watched 0
	(enum run page mbox reader state))
;a car's lap, of car_gaps
(enums +car_lap 0
	(enum lap gap ms))
;the tower's columns, +tower, and the column of a table's chips, there
;and in the exchange's, +roster_cols
(enums +tower_col 0
	(enum place chip driver moved lap int gap s1 s2 s3 last best kmh touches))
(defq +chip_col +tower_col_chip)
;the record's file: what says it is one, the things of it, where the
;window was, and the user's drivers' own, the last, (record-load); the most
;a file has, one of before having the races it kept before that last
(enums +record_kept 0
	(enum tag things bounds own))
(defq +record_kept_most (inc +record_kept_size))
;the trainings there are, by their place in +trainings, and one of them:
;what its run is named, the task that is it, :nil one that is run by hand,
;and the tab it is shown in
(enums +trainings 0
	(enum drive robots worlds))
(enums +trained 0
	(enum name task page))
;the tabs, one row of them for all: each demo's own, its training and what
;that is for, then the races', each session's own, the last
(enums +page 0
	(enum drive drivers robots squad worlds races))

(defq
	;a frame each twentieth of a second, the training looked for every three
	;seconds; the races landed drawn every quarter second, their pace over
	;the last five
	+frame_rate 50000 +look_rate (* 3 +second) +flush_rate 250000 +pace_span (* 5 +second)
	;the trainings there are, a +trained each; the one looked at, by its place;
	;and which of them each demo's tab is of
	+trainings `'(("Drive drivers" "apps/demos/drive/train_task.lisp" ,+page_drive) ("Robots crew" "apps/demos/robots/train_task.lisp" ,+page_robots) ("Worlds bot" :nil ,+page_worlds))
	chosen +trainings_drive
	+page_trainings `'(,+trainings_drive ,+trainings_drive ,+trainings_robots ,+trainings_robots ,+trainings_worlds)
	;the least sizes of the pictures
	+map_w 420 +map_h 300 +race_chart_h 150 +traces_w 450 +traces_h 180 +chart_w 560 +mean_h 180 +gain_h 170 +net_w 320 +net_h 250 +races_h 200
	;a race's slot before it lands, and as it is done, no more known of it
	+races_slot 0xff262c36 +races_done 0xff3e4a5c
	;the words of the tables, the readouts and the header
	+table_font (create-font "fonts/Hack-Regular.ctf" 12)
	+big_font (create-font "fonts/OpenSans-Regular.ctf" 22)
	+read_font (create-font "fonts/OpenSans-Regular.ctf" 17)
	+head_font (create-font "fonts/OpenSans-Regular.ctf" 18)
	;the colours of a row's words: in, dropped, the best; the race's
	;fastest lap; the row and the button of the car looked at
	+row_in 0xffc8d0dc +row_dropped 0xff7d8591 +row_best 0xffffb040 +row_fastest 0xffb050ff
	+row_paper 0xff12161c +focus_paper 0xff333d4c
	;a car's chip, its colour in a rim, pixels, the width of its column; a
	;car's button's frame, amber round the one looked at, as white is the
	;rim of a car too dark for the back; and how bright a car's colour is
	;to have its name in black on it
	+chip_w 18 +chip_h 12 +chip_in 2 +chip_rim 1 +ink_dark 140000
	;the car looked at, marked either side of its name on its button
	+focus_mark "> " +focus_mark_end " <"
	;the training table's columns and the tower's, their heads and widths
	+columns ''(("id" 30) ("layers" 100) ("act" 70) ("steps" 52)
		("mean" 62) ("low" 62) ("high" 62) ("gain" 62) ("state" 86))
	+tower ''(("P" 26) ("" 18) ("Driver" 74) ("+/-" 30) ("Lap" 36) ("Int" 64) ("Gap" 64)
		("S1" 56) ("S2" 56) ("S3" 56) ("Last" 76) ("Best" 76) ("km/h" 44) ("Hits" 36))
	;what the outputs of Drive's networks are, that a run says of its own, :outs
	+drive_outs ''("lane" "foot" "value")
	;a sector's time the car's own best, of all the cars' best is +row_fastest
	+sector_own 0xff50d070
	*running* :t select :nil runs (list)
	;the training heard, a +watch_run, and the mailbox it says to; a tab
	;each race, a +watched
	train_run :nil train_mbox :nil race_tabs (list)
	;how many car buttons and tower rows are shown, (cars-shown)
	cars_n -1 rows_n -1
	;each run heard read in the order it said things, (watch-read)
	train_reader (watch-reader)
	;the record of each training, by its name: what it said of itself, kept, its
	;start, its last networks and best, and its history; the file, kept
	;at most so often while it changes, whether it has since, and when
	records (Fmap 7) +record_file (cat (get :home *env*) "telemetry.tre") +record_every (* 10 +second)
	;what a record file says it is first, so any other file of the name, an
	;older app's settings say, is passed over
	+record_tag :telemetry_record
	record_due :nil record_t 0
	;where the window was and how big as it was last closed, (x y w h)
	kept_bounds :nil
	*rows* (list) *tower* (list) *tower_heads* :nil *car_buttons* (list) last_t 0 look_t 0
	;the pictures, by name, each a +picture; those made new not yet shown, each (backdrop
	;old new width height front); when the window's size last changed,
	;whether the pictures are to be made again, after how long held, and
	;a time past any easing
	*panes* (Fmap 7) panes_old (list) layout_t 0 layout_due :nil +layout_hold 120000 +ease_done 30.0
	;the training: its candidates by id, each a +trainee; their ids in the order they came, those dropped
	;the last first; the measures, each (step ((id gain) ...)); the
	;first and last steps; the best, its model, params and view, what its
	;numbers are, the pace and whether it is done; the most of those
	;dropped that are drawn
	cands (Fmap 11) order (list) dropped (list) measures (list) base_step :nil top_step 0 +dropped_drawn 8
	;each round's test of the best against those published, (step gap), the
	;gap the new's mean time a race less the published's, ms
	benches (list)
	best_id :nil best_model :nil best_params :nil view :nil
	;every driver's network the run last said, by id, (model params); the
	;one shown, pressed, :nil the best's; the ids of the table's rows
	nets (Fmap 11) net_id :nil row_ids (list)
	units :nil step_ms 0 trained_ms 0 last_step -1 step_races 0 done :nil
	;the step being raced, its races and how many have landed, and each
	;candidate's scores of it, (olds news pending): drawn, coming in, not
	;yet drawn; when each landed, and whether any is not yet drawn
	trial_step -1 trial_races 0 trial_done 0 trial_times (list) trial_new :nil flush_t 0
	;each candidate's places in the step being raced, (sum count), its
	;line drawn on to their mean as they land
	live_places (Fmap 11)
	;the step's races as they landed, each (colour place), a tile each
	tiles (list)
	mean_chart :nil seats_chart :nil gain_chart :nil
	;the scenes they are each alone in, held, a figure's own parent not;
	;the steps the rounds of the tests shown ended at
	chart_stages (list) bench_steps (list)
	;the chart and id of the last dropped, the next joined takes them
	drop_chart :nil drop_id :nil
	;a moving line's last mean weighed as so many races, and the middle
	;place of a grid of eight, 1000ths, for one with no last mean
	+live_prior 4 +live_middle 4500
	;the race: its start, a +race_start, its last frame, a +race_frame, its
	;result, each a +finisher, lib/nav/race_records.inc, the car looked at, the rows' cars, each car's
	;samples and laps, the map and the traces, and whether a race has been
	;seen since the run was joined
	race_info :nil race_frame :nil race_result :nil focus 0 row_cars (list) button_cars (list)
	car_samples (list) car_laps (list) race_map :nil race_traces :nil race_seen :nil
	;each car's sectors, (now bests), this lap's sector times so far and
	;its best, ms, as the race says them, (:sector); the best of all the
	;cars' each sector; each car's place when first heard; each car's laps,
	;a +car_lap each, its gap to the leader as it crossed the line and its
	;time, as the race says them, (:lap), kept by the race, so one that
	;joins late has them all
	car_sectors (list) sector_best (sector-times) start_places (list) car_gaps (list)
	;the race's charts, gaps to the leader and lap times, a line each car,
	;and the scenes they are alone in, held
	race_gaps_chart :nil race_times_chart :nil race_stages (list)
	;a tab chosen, by the user or as the app opened: the training's if one
	;goes, else a race's if one does; till then looked for again
	tab_chosen :nil
	;the race's code, its game's session and its number, what it is known
	;by; the race tab whose race the race's state below is, the one last
	;shown, its state swapped in as another is; whether a race heard is
	;not the one shown, so drawn not
	race_code :nil race_shown :nil race_quiet :nil
	;the codes of races begun, their ended tabs, of a game gone and seen
	;again, to go, the game's tab having all of them now
	race_ended (list)
	;the state of a race, of each tab its own
	+race_vars ''(race_info race_frame race_result focus row_cars button_cars car_samples car_laps
		race_seen car_sectors sector_best start_places car_gaps race_code)
	;the env all of them are in, the app's, to swap a race's state in and
	;out: held weak, a ref of it in it would hold it for ever, and a task
	;that loads the app, a test's, never end
	app_env_ref (weak-ref (env)))
;the place of a race's code in its state, (race-state)
(defq +race_code_at (find 'race_code +race_vars))

(defq
+peer_service "*Telemetry_peer" +offer_rate (* 10 +second) +offer_wait (* 5 +second)
	+drivers_file "apps/demos/drive/drivers.tre"
	;what this system's training last published, offered first, its own
	+trained_file "apps/demos/drive/trained.tre" +trained_who "your training"
	;the user's own, kept in this app's record, telemetry.tre: the drivers
	;moved off the roster, on offer till deleted, and their hashes; the
	;and the hashes of the drivers deleted, none of them offered again, by
	;anyone
	+bench_who "your bench" bench (list) bench_hashes (list) ignored (list)
	;each drivers' file read, by its path, (stamp kept hashes), read again
	;only when it changes, each driver's hash made once
	driver_files (Fmap 7)
	;the columns of each, and how many of the roster race
	+roster_racing 8
	+roster_cols ''(("" 26) ("" 18) ("id" 40) ("layers" 100) ("act" 50) ("steps" 52) ("gain" 62) ("from" 136))
	;this one's service and name, the mailbox the last round of asking is
	;answered to, when it was asked, each other's roster, (who mbox drivers
	;heard), the driver being added, (mbox who id when), and the rows picked
	peer_entry :nil peer_mbox :nil peer_name "" offer_mbox :nil offer_t 0 offers (list) fetch :nil
	roster_pick :nil offer_pick :nil roster_words "")


(defq *roster_rows* (list) *offer_rows* (list) *squad_rows* (list) *brain_rows* (list)
	;of a brain, which of the bench it is, its chip, whose, how long it learnt, its
	;exam, and who it is from
	+brain_cols ''(("" 26) ("" 18) ("robot" 90) ("turns" 60) ("exam" 60) ("from" 136))
	;the rows picked, and the last thing done
	squad_pick :nil brain_pick :nil brains_words "")

(defclass Status () (Label)
	; (Status) -> status
	;a label as wide as its :min_width, or the room it is given, never its
	;words: what it says changes, the window's least never does, words too
	;long for it cut off at its edge
	(defmethod :constraint ()
		; (. status :constraint) -> (width height)
		(bind '(& h) (.super this :constraint))
		(list (+ (* (abs (get :border this)) 2) (ifn (def? :min_width this) 0)) h)))

(defmacro ui-status (n &optional p &rest x)
	; (ui-status name [props] [body]) -> status
	(ui-props p
		:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter)
		:border :border_label)
	(static-qqp (ui-element ,n (Status) ,p ~x)))

(defun tables-page (cols &rest tables)
	; (tables-page cols table ...)
	;a page of tables side by side, of some columns, (head width) each, with a
	;chip in that of +chip_col: each table its title, the list its rows are put
	;in, how many, the event of the first, and its buttons, (text event) each
	(ui-flow _ (:flow_flags +flow_right_fill :paper +row_paper)
		(each (lambda ((title rows many event buttons))
				;a gap before each table, so the two are told apart
				(ui-backdrop _ (:paper +row_paper :min_width 24))
				(ui-flow _ (:flow_flags +flow_down :paper +row_paper)
					(ui-status _ (:text title :font +head_font :ink +chart_text :paper +row_paper :min_width 430))
					(ui-flow _ (:flow_flags +flow_right :paper +row_paper :font :font_body)
						(each (lambda ((text event))
								(. (ui-button _ (:text text :min_width 90 :min_height 26
										:paper +focus_paper :ink +row_in
										:flow_flags (logior +flow_flag_align_hcenter +flow_flag_align_vcenter)))
									:connect event))
							buttons))
					(times (inc many)
						(defq heads (= (!) 0))
						(ui-button row (:flow_flags (logior +flow_flag_right +flow_flag_align_vcenter)
								:border 0 :paper +row_paper :ink (if heads +chart_zero +row_in))
							;its chip, a colour, (chip-set), and its words
							(each (lambda ((head width))
									(if (and (= (!) +chip_col) (not heads))
										(ui-element _ (.-> (Canvas +chip_w +chip_h) (:fill +row_paper) (:swap +swap_write)))
										(ui-status _ (:text (if heads head "") :font +table_font :min_width width
											:paper +row_paper :border 0
											:flow_flags (logior +flow_flag_align_hright +flow_flag_align_vcenter)))))
								cols))
						(unless heads
							(. row :connect (+ event (dec (!))))
							(push rows row)))))
			tables)
		(ui-backdrop _ (:paper +row_paper)))
	;behind it a back all the page, as every page has, so the page behind
	;it in the stack is not seen through it
	(ui-backdrop _ (:paper +row_paper)))

(ui-window *window* ()
	;the title bar as (ui-title-bar) makes it, its buttons close and min
	;alone, each its own event, min the window at its least size
	(ui-flow _ (:flow_flags +flow_left_fill :paper :paper_title :border_button :border_title_buttons
			:font :font_title_buttons)
		(ui-buttons (+sym_close) +event_close)
		(ui-buttons (+sym_min) +event_min)
		(ui-title _ (:text "Telemetry")))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_media_record +sym_media_stop +sym_clear_all) +event_start))
		;the step's progress, the rest of the row
		(ui-progress *progress* (:value 0 :maximum 1 :min_width 140 :min_height 10)))
	;the tabs, the rest of the window, over the status bar at its foot: the
	;run watched and how it goes
	(ui-flow _ (:flow_flags +flow_up_fill)
	(ui-flow _ (:flow_flags +flow_right_fill :paper :paper_toolbar)
		(ui-status *run* (:text " no training" :font :font_body :min_width 260
			:flow_flags +flow_flag_align_vcenter))
		(ui-status *pace* (:text "" :font :font_body :min_width 360
			:flow_flags +flow_flag_align_vcenter)))
	;the tabs, each demo's, then a race's each game that runs, (races-show); the
	;one page of a training and the one of a race moved into the tab shown,
	;(page-place)
	(. (ui-stack *stack* '("Drive training" "Drivers" "Robots training" "Robots" "Worlds training" "race") ()
		;the training
		(ui-flow *drive_page* (:flow_flags +flow_stack_fill)
		(ui-flow *train_page* (:flow_flags +flow_stack_fill)
		(ui-flow _ (:flow_flags +flow_left_fill)
			(ui-flow _ (:flow_flags +flow_down_fill)
				;the driver whose network it is, its id and shape, in its colour
				(ui-status *net_name* (:text "" :font +head_font :ink +row_in :paper +chart_back))
				(ui-backdrop *net_back* (:style :plain :paper +chart_back :min_width +net_w :min_height +net_h)
					(ui-element *net_canvas* (Canvas +net_w +net_h)))
				;the step's races as they land, a tile each, (races-draw)
				(ui-status *races_name* (:text " the step's races" :font +table_font :ink +chart_zero :paper +chart_back))
				(ui-backdrop *races_back* (:style :plain :paper +chart_back :min_width +net_w :min_height +races_h)
					(ui-element *races_canvas* (Canvas +net_w +races_h)))
				(ui-backdrop _ (:paper +chart_back)))
			(ui-flow _ (:flow_flags +flow_up_fill)
				(ui-flow _ (:flow_flags +flow_down :paper +chart_back)
					;the heads, then a row each candidate, made once, filled as
					;they come, a label a column, the row's colour its words';
					;each a button, as the tower's rows, pressed its driver's
					;network shown
					(times (inc +rows)
						(defq heads (= (!) 0))
						(ui-button cand_row (:flow_flags (logior +flow_flag_right +flow_flag_align_vcenter)
								:border 0 :paper +chart_back :ink (if heads +chart_zero +row_in))
							(each (lambda ((head width))
									(ui-status _ (:text (if heads head "") :font +table_font :min_width width
										:paper +chart_back :border 0
										:flow_flags (logior +flow_flag_align_hright +flow_flag_align_vcenter))))
								+columns))
						(unless heads
							(. cand_row :connect (+ +event_cand (dec (!))))
							(push *rows* cand_row))))
				;the charts, the room over the table shared alike: the first of
				;each colour, the other, under them the test of the best
				(ui-grid _ (:grid_width 1 :grid_height 3)
					(ui-backdrop *mean_back* (:style :plain :paper +chart_back :min_width +chart_w :min_height +mean_h)
						(ui-element *mean_canvas* (Canvas +chart_w +mean_h)))
					(ui-backdrop *seats_back* (:style :plain :paper +chart_back :min_width +chart_w :min_height +mean_h)
						(ui-element *seats_canvas* (Canvas +chart_w +mean_h)))
					(ui-backdrop *gain_back* (:style :plain :paper +chart_back :min_width +chart_w :min_height +gain_h)
						(ui-element *gain_canvas* (Canvas +chart_w +gain_h))))))
			(ui-backdrop _ (:paper +chart_back))))
		;the exchange: this system's roster on the left, the first eight what
		;its Drive races, its buttons over it; every other Telemetry's on
		;the right, a driver of them added to the roster by its button
		(ui-flow *exchange_page* (:flow_flags +flow_stack_fill)
			(tables-page +roster_cols
				(list " your roster, its first eight race" *roster_rows* +roster_rows +event_roster
					(list (list "up" +event_up) (list "down" +event_down) (list "to bench" +event_remove)))
				(list " the bench, yours, your training's and every other's" *offer_rows* +offer_rows +event_offer
					(list (list "to roster" +event_add) (list "delete" +event_delete)))))
		(ui-flow *robots_page* (:flow_flags +flow_stack_fill))
		;the brains of Robots: that each of the squad has in the game on the
		;left, on the right all others to be had, the training's and the
		;user's bench, (brains.inc)
		(ui-flow *brains_page* (:flow_flags +flow_stack_fill)
			(tables-page +brain_cols
				(list " your squad, as they are in the game" *squad_rows* +squad_rows +event_squad
					(list (list "to bench" +event_brain_keep)))
				(list " the bench, yours and your training's" *brain_rows* +brain_rows +event_brain
					(list (list "to squad" +event_brain_use) (list "best to squad" +event_brain_best) (list "delete" +event_brain_drop)))))
		(ui-flow *worlds_page* (:flow_flags +flow_stack_fill))
		;the race: the cars' buttons, then on the left the tower, the car
		;looked at and its traces, on the right the map
		;each page all the stack's room, its content in front of a dark back
		;as big: the stack keeps each page and puts the one shown in front,
		;so where a page drew nothing the one behind would be seen
		(ui-flow *race_page* (:flow_flags +flow_stack_fill)
		(ui-flow *race_tab* (:flow_flags +flow_down_fill :paper +row_paper)
			(ui-status *race_head* (:text " no race yet" :font +head_font :ink +chart_text :paper +row_paper))
			;a button each car, as many as there are, the rest of the row
			;drawn, nothing behind seen
			(ui-flow *car_bar* (:flow_flags +flow_right_fill :paper +row_paper)
				;each a button filled with its car's colour, pressed as any
				;button is, the one looked at marked by its name
				(times +cars_most
					(. (ui-button car_button (:text "" :font :font_body :paper +row_paper :ink +row_in
							:min_width 76 :min_height 24
							:flow_flags (logior +flow_flag_align_hcenter +flow_flag_align_vcenter)))
						:connect (+ +event_car (!)))
					(push *car_buttons* car_button))
				(ui-backdrop *car_bar_end* (:paper +row_paper)))
			(ui-flow _ (:flow_flags +flow_right_fill)
				(ui-flow _ (:flow_flags +flow_down_fill :paper +row_paper)
					;the tower, its heads then a row each car, a label a column
					(ui-flow *tower_box* (:flow_flags +flow_down_fill :paper +row_paper)
						(times (inc +cars_most)
							(defq heads (= (!) 0))
							(ui-button tower_row (:flow_flags (logior +flow_flag_right +flow_flag_align_vcenter)
									:border 0 :paper +row_paper :ink (if heads +chart_zero +row_in))
								(each (lambda ((head width))
										(if (and (= (!) +chip_col) (not heads))
											(ui-element _ (.-> (Canvas +chip_w +chip_h) (:fill +row_paper) (:swap +swap_write)))
											(ui-status _ (:text (if heads head "") :font +table_font :min_width width
												:paper +row_paper :border 0
												:flow_flags (logior +flow_flag_align_hright +flow_flag_align_vcenter)))))
									+tower))
							(cond
								(heads (setq *tower_heads* tower_row))
								(:t (. tower_row :connect (+ +event_row (dec (!)))) (push *tower* tower_row)))))
					;the car looked at, its readouts two to a row, its laps
					(ui-status *focus_name* (:text "" :font +big_font :ink +row_in :paper +row_paper))
					(ui-grid *readouts* (:grid_width 2 :grid_height 4 :paper +row_paper)
						(times 8 (ui-status _ (:text "" :font +read_font :ink +row_in :paper +row_paper :border 0 :min_width 160))))
					(ui-status *laps* (:text "" :font +table_font :ink +row_in :paper +row_paper))
					;its traces, the rest of the column
					(ui-backdrop *traces_back* (:style :plain :paper +chart_back :min_width +traces_w :min_height +traces_h)
						(ui-element *traces_canvas* (Canvas +traces_w +traces_h))))
				;the rest of the tab: the race's charts at its foot, each car's
				;laps, the lap times then the gaps; over them the map, Drive's,
				;the plan, and in front of it the cars, a view added first is in
				;front
				(ui-flow _ (:flow_flags +flow_up_fill :paper +row_paper)
					(ui-backdrop *times_back* (:style :plain :paper +chart_back :min_width +map_w :min_height +race_chart_h)
						(ui-element *times_canvas* (Canvas +map_w +race_chart_h)))
					(ui-backdrop *gaps_back* (:style :plain :paper +chart_back :min_width +map_w :min_height +race_chart_h)
						(ui-element *gaps_canvas* (Canvas +map_w +race_chart_h)))
					(ui-backdrop *map_back* (:style :grid :spacing 32 :ink 0xff3a4454 :paper +chart_back :min_width +map_w :min_height +map_h)
						(ui-element *dots_canvas* (Canvas +map_w +map_h))
						(ui-element *map_canvas* (Canvas +map_w +map_h))))))
			(ui-backdrop _ (:paper +row_paper)))) :connect +event_tab)))

(each (lambda ((key &rest pane)) (. *panes* :insert key pane))
	(list (list :map *map_back* *map_canvas* +map_w +map_h :nil) (list :dots *map_back* *dots_canvas* +map_w +map_h :t)
		(list :traces *traces_back* *traces_canvas* +traces_w +traces_h :nil)
		(list :mean *mean_back* *mean_canvas* +chart_w +mean_h :nil) (list :seats *seats_back* *seats_canvas* +chart_w +mean_h :nil)
		(list :gain *gain_back* *gain_canvas* +chart_w +gain_h :nil)
		(list :net *net_back* *net_canvas* +net_w +net_h :nil)
		(list :races *races_back* *races_canvas* +net_w +races_h :nil)
		(list :race_gaps *gaps_back* *gaps_canvas* +map_w +race_chart_h :nil)
		(list :race_times *times_back* *times_canvas* +map_w +race_chart_h :nil)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *main_toolbar* '("start training" "stop training" "clear history")))

;;;;;;;;;;;;
; the pictures
;;;;;;;;;;;;

(defun pane (key)
	; (pane key) -> (canvas width height)
	(slice (. *panes* :find key) +picture_canvas +picture_front))

(defun pane-canvas (key)
	; (pane-canvas key) -> canvas
	(elem-get (. *panes* :find key) +picture_canvas))

(defun pane-new (key)
	; (pane-new key) -> :t | :nil
	;a picture's canvas the size of its place, a new one if that is not
	;its size, made but not shown yet, the old one shown till the new is
	;drawn whole, (panes-show): :t if it is new
	(bind '(back canvas cw ch front) (. *panes* :find key))
	(bind '(w h) (. back :get_size))
	(when (and (> w 0) (> h 0) (or (/= w cw) (/= h ch)))
		(defq new (Canvas w h))
		(.-> new (:set_canvas_flags +canvas_flag_antialias) (:fill 0))
		(. *panes* :insert key (list back new w h front))
		(push panes_old (list back canvas new w h front))
		:t))

(defun panes-show ()
	;each new canvas, drawn whole, put in the place of the old: in front of
	;or behind it as the old is, and only then the old taken away, so the
	;place is never seen bare
	(each (lambda ((back old new w h front))
			(if front (. back :add_front new) (. back :add_child new))
			(.-> new (:change 0 0 w h) :dirty)
			(.-> old :sub :free))
		panes_old)
	(setq panes_old (list)))

;;;;;;;;;;;;
; numbers
;;;;;;;;;;;;

(defun unit-get (key)
	; (unit-get key) -> val | :nil
	;of what the run's numbers are, (:units "s" :scale 1000 ...)
	(and units (defq i (find key units)) (elem-get units (inc i))))

(defun things-word ()
	; (things-word) -> str
	;what a step is made of: races, unless the run says some other
	(ifn (unit-get :things) "races"))

(defun chosen-of (what)
	; (chosen-of what) -> str | :nil
	;a +trained of the training looked at
	(elem-get (elem-get +trainings chosen) what))

(defun num-words (v)
	; (num-words v) -> str
	;a number of the run's, in its units
	(defq scale (ifn (unit-get :scale) 1))
	(if (= scale 1) (str v)
		(cat (if (< v 0) "-" "") (str (/ (abs v) scale)) "." (digits (% (abs v) scale) (dec (length (str scale)))))))

(defun axis-words (v)
	; (axis-words v) -> str
	(cat (num-words v) " " (ifn (unit-get :units) "")))

(defun place-words (v)
	; (place-words v) -> str
	;a mean place said in 1000ths, to two places
	(defq v (/ (+ v 5) 10))
	(cat (str (/ v 100)) "." (digits (% v 100) 2)))

(defun shape-words (depth width)
	; (shape-words depth width) -> str
	;a network's hidden layers in words: 2x32 all of one width, so many of
	;it, else each layer's width, 32-48-32
	(cond
		((not (list? width)) (cat (str depth) "x" (str width)))
		((every (# (= %0 (first width))) width) (cat (str (length width)) "x" (str (first width))))
		((join (map (const str) width) "-"))))

(defun row-cells (row)
	; (row-cells row) -> (label ...)
	;a row's labels, a column each: of a button those after its own words
	(if (def? :label_flow row) (rest (. (get :label_flow row) :children)) (. row :children)))

(defun row-paper (row paper)
	; (row-paper row paper)
	;a row's back, and each of its labels', so a row lit is lit across
	(def row :paper paper)
	(each (# (if (def? :text %0) (def %0 :paper paper))) (row-cells row)))

(defun row-set (row words)
	; (row-set row words)
	;a row's labels given their words, a column each
	(each (lambda (cell word) (if (def? :text cell) (. cell :set_text (str word)))) (row-cells row) words))

;;;;;;;;;;;;
; the training
;;;;;;;;;;;;

(defun live-ids ()
	; (live-ids) -> (id ...)
	;the candidates not dropped, in the order they came
	(filter (# (nql (elem-get (. cands :find %0) +trainee_state) :dropped)) order))

(defun shown-ids ()
	; (shown-ids) -> (id ...)
	;those shown: every one not dropped, each line going back through those
	;whose places it took, (place-line), so a dropped one is not drawn
	(live-ids))

(defun colour-chart (colour)
	; (colour-chart colour) -> +chart_mean | +chart_seats
	;the chart of a new one of a colour: the first, unless one of that
	;colour, not dropped, is on it; of a run whose charts are titled, that has
	;not two of each, one after another on each
	(if (if (unit-get :step_title) (odd? (length order))
			(some (lambda (id)
				(defq c (. cands :find id))
				(and (= (elem-get c +trainee_colour) colour) (= (elem-get c +trainee_chart) +chart_mean)
					(nql (elem-get c +trainee_state) :dropped)))
			order)) +chart_seats +chart_mean))

(defun cand-add (id hp description from colour learnt chart before)
	;a candidate, of its car's colour, the run's, or if it says none one
	;of a run's that says none, the steps it had learnt before, its chart,
	;given or of its colour, and the one it took its colour from. One said
	;again keeps its row, lines and colour, a resumed run's start saying
	;each as it is now, its history after; but its join said again, after
	;the drop of the one it took the place of, gives it that one's chart
	;and line to go on from, which the start, before, could not
	(defq old (. cands :find id) colour (if old (elem-get old +trainee_colour) (ifn colour (chart-colour id))))
	(. cands :insert id (list hp description (if old (elem-get old +trainee_means) (list))
		(if old (elem-get old +trainee_last)) (if old (elem-get old +trainee_gain))
		:in colour from (ifn learnt 0)
		(cond (chart chart) (old (elem-get old +trainee_chart)) ((colour-chart colour)))
		(ifn before (if old (elem-get old +trainee_before)))))
	(unless old (push order id)))

(defun table-ids ()
	; (table-ids) -> (id ...)
	;the rows' candidates: the best, then the rest by their last gain, the
	;higher first, then those with none yet, then the dropped
	(defq live (live-ids) best (filter (# (eql (elem-get (. cands :find %0) +trainee_state) :best)) live)
		gained (filter (# (and (not (find %0 best)) (elem-get (. cands :find %0) +trainee_gain))) live)
		none (filter (# (and (not (find %0 best)) (not (elem-get (. cands :find %0) +trainee_gain)))) live))
	(cat best (sort gained (# (if (> (elem-get (. cands :find %0) +trainee_gain) (elem-get (. cands :find %1) +trainee_gain)) -1 1)))
		none (slice dropped 0 (min (length dropped) +dropped_drawn))))

(defun net-shown-id ()
	; (net-shown-id) -> id | :nil
	;the driver whose network is shown: the one pressed, else the best, else
	;the first of the table till one is known
	(ifn net_id (ifn best_id (first (table-ids)))))

(defun rows-show ()
	;each candidate's row, best first, the dropped dim and the best bright,
	;its id in the colour of its lines, the one whose network is shown lit
	(setq row_ids (table-ids))
	(defq ids row_ids looked (net-shown-id))
	(each (lambda (row)
			(defq id (if (< (!) (length ids)) (elem-get ids (!))))
			(cond
				(id (enum-bind +trainee (. cands :find id) hp means last gain state colour from learnt)
					(bind '(depth width act &ignore) hp)
					(bind '(mean low high) (ifn last '(:nil :nil :nil)))
					(def row :ink (case state (:dropped +row_dropped) (:best +row_best) (:t +row_in)))
					(row-paper row (if (eql id looked) +focus_paper +chart_back))
					(def (first (row-cells row)) :ink (if (eql state :dropped) (colour-faded colour) (colour-line colour)))
					(. row :dirty_all)
					(row-set row (list id (shape-words depth width) (rest (str act)) (+ learnt (length means))
						(if mean (num-words mean) "") (if low (num-words low) "") (if high (num-words high) "")
						(if gain (num-words gain) "")
						(case state (:dropped "dropped") (:best "best") (:t (if from (if (< from 0) "new" (cat "from #" (str from))) "in"))))))
				((row-paper row +chart_back) (row-set row (map (const (lambda (&ignore) "")) +columns)))))
		*rows*))

(defun step-seen (step)
	;a step said, the first and last kept
	(setq base_step (if base_step (min base_step step) step) top_step (max top_step step)))

(defun place-line (id base)
	; (place-line id base) -> points
	;a candidate's line of its mean place a step, ((step place) ...), from
	;base: the step being raced, till its own mean is said, its places so
	;far; and one that took its colour from one dropped, that one's line
	;before its own first, and so back, the colour's line on its chart one
	;line, unbroken
	(defq c (. cands :find id))
	(enum-bind +trainee c means before)
	(defq points (filter (lambda ((step &ignore)) (>= step base)) means))
	;its places so far weighed with its last mean as +live_prior races of
	;it, the middle place if it has none, so it glides on from where its
	;line was, a race or two not flinging it to the first or last place
	(bind '(places_sum places_n) (ifn (. live_places :find id) '(0 0)))
	(and (> places_n 0)
		(not (some (lambda ((step &ignore)) (= step trial_step)) means))
		(defq prior (if (nempty? means) (second (last means)) +live_middle))
		(push points (list trial_step (/ (+ places_sum (* prior +live_prior)) (+ places_n +live_prior)))))
	;one just joined, of no points yet, the line it takes on whole
	(while (and before (defq gone (. cands :find before))
			(> (defq first_step (if (nempty? points) (first (first points)) (inc (max top_step trial_step)))) base))
		(setq points (cat (filter (lambda ((step &ignore)) (<= base step (dec first_step))) (elem-get gone +trainee_means)) points)
			before (elem-get gone +trainee_before)))
	points)

(defun charts-show ()
	;each candidate's line of its mean place a step, of the two of each
	;colour the first on one chart and the second on the other, so a chart
	;has a colour once, both to the range of what both show now; and the
	;line of each round's test of the best against those published; from
	;the first step said to the last or the one being raced, the last
	;+watch_steps, the charts, (Chart), keep to as their window
	(defq top (max top_step trial_step) base (max (ifn base_step (max 0 trial_step)) (- top (dec +watch_steps)))
		span (list base top)
		lines (map (lambda (id)
			(enum-bind +trainee (. cands :find id) state colour chart)
			(list id (colour-line colour) (place-line id base) (eql state :dropped) chart))
		(shown-ids))
		range (chart-range lines base))
	(. mean_chart :set (filter (# (= (elem-get %0 +plotted_chart) +chart_mean)) lines) span range "step")
	(. seats_chart :set (filter (# (= (elem-get %0 +plotted_chart) +chart_seats)) lines) span range "step")
	;the tests a round each, the last +watch_steps of them, each said by
	;the step it ended at; nought always in range, the line of even, above
	;it the new were quicker and were published; or each one's measures
	(cond
		((unit-get :each)
			(setq bench_steps (map (const first) measures))
			(. gain_chart :set (map (lambda (id)
					(list id (colour-line (elem-get (. cands :find id) +trainee_colour))
						(measured-points measures id)))
				(shown-ids)) :nil :nil "exam"))
		(:t (defq rounds (map (lambda ((& gap)) (list (!) gap)) benches) gaps (map (const second) benches))
			(setq bench_steps (map (const first) benches))
			(. gain_chart :set (list (list 0 (colour-line +row_best) rounds)) :nil
				(if (nempty? gaps) (list (reduce (const min) gaps 0) (reduce (const max) gaps 0))) "round"))))

(defun bench-step (i)
	; (bench-step i) -> str
	;a round of the tests shown, by the step it ended at
	(if (< -1 i (length bench_steps)) (str (elem-get bench_steps i)) ""))

(defun chart-staged (key title fmt &optional step_fmt high)
	; (chart-staged key title fmt [step_fmt high]) -> chart
	;a chart the size of a picture's place, lower values at the top, or if high
	;the higher, alone in a scene of that size, the scene held
	(bind '(& w h) (pane key))
	(defq stage (Rostrum w h) chart (Chart w h title (not high) fmt +watch_steps step_fmt))
	(. stage :add_node chart)
	(push chart_stages stage)
	chart)

(defun charts-build ()
	;the charts made anew, the size of their places, each alone in a scene
	;of its size: the mean place a step, of the first of each colour and of
	;the second, and the test of the best against those published, each
	;the lower the better, at the top
	(defq u (unit-get :units))
	(setq chart_stages (list)
		mean_chart (chart-staged :mean (ifn (unit-get :step_title) "mean place in its races a step, the lower the better, at the top, one of each colour") (const place-words))
		seats_chart (chart-staged :seats (if (unit-get :step_title) "the same, the rest of them" "the same, the other of each colour") (const place-words))
		gain_chart (chart-staged :gain (ifn (unit-get :measure_title) (cat "each round's best eight on those published, a race" (if u (cat ", " u) "")
			", above nought published")) (const axis-words) (const bench-step) (unit-get :each)))
	(charts-show))

(defun net-build ()
	;the network shown drawn the size of its place: the pressed driver's,
	;the best's if it has none known yet, or if none is pressed; named by
	;its driver, its id and shape, in its colour
	(bind '(canvas w h) (pane :net))
	(. canvas :fill +chart_back)
	;the one shown, one given up since the best's
	(defq id (net-shown-id) known (if id (. nets :find id)) model :nil params :nil)
	(unless known (setq id best_id known (if id (. nets :find id))))
	(cond
		(known (bind '(model params) known))
		(best_model (setq model best_model params best_params)))
	(cond
		;each layer a column of its units, the inputs, the hidden layers and
		;the outputs, lane, foot and value, and the
		;strongest weights into every unit, blue adding, red taking away,
		;(nn-view-links)
		(model
			(setq view (nn-view model w h (list :columns :t
				:out_names (slice (defq outs (ifn (unit-get :outs) (if (unit-get :step_title) '() +drive_outs))) 0 (min (length outs) (nn-outs model))))))
			(nn-view-links view (nn-net model params))
			(when (defq c (. cands :find id))
				(defq colour (colour-line (elem-get c +trainee_colour)))
				(bind '(depth width act &ignore) (elem-get c +trainee_hp))
				(def *net_name* :ink colour)
				(. *net_name* :set_text (cat " #" (str id) "  " (shape-words depth width) " " (rest (str act))))))
		;none yet, its place shown empty, framed and named so
		(:t (setq view :nil)
			(.-> canvas (:set_color +chart_grid) (:fbox 0 0 w h)
				(:set_color +chart_back) (:fbox 1 1 (- w 2) (- h 2)) (:swap +swap_write))
			(def *net_name* :ink +chart_zero)
			(. *net_name* :set_text " no network yet")))
	(. *net_name* :dirty_all))

(defun net-show (row)
	;the network of a row's driver shown, and its row lit
	(when (< row (length row_ids))
		(setq net_id (elem-get row_ids row))
		(net-build)
		(rows-show)))

(import "./drivers.inc")
(import "./brains.inc")

(defun race-of-tab (i)
	; (race-of-tab i) -> :nil | k
	;the race of tab i, if it is a race's
	(and i (>= i +page_races) (< (- i +page_races) (length race_tabs)) (- i +page_races)))

(defun drivers-tab? ()
	; (drivers-tab?) -> :t | :nil
	;the exchange's tab shown
	(eql (. (. *stack* :get_radio_bar) :get_selected) +page_drivers))

(defun brains-tab? ()
	; (brains-tab?) -> :t | :nil
	;the tab of Robots' brains shown
	(eql (. (. *stack* :get_radio_bar) :get_selected) +page_squad))

(defun race-tab? ()
	; (race-tab?) -> :t | :nil
	;a Drive's tab shown, not the training's
	(race-of-tab (. (. *stack* :get_radio_bar) :get_selected)))

(defun race-cars ()
	; (race-cars) -> ((name argb) ...)
	;the cars of the race, none if there is none
	(if race_info (elem-get race_info +race_start_cars) (list)))

(defun frame-others ()
	; (frame-others) -> ((x z argb) ...)
	;what else is on the course, drones say
	(if (> (length race_frame) +race_frame_others) (elem-get race_frame +race_frame_others) (list)))

(defun frame-cars ()
	; (frame-cars) -> (racer ...)
	;the cars as the race last said they are, each a +racer
	(if race_frame (elem-get race_frame +race_frame_cars) (list)))

(defun racer-first (racers)
	; (racer-first racers) -> :nil | index
	;which of them leads
	(some (# (if (= (elem-get %0 +racer_place) 1) (!))) racers))

(defun race-own? ()
	; (race-own?) -> :nil | (name ...)
	;what the racers of the race shown have of their own, robots say, shown in the
	;place of a car's sectors, :own of its terms
	(if race_info (race-term (race-terms race_info) :own)))

(defun race-status ()
	;the race of the tab shown, at the window's foot: the leader's lap and
	;how far round it, the leader, the fastest lap and whose, how many cars
	;and touches; or that it is done, its winner
	(defq cars (race-cars) frames (frame-cars))
	(cond
		((not race_info)
			(def (. *progress* :dirty) :maximum 1 :value 0)
			(. *pace* :set_text "  no race yet"))
		(race_result
			(def (. *progress* :dirty) :maximum 1 :value 1)
			(enum-bind +finisher (first race_result) name time)
			(. *pace* :set_text (cat "  finished, " name " won in " (lap-words time))))
		(:t (defq laps (elem-get race_info +race_start_laps) at (racer-first frames) lead (if at (elem-get frames at)) fastest 0 who "" hits 0)
			(each (lambda (car (name &ignore))
					(enum-bind +racer car best touches)
					(setq hits (+ hits touches))
					(and (> best 0) (or (= fastest 0) (< best fastest)) (setq fastest best who name)))
				frames cars)
			;the bar how far round its lap the car looked at is, else the leader
			(defq looked (if (< focus (length frames)) (elem-get frames focus) lead))
			(def (. *progress* :dirty) :maximum 1000 :value (if looked (elem-get looked +racer_part) 0))
			(defq own (race-own?))
			(. *pace* :set_text (cat "  "
				(if lead (cat "lap " (lap-of (elem-get lead +racer_lap) laps) ", "
					(first (elem-get cars at)) " leads, ") "")
				(if (> fastest 0) (cat "fastest " (lap-words fastest) " " who ", ") "")
				(str (length cars)) (if own " racers, " " cars, ") (str hits) (if own " hits" " touches"))))))

(defun pace-show ()
	;at the window's foot what the tab shown is doing: a race's, (race-status),
	;or the training's step being raced and how far it is, the races a
	;second, as they land if they are said, else by the steps' times
	(cond
		((race-tab?) (race-status))
		((drivers-tab?)
			(def (. *progress* :dirty) :maximum 1 :value (if fetch 1 0))
			(. *pace* :set_text (cat "  " (str (length (offers-all))) " drivers offered by "
				(str (length offers)) (if (= (length offers) 1) " other" " others") roster_words)))
		((brains-tab?)
			(def (. *progress* :dirty) :maximum 1 :value 0)
			(. *pace* :set_text (cat "  " (str (length (brains-had))) " brains to be had" brains_words)))
		((empty? order) (def (. *progress* :dirty) :maximum 1 :value 0) (. *pace* :set_text ""))
		(:t (defq now (pii-time))
			(setq trial_times (filter (# (< (- now %0) +pace_span)) trial_times))
			(defq rate (cond
				((nempty? trial_times) (/ (* (length trial_times) (const (* 10 +second))) +pace_span))
				((> step_ms 0) (/ (* step_races 10000) step_ms))
				(0)))
			(def (. *progress* :dirty) :maximum (max 1 trial_races) :value (min trial_done trial_races))
			(. *pace* :set_text (cat "  "
				(if (>= trial_step 0) (cat "step " (str trial_step) ": " (str trial_done) " of " (str trial_races) " " (things-word) ", ") "")
				(if (> rate 0) (cat (tenths rate) " " (things-word) " a second, ") "")
				(if (> step_ms 0) (cat (tenths (/ step_ms 100)) " s a step, ") "")
				(str (/ trained_ms 60000)) " min training" (if done ", done" ""))))))

(defun races-draw ()
	;the step's races, a slot each, dim, and as they land a tile each in the
	;order they did, in rows filling the place: each its driver's colour,
	;brighter the higher it placed, first full, last faint; the slots seen
	;from the first, so the step is seen filling; one known only to be done,
	;the run not saying of whom, or before it was joined, a plain tile
	(bind '(canvas w h) (pane :races))
	(defq n (max 1 trial_races) cols (max 1 (n2i (ceil (sqrt (/ (* (n2d n) (n2d w)) (n2d (max 1 h)))))))
		rows (/ (+ n (dec cols)) cols) side (max 2 (min (/ w cols) (/ h (max 1 rows)))) gap (if (> side 4) 1 0)
		back +chart_back)
	(. canvas :fill back)
	(when (> trial_races 0)
		(. canvas :set_color +races_slot)
		(times trial_races (. canvas :fbox (* (% (!) cols) side) (* (/ (!) cols) side) (- side gap) (- side gap)))
		(. canvas :set_color +races_done)
		(times (min trial_done trial_races) (. canvas :fbox (* (% (!) cols) side) (* (/ (!) cols) side) (- side gap) (- side gap))))
	(each (lambda ((colour place))
			(defq i (!) f (- 9 (min 8 (max 1 place))) out 0xff000000)
			(each (lambda (shift)
					(defq b (logand (>> back shift) 0xff) c (logand (>> colour shift) 0xff))
					(setq out (logior out (<< (+ b (/ (* (- c b) f) 8)) shift))))
				'(16 8 0))
			(.-> canvas (:set_color out)
				(:fbox (* (% i cols) side) (* (/ i cols) side) (- side gap) (- side gap))))
		tiles)
	(. *races_name* :set_text (if (>= trial_step 0)
		(cat " step " (str trial_step) ": " (str trial_done) " of " (str trial_races) " " (things-word))
		(cat " the step's " (things-word))))
	(. *races_name* :dirty))

(defun trials-show ()
	;the races landed since last shown: the step's progress, its tiles, and
	;each candidate's line drawn on to its places so far
	(setq trial_new :nil flush_t (pii-time))
	(races-draw)
	(. (pane-canvas :races) :swap +swap_write)
	(charts-show)
	(pace-show))

(defun train-clear ()
	;a training begun, or a run joined: all of the last let go of, its
	;numbers only, the charts and the network left to be drawn again of
	;what comes, never torn down and built again, so nothing flickers
	(setq cands (Fmap 11) order (list) dropped (list) measures (list) benches (list) base_step :nil top_step 0
		best_id :nil best_model :nil best_params :nil view :nil nets (Fmap 11) net_id :nil row_ids (list)
		units :nil step_ms 0 trained_ms 0 last_step -1 step_races 0 done :nil
		trial_step -1 trial_races 0 trial_done 0 trial_times (list) trial_new :nil live_places (Fmap 11) tiles (list)
		drop_chart :nil drop_id :nil))

(defun train-reset ()
	;all let go of and the charts and the network made anew, empty, as the
	;app opens
	(train-clear)
	(charts-build)
	(net-build)
	(rows-show)
	(pace-show))

(defun train-heard (thing)
	;a thing of the training said, shown as it comes
	(case (first thing)
		(:start
			(train-clear)
			(setq units (if (> (length thing) +said_start_units) (elem-get thing +said_start_units)))
			;each a +tried, those of before its hp and description alone: a run resumed has its
			;candidates' own ids, those its :step and :trial say; one that
			;says none, their places
			(each (lambda ((hp description &optional argb learnt id))
					(cand-add (ifn id (!)) hp description :nil argb learnt :nil :nil))
				(elem-get thing +said_start_tried))
			(charts-build))
		(:join
			;the chart of the one dropped for it, and its line taken on from it
			(bind '(& id hp description from &optional argb) thing)
			(cand-add id hp description from argb :nil drop_chart drop_id)
			(setq drop_chart :nil drop_id :nil))
		(:step_start
			(bind '(& step races &ignore) thing)
			(step-seen step)
			(setq trial_step step trial_races races trial_done 0 live_places (Fmap 11) tiles (list)))
		;how many of a step's races are answered, as the run counts them: a
		;step joined part way has its count at once
		(:progress
			(bind '(& step done_n races &ignore) thing)
			(when (>= step trial_step)
				(setq trial_step step trial_races races trial_done (max trial_done done_n) trial_new :t)))
		(:step
			;its mean place in its races, 1000ths, the chart's, if said
			(enum-bind +said_step thing id step mean low high ms)
			(step-seen step)
			(when (defq c (. cands :find id))
				;a step said again, its point said again, not another
				(when (> (length thing) +said_step_place)
					(defq means (elem-get c +trainee_means) point (list step (elem-get thing +said_step_place)))
					(if (and (nempty? means) (= (first (last means)) step))
						(elem-set means (dec (length means)) point)
						(push means point)))
				(elem-set c +trainee_last (list mean low high))
				;a step's time once, and its races, as its start said them
				(unless (= step last_step)
					(setq last_step step step_ms ms trained_ms (+ trained_ms ms) step_races trial_races))))
		;the best tested against those published: the new less the published
		(:bench
			(bind '(& step new published &ignore) thing)
			(step-seen step)
			(push benches (list step (- new published))))
		(:measure
			(bind '(& step gains &ignore) thing)
			(step-seen step)
			(push measures (list step gains))
			(if (> (length measures) +watch_steps) (setq measures (rest measures)))
			(each (lambda ((id gain)) (if (defq c (. cands :find id)) (elem-set c +trainee_gain gain))) gains))
		(:drop
			(bind '(& id) thing)
			(when (and (defq c (. cands :find id)) (nql (elem-get c +trainee_state) :dropped))
				(elem-set c +trainee_state :dropped)
				(setq drop_chart (elem-get c +trainee_chart) drop_id id dropped (cat (list id) dropped))))
		(:best
			(bind '(& id description params &ignore) thing)
			;of a run each of whose has a best of its own, all of them go on
			(unless (unit-get :each)
				(and best_id (defq c (. cands :find best_id)) (eql (elem-get c +trainee_state) :best) (elem-set c +trainee_state :in))
				(if (defq c (. cands :find id)) (elem-set c +trainee_state :best)))
			(setq best_id id best_model (nn-model description) best_params params)
			(net-build))
		(:nets
			;every driver's network, by id; the one shown drawn again
			(each (lambda ((id description kind params))
					(. nets :insert id (list (nn-model description kind) params)))
				(second thing))
			(net-build))
		;its history cleared: the charts empty, the drivers, the table and
		;the networks left as they are
		(:cleared
			(. cands :each (lambda (id c) (elem-set c +trainee_means (list))))
			(setq measures (list) benches (list) dropped (list) base_step :nil top_step 0)
			(charts-build))
		(:done (setq done :t)))
	(rows-show)
	(charts-show)
	(pace-show))

;;;;;;;;;;;;
; the race
;;;;;;;;;;;;

(defun map-build ()
	;the map made anew the size of its place, the plan drawn the once, its
	;cars where they are
	;each canvas swapped only drawn whole, never seen bare
	(bind '(canvas w h) (pane :map))
	(. canvas :fill 0)
	(. (pane-canvas :dots) :fill 0)
	(cond
		(race_info
			(setq race_map (map-make (elem-get race_info +race_start_plan) w h))
			(map-plan-draw race_map canvas)
			(if race_frame (map-cars race_map (frame-cars) (frame-others))))
		(:t (setq race_map :nil)
			(each (# (. (pane-canvas %0) :swap +swap_write)) '(:map :dots)))))

(defun race-colours ()
	; (race-colours) -> (argb ...)
	;the race's cars' colours
	(map (const second) (race-cars)))

(defun traces-show ()
	;the traces of the car looked at
	(traces-set race_traces (if (< focus (length car_samples)) (elem-get car_samples focus) (list))))

(defun traces-build ()
	;the traces made anew the size of their place
	(bind '(& w h) (pane :traces))
	(setq race_traces (traces-make w h (if race_info (race-terms race_info))))
	(traces-show))

(defun sector-words (ms)
	; (sector-words ms) -> str
	;a sector's time, s.sss, "" if none
	(if (<= ms 0) "" (cat (str (/ ms 1000)) "." (digits (% ms 1000) 3))))

(defun sector-heard (i at ms)
	; (sector-heard i at ms)
	;car i's sector at, of +lap_sectors, timed, ms: the first starting its lap's
	;times again; its best and the best of all kept
	(when (< i (length car_sectors))
		(bind '(now bests) (elem-get car_sectors i))
		(if (= at 0) (setq now (sector-times)))
		(elem-set now at ms)
		(if (or (= (elem-get bests at) 0) (< ms (elem-get bests at))) (elem-set bests at ms))
		(if (or (= (elem-get sector_best at) 0) (< ms (elem-get sector_best at))) (elem-set sector_best at ms))
		(elem-set car_sectors i (list now bests))))

(defun lap-heard (i lap ms gap)
	; (lap-heard i lap ms gap)
	;car i's lap timed, ms, its gap as it crossed the line, kept once
	(when (< i (length car_gaps))
		(defq laps (elem-get car_gaps i))
		(unless (some (# (= (elem-get %0 +car_lap_lap) lap)) laps)
			(push laps (list lap gap ms))
			(push (elem-get car_laps i) ms))))

(defun race-chart-staged (key title fmt)
	; (race-chart-staged key title fmt) -> chart
	;a chart of the race the size of its place, the lower at the top, alone
	;in a scene of its size, the scene held, each lap a column
	(bind '(& w h) (pane key))
	(defq stage (Rostrum w h) chart (Chart w h title :t fmt +watch_steps))
	(. stage :add_node chart)
	(push race_stages stage)
	chart)

(defun race-charts-show ()
	;each car's laps, a line each in its colour, the car looked at bright,
	;the others faint: its gap to the leader as it ended each, and its time
	(defq cars (race-cars))
	(each (lambda (chart index)
			(. chart :set (map (lambda ((& colour) laps)
					(defq i (!))
					(list i (colour-line colour) (map (lambda (lap) (list (elem-get lap +car_lap_lap) (elem-get lap index))) laps)
						(/= i focus)))
				cars (if (= (length car_gaps) (length cars)) car_gaps (map (lambda (&ignore) (list)) cars)))
				:nil :nil "lap"))
		(list race_gaps_chart race_times_chart) (list +car_lap_gap +car_lap_ms)))

(defun race-charts-build ()
	;the race's charts made anew, the size of their places
	(setq race_stages (list)
		race_gaps_chart (race-chart-staged :race_gaps "gap to the leader as each lap ended" (const gap-axis-words))
		race_times_chart (race-chart-staged :race_times "lap times" (const lap-words)))
	(race-charts-show))

(defun head-show ()
	;the circuit, its laps, the clock and the leader's lap
	(cond
		(race_info
			(enum-bind +race_start race_info name laps lap_len)
			(. *race_head* :set_text (cat " " name "   " (long-words lap_len) "   "
				(if (> laps 0) (cat (str laps) " laps   ") "")
				(cond
					(race_result "finished")
					(race_frame (bind '(& ms racers &optional day others) race_frame)
						(defq lead (racer-first racers))
						(cat (clock-words ms) "   lap " (lap-of (if lead (elem-get (elem-get racers lead) +racer_lap) 1) laps)
							(if day (cat "   " (day-words day)) "")))
					("")))))
		((. *race_head* :set_text " no race yet"))))

(defun readable (colour)
	; (readable colour) -> argb
	;a car's colour to write in
	(colour-line colour))

(defun chip-set (row colour)
	; (chip-set row colour)
	;a row's chip a car's colour, a shape: a black one in a white rim, as
	;Drive draws its own car, none the back; round it the row's own back
	(defq canvas (elem-get (row-cells row) +chip_col))
	(. canvas :fill (ifn (def? :paper row) +row_paper))
	(when colour
		(defq w (- +chip_w (* 2 +chip_in)))
		(. canvas :set_color (if (colour-black? colour) +colour_rim colour))
		(. canvas :fbox +chip_in 0 w +chip_h)
		(. canvas :set_color colour)
		(. canvas :fbox (+ +chip_in +chip_rim) +chip_rim (- w (* 2 +chip_rim)) (- +chip_h (* 2 +chip_rim))))
	(. canvas :swap +swap_write))

(defun views-shown (flow views n &optional end)
	; (views-shown flow views n [end])
	;the first n of the views in the flow, in order, then end, and the rest
	;out of it
	(each (# (. %0 :sub)) views)
	(if end (. end :sub))
	(each! (# (. flow :add_child %0)) (list views) 0 (min n (length views)))
	(if end (. flow :add_child end)))

(defun cars-shown ()
	;a button and a row of the tower each car of the race, only when how
	;many changes, and the window laid out before it is drawn, so nothing
	;is seen where it is put before it is where it goes
	(defq n (length (race-cars))
		rows (inc (max n (if race_result (length race_result) 0))))
	(unless (and (= n cars_n) (= rows rows_n))
		(setq cars_n n rows_n rows)
		(views-shown *car_bar* *car_buttons* n *car_bar_end*)
		(views-shown *tower_box* (cat (list *tower_heads*) *tower*) rows)
		;the tab measured and laid out again, and all of it drawn; the
		;pictures under the tower made again of their places, the next
		;frame, (panes-fit), as more rows or fewer leave them more room or
		;less
		(.-> *race_tab* (:constrain :t) :dirty_all)
		(setq layout_t 0 layout_due :t)))

(defun buttons-show ()
	;a button each car filled with its colour, its name black or white to
	;be read on it, the leader's first, as the tower has them; the one
	;looked at marked either side of its name
	(defq cars (race-cars)
		order (filter (# %0) row_cars))
	(setq button_cars (if (= (length order) (length cars)) order (map (lambda (&ignore) (!)) cars)))
	(each (lambda (button)
			(cond
				((< (!) (length button_cars))
					(defq i (elem-get button_cars (!)))
					(bind '(name colour &ignore) (elem-get cars i))
					(def button :paper colour :ink (if (> (colour-bright colour) +ink_dark) 0xff000000 0xffffffff))
					(. button :set_text (if (= i focus) (cat +focus_mark name +focus_mark_end) name)))
				((. button :set_text "")))
			(. button :dirty_all))
		*car_buttons*))

(defun result-row (place_word name_word time_word best_word touches_word)
	; (result-row place name time best touches) -> words
	;a result, or its heads, in the columns of the tower, the time the race
	;took in the gap's, the rest empty
	(defq words (fill (list) +tower_col_size ""))
	(each (# (elem-set words %0 %1))
		(list +tower_col_place +tower_col_driver +tower_col_gap +tower_col_best +tower_col_touches)
		(list place_word name_word time_word best_word touches_word))
	words)

(defun tower-show ()
	;each car by its place, or the result if the race is done
	(defq cars (race-cars) frame_cars (frame-cars))
	(setq row_cars (list))
	(cond
		(race_result
			(row-set *tower_heads* (result-row "P" "Driver" "Time" "Best" "Hits"))
			(each (lambda (row)
					(cond
						((< (!) (length race_result))
							(enum-bind +finisher (elem-get race_result (!)) place name time best touches)
							(defq i (some (# (if (eql (first %0) name) (!))) cars))
							(push row_cars i)
							(def row :ink +row_in)
							(row-paper row (if (and i (= i focus)) +focus_paper +row_paper))
							(chip-set row (if i (second (elem-get cars i))))
							(each (# (def %0 :ink +row_in)) (row-cells row))
							(row-set row (result-row place name (if (> time 0) (lap-words time) "DNF") (lap-words best) touches)))
						((push row_cars :nil)
							(row-paper row +row_paper)
							(chip-set row :nil)
							(row-set row (map (const (lambda (&ignore) " ")) +tower))))
					(. row :dirty_all))
				*tower*))
		(:t (defq own (race-own?) heads (map (const first) +tower))
			(if own (setq heads (cat (slice heads 0 +tower_col_s1) (own-words own) (slice heads +tower_col_last -1))))
			(row-set *tower_heads* heads)
			(defq fastest (reduce (lambda (most c) (defq best (elem-get c +racer_best)) (if (and (> best 0) (or (= most 0) (< best most))) best most))
				frame_cars 0))
			(defq ahead 0)
			(each (lambda (row)
					(defq place_of (inc (!)) i (some (lambda (c) (if (= (elem-get c +racer_place) place_of) (!))) frame_cars))
					(push row_cars i)
					(cond
						(i (enum-bind +racer (elem-get frame_cars i) place lap kmh gap last best touches)
							(bind '(name colour &ignore) (elem-get cars i))
							(def row :ink +row_in)
							(row-paper row (if (= i focus) +focus_paper +row_paper))
							(chip-set row colour)
							;its sectors, the best of all of them purple, its own best green
							(bind '(now bests) (if (< i (length car_sectors)) (elem-get car_sectors i) (list (sector-times) (sector-times))))
							(defq cells (row-cells row)
								from (elem-get start_places i) moved (if from (- from place) 0))
							(each (lambda (ms most own_best)
									(def (elem-get cells (+ +tower_col_s1 (!))) :ink (cond
										((= ms 0) +row_in)
										((= ms most) +row_fastest)
										((= ms own_best) +sector_own)
										(+row_in))))
								now sector_best bests)
							(def (elem-get cells +tower_col_best) :ink (if (and (> best 0) (= best fastest)) +row_fastest +row_in))
							(row-set row (cat (list place "" name (cond ((> moved 0) (cat "+" (str moved))) ((< moved 0) (str moved)) (""))
									lap (if (= place 1) "" (gap-words 2 (- gap ahead))) (gap-words place gap))
								(if own (own-words (elem-get (elem-get frame_cars i) +racer_own)) (map (const sector-words) now))
								(list (lap-words last) (lap-words best) kmh touches)))
							(setq ahead gap))
						((row-paper row +row_paper)
							(chip-set row :nil)
							(row-set row (map (const (lambda (&ignore) " ")) +tower))))
					(. row :dirty_all))
				*tower*))))

(defun focus-show ()
	;the readouts of the car looked at, and its laps
	(defq cars (race-cars))
	(cond
		((and race_frame (< focus (length cars)) (< focus (length (frame-cars))))
			(bind '(name colour &ignore) (elem-get cars focus))
			(enum-bind +racer (elem-get (frame-cars) focus) place lap kmh gap last best touches gone)
			(def *focus_name* :ink (readable colour))
			(. *focus_name* :set_text (cat " " name))
			(each (lambda (cell word) (. cell :set_text (cat " " word)))
				(. *readouts* :children)
				(list (cat "P" (str place)) (cat "lap " (lap-of lap (elem-get race_info +race_start_laps))) (cat (str kmh) " km/h")
					(gap-words place gap) (cat "last " (if (> last 0) (lap-words last) "-"))
					(cat "best " (if (> best 0) (lap-words best) "-")) (long-words gone)
					(cat (str touches) " hits")))
			;what it has of its own, then its laps
			(. *laps* :set_text (cat (if (defq own (race-own?))
					(cat " " (join (map (# (cat %0 " " (str %1))) own (elem-get (elem-get (frame-cars) focus) +racer_own)) "   ") "   ") "")
				" laps  " (join (map (const lap-words) (elem-get car_laps focus)) "   "))))
		(:t (. *focus_name* :set_text "")
			(each (# (. %0 :set_text "")) (. *readouts* :children))
			(. *laps* :set_text "")))
	(. *focus_name* :dirty_all))

(defun race-show ()
	;all of the race shown, and at the window's foot if its tab is
	(head-show)
	(tower-show)
	(buttons-show)
	(focus-show)
	(traces-show)
	(if (race-tab?) (race-status)))

(defun race-clear ()
	;no race, the race's state as at the first
	(setq race_info :nil race_frame :nil race_result :nil race_seen :nil focus 0
		car_samples (list) car_laps (list) row_cars (list) button_cars (list)
		car_sectors (list) car_gaps (list) start_places (list) sector_best (sector-times) race_code :nil))

(defun race-state ()
	; (race-state) -> state
	;the race's state as it is, the values of +race_vars, of the env they
	;are in, the app's, app_env_ref
	(defq app_env (obj-ref app_env_ref))
	(map (# (get %0 app_env)) +race_vars))

(defun race-state-set (state)
	; (race-state-set state)
	;a race's state the race's, another's swapped in, as (race-state)
	(defq app_env (obj-ref app_env_ref))
	(each (# (set app_env %0 %1)) +race_vars state))

(defun race-fresh ()
	; (race-fresh) -> state
	;the state of no race, the race's own left as it is
	(defq was (race-state))
	(race-clear)
	(defq out (race-state))
	(race-state-set was)
	out)

(defun race-views ()
	;the race's pictures and words made of its state: the map, the traces
	;and charts, the buttons and rows, rebuilt only if the race has another
	;number of cars, so a race shown lays out nothing more
	(map-build)
	(traces-build)
	(race-charts-build)
	(cars-shown)
	(race-show))

(defun race-reset ()
	;no race, shown
	(race-clear)
	(race-views))

(defun race-heard (thing)
	;a thing of a race said
	(case (first thing)
		(:race_start
			;a car named for a candidate, "#id", in that one's colour
			(setq race_info (cat thing))
			(elem-set race_info +race_start_cars (map (lambda ((name colour))
					(list name (if (and (starts-with "#" name) (defq c (. cands :find (str-to-num (rest name)))))
						(elem-get c +trainee_colour) colour)))
				(race-cars)))
			(defq cars (race-cars))
			(setq race_frame :nil race_result :nil
				car_samples (map (lambda (&ignore) (list)) cars)
				car_laps (map (lambda (&ignore) (list)) cars)
				car_sectors (map (lambda (&ignore) (list (sector-times) (sector-times))) cars)
				car_gaps (map (lambda (&ignore) (list)) cars)
				sector_best (sector-times) start_places (fill (list) (length cars) :nil))
			;the car the race says to look at first, as a run is joined, the
			;player's of a game; after, the one chosen
			(unless race_seen (setq focus (if (> (length thing) +race_start_look) (elem-get thing +race_start_look) 0)))
			(if (>= focus (length car_samples)) (setq focus 0))
			(setq race_seen :t race_code (if (> (length thing) +race_start_code) (elem-get thing +race_start_code)))
			(unless race_quiet
				(cars-shown)
				(map-build)
				(traces-build)
				(race-charts-show)
				(race-show)))
		(:race
			(when race_info
				(setq race_frame thing)
				(enum-bind +race_frame thing ms cars)
				;each car's sample, the last minute of them, and its place when
				;first heard
				(each (lambda (car samples from)
						(enum-bind +racer car place kmh across steer pace braking)
						(push samples (list ms kmh steer pace across braking))
						(if (> (length samples) +trace_keep) (elem-set car_samples (!) (setq samples (slice samples 1 -1))))
						(unless from (elem-set start_places (!) place)))
					cars car_samples start_places)
				(unless race_quiet
					(if race_map (map-cars race_map cars (frame-others)))
					(race-show))))
		;a car's lap and sector, as the race times them
		(:lap
			(when race_info
				(bind '(& i lap ms gap) thing)
				(lap-heard i lap ms gap)
				(unless race_quiet (race-charts-show))))
		(:sector
			(when race_info
				(bind '(& i at ms &ignore) thing)
				(sector-heard i at ms)))
		(:race_end
			(setq race_result (second thing))
			(unless race_quiet
				(cars-shown)
				(race-show)))))

(defun focus-on (i)
	;a car looked at
	(when (and race_info (< -1 i (length (race-cars))))
		(setq focus i)
		(if race_map (elem-set race_map +car_map_dirty :t))
		(race-charts-show)
		(race-show)
		(rows-show)))

;;;;;;;;;;;;
; the runs watched
;;;;;;;;;;;;

(defun pictures-draw (dt)
	;each picture gone on by dt and drawn if it changed
	(each (lambda ((key draw thing))
			(when thing
				(defq canvas (pane-canvas key))
				(and (draw thing canvas dt) (. canvas :swap +swap_write))))
		(list (list :mean (const chart-draw) mean_chart) (list :seats (const chart-draw) seats_chart) (list :gain (const chart-draw) gain_chart)
			(list :race_gaps (const chart-draw) race_gaps_chart) (list :race_times (const chart-draw) race_times_chart)
			(list :traces (const traces-draw) race_traces)))
	(when (and race_map race_info)
		(defq canvas (pane-canvas :dots))
		(and (map-dots-draw race_map canvas (race-colours) focus) (. canvas :swap +swap_write)))
	(when view
		(defq canvas (pane-canvas :net))
		(and (nn-view-draw view canvas dt :nil) (. canvas :swap +swap_write))))

(defun pictures-whole ()
	;every picture drawn whole, its easing done, the map's plan again, and
	;only then all shown together: the one way pictures made again are
	;shown, after a resize, a min, a run joined, none seen bare or half made
	(each (# (. %0 :tick +ease_done)) (cat chart_stages race_stages))
	(if view (nn-view-draw view (pane-canvas :net) +ease_done :nil))
	(if race_map (map-plan-draw race_map (pane-canvas :map)))
	(pictures-draw 0.0)
	(races-draw)
	(each (# (. (pane-canvas %0) :swap +swap_write)) '(:dots :traces :mean :seats :gain :net :races :race_gaps :race_times)))

(defun panes-fit ()
	;each picture fitted to its place, once the window has held its size
	;a moment, what is on it made again and drawn whole, all its easing
	;done, before it is shown
	(setq layout_due :nil)
	(defq map_new (pane-new :map) dots_new (pane-new :dots) traces_new (pane-new :traces)
		mean_new (pane-new :mean) seats_new (pane-new :seats) gain_new (pane-new :gain) net_new (pane-new :net) races_new (pane-new :races)
		race_gaps_new (pane-new :race_gaps) race_times_new (pane-new :race_times))
	(if (or map_new dots_new) (map-build))
	(if traces_new (traces-build))
	(if (or race_gaps_new race_times_new) (race-charts-build))
	(if (or mean_new seats_new gain_new) (charts-build))
	(if net_new (net-build))
	(pictures-whole)
	(panes-show))

(defun record-add (thing)
	; (record-add thing)
	;a thing the training looked at said kept in its record: a start begins it
	;again, its history following; of the networks and the best only the last;
	;each thing of its history; cleared, its history let go of. A step alone is
	;not worth the writing of the file, it goes with what is said next
	(defq kind (first thing) name (chosen-of +trained_name) record (ifn (. records :find name) (list)) kept (record-with record thing))
	(when kept
		(. records :insert name kept)
		(if (nql kind :step) (setq record_due :t))))

(defun record-save ()
	;the record kept, telemetry.tre, if it has changed
	(when record_due
		(setq record_due :nil record_t (pii-time))
		(tree-save (file-stream +record_file +file_open_write)
			(list +record_tag (. records :tolist) (. *window* :get_bounds) (list bench ignored)))))

(defun heard (thing)
	;a thing the training said, kept in its record; a race landed is only
	;kept, drawn with the others landed a few times a second, (trials-show)
	(record-add thing)
	(case (first thing)
		;a race landed, counted, the step's progress and its pace, and its
		;place added to its candidate's of the step, its line drawn on to them
		(:trial
			(when (= (elem-get thing +said_trial_step) trial_step)
				(when (> (length thing) +said_trial_place)
					(enum-bind +said_trial thing id place)
					(bind '(places_sum places_n) (ifn (. live_places :find id) '(0 0)))
					(. live_places :insert id (list (+ places_sum (* place 1000)) (inc places_n)))
					(push tiles (list (if (defq c (. cands :find id)) (colour-line (elem-get c +trainee_colour)) +chart_zero) place)))
				(push trial_times (pii-time))
				(setq trial_done (inc trial_done) trial_new :t)))
		(:t (train-heard thing))))

(defun record-show ()
	; (record-show)
	;the record of the training looked at heard again as it said it, all shown,
	;nothing new to keep of it
	(defq due record_due record (ifn (. records :find (chosen-of +trained_name)) (list)))
	(train-clear)
	(charts-build)
	(net-build)
	(each (const heard) record)
	(. records :insert (chosen-of +trained_name) record)
	(setq record_due due)
	(rows-show)
	(pictures-whole))

(defun tab-live (entry)
	; (tab-live entry) -> :nil | mbox
	;the mailbox of a race tab's run, :nil once it has ended
	(elem-get (elem-get entry +watched_run) +watch_run_mbox))

(defun unwatch ()
	;the runs heard told to say no more
	(if train_run (watch-leave (elem-get train_run +watch_run_mbox) train_mbox))
	(each (lambda (entry)
			(if (defq run_mbox (tab-live entry)) (watch-leave run_mbox (elem-get entry +watched_mbox))))
		race_tabs))

(defun train-watch (run)
	;the training heard, run, :nil none: a mailbox of its own, so nothing
	;of the last is heard, the last told to say no more
	(if train_run (watch-leave (elem-get train_run +watch_run_mbox) train_mbox))
	(setq train_run run train_mbox (mail-mbox) train_reader (watch-reader))
	(elem-set select +select_train train_mbox)
	(when run
		(watch-join (elem-get run +watch_run_mbox) train_mbox)))

(defun record-load ()
	;the records kept, that of the training looked at shown: a file that says it is
	;one, (record-save), each thing of it one of a kind kept
	(when (and (defq f (file-stream +record_file)) (list? (defq file (tree-load f)))
			(< +record_kept_things (length file) (const (inc +record_kept_most))) (eql (elem-get file +record_kept_tag) +record_tag)
			(list? (defq kept (elem-get file +record_kept_things))))
		;where the window was, if it was kept
		(and (> (length file) +record_kept_bounds) (list? (defq bounds (elem-get file +record_kept_bounds)))
			(= (length bounds) 4) (setq kept_bounds bounds))
		;the user's drivers' own: their bench and those deleted, hashes, the
		;last of the file; a file of before has the races it kept before it,
		;not heard, and one older still the races alone, no hashes
		(when (and (> (length file) +record_kept_own) (list? (defq own (last file))) (= (length own) 2)
				(list? (first own)) (list? (second own)) (every (const str?) (second own)))
			(bind '(b i) own)
			(setq bench b bench_hashes (map (const driver-hash) b) ignored i))
		(each (lambda ((name things)) (. records :insert name things)) (records-of kept (first (first +trainings))))
		(record-show)))

(defun run-named (name)
	; (run-named name) -> :nil | run
	;the run of a name there is
	(some (# (if (eql (elem-get %0 +watch_run_name) name) %0)) runs))

(defun train-choose (i)
	; (train-choose i)
	;another training looked at: its run heard if it goes, else its record shown
	(when (/= i chosen)
		(setq chosen i)
		(record-show)
		(train-watch (run-named (chosen-of +trained_name)))))

(defun train-switched (msg)
	; (train-switched msg)
	;what the training said heard, in the order it said it, (watch-read).
	;A training joined: all it said before comes in one bundle; with it the
	;last's let go of, all of it heard, then every picture made whole and
	;shown at once, (pictures-whole); the step's races so far told again,
	;its tiles and moving lines, not its pace, that only of those from now
	(bind '(bundle things) (watch-read train_reader msg))
	(if bundle (train-clear))
	(each (const heard) things)
	(when bundle
		(setq trial_times (list))
		(pictures-whole)))

(defun race-tab-add (run mbox reader state &optional text)
	; (race-tab-add run mbox reader state [text])
	;a tab more for a race, its page, the race's own mailbox, reader and
	;state
	(def (defq page (Flow)) :flow_flags +flow_stack_fill)
	(push race_tabs (list run page mbox reader state))
	(. *stack* :add_tab (ifn text (cat " " (elem-get run +watch_run_name) " ")) page))

(defun race-tab-remove (k)
	; (race-tab-remove k)
	;race tab k taken out, the race shown's place kept, none if it was it
	(cond
		((eql k race_shown) (setq race_shown :nil race_map :nil) (race-clear))
		((and race_shown (> race_shown k)) (setq race_shown (dec race_shown))))
	(setq race_tabs (erase race_tabs k (inc k)))
	(. *stack* :remove_tab (+ k +page_races)))

(defun tab-name (k text)
	; (tab-name k text)
	;race tab k's button saying other words, the bar laid out again
	(defq bar (. *stack* :get_radio_bar))
	(when (defq button (elem-get (. bar :children) (+ k +page_races)))
		(. button :set_text text)
		(.-> bar (:constrain :t) :dirty_all)))

(defun tab-code (entry)
	; (tab-code entry) -> :nil | str
	;the code of a race tab's race
	(if (and race_shown (eql entry (elem-get race_tabs race_shown))) race_code (elem-get (elem-get entry +watched_state) +race_code_at)))

(defun races-ended-gone ()
	;the ended tabs of races found again in a game taken out, the game's
	;tab having all of them now
	(defq i (length race_tabs))
	(while (> (setq i (dec i)) -1)
		(defq entry (elem-get race_tabs i))
		(and (not (tab-live entry)) (find (tab-code entry) race_ended) (race-tab-remove i)))
	(setq race_ended (list)))

(defun race-thing (thing)
	; (race-thing thing)
	;a thing of a race heard; a race begun, by its code, an ended tab of it,
	;of its game gone and seen again, let go of, (races-ended-gone)
	(race-heard thing)
	(and (eql (first thing) :race_start) race_code (push race_ended race_code)))

(defun race-msg (entry msg)
	; (race-msg entry msg)
	;what a Drive said heard, in the order it said it, (watch-read), by its
	;tab's race, its state swapped in if it is not the one shown and drawn
	;not; a Drive joined, all it said before in one bundle, its race begun
	;again with it, and made whole if shown
	(enum-bind +watched entry reader state)
	(bind '(bundle things) (watch-read reader msg))
	(defq shown (eql entry (if race_shown (elem-get race_tabs race_shown))) was (if shown :nil (race-state)))
	(unless shown (race-state-set state))
	(setq race_quiet (or bundle (not shown)))
	(if bundle (race-clear))
	(each (const race-thing) things)
	(setq race_quiet :nil)
	(cond
		(shown (when bundle (race-views) (pictures-whole)))
		(:t (elem-set entry +watched_state (race-state)) (race-state-set was)))
	(if (nempty? race_ended) (races-ended-gone)))

(defun same-run? (a b)
	; (same-run? a b) -> :t | :nil
	;two runs the same, by their mailboxes: one started again is another
	(and a b (eql (elem-get a +watch_run_mbox) (elem-get b +watch_run_mbox))))

(defun races-show ()
	;a tab each Drive that runs, made as it comes; one gone ended, kept and
	;its tab so named, if its race has a code, else taken out, the last
	;first so the places of the rest hold. One ended stays till the user
	;lets it go, (race-forget), or the app is closed
	(defq races (filter (lambda ((name &ignore)) (notany (# (eql (first %0) name)) +trainings)) runs) i (length race_tabs))
	(while (> (setq i (dec i)) -1)
		(defq entry (elem-get race_tabs i))
		(bind '((name run_mbox) & mbox &ignore) entry)
		(when (and run_mbox (notany (# (same-run? %0 (elem-get entry +watched_run))) races))
			(watch-leave run_mbox mbox)
			(cond
				((tab-code entry)
					(elem-set entry +watched_run (list name :nil))
					(elem-set entry +watched_mbox :nil)
					(elem-set entry +watched_reader :nil)
					(tab-name i (cat " " name ", ended ")))
				((race-tab-remove i)))))
	(each (lambda (run)
			(unless (some (lambda (entry) (same-run? (elem-get entry +watched_run) run)) race_tabs)
				(race-tab-add run (defq mbox (mail-mbox)) (watch-reader) (race-fresh))
				(watch-join (elem-get run +watch_run_mbox) mbox)))
		races)
	(.-> *stack* :layout :dirty_all))

(defun race-forget ()
	;the race of the ended tab shown let go of, its tab
	(when (defq k (race-tab?))
		(unless (tab-live (elem-get race_tabs k))
			(race-tab-remove k))))

(defun page-place (content page)
	; (page-place content page)
	;the page of a training or of a race in the tab's page shown, if it is not,
	;laid out there and its pictures made again of its size, (panes-fit)
	(unless (eql (penv content) page)
		(. content :sub)
		(. page :add_child content)
		;all of it laid out, forced: a layout of the page alone sizes the
		;content and nothing in it
		(.-> page (:constrain :t) :dirty_all)
		(setq layout_t 0 layout_due :t)))

(defun clear-tip ()
	;the clear button's tip, what it does on the tab shown: on an ended
	;race's tab it lets that race go, on a race going nothing, else it
	;clears the training's history
	(def (elem-get (. *main_toolbar* :children) (const (- +event_clear +event_start))) :tip_text (cond
		((defq k (race-tab?))
			(if (tab-live (elem-get race_tabs k)) "still racing" "close race"))
		("clear history"))))

(defun status-show ()
	;the run of the tab shown named at the window's foot, and the clear
	;button's tip, (clear-tip)
	(clear-tip)
	(. *run* :set_text (cond
		((defq k (race-tab?))
			(bind '((name run_mbox) &ignore) (elem-get race_tabs k))
			(cat " " name (if run_mbox "" ", ended")))
		((drivers-tab?) (cat " " peer_name))
		((brains-tab?) " Robots' brains")
		(train_run (cat " " (chosen-of +trained_name)))
		((nempty? (ifn (. records :find (chosen-of +trained_name)) (list))) (cat " " (chosen-of +trained_name) ", not going, its record"))
		((cat " " (chosen-of +trained_name) ", not going" (if (chosen-of +trained_task) "" ", run by hand"))))))

(defun tab-shown ()
	;a tab shown: a demo's, its training the one looked at, or a game's, its race
	;page put in its page and that game heard
	(defq at (. (. *stack* :get_radio_bar) :get_selected))
	(when (and at (< at +page_races))
		(train-choose (elem-get +page_trainings at))
		(if (= at (chosen-of +trained_page))
			(page-place *train_page* (case chosen (+trainings_drive *drive_page*) (+trainings_robots *robots_page*) (+trainings_worlds *worlds_page*)))))
	(when (defq k (race-tab?))
		(defq entry (elem-get race_tabs k))
		(page-place *race_page* (elem-get entry +watched_page))
		;another race's state swapped in, the last's kept, all of it shown
		(unless (eql k race_shown)
			(if race_shown (elem-set (elem-get race_tabs race_shown) +watched_state (race-state)))
			(race-state-set (elem-get entry +watched_state))
			(setq race_shown k)
			(race-views)))
	(if (drivers-tab?) (drivers-show))
	(if (brains-tab?) (brains-show))
	(status-show)
	(pace-show))

(defun look ()
	;the runs there are: the training heard as it comes and gone, one
	;started again another run; a tab each Drive, (races-show); and the
	;runs heard told so again, their leases renewed, (watch-join), as
	;+look_rate is well inside +watch_lease
	(setq look_t (pii-time) runs (watch-runs))
	;the tab of the first that goes shown, till one is found or the user picks one
	(unless tab_chosen
		(when (defq going (some (# (if (run-named (first %0)) (!))) +trainings))
			(setq tab_chosen :t)
			(. *stack* :show_tab (elem-get (elem-get +trainings going) +trained_page))
			(tab-shown)))
	;the one heard for as long as it goes, else another of its name
	(defq training (ifn (and train_run (some (# (if (same-run? %0 train_run) %0)) runs)) (run-named (chosen-of +trained_name))))
	(cond
		((and training (not (same-run? training train_run))) (train-watch training))
		;gone, a fresh mailbox, so nothing of it still on its way is heard
		((and train_run (not training)) (train-watch :nil))
		;its first word lost, a node gone or the mesh split, joined again
		;with a fresh mailbox and reader, so it says all again
		((and train_run (watch-stalled? train_reader)) (train-watch train_run))
		(train_run (watch-join (elem-get train_run +watch_run_mbox) train_mbox)))
	;each Drive told again, its lease renewed; one stalled so joined again
	(each (lambda (entry)
			(bind '((& run_mbox) & mbox reader &ignore) entry)
			(when run_mbox
				(when (watch-stalled? reader)
					(watch-leave run_mbox mbox)
					(elem-set entry +watched_mbox (setq mbox (mail-mbox)))
					(elem-set entry +watched_reader (watch-reader)))
				(watch-join run_mbox mbox)))
		race_tabs)
	(races-show)
	;the tab shown as it opens: the training's if one goes, else the first
	;race's, till one is found or the user picks a tab
	(unless tab_chosen
		(when (defq live (some (# (if (tab-live %0) (!))) race_tabs))
			(setq tab_chosen :t)
			(. *stack* :show_tab (+ live +page_races))
			(tab-shown)))
	(status-show))

(defun frame ()
	;all the time since the last eased by, each picture drawn if it
	;changed; the pictures made again if the window has held a new size
	(defq now (pii-time) dt (/ (n2q (- now last_t)) (const (n2q +second))))
	(setq last_t now)
	(and trial_new (> (- now flush_t) +flush_rate) (trials-show))
	(and layout_due (> (- now layout_t) +layout_hold) (panes-fit))
	(and record_due (> (- now record_t) +record_every) (record-save))
	(pictures-draw dt)
	(if (> (- now look_t) +look_rate) (look))
	;every other Telemetry asked again for its roster
	(when (> (- now offer_t) +offer_rate)
		(offers-poll)
		(if (drivers-tab?) (pace-show))))

(defun main ()
	;the one of this system, its record its own, app.lisp: held as it runs
	(defq service (mail-declare (mail-mbox) "@Telemetry" "Telemetry 1.0"))
	(setq select (task-mboxes +select_size))
	;mailboxes of no run yet
	(elem-set select +select_train (mail-mbox))
	;this system's offer of its roster to every other Telemetry, and the
	;mailboxes of the answers to its own asking, (drivers.inc)
	(setq peer_mbox (mail-mbox) peer_name (peer-name)
		peer_entry (mail-declare peer_mbox +peer_service peer_name))
	(elem-set select +select_peer peer_mbox)
	(elem-set select +select_offer (mail-mbox))
	(elem-set select +select_fetch (mail-mbox))
	(tooltips)
	(each (# (. %0 :set_canvas_flags +canvas_flag_antialias)) (list *map_canvas* *dots_canvas* *traces_canvas* *mean_canvas* *seats_canvas* *gain_canvas* *net_canvas*
		*gaps_canvas* *times_canvas*))
	(train-reset)
	(race-reset)
	;the race page as big as it wants, the training's held to it, so the
	;window is of either, then the race page taken out, put in a game's
	;tab's page as one is shown, (page-place)
	(bind '(w h) (. *race_page* :pref_size))
	(def *train_page* :min_width w :min_height h)
	(. *stack* :remove_tab +page_races)
	(. *window* :connect +event_layout)
	;the training's record kept, drawn before the window is first seen
	(record-load)
	;the size it was closed at, never smaller than the least it needs, its
	;(:pref_size), the one measure its size button and a drag use too, on
	;the screen; the first time the least, where the pointer is
	(bind '(pw ph) (. *window* :pref_size))
	(bind '(x y w h) (if kept_bounds
		(progn (bind '(kx ky kw kh) kept_bounds) (view-fit kx ky (max kw pw) (max kh ph)))
		(view-locate pw ph)))
	(.-> *window* (:change x y w h) (:open :here))
	;the pictures fitted to the window as it first is laid out, as after a
	;drag of its size: its first layout is before it is heard
	(setq last_t (pii-time) layout_t last_t layout_due :t)
	;the runs looked for
	(look)
	(mail-timeout (elem-get select +select_timer) +frame_rate 0)
	(while *running*
		;the app's mailboxes, then each race's heard
		(defq lives (filter (# (elem-get %0 +watched_mbox)) race_tabs) boxes (cat select (map (# (elem-get %0 +watched_mbox)) lives))
			msg (mail-read (elem-get boxes (defq idx (mail-select boxes)))))
		(cond
			((>= idx +select_size) (race-msg (elem-get lives (- idx +select_size)) msg))
			((= idx +select_train) (train-switched msg))
			((= idx +select_peer) (peer-answer msg))
			((or (= idx +select_offer) (= idx +select_fetch))
				(offer-heard msg)
				(if (drivers-tab?) (pace-show)))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_timer)
				(mail-timeout (elem-get select +select_timer) +frame_rate 0)
				(frame))
			((= (defq id (getf msg +ev_msg_target_id)) +event_close)
				(setq *running* :nil))
			;the window at its least size, and the pictures made again of it,
			;as a drag of its size has them, a fit sends no layout of its own
			;the least the window needs now, where it is, on the screen
			((= id +event_min)
				(bind '(x y) (. *window* :get_pos))
				(bind '(x y w h) (apply view-fit (cat (list x y) (. *window* :pref_size))))
				(. *window* :change_dirty x y w h)
				(setq layout_t (pii-time) layout_due :t))
			;a tab shown
			((= id +event_tab) (setq tab_chosen :t) (tab-shown))
			;the training looked at started if it is not going, watched as it
			;comes; or asked to stop, whoever started it; or another looked at
			((= id +event_start)
				(if (chosen-of +trained_task) (watch-start (chosen-of +trained_task) (chosen-of +trained_name)))
				(setq tab_chosen :t)
				(. *stack* :show_tab (chosen-of +trained_page))
				(tab-shown))
			((= id +event_stop) (watch-stop (chosen-of +trained_name)))
			;the training asked to clear its history, kept with it
			;the drivers: a row of the roster or of those offered picked, the
			;one offered added or deleted, the roster's one moved or taken off
			;to the bench
			((within id +event_roster)
				(setq roster_pick (- id +event_roster)) (drivers-show))
			((within id +event_offer)
				(setq offer_pick (- id +event_offer)) (drivers-show))
			((= id +event_add) (offer-add) (pace-show))
			((= id +event_up) (roster-up))
			((= id +event_down) (roster-down))
			((= id +event_remove) (roster-remove))
			((= id +event_delete) (offer-delete) (pace-show))
			;the brains of Robots: one picked, or put in the game, on the
			;bench or away
			((within id +event_squad) (setq squad_pick (- id +event_squad)) (brains-show))
			((within id +event_brain) (setq brain_pick (- id +event_brain)) (brains-show))
			((= id +event_brain_keep) (brains-keep) (pace-show))
			((= id +event_brain_use) (brains-use) (pace-show))
			((= id +event_brain_best) (brains-best) (pace-show))
			((= id +event_brain_drop) (brains-drop) (pace-show))
			;on a race tab, an ended race's let go of
			((= id +event_clear)
				(cond
					((race-tab?) (race-forget))
					;the training's history cleared here at once, the charts
					;empty, as its own clear says it, and a training going asked
					;to clear its own too, its word of it when it comes the same
					(:t (if train_run (watch-ask (elem-get train_run +watch_run_mbox) '(:clear)))
						(record-add '(:cleared)) (train-heard '(:cleared)))))
			;a drag of the window's size, many of these, the pictures made
			;again once it holds
			((= id +event_layout) (setq layout_t (pii-time) layout_due :t))
			;a row of the training table pressed, its driver's network shown
			((within id +event_cand) (net-show (- id +event_cand)))
			((within id +event_row)
				(and (< (- id +event_row) (length row_cars)) (defq i (elem-get row_cars (- id +event_row))) (focus-on i)))
			;the car a button shows as it was pressed
			((within id +event_car)
				(and (< (- id +event_car) (length button_cars)) (focus-on (elem-get button_cars (- id +event_car)))))
			((. *window* :event msg))))
	;the record and where the window is kept as it closes
	(setq record_due :t)
	(record-save)
	(unwatch)
	(. *window* :close))
