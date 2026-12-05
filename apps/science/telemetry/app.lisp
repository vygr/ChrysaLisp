;Telemetry: a run of the mesh watched as it goes, any run that says what it
;does, a *Telemetry service, lib/task/watch.inc, headless on any machine.
;Each run there is found every few seconds, the first watched, the next by
;the button; all it said before is told again as it is joined, then the rest
;as it goes.
;
;A race it runs is shown as a timing screen is: the circuit, its laps and
;the clock; Drive's own map of it, lib/race/plan.inc, each car a dot on it
;moving smoothly between the four frames a second it is told; the tower, each car by its place, its
;gap, its last and best laps, the fastest of the race marked; a car looked
;at, chosen by its button or its row, its readouts and the traces of its
;last minute, speed, braking, what its driver asks and where it is across
;the road; and the result when it is done.
;
;A training it runs, evolution strategies over candidates: each candidate
;in a row, a chart of each one's mean a step with each race a dot as it
;lands, and one of each one's gain at each measure, lib/motion, eased; the
;best network so far, nn-view; and the pace of it.
(defq *app_root* (path-to-file))
(import "lib/consts/numbers.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/task/watch.inc")
(import "./race.inc")
(import "./config.inc")

(enums +event +event_user
	(enum next start stop car))

(enums +select 0
	(enum main tip timer watch))

(defq
	;a frame each twentieth of a second, the runs looked for every three
	;seconds; the races landed drawn every quarter second, their pace over
	;the last five; the most cars of a race, the most candidates shown
	+frame_rate 50000 +look_rate 3000000 +flush_rate 250000 +pace_span 5000000
	+cars_most 12 +rows 12 +event_row (+ +event_car 16)
	;the most runs listed, each a button, (runs-show)
	+runs_most 16 +event_run (+ +event_row 16)
	;the training table's rows, each a button, pressed its driver's network
	;shown, (net-show)
	+event_cand (+ +event_run 16)
	;the runs this app starts, each its name and the task that is it
	+startable ''(("Drive drivers" "apps/demos/drive/train_task.lisp"))
	;the least sizes of the pictures
	+map_w 480 +map_h 480 +traces_w 450 +traces_h 180 +chart_w 560 +mean_h 250 +gain_h 170 +net_w 320 +net_h 250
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
	+columns ''(("id" 30) ("layers" 62) ("act" 50) ("sigma" 56) ("rate" 56) ("steps" 52)
		("mean" 62) ("low" 62) ("high" 62) ("gain" 62) ("state" 86))
	+tower ''(("P" 26) ("" 18) ("Driver" 74) ("Lap" 40) ("Gap" 70) ("Last" 76) ("Best" 76) ("km/h" 44) ("Hits" 36))
	+result_heads ''("P" "" "Driver" "" "Time" "" "Best" "" "Hits")
	*running* :t select :nil runs (list) watching :nil watch_mbox :nil
	;how many car buttons and tower rows are shown, (cars-shown), and run
	;buttons, (runs-show)
	cars_n -1 rows_n -1 runs_n -1
	;a run joined, its first word not heard yet, the last's pictures shown
	switching :nil show_race :nil show_t 0 +show_wait 1500000
	*rows* (list) *tower* (list) *tower_heads* :nil *car_buttons* (list) *run_buttons* (list) last_t 0 look_t 0
	;the pictures, by name: (backdrop canvas width height front), a front
	;one clear, over another; those made new not yet shown, each (backdrop
	;old new width height front); when the window's size last changed,
	;whether the pictures are to be made again, after how long held, and
	;a time past any easing
	*panes* (Fmap 7) panes_old (list) layout_t 0 layout_due :nil +layout_hold 120000 +ease_done 30.0
	;the training: its candidates by id, each (hp description means last
	;gain state colour from learnt), means ((step mean) ...), from the one it
	;was copied from if any, learnt its steps before the run was started; their ids in the order they came, those dropped
	;the last first; the measures, each (step ((id gain) ...)); the
	;first and last steps; the best, its model, params and view, what its
	;numbers are, the pace and whether it is done; the most of those
	;dropped that are drawn
	cands (Fmap 11) order (list) dropped (list) measures (list) base_step :nil top_step 0 +dropped_drawn 8
	best_id :nil best_model :nil best_params :nil view :nil
	;every driver's network the run last said, by id, (model params); the
	;one shown, pressed, :nil the best's; the ids of the table's rows
	nets (Fmap 11) net_id :nil row_ids (list)
	units :nil step_ms 0 trained_ms 0 last_step -1 step_races 0 done :nil
	;the step being raced, its races and how many have landed, and each
	;candidate's scores of it, (olds news pending): drawn, coming in, not
	;yet drawn; when each landed, and whether any is not yet drawn
	trial_step -1 trial_races 0 trial_done 0 dots (Fmap 11) trial_times (list) trial_new :nil flush_t 0
	mean_chart :nil gain_chart :nil
	;the race: its start, (name laps length w h road cars), its last frame,
	;(t cars), its result, the car looked at, the rows' cars, each car's
	;samples and laps, the map and the traces, and whether a race has been
	;seen since the run was joined
	race_info :nil race_frame :nil race_result :nil focus 0 row_cars (list) button_cars (list)
	car_samples (list) car_laps (list) race_map :nil race_traces :nil race_seen :nil)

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
			(ui-buttons (+sym_play +sym_media_record +sym_media_stop) +event_next))
		;the step's progress, the rest of the row
		(ui-progress *progress* (:value 0 :maximum 1 :min_width 140 :min_height 10)))
	;the tabs, the rest of the window, over the status bar at its foot: the
	;run watched, the runs there are on the runs tab, and how it goes
	(ui-flow _ (:flow_flags +flow_up_fill)
	(ui-flow _ (:flow_flags +flow_right_fill :paper :paper_toolbar)
		(ui-label *run* (:text " no run to watch" :font :font_body :min_width 260
			:flow_flags +flow_flag_align_vcenter))
		(ui-label *pace* (:text "" :font :font_body
			:flow_flags +flow_flag_align_vcenter)))
	(ui-stack *stack* '("race" "training" "runs") ()
		;the race: the cars' buttons, then on the left the tower, the car
		;looked at and its traces, on the right the map
		;each page all the stack's room, its content in front of a dark back
		;as big: the stack keeps each page and puts the one shown in front,
		;so where a page drew nothing the one behind would be seen
		(ui-flow _ (:flow_flags +flow_stack_fill)
		(ui-flow *race_tab* (:flow_flags +flow_down_fill :paper +row_paper)
			(ui-label *race_head* (:text " no race yet" :font +head_font :ink +chart_text :paper +row_paper))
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
										(if (and (= (!) 1) (not heads))
											(ui-element _ (.-> (Canvas +chip_w +chip_h) (:fill +row_paper) (:swap +swap_write)))
											(ui-label _ (:text (if heads head "") :font +table_font :min_width width
												:paper +row_paper :border 0
												:flow_flags (logior +flow_flag_align_hright +flow_flag_align_vcenter)))))
									+tower))
							(cond
								(heads (setq *tower_heads* tower_row))
								(:t (. tower_row :connect (+ +event_row (dec (!)))) (push *tower* tower_row)))))
					;the car looked at, its readouts two to a row, its laps
					(ui-label *focus_name* (:text "" :font +big_font :ink +row_in :paper +row_paper))
					(ui-grid *readouts* (:grid_width 2 :grid_height 4 :paper +row_paper)
						(times 8 (ui-label _ (:text "" :font +read_font :ink +row_in :paper +row_paper :border 0))))
					(ui-label *laps* (:text "" :font +table_font :ink +row_in :paper +row_paper))
					;its traces, the rest of the column
					(ui-backdrop *traces_back* (:style :plain :paper +chart_back :min_width +traces_w :min_height +traces_h)
						(ui-element *traces_canvas* (Canvas +traces_w +traces_h))))
				;the map, Drive's, the rest of the tab: the plan, and in front of
				;it the cars, a view added first is in front
				(ui-backdrop *map_back* (:style :grid :spacing 32 :ink 0xff3a4454 :paper +chart_back :min_width +map_w :min_height +map_h)
					(ui-element *dots_canvas* (Canvas +map_w +map_h))
					(ui-element *map_canvas* (Canvas +map_w +map_h)))))
			(ui-backdrop _ (:paper +row_paper)))
		;the training
		(ui-flow _ (:flow_flags +flow_stack_fill)
		(ui-flow _ (:flow_flags +flow_left_fill)
			(ui-flow _ (:flow_flags +flow_down_fill)
				;the driver whose network it is, its id and shape, in its colour
				(ui-label *net_name* (:text "" :font +head_font :ink +row_in :paper +chart_back))
				(ui-backdrop *net_back* (:style :plain :paper +chart_back :min_width +net_w :min_height +net_h)
					(ui-element *net_canvas* (Canvas +net_w +net_h)))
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
									(ui-label _ (:text (if heads head "") :font +table_font :min_width width
										:paper +chart_back :border 0
										:flow_flags (logior +flow_flag_align_hright +flow_flag_align_vcenter))))
								+columns))
						(unless heads
							(. cand_row :connect (+ +event_cand (dec (!))))
							(push *rows* cand_row))))
				(ui-backdrop *gain_back* (:style :plain :paper +chart_back :min_width +chart_w :min_height +gain_h)
					(ui-element *gain_canvas* (Canvas +chart_w +gain_h)))
				(ui-backdrop *mean_back* (:style :plain :paper +chart_back :min_width +chart_w :min_height +mean_h)
					(ui-element *mean_canvas* (Canvas +chart_w +mean_h)))))
			(ui-backdrop _ (:paper +chart_back)))
		;the runs there are, a button each, pressed watched
		(ui-flow _ (:flow_flags +flow_stack_fill)
		(ui-flow *runs_box* (:flow_flags +flow_down :paper +row_paper)
			(times +runs_most
				(. (ui-button run_button (:text "" :font :font_body :paper +row_paper :ink +row_in :min_width 400
						:flow_flags +flow_flag_align_vcenter))
					:connect (+ +event_run (!)))
				(push *run_buttons* run_button)))
			(ui-backdrop _ (:paper +row_paper))))))

(each (lambda ((key &rest pane)) (. *panes* :insert key pane))
	(list (list :map *map_back* *map_canvas* +map_w +map_h :nil) (list :dots *map_back* *dots_canvas* +map_w +map_h :t)
		(list :traces *traces_back* *traces_canvas* +traces_w +traces_h :nil)
		(list :mean *mean_back* *mean_canvas* +chart_w +mean_h :nil) (list :gain *gain_back* *gain_canvas* +chart_w +gain_h :nil)
		(list :net *net_back* *net_canvas* +net_w +net_h :nil)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *main_toolbar* '("next run" "start training" "stop the run")))

;;;;;;;;;;;;
; the pictures
;;;;;;;;;;;;

(defun pane (key)
	; (pane key) -> (canvas width height)
	(slice (. *panes* :find key) 1 4))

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

(defun panes-fit ()
	;each picture fitted to its place, once the window has held its size
	;a moment, what is on it made again and drawn whole, all its easing
	;done, before it is shown
	(setq layout_due :nil)
	(defq map_new (pane-new :map) dots_new (pane-new :dots) traces_new (pane-new :traces)
		mean_new (pane-new :mean) gain_new (pane-new :gain) net_new (pane-new :net))
	(if (or map_new dots_new) (map-build))
	(if traces_new (traces-build))
	(if (or mean_new gain_new) (charts-build))
	(if net_new (net-build))
	(pictures-whole)
	(panes-show))

(defun pictures-whole ()
	;every picture drawn whole, its easing done, the map's plan again, and
	;only then all shown together: the one way pictures made again are
	;shown, after a resize, a min, a run joined, none seen bare or half made
	(each (# (if %0 (. (first %0) :tick +ease_done))) (list mean_chart gain_chart))
	(if view (nn-view-draw view (first (pane :net)) +ease_done :nil))
	(if race_map (map-plan-draw race_map (first (pane :map))))
	(pictures-draw 0.0)
	(each (# (. (first (pane %0)) :swap +swap_write)) '(:dots :traces :mean :gain :net)))

;;;;;;;;;;;;
; numbers
;;;;;;;;;;;;

(defun unit-get (key)
	; (unit-get key) -> val | :nil
	;of what the run's numbers are, (:units "s" :scale 1000 ...)
	(and units (defq i (find key units)) (elem-get units (inc i))))

(defun num-words (v)
	; (num-words v) -> str
	;a number of the run's, in its units
	(defq scale (ifn (unit-get :scale) 1))
	(if (= scale 1) (str v)
		(cat (if (< v 0) "-" "") (str (/ (abs v) scale)) "." (digits (% (abs v) scale) (dec (length (str scale)))))))

(defun axis-words (v)
	; (axis-words v) -> str
	(cat (num-words v) " " (ifn (unit-get :units) "")))

(defun thousandths (v)
	; (thousandths v) -> str
	;a number of any kind to three places
	(defq m (n2i (+ 0.0005 (* (n2q v) 1000.0))))
	(cat (str (/ m 1000)) "." (digits (% m 1000) 3)))

(defun tenths (n)
	; (tenths n) -> str
	;tenths as a number to one place
	(cat (str (/ n 10)) "." (str (% n 10))))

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
	(filter (# (not (eql (elem-get (. cands :find %0) 5) :dropped))) order))

(defun shown-ids ()
	; (shown-ids) -> (id ...)
	;those shown: every one not dropped, then the last dropped
	(cat (live-ids) (slice dropped 0 (min (length dropped) +dropped_drawn))))

(defun cand-add (id hp description from colour learnt)
	;a candidate, of its car's colour, the run's, or if it says none one
	;of a run's that says none, and the steps it had learnt before
	(. cands :insert id (list hp description (list) :nil :nil :in (ifn colour (chart-colour id)) from (ifn learnt 0)))
	(push order id))

(defun table-ids ()
	; (table-ids) -> (id ...)
	;the rows' candidates: the best, then the rest by their last gain, the
	;higher first, then those with none yet, then the dropped
	(defq live (live-ids) best (filter (# (eql (elem-get (. cands :find %0) 5) :best)) live)
		gained (filter (# (and (not (find %0 best)) (elem-get (. cands :find %0) 4))) live)
		none (filter (# (and (not (find %0 best)) (not (elem-get (. cands :find %0) 4)))) live))
	(cat best (sort gained (lambda (a b) (if (> (elem-get (. cands :find a) 4) (elem-get (. cands :find b) 4)) -1 1)))
		none (slice dropped 0 (min (length dropped) +dropped_drawn))))

(defun net-shown-id ()
	; (net-shown-id) -> id | :nil
	;the driver whose network is shown: the one pressed, else the best
	(ifn net_id best_id))

(defun rows-show ()
	;each candidate's row, best first, the dropped dim and the best bright,
	;its id in the colour of its lines, the one whose network is shown lit
	(setq row_ids (table-ids))
	(defq ids row_ids looked (net-shown-id))
	(each (lambda (row)
			(defq id (if (< (!) (length ids)) (elem-get ids (!))))
			(cond
				(id (bind '(hp & means last gain state colour from learnt) (. cands :find id))
					(bind '(depth width act sigma rate &ignore) hp)
					(bind '(mean low high) (ifn last '(:nil :nil :nil)))
					(def row :ink (case state (:dropped +row_dropped) (:best +row_best) (:t +row_in)))
					(row-paper row (if (eql id looked) +focus_paper +chart_back))
					(def (first (row-cells row)) :ink (if (eql state :dropped) (colour-faded colour) (colour-line colour)))
					(. row :dirty_all)
					(row-set row (list id (cat (str depth) "x" (str width)) (rest (str act))
						(thousandths sigma) (thousandths rate) (+ learnt (length means))
						(if mean (num-words mean) "") (if low (num-words low) "") (if high (num-words high) "")
						(if gain (num-words gain) "")
						(case state (:dropped "dropped") (:best "best") (:t (if from (if (< from 0) "new" (cat "from #" (str from))) "in"))))))
				((row-paper row +chart_back) (row-set row (map (const (lambda (&ignore) "")) +columns)))))
		*rows*))

(defun step-seen (step)
	;a step said, the first and last kept
	(setq base_step (if base_step (min base_step step) step) top_step (max top_step step)))

(defun charts-build ()
	;the charts made anew, the size of their places, by what the run's
	;numbers are: the step's the lower the better upside down
	(bind '(& mw mh) (pane :mean))
	(bind '(& gw gh) (pane :gain))
	(defq u (unit-get :units) low (eql (unit-get :step) :low))
	(setq mean_chart (chart-make mw mh (cat "mean of a step's races" (if u (cat ", " u) "")
			(if low ", the lower the better, at the top" "")) low (const axis-words))
		gain_chart (chart-make gw gh (cat "gain on the rule a measure" (if u (cat ", " u) ""))
			:nil (const axis-words)))
	(charts-show))

(defun charts-show ()
	;each candidate's line of its mean a step, and of its gain a measure,
	;by the step, from the first said
	(defq base (ifn base_step 0) xs (max 2 (inc (- top_step base))) ids (shown-ids))
	(chart-set mean_chart (map (lambda (id)
			(bind '(& & means & & state colour &ignore) (. cands :find id))
			(list id colour (map (lambda ((step v)) (list (- step base) v)) means) (eql state :dropped)
				(if (defq d (. dots :find id)) (list (- trial_step base) (first d) (second d))
					(list (- (max trial_step base) base) (list) (list)))))
		ids) xs base "step")
	(chart-set gain_chart (map (lambda (id)
			(bind '(& & & & & state colour &ignore) (. cands :find id))
			(list id colour
				(reduce (lambda (out (step gains))
						(if (defq g (some (lambda ((i g)) (if (= i id) g)) gains)) (push out (list (- step base) g)) out))
					measures (list))
				(eql state :dropped) :nil))
		ids) xs base "step"))

(defun net-build ()
	;the network shown drawn the size of its place: the pressed driver's,
	;the best's if it has none known yet, or if none is pressed; named by
	;its driver, its id and shape, in its colour
	(bind '(canvas w h) (pane :net))
	(. canvas :fill +chart_back)
	(defq id (net-shown-id) known (if id (. nets :find id)) model best_model params best_params)
	(cond
		(known (bind '(model params) known))
		((setq id best_id)))
	(cond
		(model
			(setq view (nn-view model w h))
			(nn-view-weights view (nn-net model params))
			(when (defq c (. cands :find id))
				;its links in its colour, each as bright as it was
				(defq colour (colour-line (elem-get c 6)) rgb (logand colour 0xffffff))
				(each (lambda (fig) (def fig :fig_stroke (logior (logand (get :fig_stroke fig) 0xff000000) rgb)))
					(elem-get view 4))
				(bind '(depth width act &ignore) (first c))
				(def *net_name* :ink colour)
				(. *net_name* :set_text (cat " #" (str id) "  " (str depth) "x" (str width) " " (rest (str act))))))
		(:t (setq view :nil)
			(. *net_name* :set_text "")))
	(. *net_name* :dirty_all))

(defun net-show (row)
	;the network of a row's driver shown, and its row lit
	(when (< row (length row_ids))
		(setq net_id (elem-get row_ids row))
		(net-build)
		(rows-show)))

(defun pace-show ()
	;the step being raced and how far it is, the races a second, as they
	;land if they are said, else by the steps' times
	(cond
		((empty? order) (. *pace* :set_text ""))
		(:t (defq now (pii-time))
			(setq trial_times (filter (# (< (- now %0) +pace_span)) trial_times))
			(defq rate (cond
				((nempty? trial_times) (/ (* (length trial_times) 10000000) +pace_span))
				((> step_ms 0) (/ (* step_races 10000) step_ms))
				(0)))
			(def (. *progress* :dirty) :maximum (max 1 trial_races) :value (min trial_done trial_races))
			(. *pace* :set_text (cat "  "
				(if (>= trial_step 0) (cat "step " (str trial_step) ": " (str trial_done) " of " (str trial_races) " races, ") "")
				(if (> rate 0) (cat (tenths rate) " races a second, ") "")
				(if (> step_ms 0) (cat (tenths (/ step_ms 100)) " s a step, ") "")
				(str (/ trained_ms 60000)) " min training" (if done ", done" ""))))))

(defun trials-show ()
	;the races landed since last drawn: those coming in now in, those
	;landed since coming in
	(setq trial_new :nil flush_t (pii-time))
	(. dots :each (lambda (id d)
		(bind '(olds news pending) d)
		(. dots :insert id (list (cat olds news) pending (list)))))
	(charts-show)
	(pace-show))

(defun train-reset ()
	;a training begun, or a run joined: all of the last let go of
	(setq cands (Fmap 11) order (list) dropped (list) measures (list) base_step :nil top_step 0
		best_id :nil best_model :nil best_params :nil view :nil nets (Fmap 11) net_id :nil row_ids (list)
		units :nil step_ms 0 trained_ms 0 last_step -1 step_races 0 done :nil
		trial_step -1 trial_races 0 trial_done 0 dots (Fmap 11) trial_times (list) trial_new :nil)
	(charts-build)
	(net-build)
	(rows-show)
	(pace-show))

(defun train-heard (thing)
	;a thing of the training said, shown as it comes
	(case (first thing)
		(:start
			(bind '(& & tried &ignore) thing)
			(train-reset)
			(setq units (if (> (length thing) 3) (elem-get thing 3)))
			;each (hp description [colour learnt id]): a run resumed has its
			;candidates' own ids, those its :step and :trial say; one that
			;says none, their places
			(each (lambda (tried_one)
					(cand-add (if (> (length tried_one) 4) (elem-get tried_one 4) (!)) (first tried_one) (second tried_one) :nil
						(if (> (length tried_one) 2) (third tried_one))
						(if (> (length tried_one) 3) (elem-get tried_one 3))))
				tried)
			(charts-build))
		(:join
			;(:join id hp description from [colour])
			(bind '(& id hp description from &ignore) thing)
			(cand-add id hp description from (if (> (length thing) 5) (elem-get thing 5)) :nil))
		(:step_start
			(bind '(& step races &ignore) thing)
			(step-seen step)
			(setq trial_step step trial_races races trial_done 0 dots (Fmap 11)))
		;how many of a step's races are answered, as the run counts them: a
		;step joined part way has its count at once
		(:progress
			(bind '(& step done_n races &ignore) thing)
			(when (>= step trial_step)
				(if (> step trial_step) (setq dots (Fmap 11)))
				(setq trial_step step trial_races races trial_done (max trial_done done_n) trial_new :t)))
		(:step
			(bind '(& id step mean low high ms &ignore) thing)
			(step-seen step)
			(when (defq c (. cands :find id))
				(push (third c) (list step mean))
				(elem-set c 3 (list mean low high))
				;a step's time once, its races each candidate's
				(unless (= step last_step)
					(setq last_step step step_ms ms trained_ms (+ trained_ms ms) step_races 0))
				(setq step_races (+ step_races (* 2 (elem-get (first c) 5))))))
		(:measure
			(bind '(& step gains &ignore) thing)
			(step-seen step)
			(push measures (list step gains))
			(each (lambda ((id gain)) (if (defq c (. cands :find id)) (elem-set c 4 gain))) gains))
		(:drop
			(when (and (defq c (. cands :find (second thing))) (not (eql (elem-get c 5) :dropped)))
				(elem-set c 5 :dropped)
				(setq dropped (cat (list (second thing)) dropped))))
		(:best
			(bind '(& id description params &ignore) thing)
			(and best_id (defq c (. cands :find best_id)) (eql (elem-get c 5) :best) (elem-set c 5 :in))
			(setq best_id id best_model (nn-model description) best_params params)
			(if (defq c (. cands :find id)) (elem-set c 5 :best))
			(net-build))
		(:nets
			;every driver's network, by id; the one shown drawn again
			(each (lambda ((id description kind params))
					(. nets :insert id (list (nn-model description kind) params)))
				(second thing))
			(net-build))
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
	(. (first (pane :dots)) :fill 0)
	(cond
		(race_info
			(setq race_map (map-make (elem-get race_info 3) w h))
			(map-plan-draw race_map canvas)
			(if race_frame (map-cars race_map (second race_frame))))
		(:t (setq race_map :nil)
			(each (# (. (first (pane %0)) :swap +swap_write)) '(:map :dots)))))

(defun race-colours ()
	; (race-colours) -> (argb ...)
	;the race's cars' colours
	(map (const second) (elem-get race_info 4)))

(defun traces-build ()
	;the traces made anew the size of their place
	(bind '(& w h) (pane :traces))
	(setq race_traces (traces-make w h))
	(traces-show))

(defun traces-show ()
	;the traces of the car looked at
	(traces-set race_traces (if (< focus (length car_samples)) (elem-get car_samples focus) (list))))

(defun head-show ()
	;the circuit, its laps, the clock and the leader's lap
	(cond
		(race_info
			(bind '(name laps len &ignore) race_info)
			(. *race_head* :set_text (cat " " name "   " (str (/ len 1000)) "." (digits (/ (% len 1000) 10) 2) " km   "
				(if (> laps 0) (cat (str laps) " laps   ") "")
				(cond
					(race_result "finished")
					(race_frame (bind '(t cars) race_frame)
						(defq lead (some (# (if (= (first %0) 1) %0)) cars))
						(cat (clock-words t) "   lap " (lap-of (if lead (second lead) 1) laps)))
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
	(defq canvas (second (row-cells row)))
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
	(defq n (if race_info (length (elem-get race_info 4)) 0)
		rows (inc (max n (if race_result (length race_result) 0))))
	(unless (and (= n cars_n) (= rows rows_n))
		(setq cars_n n rows_n rows)
		(views-shown *car_bar* *car_buttons* n *car_bar_end*)
		(views-shown *tower_box* (cat (list *tower_heads*) *tower*) rows)
		;the tab measured and laid out again, and all of it drawn
		(.-> *race_tab* (:constrain :t) :dirty_all)))

(defun buttons-show ()
	;a button each car filled with its colour, its name black or white to
	;be read on it, the leader's first, as the tower has them; the one
	;looked at marked either side of its name
	(defq cars (if race_info (elem-get race_info 4) (list))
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

(defun tower-show ()
	;each car by its place, or the result if the race is done
	(defq cars (if race_info (elem-get race_info 4) (list)) frame_cars (if race_frame (second race_frame) (list)))
	(setq row_cars (list))
	(cond
		(race_result
			(row-set *tower_heads* +result_heads)
			(each (lambda (row)
					(cond
						((< (!) (length race_result))
							(bind '(place name time best touches &ignore) (elem-get race_result (!)))
							(defq i (some (lambda ((n &ignore)) (if (eql n name) (!))) cars))
							(push row_cars i)
							(def row :ink +row_in)
							(row-paper row (if (and i (= i focus)) +focus_paper +row_paper))
							(chip-set row (if i (second (elem-get cars i))))
							(row-set row (list place "" name "" (if (> time 0) (lap-words time) "DNF") "" (lap-words best) "" touches)))
						((push row_cars :nil)
							(row-paper row +row_paper)
							(chip-set row :nil)
							(row-set row (map (const (lambda (&ignore) " ")) +tower))))
					(. row :dirty_all))
				*tower*))
		(:t (row-set *tower_heads* (map (const first) +tower))
			(defq fastest (reduce (lambda (f c) (if (and (> (elem-get c 9) 0) (or (= f 0) (< (elem-get c 9) f))) (elem-get c 9) f))
				frame_cars 0))
			(each (lambda (row)
					(defq place_of (inc (!)) i (some (lambda (c) (if (= (first c) place_of) (!))) frame_cars))
					(push row_cars i)
					(cond
						(i (bind '(place lap & & & & kmh gap last best touches &ignore) (elem-get frame_cars i))
							(bind '(name colour &ignore) (elem-get cars i))
							(def row :ink +row_in)
							(row-paper row (if (= i focus) +focus_paper +row_paper))
							(chip-set row colour)
							(def (elem-get (row-cells row) 6) :ink (if (and (> best 0) (= best fastest)) +row_fastest +row_in))
							(row-set row (list place "" name lap (gap-words place gap) (lap-words last) (lap-words best) kmh touches)))
						((row-paper row +row_paper)
							(chip-set row :nil)
							(row-set row (map (const (lambda (&ignore) " ")) +tower))))
					(. row :dirty_all))
				*tower*))))

(defun focus-show ()
	;the readouts of the car looked at, and its laps
	(defq cars (if race_info (elem-get race_info 4) (list)))
	(cond
		((and race_frame (< focus (length cars)) (< focus (length (second race_frame))))
			(bind '(name colour &ignore) (elem-get cars focus))
			(bind '(place lap & & & & kmh gap last best touches & & & & gone &ignore) (elem-get (second race_frame) focus))
			(def *focus_name* :ink (readable colour))
			(. *focus_name* :set_text (cat " " name))
			(each (lambda (cell word) (. cell :set_text (cat " " word)))
				(. *readouts* :children)
				(list (cat "P" (str place)) (cat "lap " (lap-of lap (second race_info))) (cat (str kmh) " km/h")
					(gap-words place gap) (cat "last " (if (> last 0) (lap-words last) "-"))
					(cat "best " (if (> best 0) (lap-words best) "-")) (cat (str (/ gone 1000)) "." (str (/ (% gone 1000) 100)) " km")
					(cat (str touches) " hits")))
			(. *laps* :set_text (cat " laps  " (join (map (const lap-words) (elem-get car_laps focus)) "   "))))
		(:t (. *focus_name* :set_text "")
			(each (# (. %0 :set_text "")) (. *readouts* :children))
			(. *laps* :set_text "")))
	(. *focus_name* :dirty_all))

(defun race-show ()
	;all of the race shown
	(head-show)
	(tower-show)
	(buttons-show)
	(focus-show)
	(traces-show))

(defun race-reset ()
	;a run joined: no race
	(setq race_info :nil race_frame :nil race_result :nil race_map :nil race_seen :nil
		car_samples (list) car_laps (list) row_cars (list) button_cars (list))
	;the buttons and rows left in, emptied, (race-show): rebuilt only if the
	;next race has another number of cars, so a run joined lays out nothing
	(map-build)
	(traces-build)
	(race-show))

(defun race-heard (thing)
	;a thing of a race said
	(case (first thing)
		;no race for now, and why
		(:idle
			(race-reset)
			(. *race_head* :set_text (cat " " (second thing)))
			(. *race_head* :dirty_all))
		(:race_start
			;a car named for a candidate, "#id", in that one's colour
			(setq race_info (rest thing))
			(elem-set race_info 4 (map (lambda ((name colour))
					(list name (if (and (starts-with "#" name) (defq c (. cands :find (str-as-num (rest name)))))
						(elem-get c 6) colour)))
				(elem-get race_info 4)))
			(setq race_frame :nil race_result :nil
				car_samples (map (lambda (&ignore) (list)) (elem-get race_info 4))
				car_laps (map (lambda (&ignore) (list)) (elem-get race_info 4)))
			;the car the race says to look at first, as a run is joined, the
			;player's of a game; after, the one chosen
			(unless race_seen (setq focus (if (> (length thing) 6) (elem-get thing 6) 0)))
			(if (>= focus (length car_samples)) (setq focus 0))
			(cars-shown)
			(setq race_seen :t)
			(map-build)
			(race-show))
		(:race
			(when race_info
				(setq race_frame (rest thing))
				(bind '(t cars) race_frame)
				;each car's sample, the last minute of them, and its laps
				(each (lambda (car samples laps)
						(bind '(& & & & & & kmh & last_ms & & across lane pace braking &ignore) car)
						(push samples (list t kmh lane pace across braking))
						(if (> (length samples) +trace_keep) (elem-set car_samples (!) (setq samples (slice samples 1 -1))))
						(and (> last_ms 0) (or (empty? laps) (/= (last laps) last_ms)) (push laps last_ms)))
					cars car_samples car_laps)
				(if race_map (map-cars race_map cars))
				(race-show)))
		(:race_end
			(setq race_result (second thing))
			(cars-shown)
			(race-show))))

(defun focus-on (i)
	;a car looked at
	(when (and race_info (< -1 i (length (elem-get race_info 4))))
		(setq focus i)
		(if race_map (elem-set race_map 4 :t))
		(race-show)
		(rows-show)))

;;;;;;;;;;;;
; runs
;;;;;;;;;;;;

(defun heard (thing)
	;a thing the run said; a race landed is only kept, drawn with the
	;others landed a few times a second, (trials-show)
	(case (first thing)
		(:trial
			(bind '(& id step & score &ignore) thing)
			(when (= step trial_step)
				(unless (defq d (. dots :find id)) (. dots :insert id (setq d (list (list) (list) (list)))))
				(push (third d) score)
				(push trial_times (pii-time))
				(setq trial_done (inc trial_done) trial_new :t)))
		(:t (if (find (first thing) '(:race_start :race :race_end :idle)) (race-heard thing) (train-heard thing)))))

(defun unwatch ()
	;the run watched told to say no more
	(if watching (watch-leave (second watching) watch_mbox)))

(defun watch (run)
	;a run watched: a mailbox of its own, so nothing of the last is heard,
	;the last told to say no more
	(bind '(name mbox) run)
	(unwatch)
	(setq watching run watch_mbox (mail-mbox) switching :t)
	(elem-set select +select_watch watch_mbox)
	(. *run* :set_text (cat " " name))
	(watch-join mbox watch_mbox))

(defun switched (msg)
	; (switched msg)
	;what a run said heard. The first of a run joined: the last's let go of,
	;and all the new has said so far heard, then every picture made whole
	;and shown at once, (pictures-whole): the old shown till then
	(cond
		(switching
			(setq switching :nil)
			(train-reset)
			(race-reset)
			(heard (watch-heard msg))
			(while (mail-poll (list watch_mbox))
				(heard (watch-heard (mail-read watch_mbox))))
			(pictures-whole))
		((heard (watch-heard msg))))
	;a run picked: its race tab shown once its race has come, start and a
	;frame, from the race's own voice, drawn whole behind, never built in
	;sight; or a while on, a run with no race
	(when (and show_race (or (and race_info race_frame) (> (- (pii-time) show_t) +show_wait)))
		(setq show_race :nil)
		(pictures-whole)
		(. *stack* :show_tab 0)))

(defun look ()
	;the runs there are, the first watched if none is, or if the one
	;watched has gone and another is there; one gone and none there shown
	;as it was
	(setq runs (watch-runs) look_t (pii-time))
	(defq there (and watching (find (first watching) (map (const first) runs)))
		kept (some (lambda (run) (if (eql (first run) (. *config* :find :run)) run)) runs))
	(cond
		((and (not there) (nempty? runs)) (watch (ifn kept (first runs))))
		((and watching (not there))
			(. *run* :set_text (cat " " (first watching) ", gone"))))
	(runs-show))

(defun runs-show ()
	;a button each run there is, the one watched marked, as many as there
	;are, laid out again
	(unless (= (length runs) runs_n)
		(setq runs_n (length runs))
		(views-shown *runs_box* *run_buttons* runs_n)
		(.-> *runs_box* (:layout) :dirty_all))
	(each (lambda (button)
			(cond
				((< (!) (length runs))
					(defq name (first (elem-get runs (!))))
					(. button :set_text (if (and watching (eql name (first watching))) (cat " > " name " <") (cat " " name))))
				((. button :set_text "")))
			(. button :dirty_all))
		*run_buttons*))

(defun next-run ()
	;the run after the one watched, if there is another; the one watched
	;never let go of for itself
	(setq runs (watch-runs))
	(defq at (some (lambda ((n &ignore)) (and watching (eql n (first watching)) (!))) runs))
	(cond
		((not at) (if (nempty? runs) (watch (first runs))))
		((> (length runs) 1) (watch (elem-get runs (% (inc at) (length runs)))))))

(defun frame ()
	;all the time since the last eased by, each picture drawn if it
	;changed; the pictures made again if the window has held a new size
	(defq now (pii-time) dt (/ (n2q (- now last_t)) 1000000.0))
	(setq last_t now)
	(and trial_new (> (- now flush_t) +flush_rate) (trials-show))
	(and layout_due (> (- now layout_t) +layout_hold) (panes-fit))
	(pictures-draw dt)
	(if (> (- now look_t) +look_rate) (look)))

(defun pictures-draw (dt)
	;each picture gone on by dt and drawn if it changed
	(each (lambda ((key draw thing))
			(when thing
				(defq canvas (first (pane key)))
				(and (draw thing canvas dt) (. canvas :swap +swap_write))))
		(list (list :mean (const chart-draw) mean_chart) (list :gain (const chart-draw) gain_chart)
			(list :traces (const traces-draw) race_traces)))
	(when race_map
		(defq canvas (first (pane :dots)))
		(and (map-dots-draw race_map canvas (race-colours) focus) (. canvas :swap +swap_write)))
	(when view
		(defq canvas (first (pane :net)))
		(and (nn-view-draw view canvas dt :nil) (. canvas :swap +swap_write))))

(defun main ()
	(setq select (task-mboxes +select_size))
	;a mailbox of no run yet
	(elem-set select +select_watch (mail-mbox))
	(tooltips)
	(each (# (. %0 :set_canvas_flags +canvas_flag_antialias)) (list *map_canvas* *dots_canvas* *traces_canvas* *mean_canvas* *gain_canvas* *net_canvas*))
	(train-reset)
	(race-reset)
	;as it was last closed: its tab, and the run it watched, watched again
	;if it is there, (look). The tab is the user's: never changed but by
	;them
	(config-load)
	(. *stack* :show_tab (ifn (. *config* :find :tab) 0))
	(. *window* :connect +event_layout)
	(. *window* :open)
	;the pictures fitted to the window as it first is laid out, as after a
	;drag of its size: its first layout is before it is heard
	(setq last_t (pii-time) layout_t last_t layout_due :t)
	(look)
	(mail-timeout (elem-get select +select_timer) +frame_rate 0)
	(while *running*
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((= idx +select_watch) (switched msg))
			((= idx +select_tip) (. *window* :tip msg))
			((= idx +select_timer)
				(mail-timeout (elem-get select +select_timer) +frame_rate 0)
				(frame))
			((= (defq id (getf msg +ev_msg_target_id)) +event_close)
				(setq *running* :nil))
			;the window at its least size, and the pictures made again of it,
			;as a drag of its size has them, a fit sends no layout of its own
			((= id +event_min) (. *window* :fit) (setq layout_t (pii-time) layout_due :t))
			((= id +event_next) (next-run))
			;a run picked from the runs tab watched
			((<= +event_run id (+ +event_run +runs_most -1))
				(when (< (- id +event_run) (length runs))
					;its race shown with its pictures, at once, (switched)
					(setq show_race :t show_t (pii-time))
					(watch (elem-get runs (- id +event_run)))))
			;the runs this app can start, Drive's drivers trained, one that is
			;not going started; the run watched asked to stop
			((= id +event_start) (each (lambda ((name task)) (watch-start task name)) +startable))
			((= id +event_stop) (if watching (watch-ask (second watching) '(:stop))))
			;a drag of the window's size, many of these, the pictures made
			;again once it holds
			((= id +event_layout) (setq layout_t (pii-time) layout_due :t))
			;a row of the training table pressed, its driver's network shown
			((<= +event_cand id (+ +event_cand +rows -1)) (net-show (- id +event_cand)))
			((<= +event_row id (+ +event_row +cars_most -1))
				(and (< (- id +event_row) (length row_cars)) (defq i (elem-get row_cars (- id +event_row))) (focus-on i)))
			;the car a button shows as it was pressed
			((<= +event_car id (+ +event_car +cars_most -1))
				(and (< (- id +event_car) (length button_cars)) (focus-on (elem-get button_cars (- id +event_car)))))
			((. *window* :event msg))))
	(config-save)
	(unwatch)
	(. *window* :close))
