(case :nil
	(0 (import "lib/debug/frames.inc")))

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/task/away.inc")
(import "lib/consts/colors.inc")

(enums +select 0
	(enum main tip worker))

;the buttons of the words looked up, the synonyms and the antonyms,
;the most there are of each
(defq +max_history_items 20 +max_syns 20 +max_ants 20)
(enums +event +event_size
	(enum lookup random)
	(erange hist +max_history_items) (erange syn +max_syns) (erange ant +max_ants))

(defq +color_accent 0xff4361ee *config* :nil +config_version 100
	+config_file (cat (get :home *env*) "lexicon.tre") *current_word* "lisp"
	*history* '("lisp" "computer" "algorithm") *current_phonetic* "" *current_defs* (list)
	*current_syns* (list) *current_ants* (list) *word_cache* (Fmap 63)
	*search_input* :nil *btn_lookup* :nil *btn_random* :nil
	*status_label* :nil *info_label* :nil *left_scroll* :nil
	*left_container* :nil *right_scroll* :nil *right_container* :nil)

(defq *random_words* '(
		"algorithm" "serendipity" "epiphany" "eloquent" "labyrinth"
		"luminous" "recursion" "paradigm" "solitude" "symphony"
		"nostalgia" "ethereal" "zenith" "catalyst" "heuristic"
		"velocity" "effervescent" "quixotic" "clandestine" "resilience"
		"cacophony" "sonorous" "pragmatic" "mellifluous" "halcyon"
		"surreptitious" "transcendent" "metamorphosis" "panacea" "ephemeral"
		"ubiquitous" "quintessential" "petrichor" "nefarious" "juxtaposition"
		"ineffable" "equilibrium" "idiosyncrasy" "conundrum" "anomaly"
		"audacious" "benevolent" "lucid" "vibrant" "nebula" "zenith"))

(defun config-default ()
	(scatter (Emap)
		:version +config_version :last_word "lisp"
		:history '("lisp" "computer" "algorithm")))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(setq *current_word* (. *config* :find :last_word)
		*history* (. *config* :find :history)))

(defun config-save ()
	(scatter *config* :last_word *current_word* :history *history*)
	(config-keep +config_file *config*))

(defun pos-label (tag)
	(case tag
		("n" "Noun")
		("v" "Verb")
		("adj" "Adjective")
		("adv" "Adverb")
		("u" "Interjection")
		(:t (to-upper (str tag)))))

(defun format-word-markdown (word phonetic defs syns ants)
	(defq lines (list (cat "# " (to-lower word)) ""))
	(and phonetic (nempty? (trim phonetic))
		(push lines (cat "*Pronunciation:* `/" (trim phonetic) "/`") ""))
	(push lines "---" "")
	(if (empty? defs)
		(push lines "*No definitions found for this word.*" "")
		(push lines "### Definitions" "")
		(defq count 1)
		(each (lambda ((pos_tag def_text))
				(push lines (cat (str count) ". **[" (pos-label pos_tag) "]** " def_text) "")
				(setq count (inc count)))
			defs))
	(when (nempty? syns) (push lines "---" "" "### Synonyms" "" (cat (join syns ", ") ".") ""))
	(when (nempty? ants) (push lines "---" "" "### Antonyms" "" (cat (join ants ", ") ".") ""))
	lines)

(defun render-detail-pane (word phonetic defs syns ants)
	(each (# (. %0 :sub)) (. *right_container* :children))
	(defq page_w (max 460 (- (first (. *right_scroll* :view_size)) 16))
		lines (format-word-markdown word phonetic defs syns ants))
	(def (defq md (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
	(. *right_container* :add_child md)
	(. md :populate_lines lines)
	(.-> *right_scroll* :layout :dirty_all))

(defun render-loading-pane (word)
	(each (# (. %0 :sub)) (. *right_container* :children))
	(defq lbl (Label))
	(def lbl :text (cat "Looking up " word "..."))
	(view-variant lbl :font :font_button)
	(view-variant lbl :ink :ink_hint)
	(. *right_container* :add_child lbl)
	(.-> *right_scroll* :layout :dirty_all))

(defun render-left-pane ()
	(each (# (. %0 :sub)) (. *left_container* :children))
	(def (defq hist_hdr (Title))
		:text "Recent Searches")
	(view-variant hist_hdr :paper :paper_title)
	(. *left_container* :add_child hist_hdr)
	(each (lambda (w)
			(defq idx (!) btn (Button)
				is_cur (eql (to-lower w) (to-lower *current_word*)))
			(def btn :text (cat " * " w) :border (if is_cur 1 0))
			(view-variant btn :font :font_button)
			(when is_cur (def btn :paper +color_accent :ink +argb_white))
			(. btn :connect (+ +event_hist idx))
			(. *left_container* :add_child btn))
		*history*)
	(when (nempty? *current_syns*)
		(def (defq syn_hdr (Title)) :text "Synonyms")
		(view-variant syn_hdr :paper :paper_title)
		(. *left_container* :add_child syn_hdr)
		(each! (lambda (s)
				(defq idx (!) btn (Button))
				(def btn :text (cat " ~ " s) :border 0 :ink (skin-mix 0xff2e7d32 (get :ink_page *env*) 0.4))
				(view-variant btn :font :font_button)
				(. btn :connect (+ +event_syn idx))
				(. *left_container* :add_child btn))
			(list *current_syns*) 0 (min (length *current_syns*) +max_syns)))
	(when (nempty? *current_ants*)
		(def (defq ant_hdr (Title)) :text "Antonyms")
		(view-variant ant_hdr :paper :paper_title)
		(. *left_container* :add_child ant_hdr)
		(each! (lambda (a)
				(defq idx (!) btn (Button))
				(def btn :text (cat " != " a) :border 0 :ink (skin-mix 0xffc0392b (get :ink_page *env*) 0.4))
				(view-variant btn :font :font_button)
				(. btn :connect (+ +event_ant idx))
				(. *left_container* :add_child btn))
			(list *current_ants*) 0 (min (length *current_ants*) +max_ants)))
	(.-> *left_scroll* :layout :dirty_all))

(defun trigger-fetch-word (word)
	(. *status_label* :set_text (cat "Looking up " word "..."))
	(task-away "apps/desktop/lexicon/fetch.inc" `(lexicon-lookup ,word) (elem-get select +select_worker)))

(defun select-word (word)
	(setq word (to-lower (trim word)))
	(when (nempty? word)
		(setq *current_word* word)
		(defq new_hist (list word))
		(each (lambda (w) (unless (eql (to-lower w) word) (push new_hist w))) *history*)
		(setq *history* (slice new_hist 0 (min (length new_hist) 15)))
		(config-save)
		(when *search_input*
			(. *search_input* :set_text word))
		(defq cached (. *word_cache* :find word))
		(if cached
			(progn
				(bind '(phonetic defs syns ants) cached)
				(setq *current_phonetic* phonetic *current_defs* defs
					*current_syns* syns *current_ants* ants)
				(. *status_label* :set_text "Cached")
				(. *info_label* :set_text (cat word " | " (str (length defs)) " defs, " (str (length syns)) " syns"))
				(render-left-pane)
				(render-detail-pane word phonetic defs syns ants))
			(setq *current_phonetic* "" *current_defs* (list)
				*current_syns* (list) *current_ants* (list))
			(render-left-pane)
			(render-loading-pane word)
			(trigger-fetch-word word))))

(defun pick-random-word ()
	(defq idx (random (length *random_words*))
		word (elem-get *random_words* idx))
	(select-word word))

(ui-window *window* ()
	(ui-title-bar _ "Lexicon - Dictionary & Thesaurus" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow header_bar (:flow_flags +flow_right_fill :border 1 :font :font_button)
		(ui-label _ (:text " LEX " :paper +color_accent :ink +argb_white :font :font_bold :border 1))
		(. (ui-textfield *search_input* (:paper +argb_white :clear_text *current_word* :hint_text "Search word..." :min_width 180))
			:connect +event_lookup)
		(. (ui-button *btn_lookup* (:text "Lookup" :paper +color_accent :ink +argb_white)) :connect +event_lookup)
		(. (ui-button *btn_random* (:text "Random")) :connect +event_random)
		(ui-label _ (:min_width 6 :border 0))
		(ui-label *status_label* (:text "Ready" :border 0 :ink :ink_hint)))
	(ui-flow _ (:flow_flags +flow_up_fill)
		(ui-flow status_bar (:flow_flags +flow_right_fill :border 1)
			(ui-label _ (:min_width 8 :border 0))
			(ui-label *info_label* (:text "Ready" :font :font_small :border 0 :min_width 280)))
		(ui-flow main_split (:flow_flags +flow_right_fill)
			(ui-scroll *left_scroll* +scroll_flag_vertical (:min_width 220 :min_height 460 :child_fill +scroll_flag_both)
				(ui-flow *left_container* (:flow_flags +flow_down :filled :paper_page :paper :paper_page :ink :ink_page)))
			(ui-scroll *right_scroll* +scroll_flag_vertical (:min_width 520 :min_height 460 :child_fill +scroll_flag_both)
				(ui-flow *right_container* (:flow_flags +flow_down :filled :paper_page :paper :paper_page :ink :ink_page))))))

(defun main ()
	(config-load)
	(defq select (task-mboxes +select_size) *running* :t)
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips header_bar '("" "" "lookup word" "random word" "" ""))
	(. *window* :open)
	(select-word *current_word*)
	(while *running*
		(defq *msg* (mail-read (elem-get select (defq idx (mail-select select)))))
		(case idx
			(+select_worker
				(if (defq res (away-value *msg*))
					(case (first res)
						(:lookup
							(bind '(& word phonetic defs syns ants) res)
							(. *word_cache* :insert word (list phonetic defs syns ants))
							(when (eql (to-lower word) (to-lower *current_word*))
								(setq *current_phonetic* phonetic
									*current_defs* defs
									*current_syns* syns
									*current_ants* ants)
								(. *status_label* :set_text "Ready")
								(. *info_label* :set_text (cat word " | " (str (length defs)) " defs, " (str (length syns)) " syns"))
								(render-left-pane)
								(render-detail-pane word phonetic defs syns ants))))
					(. *status_label* :set_text "Lookup failed")))
			(+select_tip
				(. *window* :tip *msg*))
			(+select_main
				(defq id (getf *msg* +ev_msg_target_id))
				(cond
					((= id +event_close)
						(setq *running* :nil))
					((= id +event_min)
						(. *window* :fit)
						(render-detail-pane *current_word* *current_phonetic* *current_defs* *current_syns* *current_ants*))
					((= id +event_max)
						(bind '(x y) (. *window* :get_pos))
						(bind '(mx my mw mh) (gui-info))
						(defq target_w (min 1200 (- mw 40))
							target_h (min 800 (- mh 40)))
						(bind '(x y w h) (view-fit x y target_w target_h))
						(. *window* :change_dirty x y w h)
						(render-detail-pane *current_word* *current_phonetic* *current_defs* *current_syns* *current_ants*))
					((= id +event_lookup)
						(defq word (trim (. *search_input* :get_text)))
						(when (nempty? word)
							(select-word word)))
					((= id +event_random)
						(pick-random-word))
					((within id +event_hist)
						(defq h_idx (- id +event_hist))
						(when (< -1 h_idx (length *history*))
							(select-word (elem-get *history* h_idx))))
					((within id +event_syn)
						(defq s_idx (- id +event_syn))
						(when (< -1 s_idx (length *current_syns*))
							(select-word (elem-get *current_syns* s_idx))))
					((within id +event_ant)
						(defq a_idx (- id +event_ant))
						(when (< -1 a_idx (length *current_ants*))
							(select-word (elem-get *current_ants* a_idx))))
					((. *window* :event *msg*))))))
	(config-save)
	(. *window* :close))
