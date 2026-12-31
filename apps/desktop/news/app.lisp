(case :nil
	(0 (import "lib/debug/frames.inc")))

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/config.inc")
(import "lib/task/away.inc")
(import "lib/consts/colors.inc")
(import "lib/text/searching.inc")

(enums +select 0
	(enum main tip timer worker))

;the stories' buttons, the most there are
(defq +max_stories 50)
(enums +event +event_size
	(enum refresh category)
	(erange story +max_stories))

;the feeds there are, by their buttons of the bar: a feed's name, and what
;its button says
(defq +news_feeds ''(("top" "Top") ("newest" "Newest") ("show" "Show HN") ("ask" "Ask HN") ("jobs" "Jobs")))

(defq *config* :nil +config_version 100
	+config_file (cat (get :home *env*) "news.tre") *selected_category* "top" *selected_id* 0
	*current_stories* (list) *selected_story* :nil *comments_cache* (Fmap 31)
	*post_content_cache* (Fmap 31) *cat_bar* :nil *btn_refresh* :nil *status_label* :nil
	*story_scroll* :nil *story_container* :nil *detail_scroll* :nil *detail_container* :nil
	*story_count_label* :nil *item_info_label* :nil)

(defun config-default ()
	(scatter (Emap) :version +config_version :selected_category "top"))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(setq *selected_category* (. *config* :find :selected_category)))

(defun config-save ()
	(scatter *config* :selected_category *selected_category*)
	(config-keep +config_file *config*))

(defun clean-hn-text (text)
	(ifn (str? text) ""
		(replace-regex
			(reduce! (const replace-str)
				'(("<p>" "</p>" "<pre><code>" "</code></pre>" "<code>" "</code>" "<i>" "</i>" "<b>" "</b>"
						"&#x27;" "&#39;" "&#x2F;" "&quot;" "&lt;" "&gt;" "&amp;")
					("\n\n" "" "\n```\n" "\n```\n" "`" "`" "*" "*" "**" "**"
						"'" "'" "/" "\q" "<" ">" "&")) text)
			"<[^>]+>" "")))

(defun truncate-title (title max_len)
	(if (<= (length title) max_len)
		title
		(cat (slice title 0 (- max_len 3)) "...")))

(defun category-to-idx (c)
	;the first if there is none of the name
	(ifn (some (# (if (eql (first %0) c) (!))) +news_feeds) 0))

(defun idx-to-category (idx)
	(first (elem-get +news_feeds idx)))

(defun format-story-markdown (story post_content comments)
	(bind '(id title points user time_ago comments_count url domain) story)
	(defq lines (list (cat "# " title) ""
			(cat "**" (str points) " points** by *" user "* " time_ago " | **" (str comments_count) " comments** | `" (if (nempty? domain) domain "hacker-news") "`") ""))
	(and url (not (starts-with "item?id=" url))
		(push lines (cat "**Article Link**: `" url "`") ""))
	(and post_content (nempty? (trim post_content))
		(push lines "---" "" (clean-hn-text post_content) ""))
	(push lines "---" "")
	(ifn comments
		(push lines "*Fetching discussion from Hacker News...*")
		(if (empty? comments)
			(push lines "*No comments posted yet.*")
			(defq max_c (min (length comments) 30))
			(push lines (cat "### Comments (" (str (length comments)) ")") "")
			(each! (lambda (c)
					(bind '(c_user c_time c_body) c)
					(push lines (cat "* **" c_user "** *" c_time "*:"))
					(defq cleaned_body (clean-hn-text c_body))
					(each (lambda (cline)
							(if (nempty? (trim cline))
								(push lines (cat "  " cline))))
						(split cleaned_body "\n"))
					(push lines "")) (list comments) 0 max_c)))
	lines)

(defun render-detail-pane (story post_content comments)
	(each (# (. %0 :sub)) (. *detail_container* :children))
	(defq page_w (max 420 (- (first (. *detail_scroll* :view_size)) 16))
		lines (format-story-markdown story post_content comments))
	(def (defq md (Md)) :page_width page_w :zoom 1.0 :base_font_size 14)
	(. *detail_container* :add_child md)
	(. md :populate_lines lines)
	(.-> *detail_scroll* :layout :dirty_all))

(defun trigger-fetch-item (item_id)
	(. *status_label* :set_text (cat "Loading #" (str item_id) "..."))
	(task-away "apps/desktop/news/fetch.inc" `(news-item ,item_id) (elem-get select +select_worker)))

(defun render-loading-stories ()
	(each (# (. %0 :sub)) (. *story_container* :children))
	(def (defq lbl (Label)) :text "Fetching stories...")
	(view-variant lbl :font :font_button)
	(view-variant lbl :ink :ink_hint)
	(. *story_container* :add_child lbl)
	(.-> *story_scroll* :layout :dirty_all))

(defun render-story-list ()
	(each (# (. %0 :sub)) (. *story_container* :children))
	(defq sel_id (if *selected_story* (first *selected_story*) *selected_id*))
	(each (lambda (story)
			(bind '(id title points user time_ago comments_count url domain) story)
			(defq idx (!) is_selected (= id sel_id)
				card_flow (Flow) title_btn (Button) meta_flow (Flow)
				score_lbl (Label) meta_lbl (Label))
			(def card_flow :flow_flags +flow_down_fill :border 1)
			(def title_btn :text (cat (str (inc idx)) ". " (truncate-title title 24)) :border (if is_selected 1 0))
			(view-variant title_btn :font :font_button)
			(if is_selected (def title_btn :paper 0xffff6600 :ink +argb_white))
			(. title_btn :connect (+ +event_story idx))
			(def meta_flow :flow_flags +flow_right_fill)
			(def score_lbl :text (cat (str points) " pts") :ink 0xffff6600 :border 0)
			(view-variant score_lbl :font :font_small)
			(def meta_lbl :text (cat " * " user " (" (str comments_count) ")") :border 0)
			(view-variant meta_lbl :font :font_small)
			(view-variant meta_lbl :ink :ink_hint)
			(.-> meta_flow (:add_child score_lbl) (:add_child meta_lbl))
			(.-> card_flow (:add_child title_btn) (:add_child meta_flow))
			(. *story_container* :add_child card_flow))
		*current_stories*)
	(. *story_count_label* :set_text (cat (str (length *current_stories*)) " stories"))
	(.-> *story_scroll* :layout :dirty_all))

(defun select-story (idx)
	(when (< -1 idx (length *current_stories*))
		(setq *selected_story* (elem-get *current_stories* idx))
		(bind '(id title points user time_ago comments_count url domain)
			*selected_story*)
		(setq *selected_id* id)
		(config-save)
		(. *item_info_label* :set_text (cat "#" (str id) " | " domain))
		(render-story-list)
		(if (defq cached_comments (. *comments_cache* :find id))
			(render-detail-pane *selected_story* (. *post_content_cache* :find id) cached_comments)
			(render-detail-pane *selected_story* :nil :nil)
			(trigger-fetch-item id))))

(defun trigger-fetch-feed (category)
	(. *status_label* :set_text (cat "Updating " category "..."))
	(task-away "apps/desktop/news/fetch.inc" `(news-feed ,category) (elem-get select +select_worker)))

(defun select-category (cat_name)
	(setq *selected_category* cat_name)
	(config-save)
	(when *cat_bar*
		(. *cat_bar* :set_selected (category-to-idx cat_name)))
	(render-loading-stories)
	(trigger-fetch-feed cat_name))

(ui-window *window* ()
	(ui-title-bar _ "Hacker News" (+sym_close +sym_max +sym_min) +event_close)
	; Header Navigation Bar
	(ui-flow header_bar (:flow_flags +flow_right_fill :border 1 :font :font_button)
		(ui-label _ (:text " HN " :paper 0xffff6600 :ink +argb_white :font :font_bold :border 1))
		(. (ui-element *cat_bar* (Radiobar (map (const second) +news_feeds))
				(:paper :paper_toolbar :font :font_button :border :border_button)) :connect +event_category)
		(. (ui-button *btn_refresh* (:text "Refresh" :paper 0xffff6600 :ink +argb_white)) :connect +event_refresh)
		(ui-label *status_label* (:text "Connecting..." :border 0 :ink :ink_hint)))
	; makes the main_split use up all the remaining space !
	(ui-flow _ (:flow_flags +flow_up_fill)
		; Footer Status Bar
		(ui-flow status_bar (:flow_flags +flow_right_fill :border 1)
			(ui-label _ (:min_width 4 :border 0))
			(ui-label *story_count_label* (:text "0 stories" :font :font_small :border 0 :min_width 80))
			(ui-label *item_info_label* (:text "Select a story" :font :font_small :border 0 :ink :ink_hint :min_width 160)))
		; Split Pane Body: Story List (Left) + Detail/Md Viewer (Right)
		(ui-flow main_split (:flow_flags +flow_right_fill)
			(ui-scroll *story_scroll* +scroll_flag_vertical (:min_width 220 :min_height 460 :child_fill +scroll_flag_both)
				(ui-flow *story_container* (:flow_flags +flow_down :filled :paper_page :paper :paper_page :ink :ink_page)))
			(ui-scroll *detail_scroll* +scroll_flag_both (:min_width 500 :min_height 460 :child_fill +scroll_flag_both)
				(ui-flow *detail_container* (:flow_flags +flow_down :filled :paper_page :paper :paper_page :ink :ink_page))))))

(defun main ()
	(config-load)
	(defq select (task-mboxes +select_size) *running* :t
		refresh_interval (* 300 +second)) ; 5 minutes
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips header_bar '("" "" "refresh stories" ""))
	(. *window* :open)
	(. *cat_bar* :set_selected (category-to-idx *selected_category*))
	(render-loading-stories)
	(trigger-fetch-feed *selected_category*)
	(mail-timeout (elem-get select +select_timer) refresh_interval 0)
	(while *running*
		(defq *msg* (mail-read (elem-get select (defq idx (mail-select select)))))
		(case idx
			(+select_worker
				(if (defq res (away-value *msg*))
					(case (first res)
						(:feed
							(bind '(& cat_name story_list) res)
							(setq *current_stories* story_list)
							(. *status_label* :set_text "Updated feed")
							(if (and *current_stories* (nempty? *current_stories*))
								(select-story 0)
								(render-story-list)))
						(:item
							(bind '(& item_id post_content comments) res)
							(. *comments_cache* :insert item_id comments)
							(. *post_content_cache* :insert item_id post_content)
							(. *status_label* :set_text "Loaded discussion")
							(and *selected_story* (= (first *selected_story*) item_id)
								(render-detail-pane *selected_story* post_content comments))))
					(. *status_label* :set_text "Fetch error")))
			(+select_timer
				(mail-timeout (elem-get select +select_timer) refresh_interval 0)
				(trigger-fetch-feed *selected_category*))
			(+select_tip
				(. *window* :tip *msg*))
			(+select_main
				(defq id (getf *msg* +ev_msg_target_id))
				(cond
					((= id +event_close)
						(setq *running* :nil))
					((= id +event_min)
						(. *window* :fit)
						(when *selected_story*
							(render-detail-pane *selected_story* (. *post_content_cache* :find *selected_id*) (. *comments_cache* :find *selected_id*))))
					((= id +event_max)
						(bind '(x y) (. *window* :get_pos))
						(bind '(mx my mw mh) (gui-info))
						(defq target_w (min 1200 (- mw 40))
							target_h (min 800 (- mh 40)))
						(bind '(x y w h) (view-fit x y target_w target_h))
						(. *window* :change_dirty x y w h)
						(when *selected_story*
							(render-detail-pane *selected_story* (. *post_content_cache* :find *selected_id*) (. *comments_cache* :find *selected_id*))))
					((= id +event_refresh)
						(trigger-fetch-feed *selected_category*))
					((= id +event_category)
						(defq c_idx (. *cat_bar* :get_selected))
						(when c_idx
							(select-category (idx-to-category c_idx))))
					((within id +event_story)
						(select-story (- id +event_story)))
					((. *window* :event *msg*))))))
	(config-save)
	(. *window* :close))
