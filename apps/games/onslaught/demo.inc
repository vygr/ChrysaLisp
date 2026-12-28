;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; onslaught demo mode recording & playback
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the head of a recorded battle, all it starts with, then the rest of it: two,
;as the score follows on with no gap to align it. The keys come after, a byte
;of them and a byte of how many more ticks they are held
(structure +demo_head 0
	(long seed)
	(ushort level map army enemy_banner man_banner wizshot)
	(uint power strength)
	(ushort selected)
	(struct inventory (* +item_slots +short_size))
	(struct usage (* +item_slots +short_size))
	(ushort difficulty mode))
(structure +demo_rest 0
	(uint score)
	(ushort mine_max enemy_max)
	(long sky_top sky_bottom))

(defq
	; input recording & playback state for demo mode
	*record_stream* :nil *record_keys* -1 *record_count* 0 *record_start_score* 0
	*playback_stream* :nil *playback_keys* 0 *playback_count* 0
	*user_controls* 0 *demo_skip_armed* :nil *demo_saved_settings* :nil)

(defun demo-slots-str (slots)
	; (demo-slots-str slots) -> str
	;the item slots as a recording holds them, a ushort each
	(apply (const cat) (map (# (char %0 +short_size)) slots)))

(defun demo-slots (data)
	; (demo-slots str) -> slots
	(map! (# (get-ushort data (* (!) +short_size))) '() 0 +item_slots))

(defun demo-restore-settings ()
	; a demo plays with the difficulty and mode it was recorded in,
	; put the user's own settings back once it is over
	(when *demo_saved_settings*
		(bind '(difficulty mode) *demo_saved_settings*)
		(setq *menu_difficulty* difficulty *menu_mode* mode *game_mode* mode
			*demo_saved_settings* :nil)))

(defun record-battle-finish ()
	; finish recording and update session demo
	(if (= *game_state* +game_state_demo)
		(setq *record_stream* :nil)
		(when *record_stream*
			(when (/= *record_keys* -1)
				(write-byte *record_stream* *record_keys*)
				(write-byte *record_stream* *record_count*))
			(defq demo_str (str *record_stream*)
				battle_score (- *man_score* *record_start_score*))
			(setq *record_stream* :nil)
			(when (or (> battle_score *session_best_score*)
					(nil? *session_best_demo*)
					(empty? *session_best_demo*))
				(setq *session_best_score* (max 0 battle_score)
					*session_best_demo* demo_str
					*best_demo_score* *session_best_score*
					*best_demo_data* demo_str)
				(config-save)))))

(defun record-battle-start ()
	; initialize demo recording stream with initial battle state header
	(unless (= *game_state* +game_state_demo)
		(when *record_stream*
			(record-battle-finish))
		(setq *record_keys* -1 *record_count* 0
			*record_start_score* *man_score*
			*record_stream* (string-stream (cat "")))
		(write-blk *record_stream* (setf-> (str-alloc +demo_head_size)
			(+demo_head_seed *game_seed*) (+demo_head_level *game_level*)
			(+demo_head_map *current_map_idx*) (+demo_head_army *enemy_army*)
			(+demo_head_enemy_banner *enemy_banner*) (+demo_head_man_banner *man_banner*)
			(+demo_head_wizshot *enemy_wizshot*)
			(+demo_head_power *man_power*) (+demo_head_strength *man_strength*)
			(+demo_head_selected *item_selected*)
			(+demo_head_inventory (demo-slots-str *item_inventory*))
			(+demo_head_usage (demo-slots-str *item_usage*))
			(+demo_head_difficulty *menu_difficulty*) (+demo_head_mode *menu_mode*)))
		(write-blk *record_stream* (setf-> (str-alloc +demo_rest_size)
			(+demo_rest_score *man_score*)
			(+demo_rest_mine_max *mine_max*) (+demo_rest_enemy_max *enemy_max*)
			(+demo_rest_sky_top (get :sky_top *layer_sky*))
			(+demo_rest_sky_bottom (get :sky_bottom *layer_sky*))))))

(defun record-battle-tick (k)
	; record one tick of user controls using 2-byte rle (keys, count)
	(unless (= *game_state* +game_state_demo)
		(when *record_stream*
			(defq ctrl (logand k 0xff))
			(if (= *record_keys* -1)
				(setq *record_keys* ctrl *record_count* 0)
				(if (or (/= *record_keys* ctrl) (= *record_count* 255))
					(progn
						(write-byte *record_stream* *record_keys*)
						(write-byte *record_stream* *record_count*)
						(setq *record_keys* ctrl *record_count* 0))
					(++ *record_count*))))))

(defun demo-play-keys ()
	(if (> *playback_count* 0)
		(progn
			(-- *playback_count*)
			*playback_keys*)
		(if (defq k (read-ubyte *playback_stream*))
			(if (defq c (read-ubyte *playback_stream*))
				(progn
					(setq *playback_keys* k *playback_count* c)
					*playback_keys*)
				-1)
			-1)))

(defun demo-state-init ()
	(ifn (and *best_demo_data* (nempty? *best_demo_data*))
		(progn
			(setq *playback_stream* :nil)
			(goto-title +game_state_menu))
		; decode if loaded as an ascii hex string from an older .tre file
		(defq raw_demo (if (starts-with "[" *best_demo_data*)
				(hex-decode (slice *best_demo_data* 1 -2))
				*best_demo_data*)
			in_s (string-stream raw_demo)
			head (read-blk in_s +demo_head_size) more (read-blk in_s +demo_rest_size))
		(bind '(game_seed game_level map_idx enemy_army enemy_banner man_banner enemy_wizshot
				man_power man_strength item_selected item_inv item_use menu_diff menu_mode)
			(getf-> head
				+demo_head_seed +demo_head_level +demo_head_map +demo_head_army
				+demo_head_enemy_banner +demo_head_man_banner +demo_head_wizshot
				+demo_head_power +demo_head_strength +demo_head_selected
				+demo_head_inventory +demo_head_usage +demo_head_difficulty +demo_head_mode))
		(bind '(man_score mine_max enemy_max sky_top sky_bottom)
			(getf-> more
				+demo_rest_score +demo_rest_mine_max +demo_rest_enemy_max
				+demo_rest_sky_top +demo_rest_sky_bottom))
		(setq *demo_saved_settings* (list *menu_difficulty* *menu_mode*))
		(clear-sprite-layers)
		(set-world-layers-pos 0 0)
		(set-world-layers-size (* *zoom* (const (* +map_width +map_tile_width))) (* *zoom* (const (* +map_height +map_tile_height))))
		(. *layer_sky* :sky_set_cols sky_top sky_bottom)
		(setq *game_level* game_level
			*current_map_idx* map_idx)
		(case game_level
			(+game_level_seige
				(. *layer_land* :load_seige_map))
			(+game_level_defend
				(. *layer_land* :load_defend_map))
			(:t
				(. *layer_land* :load_field_map map_idx)))
		(def (defq man (Fanatic)) :sp_dir 1 :man_xv 0 :man_yv 0 :man_walk_tick 0)
		(. man :sp_set_pos 8 208)
		(. *layer_player* :add_front man)
		(setq *player_man* man *man_power* man_power *man_strength* man_strength
			*item_selected* item_selected *item_inventory* (demo-slots item_inv)
			*item_usage* (demo-slots item_use)
			*menu_difficulty* menu_diff *menu_mode* menu_mode *game_mode* menu_mode
			*man_score* man_score *mine_max* mine_max *enemy_max* enemy_max
			*enemy_army* enemy_army *enemy_banner* enemy_banner *man_banner* man_banner
			*enemy_wizshot* enemy_wizshot *enemy_stack* (list) *enemy_banner_captured* :nil
			*enemy_count* 0 *enemy_spawn_delay* 1 *mine_count* 0
			*game_controls* 0 *user_controls* 0 *game_flags* 0 *record_stream* :nil
			*demo_skip_armed* :nil *playback_stream* in_s *playback_keys* 0 *playback_count* 0
			*item_drop_cnt* 0 *game_frame_count* 0 *test_addon_pressed* :nil)
		(bind '(mx my ex ey) (case *game_level*
				(+game_level_seige '(16 192 2016 0))
				(+game_level_defend '(16 0 2016 192))
				(:t '(16 128 2016 128))))
		(defq man_ban (Banner +ftp_man_banner *man_banner*))
		(. man_ban :sp_set_pos mx my)
		(. *layer_bans* :add_front man_ban)
		(defq enemy_ban (Banner +ftp_enemy_banner *enemy_banner*))
		(. enemy_ban :sp_set_pos ex ey)
		(. *layer_bans* :add_front enemy_ban)
		(update-camera *player_man*)
		(game-seed game_seed)))

(defun demo-state-update ()
	; 1. Check if user pressed physical controls to abort demo and return to menu
	(if (/= *user_controls* 0)
		(setq *demo_skip_armed* :t)
		(when *demo_skip_armed*
			(setq *demo_skip_armed* :nil *playback_stream* :nil *game_controls* 0)
			(goto-title +game_state_menu)))
	; 2. Advance recorded playback
	(when *playback_stream*
		(defq keys (demo-play-keys))
		(cond
			((= keys -1)
				(setq *playback_stream* :nil *game_controls* 0)
				(goto-title +game_state_menu))
			((empty? (. *layer_player* :children))
				(setq *playback_stream* :nil *game_controls* 0)
				(goto-title +game_state_menu))
			((and *player_man* (get :sp_dead *player_man*))
				; death sequence in progress, wait for manbits to leave screen
				:nil)
			((or (>= (length *enemy_stack*) +max_enemy_stack) *enemy_banner_captured*)
				(setq *playback_stream* :nil *game_controls* 0)
				(goto-title +game_state_menu))
			(:t
				(setq *game_controls* keys)
				(init-mines)
				(init-enemies)
				(update-camera *player_man*)))))
