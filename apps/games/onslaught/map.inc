;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; onslaught field terrain map renderer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass FieldMap () (View)
	; (FieldMap) -> map view
	(def this :paper 0 :zoom *zoom* :map_idx 1 :map_blocks :nil :map_data :nil :map_flags :nil :map_level +game_level_field)
	(. this :set_size (const (* +map_width +map_tile_width)) (const (* +map_height +map_tile_height)))

	(defmethod :clear ()
		; (. map :clear) -> map
		(def this :map_data :nil :map_flags :nil :map_blocks :nil)
		this)

	(defmethod :reset_field_map ()
		; (. map :reset_field_map) -> map
		(raise :map_level)
		(lower (:map_blocks (case map_level
					(+game_level_seige *img_blocks2*)
					(+game_level_defend *img_blocks2*)
					(:t *img_blocks1*))))
		this)

	(defmethod :load_field_map (&optional map_idx)
		; (. map :load_field_map [map_idx]) -> map
		(setd map_idx (get :map_idx this))
		(defq map_data (load (cat *app_root* "data/fieldmap" (str map_idx) ".dat"))
			map_flags (load (cat *app_root* "data/mapflags1.dat")))
		(def this :map_idx map_idx :map_data map_data :map_flags map_flags :map_level +game_level_field)
		(. this :reset_field_map))

	(defmethod :load_seige_map ()
		; (. map :load_seige_map) -> map
		(defq map_data (load (cat *app_root* "data/seigemap.dat"))
			map_flags (load (cat *app_root* "data/mapflags2.dat")))
		(def this :map_data map_data :map_flags map_flags :map_level +game_level_seige)
		(. this :reset_field_map))

	(defmethod :load_defend_map ()
		; (. map :load_defend_map) -> map
		(defq map_data (load (cat *app_root* "data/defendmap.dat"))
			map_flags (load (cat *app_root* "data/mapflags2.dat")))
		(def this :map_data map_data :map_flags map_flags :map_level +game_level_defend)
		(. this :reset_field_map))

	(defmethod :get_tile_flags (x y)
		; (. map :get_tile_flags x y) -> flags
		(if (and (< -1 x (const (* +map_width +map_tile_width))) (< -1 y (const (* +map_height +map_tile_height))))
			(if (and (defq md (get :map_data this)) (defq fd (get :map_flags this)))
				(code fd 1 (code md 1 (+ (/ x +map_tile_width) (* (/ y +map_tile_height) +map_width))))
				+fmap_stand)
			+fmap_stand))

	(defmethod :draw ()
		; (. map :draw) -> map
		(when (and (defq md (get :map_data this))
				(defq c (get :map_blocks this))
				(defq texture (getf c +canvas_texture 0)))
			(bind '(tid tw th) (texture-sized texture))
			(bind '(vx vy) (. this :get_pos))
			(bind '(vw vh) (. (penv this) :get_size))
			(defq zoom (get :zoom this) vx (neg vx) vy (neg vy)
				tile_w (* zoom +map_tile_width) tile_h (* zoom +map_tile_height)
				tx_start (max 0 (/ vx tile_w)) ty (max 0 (/ vy tile_h))
				tx_end (min +map_width (+ (/ (+ vx vw) tile_w) 1))
				ty_end (min +map_height (+ (/ (+ vy vh) tile_h) 1))
				maxv (/ th tile_h))
			(while (< ty ty_end)
				(defq row_offset (* ty +map_width) tile_y (* ty tile_h) tx tx_start)
				(while (< tx tx_end)
					(defq tile_idx (code md 1 (+ tx row_offset)))
					(when (/= tile_idx 0)
						(defq col_idx (/ tile_idx maxv) row_tile (% tile_idx maxv)
							src_x (* col_idx tile_w) src_y (* row_tile tile_h)
							tile_x (* tx tile_w))
						(. this :ctx_blit tid +argb_white tile_x tile_y tile_w tile_h src_x src_y))
					(++ tx))
				(++ ty)))
		this))

(defmacro ui-map (n &optional p &rest x)
	; (ui-map name [props] [body]) -> map view
	(ui-props p
		:paper 0)
	(static-qqp (ui-element ,n (FieldMap) ,p ~x)))
