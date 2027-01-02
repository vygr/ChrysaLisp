(import "lib/task/options.inc")
(import "gui/path/lisp.inc")
(import "lib/math/vector.inc")
(import "lib/task/cmd.inc")
(import "gui/font/struct.inc")
(import "service/lock/app.inc")

(defq usage `(
(("-h" "--help")
"Usage: ctf [options] [path] ...

    options:
        -h --help: this help info.
        -v --verbosity num: verbosity level, default 0.
        -c --ctf: convert/upgrade font file to latest .ctf spec.
        -r --range num num: add start end char codes, default '().
        -p --pack num: with -c, the glyphs one after another from
            this char code, in the order of their codes, in one
            page, no codes between them that have none.
        -j --jobs num: max files per batch, default 0, as suits.

    Inspects and outputs information about ChrysaLisp Vector Font (.ctf)
    or OpenType/TrueType (.otf/.ttf) files. If no files are specified on the
    command line, file paths are read from stdin.")
(("-c" "--ctf") ,(opt-flag 'opt_c))
(("-v" "--verbosity") ,(opt-num 'opt_v))
(("-r" "--range") ,(opt-nums 2 'opt_r))
(("-p" "--pack") ,(opt-num 'opt_p))
(("-j" "--jobs") ,(opt-num 'opt_j))
))

(defq
	; number of vertical slices used to scan glyph envelopes
	+opt_num_slices 128
	; divisor for target optical gap from total height
	+opt_target_gap_divisor 12.0
	+opt_threshold_divisor 80.0
	;the characters that are drawn to meet their neighbours, lines and
	;blocks, and how wide the cell of a Vdu is to its height, gui/vdu/lisp.vp
	;the full block is a whole cell, whatever a font draws for it
	+cell_first 0x2500 +cell_last 0x259f +cell_full 0x2588 +cell_ratio 0.5625d)

;the scale of a CFF 16.16
(defq +cff_fixed 65536d)

;the file of an OpenType or TrueType font, big endian, by the names its
;standard gives. The head of it, and a line for each table
(structure +sfnt 0
	(uint version)
	(ushort num_tables search_range entry_selector range_shift))
(structure +sfnt_table 0
	(struct tag +int_size)
	(uint checksum offset length))
;its version if the outlines are a CFF table, "OTTO"
(defq +sfnt_cff 0x4f54544f)

;the name table, then a record for each name
(structure +sfnt_name 0
	(ushort format count string_offset))
(structure +sfnt_name_record 0
	(ushort platform encoding language name length offset))
(enums +sfnt_name_id 0
	(enum copyright family subfamily unique full version postscript))

;who numbered the codes of a name or a cmap, and of the Windows ones the
;two that are unicode, of 16 bits and of all
(enums +sfnt_platform 0
	(enum unicode mac iso windows))
(defq +sfnt_windows_bmp 1 +sfnt_windows_full 10)

;the cmap table, a record for each subtable, and the head of a subtable of
;format 4, segments of codes. Its lists are after it, a ushort a segment
;each: the ends, a ushort of 0, the starts, the deltas and the ranges
(structure +sfnt_cmap 0
	(ushort version num_tables))
(structure +sfnt_cmap_record 0
	(ushort platform encoding)
	(uint offset))
(defq +sfnt_cmap_segments 4)
(structure +sfnt_segments 0
	(ushort format length language count_x2 search_range entry_selector range_shift))

(structure +sfnt_head 0
	(uint version revision checksum_adjust magic)
	(ushort flags units_per_em)
	(uint created_high created_low modified_high modified_low)
	(short x_min y_min x_max y_max)
	(ushort mac_style lowest_ppem)
	(short direction_hint loca_format glyph_format))
;how the loca table has its offsets, halved in a ushort or whole in a uint
(enums +sfnt_loca 0
	(enum short long))
(structure +sfnt_hhea 0
	(uint version)
	(short ascender descender line_gap)
	(ushort advance_max)
	(short left_min right_min extent_max caret_rise caret_run caret_offset)
	(short reserved1 reserved2 reserved3 reserved4 metric_format)
	(ushort num_metrics))
(structure +sfnt_maxp 0
	(uint version)
	(ushort num_glyphs))
(structure +sfnt_metric 0
	(ushort advance)
	(short left))

;a glyph of the glyf table, and what the flags of its points say. A short
;x or y is a byte, and the same bit then that it is not negative; if not
;short the same bit is that there is none, it is as the last
(structure +sfnt_glyph 0
	(short contours x_min y_min x_max y_max))
(bits +sfnt_point 0
	(bit on_curve x_short y_short repeat x_same y_same))

;a glyph made of others has fewer than no contours, and after its head a
;line for each part. Its flags say how the two numbers after it are held and
;what they are, how far the part is moved or, if not xy, a point of those
;placed and one of the part to be one place; then its scales, none, one, an
;x and a y, or all four; and if there is another part
(structure +sfnt_part 0
	(ushort flags glyph))
(bits +sfnt_placed 0
	(bit words xy round scaled reserved more scaled_xy matrix instructions
		metrics overlap offset_scaled offset_unscaled))
;the scale of its 2.14 numbers
(defq +sfnt_2dot14 16384d)

;a part of a glyph as it is read here, end where the next would be
(enums +ttf_part 0
	(enum flags index arg1 arg2 scales end))
;a glyph made of others that is being put together: where it is, its next
;part, :nil if none, the contours placed, and the part it is of another
(enums +ttf_open 0
	(enum offset next contours part))
;the most parts read for one glyph, a damaged font may ask for no end of them
(defq +ttf_parts_most 1024)

;the CFF table, and an index of it, count offsets and one more after it
(structure +cff 0
	(ubyte major minor header_size offset_size))
(structure +cff_index 0
	(ushort count)
	(ubyte offset_size))

;the operators of a charstring, by the names and numbers of Adobe's 5177, a
;number from 32 up, and those of two bytes, an escape and one of these
(enums +cff_op 0
	(enum reserved0 hstem reserved2 vstem vmoveto rlineto hlineto vlineto
		rrcurveto reserved9 callsubr return escape reserved13 endchar
		reserved15 reserved16 reserved17 hstemhm hintmask cntrmask rmoveto
		hmoveto vstemhm rcurveline rlinecurve vvcurveto hhcurveto shortint
		callgsubr vhcurveto hvcurveto))
(enums +cff_escape 0
	(enum dotsection reserved1 reserved2 and or not reserved6 reserved7
		reserved8 abs add sub div reserved13 neg eq reserved16 reserved17
		drop reserved19 put get ifelse random mul reserved25 sqrt dup exch
		index roll reserved31 reserved32 reserved33 hflex flex hflex1 flex1))

;a command of a glyph's path as it is read here, a +font_element and points
(enums +command 0
	(enum type x1 y1 x2 y2 x3 y3))

(defun format-double (val)
	(str (n2q val)))

(defun flatten-commands (commands)
	(defq x 0.0 y 0.0)
	(reduce (lambda (p (type x1 y1 &optional x2 y2 x3 y3))
			(case type
				((+font_element_move +font_element_line)
					(push p (setq x (n2q x1)) (setq y (n2q y1))))
				(+font_element_curve
					(path-gen-cubic x y (n2q x1) (n2q y1) (n2q x2) (n2q y2)
						(setq x (n2q x3)) (setq y (n2q y3)) p))
				(+font_element_quad
					(path-gen-quadratic x y (n2q x1) (n2q y1)
						(setq x (n2q x2)) (setq y (n2q y2)) p))))
		commands (path)))

(defun bezier-at (places k)
	; (bezier-at places k) -> double
	;the place at k, 0 to 1, along a Bezier of one axis, each two of its
	;places drawn together till there is one
	(while (> (length places) 1)
		(setq places (map (# (+ %0 (* (- %1 %0) k))) (most places) (rest places))))
	(first places))

(defun bezier-turns (places)
	; (bezier-turns places) -> (k ...)
	;where a quad or a cubic of one axis turns back, its slope at k of
	;0 to 1, a k k + 2 b k + c, being 0
	(defq slopes (map (# (- %1 %0)) (most places) (rest places))
		c (first slopes) to (last slopes)
		mid (if (= (length slopes) 2) (* (+ c to) 0.5d) (second slopes))
		a (+ (- c (* mid 2d)) to) b (- mid c)
		disc (- (* b b) (* a c)) ks (list))
	(when (>= disc 0d)
		;the one root by a sum of two of a sign, the other by it, neither the
		;little that is left of two near the same
		(defq q (if (< b 0d) (- (sqrt disc) b) (- (neg b) (sqrt disc))))
		(if (/= a 0d) (push ks (/ q a)))
		(if (/= q 0d) (push ks (/ c q))))
	(filter (# (< 0d %0 1d)) ks))

(defun bezier-range (places)
	; (bezier-range places) -> (least most)
	;how far a line, a quad or a cubic of one axis goes: its ends, and where
	;it turns back if what bends it is outside them
	(defq least (min (first places) (last places)) most_far (max (first places) (last places)))
	(unless (every (# (<= least %0 most_far)) places)
		(each (lambda (k)
				(defq place (bezier-at places k))
				(setq least (min least place) most_far (max most_far place)))
			(bezier-turns places)))
	(list least most_far))

(defun commands-bounds (commands)
	; (commands-bounds commands) -> (min_x min_y max_x max_y)
	;the box round all that is drawn, not round what bends the curves, nor a
	;move with nothing drawn from it. All 0 if nothing is
	(defq x 0d y 0d xs (list) ys (list))
	(each (lambda ((type &rest args))
			(defq points (partition args 2) x_places (cat (list x) (map (const first) points))
				y_places (cat (list y) (map (const second) points)))
			(when (/= type +font_element_move)
				(bind '(least most_far) (bezier-range x_places))
				(push xs least most_far)
				(bind '(least most_far) (bezier-range y_places))
				(push ys least most_far))
			(setq x (last x_places) y (last y_places)))
		commands)
	(if (empty? xs) (list 0d 0d 0d 0d)
		(list (reduce (const min) xs) (reduce (const min) ys)
			(reduce (const max) xs) (reduce (const max) ys))))

(defun smooth-slice ((y xmin xmax))
	(if xmax
		(setq cur_max (max xmax (- cur_max dy_decay)))
		(setq cur_max (- cur_max dy_decay)))
	(if xmin
		(setq cur_min (min xmin (+ cur_min dy_decay)))
		(setq cur_min (+ cur_min dy_decay)))
	(list y
		(if (< cur_min 500000.0) (min (or xmin cur_min) cur_min) xmin)
		(if (> cur_max -500000.0) (max (or xmax cur_max) cur_max) xmax)))

(defun smooth-envelope (envelope step)
	; apply 2D conical dilation to prevent 1D slice cavity/overhang collapse
	; slope = 0.5 (dy_decay = 0.5 * step per slice)
	(defq dy_decay (* step 0.5) cur_max -1000000.0 cur_min 1000000.0)
	(rmap (const smooth-slice) (progn
			(setq envelope (map (const smooth-slice) envelope)
				cur_max -1000000.0 cur_min 1000000.0)
			envelope)))

(defun compute-envelope (path ascent descent)
	; path is a 16.16 path vector of flat coordinates
	(defq pts (partition path 2)
		step (/ (+ ascent descent) (const (n2q (dec +opt_num_slices))))
		envelope (list))
	; generate slices bottom-to-top so rmap in smooth-envelope outputs top-to-bottom
	(for +opt_num_slices 0
		(defq y (+ (neg ascent) (* (n2q (!)) step))
			xmin 1000000.0 xmax -1000000.0 p1 (last pts))
		(each (lambda (p2)
				(bind '(x0 y0) p1) (bind '(x1 y1) p2)
				(when (or (<= y0 y y1) (<= y1 y y0))
					(if (/= y0 y1)
						(defq x (+ x0 (/ (* (- y y0) (- x1 x0)) (- y1 y0))))
						(defq x (min x0 x1)))
					(setq xmin (min xmin x) xmax (max xmax x)))
				(setq p1 p2))
			pts)
		(push envelope (if (< xmin 1000000.0)
				(list y xmin xmax)
				(list y :nil :nil))))
	(smooth-envelope envelope step))

(defun calculate-pair-kern (profile_a profile_b width_a default_kern target_gap)
	(defq max_overlap -1000000.0)
	(each (lambda ((y_a amin_x amax_x) (y_b bmin_x bmax_x))
			(when (and (= y_a y_b) amax_x bmin_x)
				(defq required_dist (- (+ amax_x target_gap) bmin_x))
				(setq max_overlap (max max_overlap required_dist))))
		profile_a profile_b)
	(if (> max_overlap -1000000.0) (- max_overlap (+ width_a default_kern))))

(defun find-optimal-xkern (raw_overlaps threshold)
	; Find the xkern baseline that maximizes deadband hits, minimizing file size
	(defq best_x 0.0 max_count -1)
	(for 30 71
		(defq candidate (elem-get raw_overlaps (/ (* (length raw_overlaps) (!)) 100))
			count (reduce (# (if (< (abs (- %1 candidate)) threshold) (inc %0) %0))
				raw_overlaps 0))
		(when (> count max_count)
			(setq max_count count best_x candidate)))
	best_x)

(defun generate-optical-kerning (font_db)
	(defq ascent_r (. font_db :find :ascent) descent_r (. font_db :find :descent)
		ascent (n2q ascent_r) descent (n2q descent_r)
		pages (. font_db :find :pages) profiles (Fmap 101))
	; 1. Generate envelope profiles for all printable glyphs (32 to 126)
	(each (lambda (page_db)
			(each (lambda (glyph_db)
					(task-slice)
					(defq c (. glyph_db :find :char_code))
					(when (<= 32 c 126)
						(defq path (flatten-commands (. glyph_db :find :commands))
							profile (compute-envelope path ascent descent))
						(. profiles :insert c profile)))
				(. page_db :find :glyphs)))
		pages)
	; 2. First pass: calculate raw pair distances
	(defq raw_overlaps (list)
		target_gap (* (+ ascent descent) (const (recip +opt_target_gap_divisor)))
		pair_dists (Fmap 1001))
	(each (lambda (page_db)
			(each (lambda (glyph_db)
					(task-slice)
					(defq c1 (. glyph_db :find :char_code))
					(when (<= 33 c1 126)
						(defq profile_a (. profiles :find c1)
							width_a (n2q (. glyph_db :find :advance)))
						(for 33 127
							(defq c2 (!))
							(when (defq profile_b (. profiles :find c2))
								(when (defq raw_overlap (calculate-pair-kern profile_a profile_b width_a 0.0 target_gap))
									(defq dist (+ width_a raw_overlap))
									(. pair_dists :insert (+ (<< c1 8) c2) dist)
									(push raw_overlaps raw_overlap))))))
				(. page_db :find :glyphs)))
		pages)
	; 3. Triplet clearance pass: prevent glyphs A and C from colliding over glyph B
	(for 33 127
		(defq c1 (!))
		(when (. profiles :find c1)
			(for 33 127
				(defq c2 (!))
				(when (defq d12 (. pair_dists :find (+ (<< c1 8) c2)))
					(for 33 127
						(defq c3 (!))
						(when (and (. profiles :find c3)
								(defq d23 (. pair_dists :find (+ (<< c2 8) c3)))
								(defq d13_min (. pair_dists :find (+ (<< c1 8) c3))))
							(defq actual_d13 (+ d12 d23))
							(when (< actual_d13 d13_min)
								(defq delta (/ (- d13_min actual_d13) 2.0))
								(setq d12 (+ d12 delta))
								(. pair_dists :insert (+ (<< c1 8) c2) d12)
								(. pair_dists :insert (+ (<< c2 8) c3) (+ d23 delta)))))))))
	; 4. Select the optimal default spacing baseline (xkern)
	(sort raw_overlaps (const -))
	(defq threshold (* (+ ascent descent) (const (recip +opt_threshold_divisor)))
		xkern (if (empty? raw_overlaps) 0.0 (find-optimal-xkern raw_overlaps threshold)))
	(. font_db :insert :xkern (n2d xkern))
	; 5. Final pass: output kerning pair adjustments deviating from xkern
	(each (lambda (page_db)
			(each (lambda (glyph_db)
					(task-slice)
					(defq c1 (. glyph_db :find :char_code))
					(when (<= 33 c1 126)
						(defq width_a (n2q (. glyph_db :find :advance))
							text_list (list))
						(for 33 127
							(defq c2 (!))
							(when (defq dist (. pair_dists :find (+ (<< c1 8) c2)))
								(defq raw_overlap (- dist (+ width_a xkern)))
								(when (>= (abs raw_overlap) threshold)
									(push text_list (list c2 (n2d raw_overlap))))))
						(when (nempty? text_list)
							(. glyph_db :insert :kerns text_list))))
				(. page_db :find :glyphs)))
		pages)
	font_db)

;;;;;;;;;;;;;;;;;
; opentype parser
;;;;;;;;;;;;;;;;;

(defun get-otf-name (byte_data tables name_id)
	(when (defq tbl (. tables :find "name"))
		(bind '(tbl_offset tbl_len) tbl)
		(when (> tbl_len 0)
			(defq count (get-ushort-be byte_data (+ tbl_offset +sfnt_name_count))
				string_offset (+ tbl_offset (get-ushort-be byte_data (+ tbl_offset +sfnt_name_string_offset)))
				record_offset (+ tbl_offset +sfnt_name_size) found_str :nil)
			(times count
				(unless found_str
					(defq platform_id (get-ushort-be byte_data (+ record_offset +sfnt_name_record_platform))
						encoding_id (get-ushort-be byte_data (+ record_offset +sfnt_name_record_encoding))
						language_id (get-ushort-be byte_data (+ record_offset +sfnt_name_record_language))
						curr_name_id (get-ushort-be byte_data (+ record_offset +sfnt_name_record_name))
						len (get-ushort-be byte_data (+ record_offset +sfnt_name_record_length))
						ofset (get-ushort-be byte_data (+ record_offset +sfnt_name_record_offset)))
					(when (= curr_name_id name_id)
						(defq str_ptr (+ string_offset ofset))
						(cond
							((or (= platform_id +sfnt_platform_unicode) (= platform_id +sfnt_platform_windows))
								(defq decoded (str-alloc (/ len 2)) di 0)
								(times (/ len 2)
									(set-byte decoded di (get-ubyte byte_data (+ str_ptr (* di 2) 1)))
									(++ di))
								(setq found_str decoded))
							((= platform_id +sfnt_platform_mac)
								(setq found_str (get-str byte_data str_ptr len)))))
					(setq record_offset (+ record_offset +sfnt_name_record_size))))
			found_str)))

(defun cmap-subtable (byte_data tbl_offset)
	; (cmap-subtable byte_data tbl_offset) -> :nil | offset
	;the first subtable of the cmap table that is of unicode
	(defq num_tables (get-ushort-be byte_data (+ tbl_offset +sfnt_cmap_num_tables))
		subtable_offset :nil record_offset (+ tbl_offset +sfnt_cmap_size))
	(times num_tables
		(unless subtable_offset
			(defq platform_id (get-ushort-be byte_data (+ record_offset +sfnt_cmap_record_platform))
				encoding_id (get-ushort-be byte_data (+ record_offset +sfnt_cmap_record_encoding))
				ofset (get-uint-be byte_data (+ record_offset +sfnt_cmap_record_offset)))
			(when (or (and (= platform_id +sfnt_platform_windows)
						(or (= encoding_id +sfnt_windows_bmp) (= encoding_id +sfnt_windows_full)))
					(= platform_id +sfnt_platform_unicode))
				(setq subtable_offset (+ tbl_offset ofset)))
			(++ record_offset +sfnt_cmap_record_size)))
	subtable_offset)

(defun get-otf-glyph-index (byte_data tables char_code)
	(when (defq tbl (. tables :find "cmap"))
		(bind '(tbl_offset tbl_len) tbl)
		(when (> tbl_len 0)
			(when (defq subtable_offset (cmap-subtable byte_data tbl_offset))
				(defq format (get-ushort-be byte_data (+ subtable_offset +sfnt_segments_format)))
				(cond
					((= format +sfnt_cmap_segments)
						(defq seg_count (/ (get-ushort-be byte_data (+ subtable_offset +sfnt_segments_count_x2)) 2)
							end_count_offset (+ subtable_offset +sfnt_segments_size)
							start_count_offset (+ end_count_offset (* seg_count +short_size) +short_size)
							id_delta_offset (+ start_count_offset (* seg_count +short_size))
							id_range_offset (+ id_delta_offset (* seg_count +short_size))
							seg_idx 0 found_g_idx 0)
						(times seg_count
							(unless (/= found_g_idx 0)
								(defq end_code (get-ushort-be byte_data (+ end_count_offset (* seg_idx +short_size))))
								(when (>= end_code char_code)
									(defq start_code (get-ushort-be byte_data (+ start_count_offset (* seg_idx +short_size))))
									(when (<= start_code char_code)
										(defq id_range (get-ushort-be byte_data (+ id_range_offset (* seg_idx +short_size))))
										(cond
											((= id_range 0)
												(setq found_g_idx (logand (+ char_code (get-short-be byte_data (+ id_delta_offset (* seg_idx +short_size)))) 0xffff)))
											(:t (defq glyph_addr (+ id_range_offset (* seg_idx +short_size) id_range (* (- char_code start_code) +short_size)))
												(setq found_g_idx (get-ushort-be byte_data glyph_addr))
												(when (/= found_g_idx 0)
													(setq found_g_idx (logand (+ found_g_idx (get-short-be byte_data (+ id_delta_offset (* seg_idx +short_size)))) 0xffff))))))
									(setq found_g_idx (or found_g_idx -1))))
							(++ seg_idx))
						(if (= found_g_idx -1) 0 found_g_idx))
					(:t 0))))))

(defun get-ttf-glyph-offset-and-len (byte_data tables index_to_loc_format g_index)
	(ifn (when (and (defq tbl1 (. tables :find "loca")) (defq tbl2 (. tables :find "glyf")))
			(bind '(loca_offset loca_len) tbl1)
			(bind '(glyf_offset glyf_len) tbl2)
			(if (= index_to_loc_format +sfnt_loca_short)
				(defq ofset (* (get-ushort-be byte_data (+ loca_offset (* g_index +short_size))) 2)
					next_offset (* (get-ushort-be byte_data (+ loca_offset (* (inc g_index) +short_size))) 2))
				(defq ofset (get-uint-be byte_data (+ loca_offset (* g_index +int_size)))
					next_offset (get-uint-be byte_data (+ loca_offset (* (inc g_index) +int_size)))))
			(if (/= ofset next_offset)
				(list (+ glyf_offset ofset) (- next_offset ofset))))
		(list 0 0)))

(defun parse-otf-tables (byte_data)
	(defq version (get-uint-be byte_data +sfnt_version)
		num_tables (get-ushort-be byte_data +sfnt_num_tables)
		tables (Lmap) ofset +sfnt_size)
	(times num_tables
		(defq tag (get-str byte_data (+ ofset +sfnt_table_tag) +int_size)
			checksum (get-uint-be byte_data (+ ofset +sfnt_table_checksum))
			tbl_offset (get-uint-be byte_data (+ ofset +sfnt_table_offset))
			len (get-uint-be byte_data (+ ofset +sfnt_table_length)))
		(. tables :insert tag (list tbl_offset len))
		(setq ofset (+ ofset +sfnt_table_size)))
	(scatter (Lmap) :version version :tables tables))

(defun get-otf-head (byte_data tables)
	(ifn (when (defq tbl (. tables :find "head"))
			(bind '(ofset len) tbl)
			(get-ushort-be byte_data (+ ofset +sfnt_head_units_per_em)))
		0))

(defun get-otf-hhea (byte_data tables)
	(ifn (when (defq tbl (. tables :find "hhea"))
			(bind '(ofset len) tbl)
			(defq ascender (get-short-be byte_data (+ ofset +sfnt_hhea_ascender))
				descender (get-short-be byte_data (+ ofset +sfnt_hhea_descender))
				num_h_metrics (get-ushort-be byte_data (+ ofset +sfnt_hhea_num_metrics)))
			(list ascender descender num_h_metrics))
		(list 0 0 0)))

(defun get-otf-maxp (byte_data tables)
	(ifn (when (defq tbl (. tables :find "maxp"))
			(bind '(ofset len) tbl)
			(get-ushort-be byte_data (+ ofset +sfnt_maxp_num_glyphs)))
		0))

;;;;;;;;;;;;;;;;;;;;;;;;;;
; truetype outlines parser
;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun ttf-contours (byte_data glyf_offset)
	; (ttf-contours byte_data glyf_offset) -> (((x y on_curve) ...) ...)
	;the contours of a glyph that is not made of others, in the units of the
	;font
	(defq number_of_contours (get-short-be byte_data (+ glyf_offset +sfnt_glyph_contours))
		contours (list))
	(when (> number_of_contours 0)
		(defq end_pts (list) idx (+ glyf_offset +sfnt_glyph_size))
		(times number_of_contours
			(push end_pts (get-ushort-be byte_data idx))
			(++ idx +short_size))
		(defq num_points (inc (last end_pts))
			instr_len (get-ushort-be byte_data idx))
		(setq idx (+ idx +short_size instr_len))
		(defq flags (str-alloc num_points) fi 0)
		(while (< fi num_points)
			(defq f (get-ubyte byte_data idx))
			(++ idx)
			(set-byte flags fi f)
			(++ fi)
			(when (bits? f +sfnt_point_repeat)
				(defq repeat_count (get-ubyte byte_data idx))
				(++ idx)
				(times repeat_count
					(set-byte flags fi f)
					(++ fi))))
		(defq coords_x (doubles) curr_x 0d fi 0)
		(times num_points
			(defq f (get-ubyte flags fi))
			(cond
				((bits? f +sfnt_point_x_short)
					(defq dx (n2d (get-ubyte byte_data idx)))
					(++ idx)
					(unless (bits? f +sfnt_point_x_same) (setq dx (neg dx)))
					(setq curr_x (+ curr_x dx)))
				((not (bits? f +sfnt_point_x_same))
					(defq dx (n2d (get-short-be byte_data idx)))
					(++ idx +short_size)
					(setq curr_x (+ curr_x dx))))
			(push coords_x curr_x)
			(++ fi))
		(defq coords_y (doubles) curr_y 0d fi 0)
		(times num_points
			(defq f (get-ubyte flags fi))
			(cond
				((bits? f +sfnt_point_y_short)
					(defq dy (n2d (get-ubyte byte_data idx)))
					(++ idx)
					(unless (bits? f +sfnt_point_y_same) (setq dy (neg dy)))
					(setq curr_y (+ curr_y dy)))
				((not (bits? f +sfnt_point_y_same))
					(defq dy (n2d (get-short-be byte_data idx)))
					(++ idx +short_size)
					(setq curr_y (+ curr_y dy))))
			(push coords_y curr_y)
			(++ fi))
		(defq start_idx 0)
		(each (lambda (end_idx)
				(push contours (map! (lambda (x y f)
						(list x y (bits? (code f) +sfnt_point_on_curve)))
					(list coords_x coords_y flags) start_idx (inc end_idx)))
				(setq start_idx (inc end_idx)))
			end_pts))
	contours)

(defun ttf-part (byte_data idx)
	; (ttf-part byte_data idx) -> (flags index arg1 arg2 scales end)
	;a part of a glyph made of others, its scales the four of the standard,
	;xscale scale01 scale10 yscale
	(defq flags (get-ushort-be byte_data (+ idx +sfnt_part_flags))
		index (get-ushort-be byte_data (+ idx +sfnt_part_glyph))
		idx (+ idx +sfnt_part_size) words (bits? flags +sfnt_placed_words)
		next (+ idx (if words +short_size +byte_size)))
	(bind '(arg1 arg2) (if (bits? flags +sfnt_placed_xy)
			(if words (list (get-short-be byte_data idx) (get-short-be byte_data next))
				(list (get-byte byte_data idx) (get-byte byte_data next)))
			(if words (list (get-ushort-be byte_data idx) (get-ushort-be byte_data next))
				(list (get-ubyte byte_data idx) (get-ubyte byte_data next)))))
	(setq idx (+ next (- next idx)))
	(defq held (map! (lambda ()
				(/ (n2d (get-short-be byte_data (+ idx (* (!) +short_size)))) +sfnt_2dot14))
			'() 0 (cond
				((bits? flags +sfnt_placed_scaled) 1)
				((bits? flags +sfnt_placed_scaled_xy) 2)
				((bits? flags +sfnt_placed_matrix) 4)
				(0))))
	(list flags index arg1 arg2
		(case (length held)
			(0 (list 1d 0d 0d 1d))
			(1 (list (first held) 0d 0d (first held)))
			(2 (list (first held) 0d 0d (second held)))
			(:t held))
		(+ idx (* (length held) +short_size))))

(defun ttf-place (placed part contours)
	; (ttf-place placed part contours) -> placed
	;the contours of a part put with those placed, scaled and then moved
	(enum-bind +ttf_part part flags arg1 arg2 (scales xx yx xy yy))
	(defq scaled (map (lambda (points)
				(map (lambda ((x y on_curve))
						(list (+ (* x xx) (* y xy)) (+ (* x yx) (* y yy)) on_curve))
					points))
			contours)
		dx 0d dy 0d)
	(cond
		((bits? flags +sfnt_placed_xy)
			(setq dx (n2d arg1) dy (n2d arg2))
			;how far is in the units of the part only if it says so, and does
			;not say the other as well
			(if (= (logand flags (const (bit-mask +sfnt_placed_offset_scaled +sfnt_placed_offset_unscaled)))
					+sfnt_placed_offset_scaled)
				(bind '(dx dy) (list (+ (* dx xx) (* dy xy)) (+ (* dx yx) (* dy yy))))))
		(:t (defq there (reduce (const cat) placed '()) here (reduce (const cat) scaled '()))
			(when (and (< arg1 (length there)) (< arg2 (length here)))
				(bind '((x0 y0 &ignore) (x1 y1 &ignore)) (list (elem-get there arg1) (elem-get here arg2)))
				(setq dx (- x0 x1) dy (- y0 y1)))))
	(each (lambda (points)
			(push placed (map (lambda ((x y on_curve)) (list (+ x dx) (+ y dy) on_curve)) points)))
		scaled)
	placed)

(defun ttf-parts (byte_data glyf_offset tables loc_format)
	; (ttf-parts byte_data glyf_offset tables loc_format) -> (((x y on_curve) ...) ...)
	;the contours of a glyph made of others, each of its parts placed as the
	;glyf table says, and theirs in them: those not done yet are a list, the
	;last the one in hand. A part that is one of those, a glyph in itself, is
	;passed over
	(defq out (list) parts 0
		open (list (list glyf_offset (+ glyf_offset +sfnt_glyph_size) out :nil)))
	(while (nempty? open)
		(defq glyph (last open))
		(bind '(& next contours placing) glyph)
		(cond
			((and next (< parts +ttf_parts_most))
				(++ parts)
				(defq part (ttf-part byte_data next))
				(enum-bind +ttf_part part flags index end)
				(elem-set glyph +ttf_open_next (if (bits? flags +sfnt_placed_more) end))
				(bind '(offset len) (get-ttf-glyph-offset-and-len byte_data tables loc_format index))
				(cond
					((or (= len 0) (some (# (= offset (first %0))) open)))
					((< (get-short-be byte_data (+ offset +sfnt_glyph_contours)) 0)
						(push open (list offset (+ offset +sfnt_glyph_size) (list) part)))
					((ttf-place contours part (ttf-contours byte_data offset)))))
			(:t (pop open)
				(if placing (ttf-place (elem-get (last open) +ttf_open_contours) placing contours)))))
	out)

(defun parse-ttf-glyph (byte_data glyf_offset len scale_factor tables loc_format)
	; (parse-ttf-glyph byte_data glyf_offset len scale_factor tables loc_format) -> glyph
	(defq min_x (n2d (get-short-be byte_data (+ glyf_offset +sfnt_glyph_x_min)))
		min_y (n2d (get-short-be byte_data (+ glyf_offset +sfnt_glyph_y_min)))
		max_x (n2d (get-short-be byte_data (+ glyf_offset +sfnt_glyph_x_max)))
		max_y (n2d (get-short-be byte_data (+ glyf_offset +sfnt_glyph_y_max)))
		neg_scale_factor (neg scale_factor) commands (list))
	(each (lambda (c_points)
			(defq c_num_points (length c_points) resolved_points (list))
			(if (third (first c_points))
				(setq resolved_points c_points)
				(defq first_on_idx (some (# (if (third %0) (!))) c_points))
				(if first_on_idx
					(setq resolved_points (cat (slice c_points first_on_idx -1) (slice c_points 0 first_on_idx)))
					(defq p0 (last c_points) pi 0)
					(times c_num_points
						(defq p1 (elem-get c_points pi)
							mx (* (+ (first p0) (first p1)) 0.5d)
							my (* (+ (second p0) (second p1)) 0.5d))
						(push resolved_points (list mx my :t) p1)
						(setq p0 p1)
						(++ pi))))
			(when (nempty? resolved_points)
				(push resolved_points (first resolved_points))
				(defq p0 (first resolved_points)
					p1x (* (- (first p0) min_x) scale_factor)
					p1y (* (second p0) neg_scale_factor))
				(push commands (list +font_element_move p1x p1y))
				(defq r_len (length resolved_points) ri 1)
				(while (< ri r_len)
					(defq p1 (elem-get resolved_points ri))
					(cond
						((third p1)
							(push commands (list +font_element_line (* (- (first p1) min_x) scale_factor) (* (second p1) neg_scale_factor)))
							(setq p0 p1)
							(++ ri))
						(:t
							(defq p2 (elem-get resolved_points (inc ri)))
							(if (third p2)
								(++ ri 2))
							(unless (third p2)
								(setq p2 (list (* (+ (first p1) (first p2)) 0.5d) (* (+ (second p1) (second p2)) 0.5d) :t))
								(++ ri))
							(defq p0x (* (- (first p0) min_x) scale_factor)
								p0y (* (second p0) neg_scale_factor)
								p1x (* (- (first p1) min_x) scale_factor)
								p1y (* (second p1) neg_scale_factor)
								p2x (* (- (first p2) min_x) scale_factor)
								p2y (* (second p2) neg_scale_factor))
							(if (and (= p0x p1x) (= p0y p1y) (= p1x p2x) (= p1y p2y))
								(push commands (list +font_element_line p2x p2y))
								(push commands (list +font_element_quad p1x p1y p2x p2y)))
							(setq p0 p2))))))
		(if (< (get-short-be byte_data (+ glyf_offset +sfnt_glyph_contours)) 0)
			(ttf-parts byte_data glyf_offset tables loc_format)
			(ttf-contours byte_data glyf_offset)))
	;y is the other way up here, the most of it the least
	(scatter (Lmap) :advance 0d :min_x 0d :max_x (* (- max_x min_x) scale_factor)
		:min_y (* max_y neg_scale_factor) :max_y (* min_y neg_scale_factor) :commands commands))

(defun cell-full (cell ascent descent)
	; (cell-full cell ascent descent) -> glyph_db
	;a glyph that is all of a cell
	(defq top (neg ascent))
	(scatter (Lmap) :min_x 0d :max_x cell :min_y top :max_y descent :commands (list
		(list +font_element_move 0d top) (list +font_element_line cell top)
		(list +font_element_line cell descent) (list +font_element_line 0d descent) (list +font_element_line 0d top))))

(defun glyph-to-cell (glyph_db left advance cell)
	; (glyph-to-cell glyph_db left advance cell) -> glyph_db
	;a glyph that meets its neighbours, put back where it is in its cell, as wide as
	;the cell is: any other begins at its own left edge, and is as wide as it is drawn
	(defq across (/ cell advance))
	(each (lambda (command)
			(each! (# (if (= (logand (!) 1) 1) (elem-set command (!) (* (+ %0 left) across)))) (list command) 1))
		(. glyph_db :find :commands))
	(scatter glyph_db :min_x 0d :max_x cell))

;;;;;;;;;;;;;;;;;;
; otf/ttf compiler
;;;;;;;;;;;;;;;;;;

(defun get-cff-offset (byte_data idx size)
	(cond
		((= size 1) (get-ubyte byte_data idx))
		((= size 2) (get-ushort-be byte_data idx))
		((= size 3) (+ (<< (get-ubyte byte_data idx) 16) (get-ushort-be byte_data (inc idx))))
		((get-uint-be byte_data idx))))

(defun get-cff-index-end (byte_data idx)
	(defq count (get-ushort-be byte_data (+ idx +cff_index_count)))
	(cond
		((= count 0) (+ idx +short_size))
		(:t (defq off_size (get-ubyte byte_data (+ idx +cff_index_offset_size))
				last_off_addr (+ idx +cff_index_size (* count off_size))
				last_off (get-cff-offset byte_data last_off_addr off_size))
			(+ last_off_addr off_size last_off -1))))

(defun get-cff-index-item (byte_data idx i)
	(defq count (get-ushort-be byte_data (+ idx +cff_index_count)))
	(cond
		((and (> count 0) (< i count))
			(defq off_size (get-ubyte byte_data (+ idx +cff_index_offset_size))
				off_addr (+ idx +cff_index_size (* i off_size))
				o1 (get-cff-offset byte_data off_addr off_size)
				o2 (get-cff-offset byte_data (+ off_addr off_size) off_size)
				data_start (+ idx +cff_index_size (* (inc count) off_size) -1))
			(list (+ data_start o1) (- o2 o1)))
		((list 0 0))))

(defun get-cff-charstrings-offset (byte_data dict_addr dict_len)
	(defq idx dict_addr end (+ dict_addr dict_len) stack (list) res 0)
	(while (< idx end)
		(defq b (get-ubyte byte_data idx))
		(cond
			((<= 32 b 246)
				(push stack (- b 139))
				(++ idx))
			((<= 247 b 250)
				(push stack (+ (* (- b 247) 256) (get-ubyte byte_data (inc idx)) 108))
				(++ idx 2))
			((<= 251 b 254)
				(push stack (- (neg (* (- b 251) 256)) (get-ubyte byte_data (inc idx)) 108))
				(++ idx 2))
			((= b 28)
				(push stack (get-short-be byte_data (inc idx)))
				(++ idx 3))
			((= b 29)
				(push stack (get-int-be byte_data (inc idx)))
				(++ idx 5))
			((= b 30)
				(++ idx)
				(while (and (< idx end) (/= (logand (get-ubyte byte_data idx) 0xf) 0xf))
					(++ idx))
				(++ idx))
			((= b 12)
				(setq idx (+ idx 2) stack (clear stack)))
			(:t (if (= b 17)
					(setq res (pop stack) idx end)
					(clear stack))
				(++ idx))))
	res)

(defun push-curveto (x1 y1 x2 y2 x3 y3)
	(if (and (= cx x1) (= cy y1) (= x2 x3) (= y2 y3))
		(push commands (list +font_element_line (* x3 r_scale) (* y3 r_scale)))
		(push commands (list +font_element_curve (* x1 r_scale) (* y1 r_scale)
				(* x2 r_scale) (* y2 r_scale)
				(* x3 r_scale) (* y3 r_scale)))))

(defun cff-lines (deltas)
	;a line for each two, how far on it goes, across and up
	(each (lambda ((dx dy))
			(++ cx dx) (-- cy dy)
			(push commands (list +font_element_line (* cx r_scale) (* cy r_scale))))
		(partition deltas 2)))

(defun cff-curves (deltas)
	;a curve for each six, each of its points from the one before
	(each (lambda ((dxa dya dxb dyb dxc dyc))
			(defq x1 (+ cx dxa) y1 (- cy dya)
				x2 (+ x1 dxb) y2 (- y1 dyb)
				x3 (+ x2 dxc) y3 (- y2 dyc))
			(push-curveto x1 y1 x2 y2 x3 y3)
			(setq cx x3 cy y3))
		(partition deltas 6)))

(defun cff-escape (op)
	;an operator of two bytes, by the second. A flex is always its two
	;curves, however small, and the rest are sums of what is on the stack
	(case op
		(+cff_escape_hflex
			(bind '(dx1 dx2 dy2 dx3 dx4 dx5 dx6) stack)
			(cff-curves (list dx1 0d dx2 dy2 dx3 0d
				dx4 0d dx5 (neg dy2) dx6 0d))
			(clear stack))
		(+cff_escape_flex
			;the last is the depth it may be drawn flat at
			(cff-curves (most stack))
			(clear stack))
		(+cff_escape_hflex1
			(bind '(dx1 dy1 dx2 dy2 dx3 dx4 dx5 dy5 dx6) stack)
			(cff-curves (list dx1 dy1 dx2 dy2 dx3 0d
				dx4 0d dx5 dy5 dx6 (neg (+ dy1 dy2 dy5))))
			(clear stack))
		(+cff_escape_flex1
			;the last is how far on it goes the way it has gone the most, and
			;it ends level with its start the other way
			(bind '(dx1 dy1 dx2 dy2 dx3 dy3 dx4 dy4 dx5 dy5 d6) stack)
			(defq dx (+ dx1 dx2 dx3 dx4 dx5) dy (+ dy1 dy2 dy3 dy4 dy5))
			(cff-curves (cat (most stack)
				(if (> (abs dx) (abs dy)) (list d6 (neg dy)) (list (neg dx) d6))))
			(clear stack))
		(+cff_escape_abs (push stack (abs (pop stack))))
		(+cff_escape_neg (push stack (neg (pop stack))))
		(+cff_escape_sqrt (push stack (sqrt (pop stack))))
		(+cff_escape_add (push stack (+ (pop stack) (pop stack))))
		(+cff_escape_mul (push stack (* (pop stack) (pop stack))))
		(+cff_escape_sub
			(defq n2 (pop stack) n1 (pop stack))
			(push stack (- n1 n2)))
		(+cff_escape_div
			(defq n2 (pop stack) n1 (pop stack))
			(push stack (/ n1 n2)))
		(+cff_escape_eq
			(push stack (if (= (pop stack) (pop stack)) 1d 0d)))
		(+cff_escape_not
			(push stack (if (= (pop stack) 0d) 1d 0d)))
		(+cff_escape_and
			(defq n2 (pop stack) n1 (pop stack))
			(push stack (if (or (= n1 0d) (= n2 0d)) 0d 1d)))
		(+cff_escape_or
			(defq n2 (pop stack) n1 (pop stack))
			(push stack (if (= n1 n2 0d) 0d 1d)))
		(+cff_escape_ifelse
			(defq v2 (pop stack) v1 (pop stack) s2 (pop stack) s1 (pop stack))
			(push stack (if (<= v1 v2) s1 s2)))
		;over 0 and up to 1, and the same each time the font is made
		(+cff_escape_random (push stack 1d))
		(+cff_escape_put
			(defq i (n2i (pop stack)))
			(pinsert store i (pop stack)))
		(+cff_escape_get
			(push stack (ifn (pfind store (n2i (pop stack))) 0d)))
		(+cff_escape_drop (pop stack))
		(+cff_escape_dup (push stack (last stack)))
		(+cff_escape_exch
			(defq n2 (pop stack) n1 (pop stack))
			(push stack n2 n1))
		(+cff_escape_index
			(defq i (max 0 (n2i (pop stack))))
			(push stack (elem-get stack (- (length stack) i 1))))
		(+cff_escape_roll
			(defq turn (n2i (pop stack)) n (n2i (pop stack)) end (length stack) at (- end n))
			(when (> n 0)
				;the last few of the n go before the rest of them
				(defq from (- end (% (+ (% turn n) n) n)))
				(setq stack (splice stack stack (nums 0 at from end at from)))))
		;one that is no more, of no numbers
		(+cff_escape_dotsection)
		(:t (clear stack))))

(defun parse-cff-glyph (byte_data g_offset len scale_factor)
	(defq idx g_offset end (+ g_offset len)
		cx 0d cy 0d commands (list) stack (list)
		r_scale (n2d scale_factor) num_stems 0 store (pmap))
	(while (< idx end)
		(defq b (get-ubyte byte_data idx))
		(cond
			((<= 32 b 246)
				(push stack (n2d (- b 139)))
				(++ idx))
			((<= 247 b 250)
				(push stack (n2d (+ (* (- b 247) 256) (get-ubyte byte_data (inc idx)) 108)))
				(++ idx 2))
			((<= 251 b 254)
				(push stack (n2d (- (neg (* (- b 251) 256)) (get-ubyte byte_data (inc idx)) 108)))
				(++ idx 2))
			((= b 28)
				(push stack (n2d (get-short-be byte_data (inc idx))))
				(++ idx 3))
			((= b 255)
				(push stack (/ (n2d (get-int-be byte_data (inc idx))) +cff_fixed))
				(++ idx 5))
			((= b +cff_op_escape)
				(cff-escape (get-ubyte byte_data (inc idx)))
				(++ idx 2))
			(:t (++ idx)
				(case b
					((+cff_op_hstem +cff_op_vstem +cff_op_hstemhm +cff_op_vstemhm)
						(++ num_stems (/ (length stack) 2)))
					((+cff_op_hintmask +cff_op_cntrmask)
						(++ num_stems (/ (length stack) 2))
						(++ idx (/ (+ num_stems 7) 8)))
					((+cff_op_vmoveto +cff_op_rmoveto +cff_op_hmoveto)
						(defq expected_args (if (= b +cff_op_rmoveto) 2 1))
						(if (> (length stack) expected_args) (setq stack (rest stack)))
						(cond
							((= b +cff_op_vmoveto) (bind '(dy) stack) (-- cy dy))
							((= b +cff_op_hmoveto) (bind '(dx) stack) (++ cx dx))
							((bind '(dx dy) stack) (++ cx dx) (-- cy dy)))
						(push commands (list +font_element_move (* cx r_scale) (* cy r_scale))))
					(+cff_op_rlineto (cff-lines stack))
					((+cff_op_hlineto +cff_op_vlineto)
						(defq horiz (= b +cff_op_hlineto))
						(each (lambda (val)
								(if horiz (++ cx val) (-- cy val))
								(push commands (list +font_element_line (* cx r_scale) (* cy r_scale)))
								(setq horiz (not horiz))) stack))
					(+cff_op_rrcurveto (cff-curves stack))
					((+cff_op_vvcurveto +cff_op_hhcurveto)
						;each starts and ends the one way, but the first may be
						;given how far it starts the other
						(defq odd_one (odd? (length stack)) other (if odd_one (first stack) 0d))
						(each (lambda ((da dxb dyb dc))
								(cff-curves (if (= b +cff_op_hhcurveto)
									(list da other dxb dyb dc 0d)
									(list other da dxb dyb 0d dc)))
								(setq other 0d))
							(partition (if odd_one (rest stack) stack) 4)))
					((+cff_op_vhcurveto +cff_op_hvcurveto)
						(defq h (= b +cff_op_hvcurveto) i 0 sp (length stack))
						(while (< (+ i 3) sp)
							(defq x1 0d y1 0d x2 0d y2 0d x3 0d y3 0d
								extra (if (= (- sp i) 5) (elem-get stack (+ i 4)) 0d))
							(cond
								(h	(setq x1 (+ cx (elem-get stack i))
										y1 cy
										x2 (+ x1 (elem-get stack (+ i 1)))
										y2 (- y1 (elem-get stack (+ i 2)))
										y3 (- y2 (elem-get stack (+ i 3)))
										x3 (+ x2 extra)))
								(:t (setq x1 cx
										y1 (- cy (elem-get stack i))
										x2 (+ x1 (elem-get stack (+ i 1)))
										y2 (- y1 (elem-get stack (+ i 2)))
										x3 (+ x2 (elem-get stack (+ i 3)))
										y3 (- y2 extra))))
							(push-curveto x1 y1 x2 y2 x3 y3)
							(setq cx x3 cy y3
								h (not h)
								i (+ i (if (= (- sp i) 5) 5 4)))))
					(+cff_op_rcurveline
						;curves, and the last two a line
						(cff-curves (slice stack 0 -3))
						(cff-lines (slice stack -3 -1)))
					(+cff_op_rlinecurve
						;lines, and the last six a curve
						(cff-lines (slice stack 0 -7))
						(cff-curves (slice stack -7 -1)))
					(+cff_op_endchar (setq idx end)))
				(setq stack (clear stack)))))
	(bind '(min_x min_y max_x max_y) (commands-bounds commands))
	(when (nempty? commands)
		(each (lambda (cmd)
				(defq type (first cmd))
				(cond
					((= type +font_element_curve)
						(elem-set cmd +command_x1 (- (elem-get cmd +command_x1) min_x))
						(elem-set cmd +command_x2 (- (elem-get cmd +command_x2) min_x))
						(elem-set cmd +command_x3 (- (elem-get cmd +command_x3) min_x)))
					((= type +font_element_quad)
						(elem-set cmd +command_x1 (- (elem-get cmd +command_x1) min_x))
						(elem-set cmd +command_x2 (- (elem-get cmd +command_x2) min_x)))
					(:t (elem-set cmd +command_x1 (- (elem-get cmd +command_x1) min_x))))) commands)
		(setq max_x (- max_x min_x) min_x 0d))
	(scatter (Lmap) :advance 0d :min_x min_x :max_x max_x
		:min_y min_y :max_y max_y :commands commands))

(defun ttf-advance (byte_data tables num_h_metrics g_index)
	; (ttf-advance byte_data tables num_h_metrics g_index) -> num
	;how far a glyph moves on, those past the last of the table as it does
	(get-ushort-be byte_data (+ (first (. tables :find "hmtx")) (* (min g_index (dec num_h_metrics)) +sfnt_metric_size))))

(defun build-page (pstart pend)
	(defq glyphs (list) c pstart)
	(while (<= c pend)
		(defq g_index (get-otf-glyph-index byte_data tables c))
		(cond
			((> g_index 0)
				(defq glyph_db :nil)
				(cond
					(is_cff
						(when (defq cff_item (get-cff-index-item byte_data charstrings_idx g_index))
							(bind '(g_offset g_len) cff_item)
							(and (> g_offset 0) (> g_len 0)
								(setq glyph_db (parse-cff-glyph byte_data g_offset g_len scale_factor)))))
					(:t (bind '(g_offset g_len) (get-ttf-glyph-offset-and-len byte_data tables index_to_loc_format g_index))
						(and (> g_offset 0) (> g_len 0)
							(setq glyph_db (parse-ttf-glyph byte_data g_offset g_len scale_factor tables index_to_loc_format))
							(cond
								((= c +cell_full)
									(setq glyph_db (cell-full (* (+ ascent descent) +cell_ratio) ascent descent)))
								((<= +cell_first c +cell_last)
									(glyph-to-cell glyph_db
										(* (n2d (get-short-be byte_data (+ g_offset +sfnt_glyph_x_min))) scale_factor)
										(* (n2d (ttf-advance byte_data tables num_h_metrics g_index)) scale_factor)
										(* (+ ascent descent) +cell_ratio)))))))
				(unless glyph_db
					(setq glyph_db (scatter (Lmap)
							:min_x 0d :max_x 0d :min_y 0d :max_y 0d :commands (list))))
				(. glyph_db :insert :char_code c)
				(. glyph_db :insert :advance (- (. glyph_db :find :max_x) (. glyph_db :find :min_x)))
				(push glyphs glyph_db))
			(:t (push glyphs (scatter (Lmap) :char_code c :offset 0 :advance 0d
						:min_x 0d :max_x 0d :min_y 0d :max_y 0d :commands (list)))))
		(++ c))
	(scatter (Lmap) :start pstart :end pend :glyphs glyphs))

(defun load-otf-ttf-buf (byte_data file)
	(defq otf_db (parse-otf-tables byte_data)
		version (. otf_db :find :version)
		tables (. otf_db :find :tables)
		head_tbl (. tables :find "head"))
	; read basic metrics
	(defq units_per_em (n2d (get-otf-head byte_data tables)))
	(bind '(ascender descender num_h_metrics) (get-otf-hhea byte_data tables))
	(defq num_glyphs (get-otf-maxp byte_data tables)
		scale_factor (/ 1d units_per_em)
		ascent (* (n2d ascender) scale_factor)
		descent (neg (* (n2d descender) scale_factor))
		xkern (* (+ ascent descent) 0.0625d)
		is_cff (eql version +sfnt_cff)
		index_to_loc_format (if is_cff +sfnt_loca_short (get-ushort-be byte_data (+ (if head_tbl (first head_tbl) 0) +sfnt_head_loca_format))))
	; if cff, locate the charstrings index
	(defq charstrings_idx :nil)
	(when is_cff
		(when (defq tbl (. tables :find "CFF "))
			(bind '(cff_offset cff_len) tbl)
			(defq hdr_size (get-ubyte byte_data (+ cff_offset +cff_header_size))
				name_idx (+ cff_offset hdr_size)
				top_dict_idx (get-cff-index-end byte_data name_idx))
			(bind '(top_dict_addr top_dict_len) (get-cff-index-item byte_data top_dict_idx 0))
			(setq charstrings_idx (+ cff_offset (get-cff-charstrings-offset byte_data top_dict_addr top_dict_len)))))
	(defq active_chars (list))
	(when (defq tbl_info (. tables :find "cmap"))
		(bind '(tbl_offset tbl_len) tbl_info)
		(when (> tbl_len 0)
			(when (defq subtable_offset (cmap-subtable byte_data tbl_offset))
				(defq format (get-ushort-be byte_data (+ subtable_offset +sfnt_segments_format)))
				(when (= format +sfnt_cmap_segments)
					(defq seg_count (/ (get-ushort-be byte_data (+ subtable_offset +sfnt_segments_count_x2)) 2)
						end_count_offset (+ subtable_offset +sfnt_segments_size) seg_idx 0
						start_count_offset (+ end_count_offset (* seg_count +short_size) +short_size))
					(times (dec seg_count)
						(defq start (get-ushort-be byte_data (+ start_count_offset (* seg_idx +short_size))))
						(defq end (get-ushort-be byte_data (+ end_count_offset (* seg_idx +short_size))))
						(when (and (< start 0xf900) (<= start end))
							(defq end (min 0xf8ff end)
								c (max 32 start))
							(while (<= c end)
								(when (or (empty? opt_r) (some (lambda ((s e)) (<= s c e)) opt_r))
									(defq g_index (get-otf-glyph-index byte_data tables c))
									(when (> g_index 0)
										(defq g_len 0)
										(if is_cff
											(when (defq cff_item (get-cff-index-item byte_data charstrings_idx g_index))
												(setq g_len (second cff_item)))
											(bind '(& g_len) (get-ttf-glyph-offset-and-len byte_data tables index_to_loc_format g_index)))
										(when (> g_len 0)
											(push active_chars c))))
								(++ c)))
						(++ seg_idx))))))
	(defq pages (list))
	(when (nempty? active_chars)
		(defq pstart (first active_chars) pend pstart index 1)
		(while (< index (length active_chars))
			(defq c (elem-get active_chars index))
			(cond
				((= c (inc pend))
					(setq pend c))
				(:t (push pages (build-page pstart pend))
					(setq pstart c pend c)))
			(++ index))
		(push pages (build-page pstart pend)))
	(scatter (Lmap) :file file :type "CTF"
		:ascent ascent :descent descent :xkern xkern :pages pages))

(defun load-otf-ttf (file)
	(when (defq byte_data (load file))
		(scatter (load-otf-ttf-buf byte_data file) :file file)))

;;;;;;;;;;;;
; ctf parser
;;;;;;;;;;;;

(defun load-ctf-buf (byte_data)
	(defq ascent (/ (n2d (get-short byte_data +font_data_ascent)) 8192d)
		descent (/ (n2d (get-short byte_data +font_data_descent)) 8192d)
		xkern (/ (n2d (get-short byte_data +font_data_xkern)) 8192d)
		pages (list) pages_info (list)
		ofset +font_data_size)
	(defq font_db (scatter (Lmap) :file :nil :type "CTF"
			:ascent ascent :descent descent :xkern xkern)
		running :t)
	(while running
		(defq p_end (get-ushort byte_data ofset))
		(++ ofset +short_size)
		(cond
			((or (= p_end 0) (= p_end 0xffff))
				(setq running :nil))
			(:t (defq p_start (get-ushort byte_data ofset)
					count (inc (- p_end p_start))
					offsets (list))
				(++ ofset +short_size)
				(times count
					(push offsets (get-uint byte_data ofset))
					(++ ofset +int_size))
				(push pages_info (list p_start p_end offsets)))))
	(defq active_glyphs (list))
	(each (lambda (page_db)
			(bind '(start end offsets) page_db)
			(defq c start)
			(each (lambda (glyph_offset)
					(when (or (empty? opt_r) (some (lambda ((s e)) (<= s c e)) opt_r))
						(defq width (/ (n2d (get-short byte_data (+ glyph_offset +font_path_width))) 8192d)
							len (get-uint byte_data (+ glyph_offset +font_path_plen))
							klen (get-uint byte_data (+ glyph_offset +font_path_klen))
							commands (list)
							kerns (list)
							g_offset (+ glyph_offset +font_path_size)
							k_offset (+ glyph_offset +font_path_size len))
						(times klen
							(push kerns (list (get-ushort byte_data (+ k_offset +font_kern_code))
									(/ (n2d (get-short byte_data (+ k_offset +font_kern_xkern))) 8192d)))
							(++ k_offset +font_kern_size))
						(when (> len 0)
							(defq end_g_offset (+ g_offset len))
							(while (< g_offset end_g_offset)
								(defq type (get-short byte_data (+ g_offset +font_path_element_type)))
								(cond
									((or (= type +font_element_move) (= type +font_element_line))
										(defq rx (/ (n2d (get-short byte_data (+ g_offset +font_line_element_x))) 8192d)
											ry (/ (n2d (get-short byte_data (+ g_offset +font_line_element_y))) 8192d))
										(++ g_offset +font_line_element_size)
										(push commands (list type rx ry)))
									((= type +font_element_curve)
										(defq rx1 (/ (n2d (get-short byte_data (+ g_offset +font_line_element_x))) 8192d)
											ry1 (/ (n2d (get-short byte_data (+ g_offset +font_line_element_y))) 8192d)
											rx2 (/ (n2d (get-short byte_data (+ g_offset +font_quad_element_x1))) 8192d)
											ry2 (/ (n2d (get-short byte_data (+ g_offset +font_quad_element_y1))) 8192d)
											rx (/ (n2d (get-short byte_data (+ g_offset +font_curve_element_x2))) 8192d)
											ry (/ (n2d (get-short byte_data (+ g_offset +font_curve_element_y2))) 8192d))
										(++ g_offset +font_curve_element_size)
										(push commands (list type rx1 ry1 rx2 ry2 rx ry)))
									((= type +font_element_quad)
										(defq rx1 (/ (n2d (get-short byte_data (+ g_offset +font_line_element_x))) 8192d)
											ry1 (/ (n2d (get-short byte_data (+ g_offset +font_line_element_y))) 8192d)
											rx (/ (n2d (get-short byte_data (+ g_offset +font_quad_element_x1))) 8192d)
											ry (/ (n2d (get-short byte_data (+ g_offset +font_quad_element_y1))) 8192d))
										(++ g_offset +font_quad_element_size)
										(push commands (list type rx1 ry1 rx ry)))
									;what no element is, of a file that is damaged, passed over
									(:t (++ g_offset +font_path_element_size))))
							(bind '(min_x min_y max_x max_y) (commands-bounds commands))
							(push active_glyphs (scatter (Lmap)
									:char_code c :offset glyph_offset :advance width
									:min_x min_x :max_x max_x :min_y min_y :max_y max_y
									:commands commands :kerns kerns))))
					(++ c))
				offsets))
		pages_info)
	(defq pages (list))
	(when (nempty? active_glyphs)
		(sort active_glyphs (# (- (. %0 :find :char_code) (. %1 :find :char_code))))
		(defq first_g (first active_glyphs)
			pstart (. first_g :find :char_code) pend pstart
			page_glyphs (list first_g) index 1)
		(while (< index (length active_glyphs))
			(defq glyph_db (elem-get active_glyphs index)
				c (. glyph_db :find :char_code))
			(cond
				((= c (inc pend))
					(setq pend c)
					(push page_glyphs glyph_db))
				(:t (push pages (scatter (Lmap) :start pstart :end pend :glyphs page_glyphs))
					(setq pstart c pend c page_glyphs (list glyph_db))))
			(++ index))
		(push pages (scatter (Lmap) :start pstart :end pend :glyphs page_glyphs)))
	(scatter font_db :pages pages))

(defun load-ctf (file)
	(when (defq byte_data (load file))
		(scatter (load-ctf-buf byte_data) :file file)))

;;;;;;;;;;;;;;;;;;;;
; writer and printer
;;;;;;;;;;;;;;;;;;;;

(defun write-ctf (font_db file)
	(when (and font_db (defq stream (file-stream file +file_open_write)))
		(defq ascent (. font_db :find :ascent)
			descent (. font_db :find :descent)
			xkern (or (. font_db :find :xkern) (neg descent))
			pages (. font_db :find :pages))
		(sort pages (# (- (. %0 :find :start) (. %1 :find :start))))
		; write header (3.13 format shorts + dynamic padding to align to +font_data_size boundary)
		(write-char stream (n2i (* ascent 8192d)) +short_size)
		(write-char stream (n2i (* descent 8192d)) +short_size)
		(write-char stream (n2i (* xkern 8192d)) +short_size)
		(times (- +font_data_size (+ +font_data_xkern +short_size))
			(write-char stream 0 +byte_size))
		; calculate glyph offsets with natural 4-byte alignment padding
		(defq current_offset +font_data_size)
		(each (lambda (page_db)
				(defq start (. page_db :find :start) end (. page_db :find :end)
					count (inc (- end start)))
				(setq current_offset (+ current_offset +font_page_size (* count +int_size))))
			pages)
		; add bytes for the sentinel (0)
		(++ current_offset +int_size)
		; write the page tables and populate the offsets
		(each (lambda (page_db)
				(write-char stream (. page_db :find :end) +short_size)
				(write-char stream (. page_db :find :start) +short_size)
				(each (lambda (glyph_db)
						(defq plen 0
							kerns (or (. glyph_db :find :kerns) '())
							klen (length kerns))
						(each (lambda (cmd)
								(defq type (first cmd))
								(cond
									((= type +font_element_curve) (++ plen +font_curve_element_size))
									((= type +font_element_quad) (++ plen +font_quad_element_size))
									((++ plen +font_line_element_size))))
							(. glyph_db :find :commands))
						(. glyph_db :insert :offset current_offset)
						(defq glyph_size (+ +font_path_size plen (* klen +font_kern_size)))
						(write-char stream current_offset +int_size)
						(setq current_offset (+ current_offset (align glyph_size +int_size))))
					(. page_db :find :glyphs)))
			pages)
		; write sentinel
		(write-char stream 0 +int_size)
		; write the glyph data
		(each (lambda (page_db)
				(each (lambda (glyph_db)
						(defq c (. glyph_db :find :char_code)
							width (. glyph_db :find :advance)
							commands (. glyph_db :find :commands)
							kerns (or (. glyph_db :find :kerns) '())
							klen (length kerns)
							plen 0)
						(each (lambda (cmd)
								(defq type (first cmd))
								(cond
									((= type +font_element_curve) (++ plen +font_curve_element_size))
									((= type +font_element_quad) (++ plen +font_quad_element_size))
									((++ plen +font_line_element_size))))
							commands)
						(write-char stream c +short_size)
						(write-char stream (n2i (* width 8192d)) +short_size)
						(write-char stream plen +int_size)
						(write-char stream klen +int_size)
						(each (lambda ((type &rest args))
								(write-char stream type +short_size)
								(cond
									((= type +font_element_curve)
										(bind '(x1 y1 x2 y2 x3 y3) args)
										(write-char stream (n2i (* x1 8192d)) +short_size)
										(write-char stream (n2i (* y1 8192d)) +short_size)
										(write-char stream (n2i (* x2 8192d)) +short_size)
										(write-char stream (n2i (* y2 8192d)) +short_size)
										(write-char stream (n2i (* x3 8192d)) +short_size)
										(write-char stream (n2i (* y3 8192d)) +short_size))
									((= type +font_element_quad)
										(bind '(x1 y1 x2 y2) args)
										(write-char stream (n2i (* x1 8192d)) +short_size)
										(write-char stream (n2i (* y1 8192d)) +short_size)
										(write-char stream (n2i (* x2 8192d)) +short_size)
										(write-char stream (n2i (* y2 8192d)) +short_size))
									(:t (bind '(x y) args)
										(write-char stream (n2i (* x 8192d)) +short_size)
										(write-char stream (n2i (* y 8192d)) +short_size))))
							commands)
						(each (lambda ((c2 adj))
								(write-char stream c2 +short_size)
								(write-char stream (n2i (* adj 8192d)) +short_size))
							kerns)
						; pad this glyph to ensure the next glyph begins on a 4-byte boundary
						(defq written_size (+ +font_path_size plen (* klen +font_kern_size))
							aligned_size (align written_size +int_size))
						(times (- aligned_size written_size)
							(write-char stream 0 +byte_size)))
					(. page_db :find :glyphs)))
			pages)
		(stream-flush stream)
		(setq stream :nil)
		:t))

(defun print-font (font_db verbosity)
	(when font_db
		(if (> verbosity 0) (generate-optical-kerning font_db))
		(print "File: " (. font_db :find :file))
		(print "\tType: " (. font_db :find :type) " (ChrysaLisp Vector Font)")
		(print "\tAscent: " (format-double (. font_db :find :ascent)))
		(print "\tDescent: " (format-double (. font_db :find :descent)))
		(print "\tDefault Kern: " (format-double (. font_db :find :xkern)))
		(defq pages (. font_db :find :pages) total_glyphs 0)
		(each (lambda (page_db)
				(defq glyphs (. page_db :find :glyphs))
				(setq total_glyphs (+ total_glyphs (length glyphs))))
			pages)
		(print "\tTotal Pages: " (length pages))
		(each (lambda (page_db)
				(defq start (. page_db :find :start) end (. page_db :find :end)
					glyphs (. page_db :find :glyphs) count (length glyphs))
				(print "\tPage Range: " start " - " end " (Glyphs: " count ")")
				(when (> verbosity 0)
					(each (lambda (glyph_db)
							(defq c (. glyph_db :find :char_code)
								ofset (. glyph_db :find :offset)
								width (. glyph_db :find :advance)
								min_x (. glyph_db :find :min_x)
								min_y (. glyph_db :find :min_y)
								max_x (. glyph_db :find :max_x)
								max_y (. glyph_db :find :max_y)
								commands (. glyph_db :find :commands)
								kerns (or (. glyph_db :find :kerns) '()))
							(defq g_width (- max_x min_x) g_height (- max_y min_y)
								char_str (if (<= 32 c 126) (cat "'" (char c) "'") "?"))
							(print "\t\tGlyph " char_str " (" c "): Offset: " ofset
								"\n\t\t\tAdvance: " (format-double width)
								"\n\t\t\tBounds: [" (format-double min_x) ", " (format-double min_y) "]"
								" to [" (format-double max_x) ", " (format-double max_y) "]"
								"\n\t\t\tSize: " (format-double g_width) " x " (format-double g_height))
							(when (and (> verbosity 0) (nempty? kerns))
								(print "\t\t\tKerning Pairs:")
								(each (lambda ((c2 adj))
										(print "\t\t\t\t" (if (<= 32 c2 126) (cat "'" (char c2) "'") (str c2)) " : " (format-double adj)))
									(sort (cat kerns) (# (- (first %0) (first %1))))))
							(when (and (> verbosity 1) (nempty? commands))
								(print "\t\t\tCommands:")
								(each (lambda ((type &rest args))
										(cond
											((= type +font_element_move)
												(bind '(x y) args)
												(print "\t\t\t\tMoveto: [" (format-double x) ", " (format-double y) "]"))
											((= type +font_element_line)
												(bind '(x y) args)
												(print "\t\t\t\tLineto: [" (format-double x) ", " (format-double y) "]"))
											((= type +font_element_curve)
												(bind '(x1 y1 x2 y2 x3 y3) args)
												(print "\t\t\t\tCurveto: [" (format-double x1) ", " (format-double y1) "]"
													" (Control: [" (format-double x2) ", " (format-double y2) "],"
													" [" (format-double x3) ", " (format-double y3) "])"))
											((= type +font_element_quad)
												(bind '(x1 y1 x2 y2) args)
												(print "\t\t\t\tQuadto: [" (format-double x1) ", " (format-double y1) "]"
													" (Control: [" (format-double x2) ", " (format-double y2) "])"))))
									commands)))
						glyphs)))
			pages)
		(print "\tTotal Glyphs: " total_glyphs)
		(print)))

(defun process-otf-ttf (file type verbosity)
	(cond
		((defq byte_data (load file))
			(defq otf_db (parse-otf-tables byte_data)
				version (. otf_db :find :version)
				tables (. otf_db :find :tables))
			(print "File: " file)
			(print "\tType: " type " (OpenType/TrueType Font)")
			(print "\tVersion: " (long-to-hex-str version))
			; read and print naming information
			(defq family_name (get-otf-name byte_data tables +sfnt_name_id_family)
				subfamily_name (get-otf-name byte_data tables +sfnt_name_id_subfamily)
				full_name (get-otf-name byte_data tables +sfnt_name_id_full)
				ps_name (get-otf-name byte_data tables +sfnt_name_id_postscript))
			(if family_name (print "\tFamily: " family_name))
			(if subfamily_name (print "\tSubfamily: " subfamily_name))
			(if full_name (print "\tFull Name: " full_name))
			(if ps_name (print "\tPostScript Name: " ps_name))
			; read and print metrics
			(defq units_per_em (n2d (get-otf-head byte_data tables)))
			(bind '(ascender descender num_h_metrics) (get-otf-hhea byte_data tables))
			(defq num_glyphs (get-otf-maxp byte_data tables)
				scale_factor (/ 1d units_per_em)
				ascent (* (n2d ascender) scale_factor)
				descent (neg (* (n2d descender) scale_factor)))
			(print "\tUnitsPerEm: " (format-double units_per_em))
			(print "\tAscender: " ascender " (" (format-double ascent) ")")
			(print "\tDescender: " descender " (" (format-double descent) ")")
			(print "\tNumGlyphs: " num_glyphs)
			(print "\tNumberOfHMetrics: " num_h_metrics)
			(when (> verbosity 0)
				(print "\tTables:")
				(. tables :each (lambda (tag info)
						(bind '(ofset len) info)
						(print "\t\t" tag " (Offset: " ofset ", Length: " len ")"))))
			(print))
		(:t (print "Error: Cannot open font file " file))))

(defun process-file (file verbosity)
	(cond
		((ends-with ".ctf" file)
			(if (defq font_db (load-ctf file))
				(print-font font_db verbosity)
				(print "Error: Cannot open font file " file)))
		((or (ends-with ".otf" file) (ends-with ".ttf" file))
			(process-otf-ttf file (if (ends-with ".otf" file) "OTF" "TTF") verbosity)
			(when (> verbosity 0)
				(print-font (load-otf-ttf file) verbosity)))
		(:t (print "Error: Unsupported font file format " file)
			(print))))

;its glyphs one after another from code, one page, the kerning to be made
;again for the new codes. Chris, of the chess font: "gaps between the codes
;that are used"
(defun pack-glyphs (font_db code)
	; (pack-glyphs font_db code) -> font_db
	(defq glyphs (list))
	(each (lambda (page_db) (each (# (push glyphs %0)) (. page_db :find :glyphs)))
		(. font_db :find :pages))
	(sort glyphs (# (- (. %0 :find :char_code) (. %1 :find :char_code))))
	(each (lambda (glyph_db)
			(. glyph_db :insert :char_code (+ code (!)))
			(. glyph_db :insert :kerns (list)))
		glyphs)
	(scatter font_db :pages (list (scatter (Lmap) :start code :end (+ code (length glyphs) -1) :glyphs glyphs))))

(defun work (file)
	(if opt_c
		(progn
			(defq new_file (cat (slice file 0 (if (defq dot (rfind "." file)) (dec dot) -1)) ".ctf")
				font_db :nil)
			(with-read-lock file
				(cond
					((ends-with ".ctf" file)
						(setq font_db (load-ctf file)))
					((or (ends-with ".otf" file) (ends-with ".ttf" file))
						(setq font_db (load-otf-ttf file)))))
			(if font_db
				(progn
					(if opt_p (pack-glyphs font_db opt_p))
					(generate-optical-kerning font_db)
					(with-write-lock new_file
						(if (write-ctf font_db new_file)
							(print (if (ends-with ".ctf" file) "Wrote font: " "Compiled and wrote font: ") new_file)
							(print "Error: Failed to write " new_file))))
				(if (or (ends-with ".ctf" file) (ends-with ".otf" file) (ends-with ".ttf" file))
					(print "Error: Cannot open font file " file)
					(print "Error: Unsupported font file format " file))))
		(with-read-lock file
			(process-file file opt_v))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_c :nil opt_v 0 opt_r (list) opt_j 0 opt_p :nil args (options stdio usage)))
		(defq jobs (options-files args))
		(farm-files (str (first args) " -v " opt_v (if opt_c " -c" "") (if opt_p (str " -p " opt_p) "")
				(apply (const cat) (cat (list "") (map (# (str " -r " (first %0) " " (second %0))) opt_r))))
			jobs opt_j (# (each (lambda (file)
				;one that throws, a font that is not one, and the rest are done
				(catch (work file) (progn (print "Error: " file " " %0) :t))) %0)))))
