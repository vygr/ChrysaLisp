(report-header "Onslaught: its frames are those of the strips they are cut from, and its map, keys and slots are of the sizes said")
(import "apps/games/onslaught/enums.inc")
(import "gui/canvas/lisp.inc")
(import "lib/files/files.inc")

(defq +oe_root "apps/games/onslaught/")
(defun oe-drawn (file w h count)
	; (oe-drawn file w h count) -> frames
	;how many of the first count frames of a strip have something drawn on
	;them, frames w by h, down a column and then the next, as a sprite is.
	;Nothing is a pixel of 0
	(defq pixmap (getf (canvas-load (cat +oe_root "image/" file ".cpm") +load_flag_noswap) +canvas_pixmap 0)
		stride (getf pixmap +pixmap_width 0) high (getf pixmap +pixmap_height 0) stream (memory-stream)
		wide (* w +int_size) blank (pad "" wide "\x00"))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	;its rows are the end of what is written
	(defq data (read-blk stream +max_int)
		off (- (length data) (* stride high +int_size)))
	(length (filter (lambda (frame)
			(defq at (+ off (* (% (* frame h) high) stride +int_size) (* (/ (* frame h) high) wide)))
			(some! (# (defq from (+ at (* (!) stride +int_size)))
					(if (nql (slice data from (+ from wide)) blank) :t))
				'() :nil 0 h))
		(map! (const !) '() 0 count))))
;the last frame of each that a sprite is shown as, and so how many it has
(assert-list-eq "every frame of every strip is there and has something on it, (strip has should)" '() (filter (# %0) (map (lambda ((file w h last_frame))
			(defq got (oe-drawn file w h (inc last_frame)))
			(if (/= got (inc last_frame)) (list file got (inc last_frame))))
	(list (list "frm_64x64_l" 64 64 +frm_64x64_l_skeleton_horse4)
		(list "frm_64x64" 64 64 +frm64x64_tower3)
		(list "frm_64x32_l" 64 32 +frm64x32_l_carpet1)
		(list "fanatic_l" 32 32 +frm_fanatic_l_skeleton_monk2)
		(list "frm_32x32_l" 32 32 +frm_32x32_l_knight16)
		(list "frm_32c32_l" 32 32 +frm_32c32_l_monk2)
		(list "frm_32c32" 32 32 +frm_32c32_strength)
		(list "frm_32x16_l" 32 16 +frm_32x16_l_spear)
		(list "frm_16x32" 16 32 +frm_16x32_oilshot)
		(list "frm_16x64" 16 64 +frm_16x64_sword)
		(list "frm_16x16_l" 16 16 +frm_16x16_l_skeladd3)
		(list "frm_16x16" 16 16 +frm_16x16_bones4)
		(list "campain" 8 8 +frm_campain_player)))))

;the maps kept with it, of a tile a byte or of its number in two
(assert-list-eq "each battle map is the size said" (map! (const (# (* +map_width +map_height))) '() 0 5)
	(map (# (file-size (cat +oe_root "data/" %0 ".dat"))) '("fieldmap1" "fieldmap2" "fieldmap3" "seigemap" "defendmap")))
