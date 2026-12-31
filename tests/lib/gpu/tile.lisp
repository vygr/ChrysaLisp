(report-header "GPU: a tile of a frame as a job, and its answer")

(import "lib/gpu/tile.inc")
(import "gui/lisp.inc")
(import "./shaders/shade_kit.inc")

(defq te_job (shader-tile "some/file" "inputs" 1 2 5 8 16 9 0x123456789a))
(assert-list-eq "a job has the tile, the size of its frame and its pixels' key" (list 1 2 5 8 16 9 0x123456789a)
	(getf-> te_job +tile_x +tile_y +tile_x1 +tile_y1 +tile_width +tile_height +tile_shared))
(assert-list-eq "then the file, and the inputs after it" '("some/file" "inputs")
	(progn (defq end (+ +tile_file (getf te_job +tile_file_length)))
		(list (slice te_job +tile_file end) (slice te_job end -1))))
(assert-list-eq "no target if none is given, else that" '(0 77)
	(list (getf te_job +tile_target) (getf (shader-tile "f" "" 0 0 1 1 1 1 0 77) +tile_target)))

;an answer that has the pixels of a tile 2 by 1, at 1 1 of a picture of 4 by 2
(defq te_canvas (sk-picture 4 +argb_blue +argb_blue +argb_blue +argb_blue +argb_blue +argb_blue +argb_blue +argb_blue)
	te_reply (setf-> (str-alloc +tile_reply_size) (+tile_reply_x 1) (+tile_reply_y 1) (+tile_reply_x1 3) (+tile_reply_y1 2))
	te_pixels (set-int (set-int (str-alloc (* 2 +int_size)) 0 +argb_red) +int_size +argb_green)
	te_row (lambda (y) (map (# (sk-argb te_canvas %0 y)) '(0 1 2 3))))
(assert-true "one with no pixels leaves the canvas as it is" (and (eql te_canvas (shader-tile-show te_canvas te_reply))
	(every (# (= %0 +argb_blue)) (te_row 1))))
(shader-tile-show te_canvas (cat te_reply te_pixels))
(assert-list-eq "one that has them puts them where the tile is, and nowhere else" (list (list +argb_blue +argb_red +argb_green +argb_blue) :t) (list
	(te_row 1)
	(if (every (# (= %0 +argb_blue)) (te_row 0)) :t)))
