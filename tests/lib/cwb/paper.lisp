(report-header "Whiteboard paper: where its lines are, and what is behind them")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/cwb/paper.inc")

(defun wp-rows (w h &rest how)
	; (wp-rows w h back style gap [y y1]) -> strs
	;a char a pixel of a canvas of nothing with the paper drawn on it: . is
	;nothing, a space paper, # ink and o any other
	(defq canvas (Canvas w h) stream (memory-stream))
	(. canvas :fill 0)
	(apply (const cwb-paper) (cat (list canvas w h) how))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(defq pixels (slice (read-blk stream (* w h 100)) (neg (inc (* w h 4))) -1))
	(map! (lambda ()
			(defq y (!))
			(apply (const cat) (map! (lambda ()
					(defq argb (get-uint pixels (* 4 (+ (* y w) (!)))))
					(cond ((= argb 0) ".") ((= argb +cwb_paper_col) " ") ((= argb +cwb_paper_ink) "#") ("o"))) '() 0 w)))
		'() 0 h))

(assert-list-eq "plain is paper and no line" '("     " "     ") (wp-rows 5 2 0 :plain 2))
(assert-list-eq "a grid is a line each gap on, none at the edge" '("   #  " "   #  " "   #  " "######" "   #  ")
	(wp-rows 6 5 0 :grid 3))
(assert-list-eq "lines are those down it alone" '("   " "   " "###" "   " "###") (wp-rows 3 5 0 :lines 2))
(assert-list-eq "a gap is 2 at the least" '("   " "   " "###" "   " "###") (wp-rows 3 5 0 :lines 0))
;14 across is a middle of 7, on the grid of 5 at 5, 12 down a 6, at 5
(assert-list-eq "an axis is two lines on the grid by the middle, with a mark of 7 each gap" '(
		"     #        " "     #        " "     #    #   " "     #    #   " "     #    #   " "##############"
		"     #    #   " "     #    #   " "     #    #   " "     #        " "  #######     " "     #        ") (wp-rows 14 12 0 :axis 5))
(assert-list-eq "a stripe is its own rows as the whole has them, and no other" '("......" "......" "   #  " "######" "......")
	(wp-rows 6 5 0 :grid 3 2 4))
(assert-list-eq "and of an axis" (cat (map (lambda (&) "..............") '(1 2 3 4 5 6)) (slice (wp-rows 14 12 0 :axis 5) 6 11) '(".............."))
	(wp-rows 14 12 0 :axis 5 6 11))
(assert-list-eq "no rows is nothing" '("..." "...") (wp-rows 3 2 0 :grid 2 1 1))
(assert-list-eq "a solid background is there for the paper" '("oo#" "oo#") (wp-rows 3 2 0xff102030 :grid 2))
