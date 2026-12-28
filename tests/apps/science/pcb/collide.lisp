(report-header "Pcb: two tracks short when they are nearer than both radii and the larger gap, by the native")
;collide.inc is the VP of it, a part of each native that looks for a line,
;asked here of a layer
(defq *app_root* "apps/science/pcb/")
(import "apps/science/pcb/layer.inc")

(defun pc-hit (a b)
	; (pc-hit line line) -> :t | :nil
	;does a line short with the one there is, on a layer of its own
	(. (. (Layer 20 20 1.0) :add_line a) :hit_line b))
(defun pc-both (a b)
	; (pc-both line line) -> :t | :nil | :differ
	;the one with the other, and the other with the one
	(if (eql (defq hit (pc-hit a b)) (pc-hit b a)) hit :differ))

;a track 4 to 12 along at 8, 0.25 each side and a gap of 0.5: with one of
;the same, centres nearer than 1.0
(defq pc_track (Layer-line 4.0 8.0 12.0 8.0 0.25 0.5))
(defun pc-at (x y &optional radius gap)
	; (pc-at x y [radius gap]) -> :t | :nil | :differ
	;a pad there, a line of no length
	(pc-both pc_track (Layer-line x y x y (ifn radius 0.25) (ifn gap 0.5))))
(test-cases
	;beside it, on it
	(map (# (pc-at 8.0 %0)) '(8.0 8.9 9.1 7.1 6.9)) '(:t :t :nil :t :nil)
	;past each end of it as far, and round the corner of it, 0.75 0.75 is 1.06
	;off though neither way is 1.0
	(map (# (pc-at %0 8.0)) '(3.1 2.9 12.9 13.1)) '(:t :nil :t :nil)
	(list (pc-at 12.75 8.75) (pc-at 12.65 8.65) (pc-at 3.25 7.25) (pc-at 3.35 7.35)) '(:nil :t :nil :t)
	;the larger gap of the two is the one kept, not both
	(list (pc-at 8.0 9.4 0.25 0.5) (pc-at 8.0 9.4 0.25 1.0) (pc-at 8.0 9.6 0.25 1.0)) '(:nil :t :nil)
	;a wider one shorts from further
	(list (pc-at 8.0 9.4 0.75 0.5) (pc-at 8.0 9.6 0.75 0.5)) '(:t :nil)
	;two that cross in their middles, ends far from each other
	(pc-both pc_track (Layer-line 8.0 1.0 8.0 15.0 0.1 0.1)) :t
	;one that would cross if it went on, stopping short of it
	(list (pc-both pc_track (Layer-line 8.0 1.0 8.0 7.2 0.25 0.5)) (pc-both pc_track (Layer-line 8.0 1.0 8.0 6.9 0.25 0.5))) '(:t :nil)
	;in line with it, end to end
	(list (pc-both pc_track (Layer-line 12.9 8.0 18.0 8.0 0.25 0.5)) (pc-both pc_track (Layer-line 13.1 8.0 18.0 8.0 0.25 0.5))) '(:t :nil)
	;at a slant, 3 4 5: a pad off its middle by 0.9 and 1.1 of the way across
	(map (lambda ((x y)) (pc-both (Layer-line 5.0 5.0 11.0 13.0 0.25 0.5) (Layer-line x y x y 0.25 0.5)))
		'((7.28 9.54) (7.12 9.66) (8.72 8.46) (8.88 8.34))) '(:t :nil :t :nil))
