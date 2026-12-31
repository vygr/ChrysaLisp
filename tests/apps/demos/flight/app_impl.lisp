(report-header "Flight: its land's grid, its ways of flying, and the tiles of the land it draws, with no window opened")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/demos/flight/app_impl.lisp")
(import "././untrue_kit.inc")

(defq +fa_near (n2d 0.0001) +fa_dt (/ +double_1 (n2d 60)))
(defun fa-near? (a b) (< (abs (- a b)) +fa_near))
(defun fa-long (x z) (sqrt (+ (* x x) (* z z))))

;the land's grid, cut in tiles: 4 cells of 2 each way in 4 tiles
(defun fa-areas (verts)
	; (fa-areas verts) -> doubles
	;of each triangle twice its area, more than 0 if it goes round as the
	;shaders want, counter clockwise from above
	(apply (const doubles) (map (lambda ((ax az bx bz cx cz))
			(n2d (- (* (- bz az) (- cx ax)) (* (- bx ax) (- cz az)))))
		(partition verts 6))))
(defq fa_tiles (map! (lambda () (land-verts 4 +double_2 2 (% (!) 2) (/ (!) 2))) '() 0 4) fa_whole (land-verts 4 +double_2 1 0 0))
(assert-list-eq "two triangles a cell, each counter clockwise from above, half a cell" (map! (const (# +double_4)) '() 0 (* 4 4 2)) (map (const identity) (fa-areas fa_whole)))
(assert-list-eq "the tiles are the whole, each its quarter"
	(sort (map (const str) (partition fa_whole 12)))
	(sort (map (const str) (partition (apply (const cat) fa_tiles) 12))))
(assert-true "a tile is of the side it is said to be, across and then along"
	(and (every (# (>= (first %0) +float_0)) (partition (second fa_tiles) 2))
		(every (# (<= (second %0) +float_0)) (partition (second fa_tiles) 2))))

;the pointer
(assert-true "the pointer in the middle does nothing, and at the edges all it may"
	(and (= (helm-stick +double_1/10 +dead) (helm-stick +double_-1/10 +dead) +double_0)
		(fa-near? (helm-stick +double_1 +dead) +double_1) (fa-near? (helm-stick +double_-1 +dead) +double_-1)))
(bind '(fa_x fa_z) (turned +double_0 +double_1 +double_hpi))
(assert-true "a quarter turn from straight on is to the left, which is x" (and (fa-near? fa_x +double_1) (fa-near? fa_z +double_0)))

;the eight, over land that is flat at 30, from a place and a way, turning
;to the left and then to the right
(defq land_height (lambda (&ignore) (const (n2d 30))))
(assert-list-eq "the eight, by which way it leans and what is not so of it" '() (filter (# (> (length %0) 1)) (map (lambda (lean)
		(setq place (doubles (const (n2d 1000)) (const (n2d -500))) way (doubles (const (n2d 0.6)) (const (n2d 0.8))) lean_want lean)
		(path-set :eight)
		(defq here (nums-add middle (eight-point round_at)) on (nums-add middle (eight-point (+ round_at (const (n2d 0.001)))))
			to (nums-sub on here) loop (eight-loop))
		(cat (list (n2q lean)) (untrue
			"taken up where the flight is" (< (vec-dist here place) +fa_near)
			"along its way" (> (/ (nums-dot to way) (sqrt (nums-dot to to))) (const (n2d 0.999)))
			"round it back where it began" (< (vec-dist (first loop) (last loop)) +fa_near))))
	(list +double_-1/5 +double_1/5))))

;by the pointer
(setq place (doubles +double_0 +double_0) way (doubles +double_0 +double_1) height (const (n2d 100)) turning +double_0 rising +double_0 stick :nil)
(defq fa_went :nil)
(times 60 (setq fa_went (mouse-pose +fa_dt)))
(assert-true "with no pointer over the picture it goes straight on, level, a second of its speed"
	(and (fa-near? height (const (n2d 100))) (fa-near? (first place) +double_0) (fa-near? (second place) +speed) (= (third fa_went) +double_0)))
(setq stick (doubles +double_0 +double_-1))
(defq fa_low height)
(times 900 (mouse-pose +fa_dt) (setq fa_low (min fa_low height)))
(assert-true "held down, it dives, but never nearer the land than its floor"
	(and (< height (const (n2d 60))) (>= fa_low (+ (const (n2d 30)) +floor))))
(setq stick (doubles +double_1 +double_0))
(times 60 (setq fa_went (mouse-pose +fa_dt)))
(assert-true "held to the right it turns to the right, away from x, and leans over, its way as long as it was"
	(and (< (first way) +double_0) (> (third fa_went) +double_0) (fa-near? (fa-long (first way) (second way)) +double_1)))

;the tiles seen: a place of a tile that the eye sees is of a tile drawn. The
;eye is over the middle, looking level along each way and down
(defun fa-missed (eye forward right up)
	; (fa-missed eye forward right up) -> (seen (tile ...))
	;how many tiles are drawn, and those not that have a place in sight
	(defq spread (const (n2d 0.667)) seen (land-seen eye forward right up spread (doubles +double_0 +double_0)) missed (list))
	(each! (lambda ()
			(defq tile (!) tx (n2d (% tile +tiles)) tz (n2d (/ tile +tiles)))
			(and (not (find tile seen))
				(some (lambda (dx) (some (lambda (dz) (some (lambda (y)
						(defq to (nums-sub (doubles (- (* (+ tx dx) +land_tile) +land_half) y (- (* (+ tz dz) +land_tile) +land_half)) eye)
							on (nums-dot to forward))
						(and (< +double_0 on +far) (<= (abs (nums-dot to right)) (* on spread)) (<= (abs (nums-dot to up)) (* on +spread_y))))
					(list +land_low +double_0 (+ +land_low +land_tall)))) fa_steps)) fa_steps)
				(push missed tile)))
		'() 0 (* +tiles +tiles))
	(list (length seen) missed))
(defq fa_steps (list +double_0 +double_1/2 +double_1) fa_eye (doubles +double_10 (const (n2d 85)) (const (n2d -20)))
	fa_y (doubles +double_0 +double_1 +double_0) fa_x (doubles +double_1 +double_0 +double_0) fa_z (doubles +double_0 +double_0 +double_1))
(assert-list-eq "looking which way tiles in sight are left out, or half or more are drawn" '() (filter (# (or (second %0) (third %0))) (map (lambda (name forward right up)
		(bind '(n missed) (fa-missed fa_eye forward right up))
		(list name (if (nempty? missed) missed) (if (< 0 n (/ (* +tiles +tiles) 2)) :nil n)))
	'("along z" "back" "along x" "down")
	(list fa_z (nums-scale fa_z +double_-1) fa_x (nums-scale fa_y +double_-1))
	(list (nums-scale fa_x +double_-1) fa_x fa_z fa_x)
	(list fa_y fa_y fa_y fa_z))))

;what is kept
(assert-list-eq "the first time it flies the eight, small, with the music" '(:eight :nil :t)
	(gather (config-default) :path :large :music))
