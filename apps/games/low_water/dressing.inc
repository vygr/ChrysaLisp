;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a sector dressed, from Anthony Green's scene.lisp. A map says
; only where the walls are: here each gets its plinth and its painted band,
; its pilasters, pipes and lamps, the ceilings their beams and bays, the
; crates become pump housings or racks, and the sector's name is stencilled
; on a wall. None of it moves, so it is made the once for a sector, and the
; render keeps it as one mesh of instances, (dressing-make).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./look.inc")
(import "./levels.inc")

;the burst main's height, the sluice wheel's hub and its size
(defq +main_height (dbl 5.0) +wheel_height (dbl 3.6) +wheel_radius (dbl 2.6))

;module
(env-push)

;the ways a wall can face, and how high the ceiling of a room is
(defq +ways (list quote (dbls '((1.0 0.0) (-1.0 0.0) (0.0 1.0) (0.0 -1.0)))) +ceiling_height (dbl 3.2)
	;the colour of the soft light each sector of a mission has, so no two
	;look the same, none of them the warm white of the way forward's lamp,
	;and the paint that goes with each
	+accents (list quote (dbls '((0.30 0.62 0.70) (0.78 0.46 0.20) (0.40 0.66 0.40) (0.62 0.36 0.78)
		(0.76 0.30 0.26) (0.34 0.46 0.86) (0.74 0.34 0.48))))
	+accent_mats (list quote (list +mat_sea_green +mat_yellow_paint +mat_verdigris +mat_violet_paint
		+mat_red_paint +mat_blue_paint +mat_dark_red))
	;the colour of the ceiling lamps of each theme
	+lamp_colours (list quote (dbls '((0.95 1.02 1.1) (1.05 1.45 1.55) (1.7 1.05 0.62) (1.0 1.6 1.25)
		(0.95 1.02 1.1) (0.85 1.55 1.3) (1.2 1.25 1.45) (1.25 0.9 1.65))))
	;where the lamps are in a sector with no lit way
	+lamps_plain (list quote (dbls '((2.0 -2.0) (6.0 -2.0) (2.0 -7.2) (6.0 -7.2)))))

(defun box-parts (box)
	; (box-parts box) -> (x y z w h d)
	;a box of the world by its middle and its size
	(bind '((x0 y0 z0) (x1 y1 z1) &ignore) box)
	(list (* +double_1/2 (+ x0 x1)) (* +double_1/2 (+ y0 y1)) (* +double_1/2 (+ z0 z1)) (- x1 x0) (- y1 y0) (- z1 z0)))

(defun wall-solid? (wall)
	; (wall-solid? wall) -> :nil | :t
	;is it one from floor to ceiling, that is drawn
	(bind '((& y0 &ignore) (& y1 &ignore) mat) wall)
	(and (> (- y1 y0) +double_2) (/= mat +mat_hidden)))

(defun wall-top (s)
	; (wall-top s) -> y
	(reduce (# (max %0 (box-top %1))) (get :walls s) +double_3))

(defun lamp-points (s)
	; (lamp-points s) -> ((x z) ...)
	;where the lamps over the marked way are
	(if (nempty? (get :fittings s))
		(map (# (bind '(x & z &ignore) (box-parts %0)) (list x z)) (get :fittings s))
		+lamps_plain))

(defun open-point? (s x z)
	; (open-point? s x z) -> :nil | :t
	;is a place on the floor, and in no wall nor the gate
	(bind '((x0 & z0) (x1 & z1) &ignore) (get :floor s))
	(dbls (and (< (+ x0 0.05) x (- x1 0.05)) (< (+ z0 0.05) z (- z1 0.05))
		(not (box-over? x z 0.02 (get :gate s))) (notany (# (box-over? x z 0.02 %0)) (get :walls s)))))

(defun hatch-near? (s x z far)
	; (hatch-near? s x z far) -> :nil | :t
	;is a place so near either of the sector's hatches
	(some (lambda (kind)
			(bind '(hx hz &ignore) (sector-hatch s kind))
			(< (flat-dist2 x z hx hz) (* far far)))
		'(:exit :start)))

(defun accent-of (mission sector)
	; (accent-of mission sector) -> index
	(% (+ sector (* 2 mission)) (length +accents)))

(defun cabinet (cx cz length on_face)
	; (cabinet cx cz length on_face)
	;the core's walls: a bank of servers, their lights in rows, a tray of
	;cables over them. So thin, 0.2 m, that the runner is never in them
	(dbls (on_face 0.09 1.1 (* 0.92 length) 2.2 0.18 +mat_core_panel)
		(on_face 0.19 1.1 (* 0.86 length) 2.0 0.02 +mat_black_steel)
		(times 6
			(defq row (!))
			(times 4
				(defq luck (hash01 cx cz row (!)))
				(on_face 0.205 (+ 0.45 (* 0.28 (n2d row))) 0.06 0.03 0.01
					(cond ((< luck 0.55) +mat_green_light) ((< luck 0.8) +mat_sea_green)
						((< luck 0.93) +mat_amber_light) (+mat_red_light))
					(+ 0.8 (* 1.6 luck)) (- (* 0.18 (n2d (!))) 0.27))))
		(on_face 0.24 (- top 0.12) length 0.06 0.36 +mat_grate)))

(defun wall-fitting (cx cz nx nz luck bare on_face)
	; (wall-fitting cx cz nx nz luck bare on_face)
	;what hangs on a part of a wall, by luck: a caged lamp, a junction box,
	;a conduit, or nothing. bare is :nil where cabinets cover the wall, and
	;only the lamp's light is there
	(dbls (cond
			((< luck 0.16)
				(when bare
					(on_face 0.10 2.15 0.46 0.34 0.14 +mat_black_steel)
					(on_face 0.19 2.15 0.36 0.10 0.06 +mat_orange_light 3.2))
				(lamp (+ cx (* nx 0.45)) 2.05 (+ cz (* nz 0.45)) 5.5 1.9 0.95 0.38))
			((not bare))
			((< luck 0.30)
				(on_face 0.12 1.35 0.55 0.7 0.18 +mat_olive)
				(on_face 0.22 1.58 0.07 0.07 0.04 (if (< luck 0.23) +mat_green_light +mat_red_light) 2.0))
			((< luck 0.40) (on_face 0.1 (* 0.5 top) 0.09 top 0.09 +mat_gunmetal 0.0 0.3)))))

(defun dress-wall (s wall nx nz top accent)
	; (dress-wall s wall nx nz top accent)
	;one face of a wall, a metre and a half at a time, only where there is
	;floor before it and no hatch in it
	(bind '(wx & wz ww & wd) (box-parts wall))
	(dbls (defq along_x (= nx 0.0) theme (get :theme s) core (= theme +theme_core) mat (third wall)
			span (* 0.5 (if along_x ww wd)) face_x (+ wx (* nx 0.5 ww)) face_z (+ wz (* nz 0.5 wd))
			pipes (< (hash01 face_x face_z 3) 0.62) parts (max 1 (n2i (floor (+ 0.5 (/ (* 2.0 span) 1.5)))))
			length (/ (* 2.0 span) (n2d parts)) cx 0.0 cz 0.0
			;a box on the face, so far out from it, so far along
			on_face (lambda (out y w h d mat &optional glow along)
				(setd along 0.0)
				(box (+ cx (* nx out) (if along_x along 0.0)) y (+ cz (* nz out) (if along_x 0.0 along))
					(if along_x w d) h (if along_x d w) mat 0.0 glow)))
		(times parts
			(defq off (- (* length (+ (n2d (!)) 0.5)) span))
			(setq cx (if along_x (+ wx off) face_x) cz (if along_x face_z (+ wz off)))
			(when (and (open-point? s (+ cx (* nx 0.45)) (+ cz (* nz 0.45))) (not (hatch-near? s cx cz 1.6)))
				(on_face 0.06 0.16 length 0.32 0.12 mat)
				(if (= theme +theme_tidal) (on_face 0.04 0.55 length 0.5 0.06 +mat_algae))
				(if core (cabinet cx cz length on_face))
				(if (< (hash01 cx cz 11) 0.22) (on_face 0.07 0.40 length 0.12 0.04 +mat_hazard))
				;a band of the sector's paint, over the cabinets if there are
				(on_face (if core 0.2 0.07) (if core 2.32 1.05) length (if core 0.12 0.14) 0.03 accent)
				(when (= 0 (% (n2i (floor (+ 0.5 (/ cx 1.5) (/ cz 1.5)))) 2))
					(on_face 0.09 (* 0.5 top) 0.32 top 0.18 +mat_black_steel 0.0 (* -0.5 length))
					(on_face 0.2 (- top 0.35) 0.42 0.12 0.06 +mat_gunmetal 0.0 (* -0.5 length)))
				(when pipes
					(on_face 0.22 (- top 0.62) length 0.2 0.2 (if (= theme +theme_tidal) +mat_verdigris +mat_pipe))
					(on_face 0.17 (- top 0.92) length 0.1 0.1 +mat_steel)
					(if (< (hash01 cx cz 5) 0.3) (on_face 0.36 (- top 0.62) 0.36 0.36 0.05 +mat_dark_red)))
				(wall-fitting cx cz nx nz (hash01 cx cz 7) (not core) on_face)))))

(defun dress-parapet (x z w h d)
	; (dress-parapet x z w h d)
	;wet concrete, a coping stone, and a rail along it both ways, so it
	;joins those of the tiles beside it
	(dbls (box x (* h 0.5) z w h d +mat_parapet)
		(box x (+ h 0.05) z (+ w 0.1) 0.1 (+ d 0.1) +mat_steel)
		(each (lambda ((dx dz)) (box (+ x dx) (+ h 0.45) (+ z dz) 0.06 0.8 0.06 +mat_black_steel))
			'((0.0 0.0) (1.0 0.0) (-1.0 0.0) (0.0 1.0) (0.0 -1.0)))
		(box x (+ h 0.84) z w 0.05 0.06 +mat_yellow_paint)
		(box x (+ h 0.84) z 0.06 0.05 d +mat_yellow_paint)))

(defun dress-walkway (x z w h d)
	; (dress-walkway x z w h d)
	;a poured slab, a walkway or a stair, its top grated, its edges striped
	(dbls (box x (* h 0.5) z w h d +mat_walkway)
		(box x (+ h 0.01) z (* w 0.9) 0.02 (* d 0.9) +mat_grate)
		(each (lambda ((nx nz))
				(box (+ x (* nx (- (* 0.5 w) 0.06))) (+ h 0.012) (+ z (* nz (- (* 0.5 d) 0.06)))
					(if (= nx 0.0) w 0.1) 0.025 (if (= nz 0.0) d 0.1) +mat_hazard))
			+ways)))

(defun dress-rack (x z w h d)
	; (dress-rack x z w h d)
	;a crate of the core's, a rack of servers
	(dbls (box x (* h 0.5) z w h d +mat_core_panel)
		(box x (+ h 0.04) z (* w 0.9) 0.08 (* d 0.9) +mat_black_steel)
		(each (lambda (side)
				(times 20
					(defq row (/ (!) 5) led (% (!) 5) luck (hash01 x z side row led))
					(box (+ x (* 0.3 (n2d (- led 2)))) (+ 0.25 (* 0.24 (n2d row))) (+ z (* side (+ 0.01 (* 0.5 d))))
						0.07 0.03 0.02
						(cond ((< luck 0.7) +mat_green_light) ((< luck 0.9) +mat_sea_green) (+mat_red_light))
						0.0 (+ 0.7 (* 1.5 luck)))))
			'(-1.0 1.0))))

(defun dress-pump (x z w h d)
	; (dress-pump x z w h d)
	;a crate of anywhere else's, a pump in its housing
	(dbls (box x (* h 0.5) z w h d +mat_olive)
		(box x (+ h 0.06) z (* w 0.8) 0.12 (* d 0.8) +mat_gunmetal)
		(box x (+ h 0.32) (- z (* d 0.15)) 0.42 0.42 0.42 +mat_steel)
		(box (+ x (* w 0.3)) (+ h 0.55) (+ z (* d 0.2)) 0.18 1.1 0.18 +mat_pipe)
		(box x (* h 0.62) (- z (* 0.5 d) 0.005) (* w 0.6) 0.09 0.01 +mat_hazard)
		(box (- x (* w 0.32)) (* h 0.82) (- z (* 0.5 d) 0.012) 0.08 0.08 0.02 +mat_green_light 0.0 2.0)))

(defun dress-walls (s top accent)
	; (dress-walls s top accent)
	(each (lambda (wall)
			(bind '(x y z w h d) (box-parts wall))
			(defq mat (third wall))
			(cond
				((= mat +mat_hidden))
				((wall-solid? wall)
					(box x y z w h d mat)
					(each (lambda ((nx nz)) (dress-wall s wall nx nz top accent)) +ways))
				((= mat +mat_parapet) (dress-parapet x z w h d))
				((= mat +mat_walkway) (dress-walkway x z w h d))
				((= (get :theme s) +theme_core) (dress-rack x z w h d))
				((dress-pump x z w h d))))
		(get :walls s)))

(defun stencil (text x y z nx nz dot mat)
	; (stencil text x y z nx nz dot mat)
	;letters painted on a wall that faces nx nz, about a place, each dot of
	;them so big
	(dbls (defq left (* -0.5 dot (n2d (dec (* 6 (length text)))))
			across (= nx 0.0))
		(each (lambda (letter)
				(defq at (* 6 (!)))
				(each (lambda ((row from run))
						(defq along (+ left (* dot (+ (n2d (+ at from)) (* 0.5 (n2d run))))) long (* dot (n2d run)))
						(box (+ x (* nz along)) (- y (* dot (n2d (- row 3)))) (- z (* nx along))
							(if across long 0.02) dot (if across 0.02 long) mat))
					(glyph-runs letter)))
			text)))

(defun stencil-faces (s width)
	; (stencil-faces s width) -> ((x z nx nz) ...)
	;the faces of walls with room for a board so wide, and nothing by them
	;that the runner has to find, 10 m or more apart
	(defq faces (list) busy (filter (# %0) (cat (list (get :panel s) (get :valve s) (get :terminal s)) (get :breakers s)
			(map (const rest) (filter (# (> (length %0) 1)) (get :pieces s)))))
		clear (dbls (+ 2.0 (* 0.5 width))))
	(each (lambda (wall)
			(bind '(wx & wz w & d) (box-parts wall))
			(each (lambda ((nx nz))
					(dbls (defq fx (+ wx (* nx 0.5 w)) fz (+ wz (* nz 0.5 d)))
						(and (> (if (= nx 0.0) w d) (+ width 1.0))
							(every (lambda (k)
									(defq along (* k (+ width 0.6)))
									(open-point? s (+ fx (* nz along) (* nx 0.45)) (+ fz (* (neg nx) along) (* nz 0.45))))
								'(-0.5 -0.4 -0.3 -0.2 -0.1 0.0 0.1 0.2 0.3 0.4 0.5))
							(not (hatch-near? s fx fz 4.0))
							(notany (lambda ((x z &ignore)) (< (flat-dist2 fx fz x z) (* clear clear))) busy)
							(notany (lambda ((x z &ignore)) (< (flat-dist2 fx fz x z) 100.0)) faces)
							(push faces (list fx fz nx nz)))))
				+ways))
		(filter (const wall-solid?) (get :walls s)))
	faces)

(defun dress-name (s number accent)
	; (dress-name s number accent)
	;the sector's number and its name on up to three walls, on a dark board
	;edged in its paint
	(dbls (defq text (cat (if (< number 10) "0" "") (str number) "  " (get :label s))
			dot 0.07 width (* dot (n2d (dec (* 6 (length text))))) board (+ width 0.5)
			mat (if (= (get :theme s) +theme_core) +mat_yellow_paint +mat_enamel) faces (stencil-faces s width))
		(each (lambda ((x z nx nz))
				(defq across (= nx 0.0) w (if across board 0.03) d (if across 0.03 board))
				(box (+ x (* nx 0.21)) 1.55 (+ z (* nz 0.21)) w 0.85 d +mat_black_steel)
				(each (# (box (+ x (* nx 0.215)) (+ 1.55 %0) (+ z (* nz 0.215)) w 0.07 d accent)) '(-0.46 0.46))
				(stencil text (+ x (* nx 0.23)) 1.55 (+ z (* nz 0.23)) nx nz dot mat))
			(slice faces 0 (min 3 (length faces))))))

(defun dress-bay-edge (s x z nx nz h low wall mat claimed)
	; (dress-bay-edge s x z nx nz h low wall mat claimed)
	;where a tile's ceiling is higher than what is beside it: the wall
	;carried on up, or a downstand to the lower one. A tall bay's has ribs,
	;a gallery with a rail, and here and there a lamp, but not where a set
	;piece has the wall
	(dbls (defq across (= nx 0.0) on_edge (lambda (out y along tall thick mat &optional glow shift)
				(setd shift 0.0)
				(box (+ x (* nx (+ 1.5 out)) (* nz shift)) y (+ z (* nz (+ 1.5 out)) (* nx shift))
					(if across along thick) tall (if across thick along) mat 0.0 glow)))
		(on_edge (if wall 0.1 0.0) (* 0.5 (+ low h)) (if wall 3.2 3.0) (- h low) 0.2 mat)
		(when (and wall (> h (+ +ceiling_height 1.5))
				(notany (lambda ((px pz)) (and (< (abs (- x px)) 7.0) (< (abs (- z pz)) 2.0))) claimed))
			(on_edge -0.1 (* 0.5 (+ low h)) 0.3 (- h low) 0.2 +mat_black_steel)
			(on_edge -0.45 (- +ceiling_height 0.05) 3.0 0.1 0.9 +mat_grate)
			(on_edge -0.12 (- +ceiling_height 0.2) 3.0 0.2 0.24 +mat_black_steel)
			(on_edge -0.88 (+ +ceiling_height 1.0) 3.0 0.05 0.05 +mat_yellow_paint)
			(on_edge -0.88 (+ +ceiling_height 0.5) 3.0 0.04 0.04 +mat_black_steel)
			(on_edge -0.88 (+ +ceiling_height 0.5) 0.05 1.0 0.05 +mat_black_steel)
			(when (< (hash01 x z nx nz 17) 0.34)
				(on_edge -0.12 (- h 1.2) 0.46 0.34 0.2 +mat_black_steel 0.0 0.8)
				(on_edge -0.22 (- h 1.2) 0.36 0.1 0.06 +mat_orange_light 3.2 0.8)
				(lamp (+ x nx (* nz 0.8)) (- h 1.4) (+ z nz (* nx 0.8)) 6.0 1.9 0.95 0.38)))))

(defun dress-ceilings (s mat colour)
	; (dress-ceilings s mat colour)
	;a slab over each run of tiles as high as each other, what closes the
	;gaps between, and a light up in each tall bay, so its height is seen
	(defq grid (get :ceilings s) rows (length grid) columns (length (first grid))
		claimed (map (const rest) (filter (# (find (first %0) '(:burst_main :sluice_wheel))) (get :pieces s)))
		height (lambda (row column)
			(if (and (< -1 row rows) (< -1 column columns)) (elem-get (elem-get grid row) column) +double_0)))
	(dbls (times rows
			(defq row (!) from 0 z (* -3.0 (n2d row)))
			(times columns
				(defq column (!) h (height row column) x (* 3.0 (n2d column)))
				(when (/= h (height row (inc column)))
					(if (> h 0.0) (box (* 1.5 (n2d (+ from column))) (+ h 0.1) z (* 3.0 (n2d (- (inc column) from))) 0.2 3.0 +mat_ceiling))
					(setq from (inc column)))
				(when (> h 0.0)
					(each (lambda ((nx nz))
							(defq beside (height (- row (n2i nz)) (+ column (n2i nx))) wall (<= beside 0.0)
								low (if wall +ceiling_height beside))
							(if (> h (+ low 0.01)) (dress-bay-edge s x z nx nz h low wall mat claimed)))
						+ways)
					(when (and (> h (+ +ceiling_height 1.5)) (= 0 (% row 2)) (= 0 (% column 2)))
						(bind '(r g b) colour)
						(lamp x (- h 1.2) z (* 1.4 h) (* 0.9 r) (* 0.9 g) (* 0.9 b))))))))

(defun dress-roof (s top mat colour)
	; (dress-roof s top mat colour)
	;the ceiling and its beams
	(bind '(x & z w & d) (box-parts (get :floor s)))
	(dbls (if (get :ceilings s) (dress-ceilings s mat colour)
			(box x (+ top 0.1) z w 0.2 d +mat_ceiling))
		(for 1 (n2i (floor (/ w 3.0)))
			(box (+ (- x (* 0.5 w)) (- (* 3.0 (n2d (!))) 1.5)) (- top 0.1) z 0.24 0.2 d +mat_black_steel))))

(defun dress-lamps (s top colour)
	; (dress-lamps s top colour)
	;a lamp over the marked way every so often, on a rod in a tall bay, on
	;a post out on the deck
	(bind '(r g b) colour)
	(dbls (each (lambda ((x z))
				(cond
					((sector-sky? s)
						(defq px (+ x 1.2))
						(box px 1.6 z 0.14 3.2 0.14 +mat_black_steel)
						(box (- px 0.35) 3.2 z 0.8 0.08 0.1 +mat_black_steel)
						(box (- px 0.7) 3.12 z 0.36 0.1 0.22 +mat_white_light 0.0 2.0)
						(lamp (- px 0.7) 2.9 z 8.0 r g b))
					(:t (defq ceiling (ifn (sector-ceiling s x z) top) hang (min top ceiling))
						(if (> ceiling hang) (box x (* 0.5 (+ ceiling hang)) z 0.05 (- ceiling hang) 0.05 +mat_black_steel))
						(box x (- hang 0.08) z 1.5 0.12 0.34 +mat_black_steel)
						(box x (- hang 0.15) z 1.3 0.04 0.18 +mat_white_light 0.0 2.2)
						(lamp x (- hang 0.45) z 7.5 r g b))))
			(lamp-points s))))

(defun dress-vents (s top)
	; (dress-vents s top) -> ((x z) ...)
	;gratings in the ceiling, that let the storm's light and its rain in
	(dbls (defq spots (filter (lambda ((x z))
					(and (open-point? s x z) (< (abs (- (ifn (sector-ceiling s x z) top) top)) 0.01)))
				(if (sector-sky? s) '() (map (lambda ((x z)) (list (+ x 1.5) (- z 1.5))) (lamp-points s))))
			vents (list))
		(each (lambda ((x z))
				(when (or (= (!) 0) (< (hash01 x z 13) 0.4))
					(push vents (list x z))
					(box x (+ top 0.02) z 1.3 0.1 1.3 +mat_grate)))
			spots)
		vents))

(defun key-lamps (s top accent)
	; (key-lamps s top accent) -> (lamp ...)
	;soft light of the sector's own colour every 12 m or so, fainter to the
	;walls, so the middle of a room stands out
	(bind '(x & z w & d) (box-parts (get :floor s)))
	(bind '(r g b) (elem-get +accents accent))
	(defq *lamps* (list))
	(dbls (unless (sector-sky? s)
			(defq nx (max 1 (n2i (floor (+ 0.5 (/ w 12.0))))) nz (max 1 (n2i (floor (+ 0.5 (/ d 12.0)))))
				bright (if (= (get :theme s) +theme_core) 1.5 1.1))
			(times (* nx nz)
				;how far each is across the floor and down it, -1 to 1
				(defq u (- (/ (+ 1.0 (* 2.0 (n2d (/ (!) nz)))) (n2d nx)) 1.0) v (- (/ (+ 1.0 (* 2.0 (n2d (% (!) nz)))) (n2d nz)) 1.0)
					k (* bright (- 1.0 (* 0.5 (max (abs u) (abs v))))))
				(lamp (+ x (* 0.5 w u)) (* 0.6 top) (+ z (* 0.5 d v)) 13.0 (* k r) (* k g) (* k b)))))
	*lamps*)

(defun dress-main (x z)
	; (dress-main x z)
	;a water main high on the wall behind a tile, split open over it, a
	;hanger of it torn loose, the panel it blew off on the floor
	(dbls (defq zp (+ z 0.75) y +main_height)
		(each (lambda (side)
				(box (+ x (* side 3.375)) y zp 6.25 1.2 1.2 +mat_pipe)
				(each (# (box (+ x (* side %0)) y zp 0.2 1.45 1.45 +mat_black_steel)) '(3.0 6.0))
				(box (+ x (* side 4.5)) 6.0 zp 0.08 0.8 0.3 +mat_black_steel))
			'(-1.0 1.0))
		(box x y zp 0.5 1.0 1.0 +mat_black_steel)
		(each (lambda ((dx dy dz w h d)) (box (+ x dx) (+ y dy) (+ zp dz) w h d +mat_pipe))
			'((-0.32 0.42 -0.5 0.18 0.5 0.06) (0.3 -0.4 -0.55 0.2 0.45 0.06)
				(-0.3 -0.45 -0.45 0.16 0.35 0.06) (0.34 0.38 -0.4 0.06 0.4 0.2)))
		(box (+ x 1.2) 6.15 zp 0.08 0.5 0.3 +mat_black_steel)
		(box (+ x 1.55) 3.95 (- zp 0.7) 0.06 1.1 0.06 +mat_black_steel 0.0 0.0 0.45)
		(box x 2.4 (+ z 1.48) 1.8 4.8 0.02 +mat_algae)
		(box (- x 2.6) 0.03 (- z 0.9) 1.1 0.06 0.8 +mat_gunmetal 0.5)
		(box (+ x 2.2) 0.03 (- z 0.4) 0.6 0.04 0.5 +mat_pipe -0.8)
		(box (- x 1.8) 5.95 (+ z 1.4) 0.46 0.34 0.2 +mat_black_steel)
		(box (- x 1.8) 5.95 (+ z 1.29) 0.36 0.1 0.04 +mat_orange_light 0.0 3.2)
		(lamp (- x 1.8) 5.6 (- zp 0.3) 7.0 1.9 0.95 0.38)))

(defun dress-wheel (x z)
	; (dress-wheel x z)
	;what does not turn of the lock's sluice wheel: its bracket, the marks
	;of the water's depth by it, the last, full, in red, and a flood lamp
	(dbls (defq face (- z 1.5))
		(box x +wheel_height (+ face 0.15) 1.2 1.2 0.3 +mat_black_steel)
		(box x +wheel_height (+ face 0.5) 0.4 0.4 0.7 +mat_steel)
		(box (- x 3.3) 0.75 (+ face 0.02) 0.06 1.5 0.03 +mat_enamel)
		(each (# (box (- x 3.3) %0 (+ face 0.03) 0.45 0.06 0.03 +mat_enamel)) '(0.4 0.8))
		(box (- x 3.3) 1.2 (+ face 0.03) 0.8 0.08 0.03 +mat_red_paint)
		(box x 6.6 (+ face 0.12) 0.7 0.2 0.24 +mat_black_steel)
		(box x 6.5 (+ face 0.2) 0.6 0.04 0.16 +mat_white_light 0.0 2.4)
		(lamp x 5.6 (+ face 1.6) 9.0 1.9 0.95 0.38)))

(defun dress-tide (s height)
	; (dress-tide s height)
	;the line the surge left round the walls: weed, a crust of salt on it
	(each (lambda (wall)
			(bind '(wx & wz w & d) (box-parts wall))
			(each (lambda ((nx nz))
					(dbls (defq across (= nx 0.0) span (* 0.5 (if across w d)))
						(times (n2i (floor (/ (* 2.0 span) 1.5)))
							(defq off (- (+ 0.75 (* 1.5 (n2d (!)))) span)
								x (if across (+ wx off) (+ wx (* nx 0.5 w))) z (if across (+ wz (* nz 0.5 d)) (+ wz off)))
							(and (open-point? s (+ x (* nx 0.45)) (+ z (* nz 0.45))) (not (hatch-near? s x z 1.6))
								(each (lambda ((out y h mat))
										(box (+ x (* nx out)) (+ height y) (+ z (* nz out)) (if across 1.5 0.03) h (if across 0.03 1.5) mat))
									(const (list quote (list (list 0.03 -0.12 0.24 +mat_algae) (list 0.045 0.03 0.07 +mat_enamel)))))))))
				+ways))
		(filter (const wall-solid?) (get :walls s))))

(defun dress-lockers (x z tide)
	; (dress-lockers x z tide)
	;the crew's lockers on the wall by a tile: one tipped over, one open,
	;its owner's jacket still in it, and what fell out on the floor
	(dbls (defq face (- x 1.5) slits (lambda (lz)
				(times 3 (box (+ face 0.455) (+ 1.45 (* 0.08 (n2d (!)))) lz 0.01 0.03 0.4 +mat_black_steel))))
		(each (# (defq lz (+ z %0))
				(box (+ face 0.225) 0.95 lz 0.45 1.9 0.86 +mat_blue_paint)
				(slits lz)
				(box (+ face 0.455) 1.84 lz 0.01 0.06 0.3 +mat_enamel))
			'(1.8 0.0 -1.8))
		;the open one, dark in it, its door swung out, a name over it
		(defq lz (+ z 0.9))
		(box (+ face 0.225) 0.95 lz 0.45 1.9 0.86 +mat_black_steel)
		(each (# (box (+ face 0.225) 0.95 (+ lz %0) 0.45 1.9 0.02 +mat_blue_paint)) '(0.42 -0.42))
		(box (+ face 0.3) 1.2 lz 0.14 0.8 0.42 +mat_yellow_paint)
		(box (+ face 0.3) 1.62 lz 0.04 0.04 0.3 +mat_steel)
		(box (+ face 0.85) 0.95 (+ lz 0.47) 0.8 1.8 0.02 +mat_blue_paint 0.25)
		(box (+ face 0.462) 1.84 lz 0.01 0.1 0.7 +mat_enamel)
		(stencil "REYES" (+ face 0.47) 1.84 lz 1.0 0.0 0.012 +mat_black_steel)
		(box (+ face 0.47) (- tide 0.1) z 0.01 0.2 4.5 +mat_algae)
		;the one on its face, a hard hat and papers
		(box (- x 0.05) 0.23 (- z 0.9) 1.9 0.45 0.86 +mat_blue_paint)
		(times 3 (box (+ x 0.45 (* 0.08 (n2d (!)))) 0.46 (- z 0.9) 0.03 0.01 0.4 +mat_black_steel))
		(box (+ x 0.6) 0.08 (+ z 0.9) 0.3 0.16 0.34 +mat_yellow_paint)
		(box (+ x 0.6) 0.015 (+ z 0.9) 0.42 0.03 0.46 +mat_yellow_paint)
		(each (lambda ((dx dz yaw)) (box (+ x dx) 0.006 (+ z dz) 0.21 0.005 0.3 +mat_enamel yaw))
			'((1.1 -0.2 0.4) (1.4 0.5 -0.7) (0.9 -1.8 1.2) (1.7 -1.1 0.1) (0.5 1.5 -0.3)))))

(defun dressing-make (mission sector)
	; (dressing-make mission sector) -> (boxes lamps keys vents top)
	;a sector of a mission, by their numbers, all of it that does not move:
	;the instances of its boxes, a floats, its lamps, the soft light of its
	;own, where its vents are and how high its walls
	(sheets-new)
	(defq m (elem-get *missions* mission) s (elem-get (get :sectors m) sector) top (wall-top s)
		index (accent-of mission sector) accent (elem-get +accent_mats index)
		colour (elem-get +lamp_colours (get :theme s)) tide (get :flood_cap m))
	(bind '(x y z w h d) (box-parts (get :floor s)))
	(box x y z w h d +mat_floor)
	(unless (sector-sky? s)
		(dress-roof s top (ifn (some (# (if (wall-solid? %0) (third %0))) (get :walls s)) +mat_wall) colour))
	(dress-walls s top accent)
	(each (lambda ((kind &rest place))
			(case kind
				(:burst_main (dress-main (first place) (second place)))
				(:sluice_wheel (dress-wheel (first place) (second place)))
				(:tide_line (dress-tide s tide))
				(:lockers (dress-lockers (first place) (second place) tide))
				(:t :nil)))
		(get :pieces s))
	(dress-name s (inc sector) accent)
	(dress-lamps s top colour)
	(defq vents (dress-vents s top))
	(list (nums-convert *boxes* (floats)) *lamps* (key-lamps s top index) vents top))

;module
(export-symbols '(box-parts lamp-points stencil dressing-make))
(env-pop)
