;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/gui/skin.inc - what widgets are drawn with
;
; A sheet is the look of a widget in nine sections, four corners, four
; edges and a middle, drawn the once by a canvas in white and greys, its
; edges smooth, and blitted in any colour, stretched to any size, by
; (. view :ctx_skin). One is kept for its greys, border, radius, place in
; a group, shadow and how solid it is, for all the apps of a node, as
; the GUI loads this file the once. A blit's colour has no alpha of its
; own, so what is seen through is so in the texture.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/canvas/struct.inc")
(import "gui/pixmap/struct.inc")
(import "././consts/colors.inc")
(import "././consts/symbols.inc")

;where a thing is in a group, the sides of it that are on the outside, set
;by what lays it out; none for one in the middle, all for one alone
(bits +flag_location 0
	(bit left right top bottom))

(defq +flag_location_all (bit-mask +flag_location_left +flag_location_right +flag_location_top +flag_location_bottom)
	;the middle section, there to be stretched
	+skin_middle 32
	;the greys of a skin: what of it is the colour asked for, its edge at the
	;top and at the foot, and its face at the top and at the foot. A face less
	;than white leaves room for an edge that is brighter. Those of a theme
	;are its :border_skin_raised and the like, this is one with no light on it
	+skin_flat ''(0xff 0xff 0xff 0xff 0xff)
	;the greys a face is made lighter to, for a colour brighter than it is
	+skin_steps ''(0xc0 0xff)
	;a window's own buttons, the picture of each and the room it has
	+skin_drop_size 18 +skin_drop_room 24
	*skin_drops* (scatter (Fmap) (num-to-utf8 +sym_close) :paper_close
		(num-to-utf8 +sym_min) :paper_min (num-to-utf8 +sym_max) :paper_max)
	*skins* (Fmap 31)
	;what was last worked out to draw with, (skin-ready), a place for each
	;colour and shape to fall in, those that fall in one taking turns
	+skin_ready_size 251 *skin_ready* (lists +skin_ready_size))

(defun skin-kept (key make)
	; (skin-kept key make) -> obj
	;what (make) gave for this key the first time. It is held from then on,
	;as a texture is there only as long as its canvas
	(ifn (. *skins* :find key)
		(. *skins* :update key (lambda (&ignore) (make)))))

(defun skin-corner? (location side side1)
	; (skin-corner? location side side1) -> :t | :nil
	;a corner is round if both of its sides are on the outside of the group
	(= (logand location (+ side side1)) (+ side side1)))

(defun skin-inset (location gap)
	; (skin-inset location gap) -> (left top right bottom)
	;the room round a group, on the sides of it that are its outside
	(cond
		((= gap 0) '(0 0 0 0))
		((= location +flag_location_all) (list gap gap gap gap))
		((list (if (bits? location +flag_location_left) gap 0) (if (bits? location +flag_location_top) gap 0)
			(if (bits? location +flag_location_right) gap 0) (if (bits? location +flag_location_bottom) gap 0)))))

(defun skin-shape (x y x1 y1 r location)
	; (skin-shape x y x1 y1 r location) -> path
	(defq dst (path) lx (+ x r) ly (+ y r) hx (- x1 r) hy (- y1 r))
	(if (and (> r 0.0) (skin-corner? location +flag_location_left +flag_location_top))
		(path-gen-arc lx ly +fp_pi +fp_hpi r dst) (push dst x y))
	(if (and (> r 0.0) (skin-corner? location +flag_location_left +flag_location_bottom))
		(path-gen-arc lx hy (+ +fp_pi +fp_hpi) +fp_hpi r dst) (push dst x y1))
	(if (and (> r 0.0) (skin-corner? location +flag_location_right +flag_location_bottom))
		(path-gen-arc hx hy 0.0 +fp_hpi r dst) (push dst x1 y1))
	(if (and (> r 0.0) (skin-corner? location +flag_location_right +flag_location_top))
		(path-gen-arc hx ly +fp_hpi +fp_hpi r dst) (push dst x1 y))
	dst)

(defun skin-grey (n)
	; (skin-grey n) -> argb
	(+ 0xff000000 (* n 0x10101)))

(defun skin-made (greys border radius location shadow dark alpha)
	; (skin-made greys border radius location shadow dark alpha) -> (canvas corner)
	;the sheet and how big a corner of it is. shadow is how wide its shadow is
	;all round and dark how dark, alpha how solid its face, of 255. What is
	;seen through has none of its shadow nor its edge behind it, they are
	;drawn round it
	(skin-kept (sym (str greys "_" border "_" radius "_" location "_" shadow "_" dark "_" alpha)) (lambda ()
			(bind '(& edge edge1 face face1) greys)
			(defq corner (+ shadow (max radius border) 1) size (+ corner corner +skin_middle)
				canvas (Canvas size size 1) fall (/ shadow 4) solid (- (<< alpha 24) 0xff000000)
				s (n2q shadow) e (n2q (- size shadow)) r (n2q radius) b (n2q border) i -1 was 0.0
				whole (skin-shape s s e e r location)
				inner (skin-shape
					(+ s (if (bits? location +flag_location_left) b 0.0)) (+ s (if (bits? location +flag_location_top) b 0.0))
					(- e b) (- e b) (max 0.0 (- r b)) location)
				around (lambda (out in) (if (= alpha 0xff) (list out) (list out in))))
			(.-> canvas (:set_canvas_flags +canvas_flag_antialias) (:fill 0))
			;the shadow, a shape in a shape, each as dark as makes up what is wanted
			(while (< (++ i) (- shadow fall))
				(defq out (n2q (- shadow fall i)) f (/ (n2q (inc i)) (n2q (- shadow fall)))
					want (* (/ (n2q dark) 255.0) f f) a (/ (- want was) (- 1.0 was)) was want)
				(.-> canvas (:set_color (<< (n2i (* a 255.0)) 24))
					(:fpoly 0.0 0.0 +winding_odd_even (around (skin-shape (- s out) (+ (- s out) (n2q fall))
						(+ e out) (+ e out (n2q fall)) (+ r out) location) whole))))
			;the edge, then the face in it. A side that has another of the group
			;beside it has no edge, but for the one line between the two
			(when (> border 0)
				(. canvas :set_linear 0.0 s 0.0 e `((0.0 ,(skin-grey edge)) (1.0 ,(skin-grey edge1))))
				(. canvas :fpoly 0.0 0.0 +winding_odd_even (around whole inner)))
			(. canvas :set_linear 0.0 (n2q corner) 0.0 (n2q (- size corner))
				`((0.0 ,(+ (skin-grey face) solid)) (1.0 ,(+ (skin-grey face1) solid))))
			(. canvas :fpoly 0.0 0.0 +winding_none_zero (list inner))
			(. canvas :swap +pixmap_mode_greyscale)
			(list canvas corner))))

(defun skin-tint (greys col)
	; (skin-tint greys col) -> argb
	;what a sheet is blitted in for its face to be of a colour
	(if (= (defq face (first greys)) 0xff)
		(+ 0xff000000 (logand col 0xffffff))
		(+ 0xff000000
			(<< (min 0xff (/ (* (logand (>>> col 16) 0xff) 0xff) face)) 16)
			(<< (min 0xff (/ (* (logand (>>> col 8) 0xff) 0xff) face)) 8)
			(min 0xff (/ (* (logand col 0xff) 0xff) face)))))

(defun skin-lit (greys col plain)
	; (skin-lit greys col plain) -> greys
	;the greys of a sheet for a colour. A blit only ever darkens, so a colour
	;with more in it than the face is had from a lighter one, all its greys as
	;much more, in few steps so that few are kept. What would be brighter than
	;white, an edge, is darker by half as much, and so is still seen. plain is
	;a face all of the colour asked for, with no light on it
	(bind '(face edge edge1 &ignore) greys)
	(if plain (setq greys (list face edge edge1 face face)))
	(defq most (max (logand (>>> col 16) 0xff) (logand (>>> col 8) 0xff) (logand col 0xff)))
	(if (<= most face) greys
		(defq step (some (# (if (>= %0 most) %0)) +skin_steps))
		(map (# (if (> (defq grey (/ (* %0 step) face)) 0xff) (- 0xff (/ (- grey 0xff) 2)) grey)) greys)))

(defun skin-ready (greys border radius location shadow dark col plain)
	; (skin-ready greys border radius location shadow dark col plain) -> (greys key texture tint corner)
	;all a box of a colour is drawn with: the sheet's texture, what it is
	;blitted in and how big its corners are. Drawn again it is the same, so it
	;is kept, and no more than so many are, as an app may have any colours.
	;The greys are a theme's, known by being the very same list
	(defq key (nums border radius location shadow dark col (if plain 1 0))
		at (% (+ col radius (* location 31)) +skin_ready_size) was (elem-get *skin_ready* at))
	(cond
		((and (eql (first was) greys) (eql (second was) key)) was)
		(:t (defq lit (skin-lit greys col plain))
			(bind '(canvas corner) (skin-made lit border radius location shadow dark (logand (>>> col 24) 0xff)))
			(elem-set *skin_ready* at (setq was (list greys key (getf canvas +canvas_texture 0) (skin-tint lit col) corner)))
			was)))

(defun skin-over (col wash)
	; (skin-over col wash) -> argb
	;a colour with a wash that is see-through over it
	(if (= (defq a (logand (>>> wash 24) 0xff)) 0)
		(+ 0xff000000 (logand col 0xffffff))
		(defq b (- 0xff a))
		(+ 0xff000000
			(<< (/ (+ (* (logand (>>> wash 16) 0xff) a) (* (logand (>>> col 16) 0xff) b)) 0xff) 16)
			(<< (/ (+ (* (logand (>>> wash 8) 0xff) a) (* (logand (>>> col 8) 0xff) b)) 0xff) 8)
			(/ (+ (* (logand wash 0xff) a) (* (logand col 0xff) b)) 0xff))))

(defun skin-mix (col to f)
	; (skin-mix col to f) -> argb
	(skin-over col (+ (<< (n2i (* f 255.0)) 24) (logand to 0xffffff))))

(defun skin-drop (kind col mark down)
	; (skin-drop kind col mark down) -> canvas
	;a window's own button, a drop of coloured glass, mark if its sign is on it
	(skin-kept (sym (str "drop_" kind "_" col "_" mark "_" down)) (lambda ()
			(defq canvas (Canvas +skin_drop_size +skin_drop_size 1) c (/ (n2q +skin_drop_size) 2.0) r (- c 1.5)
				ink (skin-mix col 0 0.7) m (* r 0.42))
			(if down (setq col (skin-mix col 0 0.25)))
			(.-> canvas (:set_canvas_flags +canvas_flag_antialias) (:fill 0)
				;its rim
				(:set_color (skin-mix col 0 0.45))
				(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc c c 0.0 +fp_2pi r (path))))
				;light gathered at its foot, as in glass
				(:set_radial c (+ c (* r 0.75)) (* r 1.7) `((0.0 ,(skin-mix col 0xffffff 0.55))
					(0.55 ,col) (1.0 ,(skin-mix col 0 0.25))))
				(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc c c 0.0 +fp_2pi (- r 0.9) (path))))
				;and the shine on its top
				(:set_linear 0.0 (- c (* r 0.85)) 0.0 (- c (* r 0.05)) '((0.0 0xd8ffffff) (1.0 0x18ffffff)))
				(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-rect (- c (* r 0.6)) (- c (* r 0.85))
					(+ c (* r 0.6)) (- c (* r 0.05)) (* r 0.6) (* r 0.4) (path)))))
			(when mark
				(. canvas :set_color ink)
				(each (# (. canvas :fpoly 0.0 0.0 +winding_none_zero
						(list (path-stroke-polyline %0 0.8 +join_round +cap_round +cap_round))))
					(case kind
						(:paper_close (list (path (- c m) (- c m) (+ c m) (+ c m)) (path (+ c m) (- c m) (- c m) (+ c m))))
						(:paper_min (list (path (- c m) c (+ c m) c)))
						(:t (list (path (- c m) c (+ c m) c) (path c (- c m) c (+ c m)))))))
			(. canvas :swap +pixmap_mode_normal)
			canvas)))
