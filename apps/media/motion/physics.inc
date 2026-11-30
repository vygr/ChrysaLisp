;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Physics: a film of lib/physics/world.inc, told by a world of its own. The
; stage has a Physics, :ros_world, which goes on a step each tick, and every
; ball is a thing of it that a figure follows, (Body). Nothing here moves a
; ball: what drifts, bounces, sparks, orbits and falls does so by the world,
; its handlers, its senses and its fixed things, as an app's do. The film is
; the same each time from its seed, so it is sought as the others are.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/world.inc")
(import "lib/math/quaternion.inc")
(import "lib/math/polygon.inc")

(defq +phys_paper 0xff101418 +phys_gold 0xffe0a040 +phys_blue 0xff40a0e0 +phys_green 0xff60c060
	+phys_pink 0xffe06080 +phys_violet 0xffa070e0 +phys_grey 0xff59616a +phys_line 0xff3a424a
	+phys_colours ''(0xffe0a040 0xff40a0e0 0xff60c060 0xffe06080 0xffa070e0)
	;the world, the picture's size, wrapping across and down, and its cells,
	;as the world has them and as the picture
	+phys_w (n2d 640) +phys_h (n2d 480) +phys_cell (n2d 64) +phys_cell_px 64.0
	;a thing's mass, of its size cubed, and how lively a bounce is
	+phys_mass (n2d 0.001) +phys_bounce (n2d 0.9)
	;the pull: how far the star's sense reaches, softened, how hard, as the
	;world has it and as the picture, and each step's seconds
	+phys_reach (n2d 220) +phys_reach_px 220.0 +phys_soft (n2d 400) +phys_pull (n2d 360000) +phys_pull_px 360000.0
	+phys_dt (n2d (/ 1.0 60.0))
	;where the grid's ball is put, and how it goes, slowly across the middle
	+phys_focus_x (n2d 170) +phys_focus_y (n2d 210) +phys_focus_vx (n2d 38) +phys_focus_vy (n2d 6)
	;the fall: what pulls down, how lively a fall's bounce, and how thick
	;a wall is through the picture
	+phys_fall (doubles +double_0 (n2d 220) +double_0) +phys_fall_bounce (n2d 0.5) +phys_deep (n2d 40)
	;the points round a rock, and the colours of a bound, and one asked of
	;its narrow test, and for how many steps after
	+phys_rock_points 9 +phys_dashes 0xe0ffffff +phys_amber 0xffffa020 +phys_lit 6
	;a thing out of what is asked of, dimmed; how far the radar's sense
	;reaches, the beam goes and the eye sees, as the world has them and as
	;the picture, each less than half the world, which wraps; the eye's
	;half angle, and how fast each turns
	+phys_dim 0xff3a424a +phys_radar (n2d 150) +phys_radar_px 150.0 +phys_far (n2d 300) +phys_far_px 300.0
	+phys_sight (n2d 230) +phys_sight_px 230.0 +phys_half 0.5 +phys_turn 0.5)

;;;;;;;;;;;;;;;;
; things to make
;;;;;;;;;;;;;;;;

(defun phys-mover ()
	(. (get :ros_world stage) :mover))

(defun phys-keep (thing fig r)
	; (phys-keep thing fig r) -> thing
	;a thing and the figure that follows it, in the group of the things,
	;kept by the scene with how far it reaches, r a double
	(defq body (Body (get :ros_world stage) thing) figs (get :figs stage) radii (get :radii stage))
	(def fig :body body)
	(. fig :add body)
	(scene-add fig (get :things stage))
	(while (<= (length figs) thing) (push figs :nil) (push radii +double_0))
	(elem-set figs thing fig)
	(elem-set radii thing r)
	(push (get :alive stage) thing)
	thing)

(defun phys-ball (kind x y r colour vx vy)
	; (phys-ball kind x y r colour vx vy) -> thing
	;a ball of the picture's numbers, a thing of the world of a kind, its
	;doubles, and the figure that follows it
	(defq rd (n2d r) thing (. (get :ros_world stage) :add kind (doubles (n2d x) (n2d y) +double_0) (list :sphere rd)
			:drift (doubles (n2d vx) (n2d vy) +double_0) :mass (* rd rd rd +phys_mass) :bounce +phys_bounce)
		fig (Figure "ball"))
	(. fig :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 r r (path)))))
	(def fig :fig_fill colour :colour colour :fig_stroke 0xc0ffffff :fig_width 1.0 :fig_x x :fig_y y)
	(phys-keep thing fig rd))

(defun phys-clear ()
	;every ball gone from the world, its figure fading where it stopped,
	;no longer following its number, which the next made takes; and what
	;was drawn over them, if anything
	(defq world (get :ros_world stage))
	(when (defq over (get :overlay stage))
		(scene-go over 0.4)
		(def stage :overlay :nil))
	(each (lambda (thing)
			(. world :remove thing)
			(defq fig (elem-get (get :figs stage) thing))
			(def (get :body fig) 'thing :nil)
			(scene-go fig 0.4))
		(get :alive stage))
	(def stage :alive (list)))

(defun phys-scatter (n kinds lo hi speed)
	;so many balls at random, each of one of the kinds, (kind colour)
	(times n
		(bind '(kind colour) (elem-get kinds (. stage :random (length kinds))))
		(phys-ball kind (random-fixed 0.0 640.0) (random-fixed 0.0 480.0) (random-fixed lo hi) colour
			(random-fixed (neg speed) speed) (random-fixed (neg speed) speed))))

(defun phys-box (x y hx hy colour &optional parent)
	;a box drawn, its middle at x y, its half sizes hx hy
	(defq fig (Figure "box"))
	(. fig :set_outline (list (list :t (path (neg hx) (neg hy) hx (neg hy) hx hy (neg hx) hy))))
	(def fig :fig_fill colour :fig_x x :fig_y y :fig_alpha 0.0)
	(scene-show fig 0.5)
	(scene-add fig parent))

;;;;;;;;;;;;;;;;
; a world of things
;;;;;;;;;;;;;;;;

(defun phys-new ()
	;the world on the stage, gone on by each tick, and things drifting in it
	(def stage :paper_is +phys_paper :ros_world (Physics (doubles +phys_w +phys_h +double_0) +phys_cell)
		:figs (list) :radii (list) :alive (list) :beat :drift)
	(def stage :things (scene-add (Figure "things")))
	(defq title (Figure "title"))
	(. title :set_outline (outline-centred (scene-text "Physics" 48 +font)))
	(def title :fig_fill +phys_gold :fig_x 320.0 :fig_y 52.0 :fig_alpha 0.0)
	(. title :add (Wave :fig_ry 0.2 8.0))
	(scene-show title 0.8)
	(def stage :title (scene-add title))
	(phys-scatter 26 (list (list :ball +phys_blue) (list :ball +phys_green) (list :ball +phys_pink)
		(list :ball +phys_violet)) 7.0 18.0 70.0)
	(scene-say '("A world of things: each moves on by itself," "and is bounced off what it meets") 5.0 phys-layers))

;;;;;;;;;;;;;;;;
; the layers
;;;;;;;;;;;;;;;;

(defun phys-layers (f c)
	;the things fade back, and what the world is made of comes up over them
	(. (get :things stage) :add (Tween :fig_alpha 0.2 0.6))
	(scene-title "Layers" +phys_gold 40)
	(defq layers (scene-add (Figure "layers")))
	(def stage :layers layers)
	(scene-chip "the app: its kinds and handlers" 320.0 118.0 250 34 +phys_gold layers 13)
	(scene-chip "Physics, world.inc" 320.0 190.0 200 34 +phys_blue layers 13)
	(scene-chip "Mover" 200.0 262.0 150 34 +phys_blue layers 13)
	(scene-chip "Collide" 440.0 262.0 150 34 +phys_blue layers 13)
	(scene-chip "VP natives: step, hit, sweep" 320.0 336.0 300 34 +phys_green layers 13)
	(each (lambda ((x y x1 y1)) (scene-arrow x y x1 y1 +phys_grey 0.6 layers))
		'((320.0 136.0 320.0 172.0) (290.0 208.0 220.0 244.0) (350.0 208.0 420.0 244.0)
			(200.0 280.0 280.0 318.0) (440.0 280.0 360.0 318.0)))
	(scene-say '("The app says what its things are and what two kinds do as they meet;"
		"the world does the rest, and what is heavy in it is VP") 7.0 phys-grid))

;;;;;;;;;;;;;;;;
; the grid
;;;;;;;;;;;;;;;;

(defun phys-lines ()
	; (phys-lines) -> figure
	;the lines of the world's grid, coming into view
	(defq grid (Figure "grid") lines (list))
	(each! (lambda () (defq x (* (n2q (!)) +phys_cell_px)) (push lines (list :nil (path x 0.0 x 480.0)))) '() 1 10)
	(each! (lambda () (defq y (* (n2q (!)) +phys_cell_px)) (push lines (list :nil (path 0.0 y 640.0 y)))) '() 1 8)
	(. grid :set_outline lines)
	(def grid :fig_stroke +phys_line :fig_width 1.0 :fig_alpha 0.0)
	(scene-show grid 0.6)
	grid)

(defun phys-cells (fig dt)
	;the cells the gold ball's box covers lit, those that share one blue
	;and the rest grey, as the sweep has it: a ball is met only with those
	;in its own cells
	(when (eql (get :beat stage) :grid)
		(defq world (get :ros_world stage) focus (get :focus stage) figs (get :figs stage))
		(bind '(lo hi) (. world :aabb focus))
		(defq x0 (n2i (floor (/ (n2q (first lo)) +phys_cell_px))) y0 (n2i (floor (/ (n2q (second lo)) +phys_cell_px)))
			x1 (n2i (floor (/ (n2q (first hi)) +phys_cell_px))) y1 (n2i (floor (/ (n2q (second hi)) +phys_cell_px)))
			ax (* (n2q x0) +phys_cell_px) ay (* (n2q y0) +phys_cell_px)
			bx (* (n2q (inc x1)) +phys_cell_px) by (* (n2q (inc y1)) +phys_cell_px))
		(. fig :set_outline (list (list :t (path ax ay bx ay bx by ax by))))
		(each (lambda (thing)
				(unless (= thing focus)
					(bind '(l h) (. world :aabb thing))
					(def (elem-get figs thing) :fig_fill
						(if (and (< (n2q (first l)) bx) (> (n2q (first h)) ax) (< (n2q (second l)) by) (> (n2q (second h)) ay))
							+phys_blue +phys_grey))))
			(get :alive stage))
		:t))

(defun phys-grid (f c)
	;the grid over the world, and one ball's cells as it goes
	(scene-go (get :layers stage) 0.5)
	(. (get :things stage) :add (Tween :fig_alpha 1.0 0.6))
	(scene-title "The Grid" +phys_gold 40)
	;the biggest ball, its box over the most cells
	(defq radii (get :radii stage))
	(def stage :beat :grid :focus (reduce (lambda (best thing)
			(if (> (elem-get radii thing) (elem-get radii best)) thing best))
		(get :alive stage) (first (get :alive stage))))
	(def (elem-get (get :figs stage) (get :focus stage)) :fig_fill +phys_gold :fig_width 2.0)
	;put left of the middle and sent slowly across it, so its cells stay
	;in the picture
	(defq mover (phys-mover) at (. mover :place (get :focus stage)) going (. mover :velocity (get :focus stage)))
	(elem-set at 0 +phys_focus_x)
	(elem-set at 1 +phys_focus_y)
	(elem-set going 0 +phys_focus_vx)
	(elem-set going 1 +phys_focus_vy)
	(defq grid (phys-lines) cells (Figure "cells"))
	(def cells :fig_fill 0x40ffe8a8 :fig_stroke +phys_gold :fig_width 1.5)
	(. cells :add (Custom (const phys-cells)))
	(scene-add cells grid)
	(def stage :grid (scene-add grid (get :things stage)))
	(scene-say '("Each thing is filed in every cell its box covers, and met only"
		"with those in its own cells: the blue, never the grey") 8.0 phys-hit))

;;;;;;;;;;;;;;;;
; a hit
;;;;;;;;;;;;;;;;

(defun phys-hit (f c)
	;the room cleared, and two of no handler meet: bounced apart, the
	;lighter the more
	(def stage :beat :hit)
	(scene-go (get :grid stage) 0.4)
	(phys-clear)
	(scene-title "A Hit" +phys_gold 40)
	(defq heavy (phys-ball :heavy 150.0 240.0 46.0 +phys_gold 45.0 0.0)
		light (phys-ball :light 520.0 258.0 16.0 +phys_blue -170.0 0.0))
	(each (# (def (elem-get (get :figs stage) %0) :fig_trail 14)) (list heavy light))
	(scene-say '("Two that meet with no handler are bounced apart by the world,"
		"the lighter the more, and shoved out of each other") 6.0 phys-shapes))

;;;;;;;;;;;;;;;;
; shapes, their bounds, and the boxes the grid files them by
;;;;;;;;;;;;;;;;

(defun phys-outline (rx ry)
	; (phys-outline rx ry) -> path
	;a rock's outline, so wide and so high, each point a little in or out
	(defq out (path))
	(times +phys_rock_points
		(defq a (+ (* (n2q (!)) (/ +fp_2pi (n2q +phys_rock_points))) (random-fixed -0.2 0.2))
			k (random-fixed 0.75 1.1))
		(push out (* rx k (cos a)) (* ry k (sin a))))
	out)

(defun phys-bound ((mid turn bound))
	; (phys-bound shape) -> path
	;a shape's bound in its thing's own space, a ball, or a box turned so
	(defq cx (n2q (first mid)) cy (n2q (second mid)))
	(cond
		((eql (first bound) :sphere)
			(defq r (n2q (second bound)))
			(path-gen-ellipse cx cy r r (path)))
		(:t (bind '(& hx hy &ignore) bound)
			(defq out (path))
			(each (lambda ((x y))
					(defq c (doubles x y +double_0))
					(if turn (setq c (quat-vec3-rot turn c)))
					(push out (+ cx (n2q (first c))) (+ cy (n2q (second c)))))
				(list (list (neg hx) (neg hy)) (list hx (neg hy)) (list hx hy) (list (neg hx) hy)))
			out)))

(defun phys-shaped (thing fig shape)
	;a thing of a shape: its bound drawn over it, turning with it, and the
	;box square to the world round it kept as it goes, (phys-boxes)
	(defq bound (Figure "bound") box (Figure "box"))
	(. bound :set_outline (list (list :t (phys-bound shape))))
	(def bound :fig_stroke 0xe0ffffff :fig_width 1.5 :fig_dash '(5.0 4.0))
	(. fig :add_node bound)
	(def box :fig_stroke 0xc0e0a040 :fig_width 1.0)
	(scene-add box (get :boxes stage))
	(push (get :shaped stage) (list thing box)))

(defun phys-rock (x y rx ry colour vx vy wz)
	; (phys-rock x y rx ry colour vx vy wz) -> thing
	;a rock, its outline round its middle and a point above and below it
	;as far as it is narrow, so a round one is baked a ball, the less in
	;volume, and a long one a box turned to it; tumbling at wz
	(defq world (get :ros_world stage) outline (phys-outline rx ry) d (n2d (min rx ry))
		verts (doubles +double_0 +double_0 d +double_0 +double_0 (neg d)))
	(each (lambda ((px py)) (push verts (n2d px) (n2d py) +double_0)) (partition outline 2))
	(defq shape (. world :bake verts 3) r (n2d (max rx ry))
		thing (. world :add :rock (doubles (n2d x) (n2d y) +double_0) shape
			:drift (doubles (n2d vx) (n2d vy) +double_0) :spin (doubles +double_0 +double_0 (n2d wz) +double_1 +double_0 +double_0 +double_0)
			:mass (* r r r +phys_mass) :bounce +phys_bounce)
		fig (Figure "rock"))
	(. fig :set_outline (list (list :t outline)))
	(def fig :fig_fill colour :colour colour :fig_x x :fig_y y)
	(phys-keep thing fig r)
	(phys-shaped thing fig shape)
	thing)

(defun phys-crate (x y hx hy colour vx vy wz)
	; (phys-crate x y hx hy colour vx vy wz) -> thing
	;a crate, its bound the box it is; tumbling at wz, or square to the
	;world if that is 0
	(defq dx (n2d hx) dy (n2d hy) r (max dx dy) world (get :ros_world stage)
		at (doubles (n2d x) (n2d y) +double_0) drift (doubles (n2d vx) (n2d vy) +double_0)
		thing (if (/= wz 0.0)
			(. world :add :crate at (list :box dx dy dy) :drift drift :mass (* r r r +phys_mass) :bounce +phys_bounce
				:spin (doubles +double_0 +double_0 (n2d wz) +double_1 +double_0 +double_0 +double_0))
			(. world :add :crate at (list :box dx dy dy) :drift drift :mass (* r r r +phys_mass) :bounce +phys_bounce))
		fig (Figure "crate"))
	(. fig :set_outline (list (list :t (path (neg hx) (neg hy) hx (neg hy) hx hy (neg hx) hy))))
	(def fig :fig_fill colour :colour colour :fig_x x :fig_y y)
	(phys-keep thing fig r)
	(phys-shaped thing fig (list (doubles +double_0 +double_0 +double_0) :nil (list :box dx dy dy)))
	thing)

(defun phys-boxes (fig dt)
	;each shaped thing's box square to the world, as its body has it now
	(when (eql (get :beat stage) :shapes)
		(defq world (get :ros_world stage))
		(each (lambda ((thing box))
				(bind '(lo hi) (. world :aabb thing))
				(defq x (n2q (first lo)) y (n2q (second lo)) x1 (n2q (first hi)) y1 (n2q (second hi)))
				(. box :set_outline (list (list :t (path x y x1 y x1 y1 x y1)))))
			(get :shaped stage))
		:t))

(defun phys-shapes (f c)
	;rocks and crates over the grid, each with its bound and its box
	(def stage :beat :shapes :shaped (list))
	(phys-clear)
	(scene-title "Shapes" +phys_gold 40)
	(defq over (phys-lines) boxes (Figure "boxes"))
	(. boxes :add (Custom (const phys-boxes)))
	(scene-add boxes over)
	(def stage :boxes boxes :overlay (scene-add over (get :things stage)))
	(each (lambda ((x y rx ry colour))
			(phys-rock x y rx ry colour (random-fixed -40.0 40.0) (random-fixed -40.0 40.0) (random-fixed -1.5 1.5)))
		(list (list 120.0 140.0 34.0 30.0 +phys_blue) (list 320.0 120.0 50.0 18.0 +phys_green)
			(list 520.0 150.0 30.0 28.0 +phys_pink) (list 180.0 330.0 46.0 16.0 +phys_violet)
			(list 440.0 320.0 38.0 22.0 +phys_blue) (list 320.0 260.0 26.0 25.0 +phys_green)))
	(phys-crate 80.0 240.0 26.0 26.0 +phys_grey 30.0 -20.0 0.0)
	(phys-crate 560.0 280.0 34.0 16.0 +phys_grey -30.0 25.0 1.2)
	(phys-crate 420.0 410.0 22.0 22.0 +phys_grey 20.0 -35.0 -0.9)
	(scene-say '("A thing is a ball or a box, a shape of its own baked to its bound,"
		"the dashed: turned as it tumbles, the world keeping the box round it") 8.0 phys-shapes-filed))

(defun phys-shapes-filed (f c)
	(scene-say '("and that box, the gold, is what the grid files it by, in every"
		"cell it covers; then its bound is met, never more than it is") 7.0 phys-narrows))

;;;;;;;;;;;;;;;;
; a narrow test of the app's own, its outlines
;;;;;;;;;;;;;;;;

(defun phys-star (points r inner)
	; (phys-star points r inner) -> path
	;a star of so many points, out to r and in to inner of it between
	(defq out (path) step (/ +fp_pi (n2q points)))
	(times (* 2 points)
		(defq a (* (n2q (!)) step) k (if (odd? (!)) (* r inner) r))
		(push out (* k (cos a)) (* k (sin a))))
	out)

(defun phys-placed (collide body x y)
	; (phys-placed collide body x y) -> path
	;a body's outline, the shape its narrow test keeps, turned as its thing
	;is and put at x y, as its figure is drawn
	(defq spin (elem-get (get :spins (phys-mover)) (elem-get (get :owners collide) body))
		a (n2q (* +double_2 (atan2 (elem-get spin 6) (elem-get spin 3)))) c (cos a) s (sin a)
		outline (. collide :shape body))
	(mat3x2-vec2-mul (fixeds c (neg s) x s c y) outline (cat outline)))

(defun phys-pair (collide a b)
	; (phys-pair collide a b) -> (path path)
	;two bodies' outlines where they are, b put by a the nearest way round
	;the world
	(defq mover (phys-mover) owners (get :owners collide)
		pa (. mover :place (elem-get owners a))
		d (collide-near-of (nums-sub (. mover :place (elem-get owners b)) pa) (get :wrap collide))
		x (n2q (first pa)) y (n2q (second pa)))
	(list (phys-placed collide a x y) (phys-placed collide b (+ x (n2q (first d))) (+ y (n2q (second d))))))

(defun phys-narrow (collide a b)
	; (phys-narrow collide a b) -> :t | :nil
	;the narrow test, asked only of two whose bounds meet: their bounds lit
	;amber, and do their outlines touch, (poly-hit?), polygon to polygon
	(defq owners (get :owners collide) figs (get :figs stage))
	(each (# (def (get :bound (elem-get figs (elem-get owners %0))) :lit +phys_lit)) (list a b))
	(bind '(pa pb) (phys-pair collide a b))
	(poly-hit? (list pa) (list pb)))

(defun phys-lit (fig dt)
	;a bound amber while its pair is asked, white again after
	(defq lit (get :lit fig))
	(def fig :lit (max 0 (dec lit)) :fig_stroke (if (> lit 0) +phys_amber +phys_dashes))
	:t)

(defun phys-touch (a b way depth stands)
	;two whose outlines touch, the narrow test said: bounced, and where they
	;cross drawn white a moment, (poly-intersect)
	(defq mover (phys-mover) world (get :ros_world stage) collide (. world :collide)
		radii (get :radii stage) ra (elem-get radii a) rb (elem-get radii b))
	(when (< (. mover :hit a b way +double_0 ra rb) +double_0)
		(bind '(pa pb) (phys-pair collide (. world :body a) (. world :body b)))
		(when (nempty? (defq cross (poly-intersect (list pa) (list pb))))
			(defq fig (Figure "cross"))
			(. fig :set_outline (map (# (list :t %0)) cross))
			(def fig :fig_fill 0xffffffff)
			(. fig :add (Tween :fig_alpha 0.0 0.6 (const ease-in) (lambda (f c) (. f :kill))))
			(scene-add fig (get :things stage)))))

(defun phys-spiky (outline r x y colour vx vy wz)
	; (phys-spiky outline r x y colour vx vy wz) -> thing
	;a thing of a ball's bound round an outline with points and hollows, its
	;narrow test the app's, and the outline kept for it
	(defq world (get :ros_world stage) rd (n2d r)
		thing (. world :add :spiky (doubles (n2d x) (n2d y) +double_0) (list :sphere rd)
			:drift (doubles (n2d vx) (n2d vy) +double_0) :mass (* rd rd rd +phys_mass) :bounce +phys_bounce
			:spin (doubles +double_0 +double_0 (n2d wz) +double_1 +double_0 +double_0 +double_0))
		fig (Figure "spiky") bound (Figure "bound"))
	(. fig :set_outline (list (list :t outline)))
	(def fig :fig_fill colour :colour colour :fig_x x :fig_y y)
	(. bound :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 r r (path)))))
	(def bound :fig_stroke +phys_dashes :fig_width 1.5 :fig_dash '(5.0 4.0) :lit 0)
	(. bound :add (Custom (const phys-lit)))
	(. fig :add_node bound)
	(def fig :bound bound)
	(phys-keep thing fig rd)
	(. (. world :collide) :narrow (. world :body thing) (const phys-narrow) outline)
	thing)

(defun phys-narrows (f c)
	;stars and crosses in balls far bigger than they are, met only as
	;their outlines touch
	(def stage :beat :narrow)
	(phys-clear)
	(scene-title "Narrow Tests" +phys_gold 40)
	(. (get :ros_world stage) :on :spiky :spiky (const phys-touch))
	(each (lambda ((x y r points inner colour))
			(phys-spiky (phys-star points r inner) r x y colour
				(random-fixed -45.0 45.0) (random-fixed -45.0 45.0) (random-fixed -0.9 0.9)))
		(list (list 140.0 150.0 46.0 5 0.38 +phys_gold) (list 330.0 130.0 40.0 4 0.3 +phys_blue)
			(list 510.0 160.0 44.0 6 0.45 +phys_pink) (list 180.0 320.0 42.0 4 0.3 +phys_green)
			(list 380.0 300.0 48.0 5 0.38 +phys_violet) (list 540.0 340.0 38.0 3 0.35 +phys_blue)
			(list 300.0 400.0 36.0 5 0.42 +phys_green)))
	(scene-say '("A pair whose bounds meet, amber, is asked of a narrow test of the"
		"app's own: here its outlines, polygon to polygon, (poly-hit?)") 8.0 phys-narrows-touch))

(defun phys-narrows-touch (f c)
	(scene-say '("only if they touch are they told, and bounced; where they cross"
		"flashes white, (poly-intersect), the same polygon code") 8.0 phys-kinds))

;;;;;;;;;;;;;;;;
; kinds and a handler
;;;;;;;;;;;;;;;;

(defun phys-met (a b way depth stands)
	;a red and a blue that meet: bounced by the mover's hit, and as they
	;close, sparks where they touch and both flash
	(defq mover (phys-mover) ra (elem-get (get :radii stage) a) rb (elem-get (get :radii stage) b))
	(when (< (. mover :hit a b way depth ra rb) +double_0)
		(bind '(x y &ignore) (. mover :place a))
		(defq sx (n2q (+ x (* (first way) ra))) sy (n2q (+ y (* (second way) ra))))
		(times 4 (spark-at sx sy 0xffffffff))
		(each (lambda (thing)
				(defq fig (elem-get (get :figs stage) thing))
				(. fig :add (Cues (Tween :fig_fill 0xffffffff 0.06 (const ease-out))
					(Tween :fig_fill (get :colour fig) 0.4 (const ease-in)))))
			(list a b))))

(defun phys-kinds (f c)
	;reds and blues, those of a kind bounced as before, a red and a blue
	;told to the scene's handler
	(def stage :beat :kinds)
	(phys-clear)
	(scene-title "Kinds" +phys_gold 40)
	(. (get :ros_world stage) :on :red :blue (const phys-met))
	(phys-scatter 22 (list (list :red +phys_pink) (list :blue +phys_blue)) 9.0 15.0 110.0)
	(scene-say '("What two kinds do as they meet is the app's own:"
		"a handler of the two, (. world :on :red :blue fnc)") 7.0 phys-pull))

;;;;;;;;;;;;;;;;
; a sense, and its pull
;;;;;;;;;;;;;;;;

(defun phys-pulling (fig dt)
	;the pairs the star's sense gathered this step, all pulled in one call
	(when (eql (get :beat stage) :pull)
		(. (phys-mover) :attract (get :pulls stage) +phys_reach +phys_soft +phys_dt)
		:t))

(defun phys-pull (f c)
	;a star that does not move, and dust round it, each going as fast as an
	;orbit there wants, pulled by its sense
	(def stage :beat :pull)
	(phys-clear)
	(scene-title "Senses" +phys_gold 40)
	(defq world (get :ros_world stage) mover (phys-mover)
		star (phys-ball :star 320.0 240.0 26.0 +phys_violet 0.0 0.0))
	(. mover :set star :kinematic :t :pull +phys_pull)
	(. world :sense star :pull +phys_reach)
	(def stage :pulls (. world :gather :pull :dust))
	(. (elem-get (get :figs stage) star) :add (Custom (const phys-pulling)))
	;how far its sense reaches, drawn round it
	(defq ring (Figure "sense"))
	(. ring :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 +phys_reach_px +phys_reach_px (path)))))
	(def ring :fig_stroke 0x80a070e0 :fig_width 1.5 :fig_dash '(6.0 6.0) :fig_x 320.0 :fig_y 240.0 :fig_alpha 0.0)
	(. ring :add (Rate :fig_dash_phase 8.0))
	(scene-show ring 0.8)
	(def stage :ring (scene-add ring (get :things stage)))
	(times 34
		(defq a (random-fixed 0.0 +fp_2pi) d (random-fixed 60.0 190.0)
			v (sqrt (/ +phys_pull_px d)) ux (cos a) uy (sin a))
		(phys-ball :dust (+ 320.0 (* d ux)) (+ 240.0 (* d uy)) (random-fixed 3.0 6.0)
			(elem-get +phys_colours (. stage :random (length +phys_colours))) (* v (neg uy)) (* v ux)))
	(scene-say '("A sense says what is in it: the star's, its pairs gathered and"
		"all pulled in one call, (. mover :attract)") 9.0 phys-radar))

;;;;;;;;;;;;;;;;
; asking the world: what a sense keeps, what a ray meets, what an eye sees
;;;;;;;;;;;;;;;;

(defun phys-light (seen &optional skip white)
	; (phys-light seen [skip white]) -> count
	;the things in seen, a nums, lit in their colours, or white, the rest
	;dimmed, but skip; how many of them there are
	(defq figs (get :figs stage) n 0)
	(each (lambda (thing)
			(unless (eql thing skip)
				(defq fig (elem-get figs thing))
				(cond
					((find thing seen) (++ n) (def fig :fig_fill (if white 0xffffffff (get :colour fig))))
					((def fig :fig_fill (if white (get :colour fig) +phys_dim))))))
		(get :alive stage))
	n)

(defun phys-held (fig dt)
	;what the radar's sense holds as of the world's last step lit, the rest
	;dimmed, and how many said when it changes
	(when (eql (get :beat stage) :radar)
		(defq n (phys-light (get :held stage) (get :radar stage)))
		(unless (= n (get :shown stage))
			(def stage :shown n)
			(. (get :count stage) :set_outline
				(outline-centred (scene-text (cat (str n) " held") 22 +font))))
		:t))

(defun phys-radar (f c)
	;a radar that does not move, its sense keeping what is in it: things
	;drifting through lit while they are, and how many said
	(def stage :beat :radar :shown -1)
	(scene-go (get :ring stage) 0.4)
	(phys-clear)
	(scene-title "Keep" +phys_gold 40)
	(defq world (get :ros_world stage) radar (phys-ball :radar 320.0 240.0 12.0 +phys_gold 0.0 0.0)
		over (Figure "radar") ring (Figure "sense") sweep (Figure "sweep") count (Figure "count"))
	(. (phys-mover) :set radar :kinematic :t)
	(def stage :radar radar :held (. world :keep (. world :sense radar :radar +phys_radar)) :count count)
	(. (elem-get (get :figs stage) radar) :add (Custom (const phys-held)))
	;its reach, a sweep going round it, and the count
	(. ring :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 +phys_radar_px +phys_radar_px (path)))))
	(def ring :fig_stroke 0x80e0a040 :fig_width 1.5 :fig_dash '(6.0 6.0) :fig_x 320.0 :fig_y 240.0)
	(. sweep :set_outline (list (list :nil (path 0.0 0.0 +phys_radar_px 0.0))))
	(def sweep :fig_stroke 0xc0e0a040 :fig_width 2.0)
	(. sweep :add (Rate :fig_rz 2.0))
	(. ring :add_node sweep)
	(. over :add_node ring)
	(def count :fig_fill +phys_gold :fig_x 560.0 :fig_y 100.0)
	(. over :add_node count)
	(def over :fig_alpha 0.0)
	(scene-show over 0.8)
	(def stage :overlay (scene-add over (get :things stage)))
	(phys-scatter 24 (list (list :ball +phys_blue) (list :ball +phys_green) (list :ball +phys_pink)
		(list :ball +phys_violet)) 6.0 12.0 80.0)
	(scene-say '("A sense may keep what is in it, always to hand: the sweep fills"
		"it each step, in VP, no handler run, (. world :keep sense)") 9.0 phys-beam))

(defun phys-beam-step (fig dt)
	;the beam turned on, asked of the world, and drawn to what it meets
	;first, that one lit white
	(when (eql (get :beat stage) :cast)
		(def stage :beam_a (+ (get :beam_a stage) (* +phys_turn dt)))
		(defq a (get :beam_a stage) ux (cos a) uy (sin a)
			hit (. (get :ros_world stage) :cast (doubles (n2d 320) (n2d 240) +double_0)
				(doubles (n2d ux) (n2d uy) +double_0) +phys_far)
			d (if hit (n2q (second hit)) +phys_far_px))
		(. fig :set_outline (list (list :nil (path 0.0 0.0 (* d ux) (* d uy)))))
		(def (get :spot stage) :fig_x (* d ux) :fig_y (* d uy) :fig_alpha (if hit 1.0 0.0))
		(phys-light (if hit (nums (first hit)) (nums)) :nil :t)
		:t))

(defun phys-beam (f c)
	;a beam from the middle turning round, what it meets first lit, its end
	;where it meets it
	(def stage :beat :cast :beam_a 0.0)
	(phys-clear)
	(scene-title "Cast" +phys_gold 40)
	(defq over (Figure "beam") beam (Figure "ray") spot (Figure "spot") hub (Figure "hub"))
	(def beam :fig_stroke 0xe0ffe8a8 :fig_width 2.0)
	(. beam :add (Custom (const phys-beam-step)))
	(. spot :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 5.0 5.0 (path)))))
	(def spot :fig_fill 0xffffffff)
	(. beam :add_node spot)
	(. hub :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 8.0 8.0 (path)))))
	(def hub :fig_fill +phys_gold)
	(def stage :spot spot)
	(each (# (. over :add_node %0)) (list beam hub))
	(def over :fig_x 320.0 :fig_y 240.0 :fig_alpha 0.0)
	(scene-show over 0.6)
	(def stage :overlay (scene-add over (get :things stage)))
	(phys-scatter 30 (list (list :ball +phys_blue) (list :ball +phys_green) (list :ball +phys_pink)
		(list :ball +phys_violet)) 9.0 18.0 50.0)
	(scene-say '("A ray asked of the world: what it meets first, and how far along,"
		"(. world :cast from way far), a sight line, a laser, a shot") 9.0 phys-eye))

(defun phys-eye-step (fig dt)
	;the eye turned on, the world asked what is inside its two sides and no
	;further than it sees, those lit, and its field drawn
	(when (eql (get :beat stage) :view)
		(def stage :eye_a (+ (get :eye_a stage) (* +phys_turn dt)))
		(defq a (get :eye_a stage) l (- (+ a +phys_half) +fp_hpi) r (+ (- a +phys_half) +fp_hpi)
			;each side a plane through the eye, its way in
			sides (doubles (n2d (cos l)) (n2d (sin l)) +double_0 (n2d (cos r)) (n2d (sin r)) +double_0)
			seen (. (get :ros_world stage) :view (doubles (n2d 320) (n2d 240) +double_0) sides +phys_sight)
			field (path 0.0 0.0))
		(times 13
			(defq b (+ (- a +phys_half) (* (n2q (!)) (/ +phys_half 6.0))))
			(push field (* +phys_sight_px (cos b)) (* +phys_sight_px (sin b))))
		(. fig :set_outline (list (list :t field)))
		(phys-light seen)
		:t))

(defun phys-eye (f c)
	;an eye in the middle turning round, the things in its field lit
	(def stage :beat :view :eye_a 0.0)
	(phys-clear)
	(scene-title "View" +phys_gold 40)
	(defq over (Figure "eye") field (Figure "field") pupil (Figure "pupil"))
	(def field :fig_fill 0x30e0a040 :fig_stroke 0x80e0a040 :fig_width 1.5)
	(. field :add (Custom (const phys-eye-step)))
	(. pupil :set_outline (list (list :t (path-gen-ellipse 0.0 0.0 9.0 9.0 (path)))))
	(def pupil :fig_fill +phys_gold)
	(each (# (. over :add_node %0)) (list field pupil))
	(def over :fig_x 320.0 :fig_y 240.0 :fig_alpha 0.0)
	(scene-show over 0.6)
	(def stage :overlay (scene-add over (get :things stage)))
	(phys-scatter 26 (list (list :ball +phys_blue) (list :ball +phys_green) (list :ball +phys_pink)
		(list :ball +phys_violet)) 7.0 14.0 45.0)
	(scene-say '("An eye asked what it sees: the things inside its sides and no"
		"further than far, (. world :view eye sides far), what a camera draws") 9.0 phys-fixed))

;;;;;;;;;;;;;;;;
; a static world
;;;;;;;;;;;;;;;;

(defun phys-drop (fig)
	;a ball dropped in from the top, falling
	(defq thing (phys-ball :ball (random-fixed 90.0 550.0) 20.0 (random-fixed 6.0 12.0)
		(elem-get +phys_colours (. stage :random (length +phys_colours))) (random-fixed -30.0 30.0) 0.0))
	(. (phys-mover) :set thing :accel +phys_fall :bounce +phys_fall_bounce))

(defun phys-fixed (f c)
	;shelves and a floor that never move, of a group, balls falling on them
	(def stage :beat :fixed)
	(phys-clear)
	(scene-title "A Static World" +phys_gold 40)
	(defq world (get :ros_world stage) walls (scene-add (Figure "walls") (get :things stage)))
	(def stage :walls walls)
	(each (lambda ((x y hx hy))
			(. world :fix :walls :wall (doubles (n2d x) (n2d y) +double_0) (list :box (n2d hx) (n2d hy) +phys_deep))
			(phys-box x y hx hy +phys_grey walls))
		'((200.0 210.0 120.0 7.0) (440.0 300.0 120.0 7.0) (320.0 405.0 300.0 8.0)))
	(defq spout (scene-add (Figure "spout")))
	(. spout :add (Emit 3.0 (const phys-drop) 7.0))
	(scene-say '("A static world is fixed things in groups, a shelf, a stone, a wall:"
		"made as they are wanted, (. world :fix :walls ...)") 8.0 phys-unfix))

(defun phys-unfix (f c)
	;the group let go of, and what was on it falls
	(. (get :ros_world stage) :unfix :walls)
	(scene-go (get :walls stage) 0.3)
	(scene-say '("and let go of together, (. world :unfix :walls)") 4.0 phys-demos))

;;;;;;;;;;;;;;;;
; the demos, and the end
;;;;;;;;;;;;;;;;

(defun phys-demos (f c)
	;the three demos that stand on the one world
	(def stage :beat :demos)
	(phys-clear)
	(scene-title "One World" +phys_gold 40)
	(each (lambda (name colour y)
			(defq word (scene-word name 30 320.0 y colour))
			(scene-show word 0.5 (* 0.6 (n2q (!)))))
		'("Flight" "Space" "Water") (list +phys_green +phys_violet +phys_blue) '(160.0 240.0 320.0))
	(scene-say '("Flight, Space and Water each stand on one such world,"
		"and so does this film: every move in it is the world's") 7.0 phys-end))

(defun phys-end (f c)
	;all goes, and a moment later it all begins again
	(each (# (scene-go %0 1.0)) (. stage :find_nodes "word"))
	(scene-go (get :title stage) 1.0)
	(scene-go (get :caption stage) 1.0)
	(defq clock (Figure "clock"))
	(. clock :add (Wait 2.0 (lambda (f c) (setq restart :t))))
	(scene-add clock))
