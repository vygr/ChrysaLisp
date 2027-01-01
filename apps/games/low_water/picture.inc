;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, a frame put together for a (Render-tris): the meshes there
; are, (picture-meshes), where the eye is, (camera-of), how the picture is
; graded, (mood-of), and the draws of it and the passes under them,
; (picture-frame).
;
; On the GPU the scene is drawn as light, into a picture of its own, and
; the bright of that spread near and wide, then all of it graded onto the
; canvas, (the passes). The nodes have no passes, and have the scene graded
; as it is drawn. What is written over it, hud.inc's, is the last draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./scene.inc")
(import "./bodies.inc")
(import "./dressing.inc")
(import "./fx.inc")
(import "./session.inc")
(import "lib/math/matrix.inc")
(import "lib/math/view.inc")
(import "lib/gpu/shapes.inc")

;the app's own files, from where it is
(defq *low_root* (path-to-file))

(enums +mesh 0
	(enum cube globe grid square quad)
	;the fixed boxes of the sector, a new number each time
	(enum dressing))

;module
(env-push)

(defq +sky_vertex "lib/gpu/shaders/sky_vertex.shader"
	*box_files* :nil *glow_files* :nil *speck_files* :nil *spark_files* :nil *water_files* :nil *ink_files* :nil
	*haze_files* :nil *bright_files* :nil *blur_files* :nil *finish_files* :nil
	;how the eye sees: how near and how far, and the far of the title's
	+near (dbl 0.05) +far (dbl 90)
	;the squares of the sea's grid either way
	+grid_size 72
	;the lens, its focal length, and that much more to aim
	+focal (dbl 1.43) +focal_aim (dbl 0.6) +torch (dbl 0.8)
	+unity (list quote (mat4x4-unity))
	;the weapon's depth, before all else there is
	+to_front (list quote (dvec 1.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.05 -0.95 0.0 0.0 0.0 1.0)))

;the pairs of files, by where the app is
(defq *box_files* (list (cat *low_root* "box_vertex.shader") (cat *low_root* "scene_lit.shader"))
	*glow_files* (list (first *box_files*) (cat *low_root* "glow.shader"))
	*speck_files* (list (cat *low_root* "speck_vertex.shader") (second *box_files*))
	*spark_files* (list (first *speck_files*) (second *glow_files*))
	*water_files* (list (cat *low_root* "water_vertex.shader") (second *box_files*))
	*ink_files* (list (cat *low_root* "hud_vertex.shader") (cat *low_root* "hud_ink.shader"))
	*haze_files* (list +sky_vertex (cat *low_root* "haze.shader"))
	*bright_files* (list +sky_vertex (cat *low_root* "bright.shader"))
	*blur_files* (list +sky_vertex (cat *low_root* "blur.shader"))
	*finish_files* (list +sky_vertex (cat *low_root* "finish.shader")))

(defun corners (points)
	;places as the numbers of a mesh
	(nums-convert (apply (const doubles) (apply (const cat) points)) (floats)))

(defun cube-verts ()
	; (cube-verts) -> floats
	;a cube from -1 to 1, a vertex its corner and the way its face looks,
	;each face counter clockwise as seen from outside
	(defq out (list))
	(dbls (each (lambda ((n u v))
				(each (lambda ((a b))
						(push out (map (# (+ %0 (* a %1) (* b %2))) n u v) n))
					'((-1.0 -1.0) (1.0 -1.0) (1.0 1.0) (-1.0 -1.0) (1.0 1.0) (-1.0 1.0))))
			;the way out, and two along the face that turn to it
			'(((1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0)) ((-1.0 0.0 0.0) (0.0 0.0 1.0) (0.0 1.0 0.0))
				((0.0 1.0 0.0) (0.0 0.0 1.0) (1.0 0.0 0.0)) ((0.0 -1.0 0.0) (1.0 0.0 0.0) (0.0 0.0 1.0))
				((0.0 0.0 1.0) (1.0 0.0 0.0) (0.0 1.0 0.0)) ((0.0 0.0 -1.0) (0.0 1.0 0.0) (1.0 0.0 0.0)))))
	(corners out))

(defun ball-verts (segs rings)
	; (ball-verts segs rings) -> floats
	;a ball of radius 1, a vertex its place and the way out, the same
	(corners (map (lambda (v) (defq p (map! (const n2d) (list v) 0 3)) (cat p p)) (partition (globe-verts segs rings) 5))))

(defun grid-verts (size)
	; (grid-verts size) -> floats
	;a flat grid from -1 to 1, a vertex its two numbers, seen from above
	(defq out (list) line (map! (lambda () (- (/ (n2d (* 2 (!))) (n2d size)) +double_1)) '() 0 (inc size)))
	(times size
		(defq z0 (elem-get line (!)) z1 (elem-get line (inc (!))))
		(times size
			(defq x0 (elem-get line (!)) x1 (elem-get line (inc (!))))
			(push out (list x0 z0 x0 z1 x1 z1 x0 z0 x1 z1 x1 z0))))
	(corners out))

(defun picture-meshes (render)
	; (picture-meshes render)
	;the meshes every sector is drawn of
	(.-> render
		(:mesh +mesh_cube (cube-verts) (first *box_files*))
		(:mesh +mesh_globe (ball-verts 20 12) (first *box_files*))
		(:mesh +mesh_grid (grid-verts +grid_size) (first *water_files*))
		(:mesh +mesh_square (sky-verts) +sky_vertex)
		(:mesh +mesh_quad (nums-convert (dvec 0.0 0.0 0.0 1.0 1.0 1.0 0.0 0.0 1.0 1.0 1.0 0.0) (floats)) (first *ink_files*))))

(defun title-camera (time)
	; -> (x y z yaw pitch)
	;the title's eye, adrift by the lock's floodgate
	(dbls (list (+ 4.0 (* 0.6 (sin (* time 0.07)))) (+ 1.5 (* 0.08 (sin (* time 0.13)))) (- (* 0.15 (sin (* time 0.05))) 0.45)
			(* 0.12 (sin (* time 0.06))) (- (* 0.03 (sin (* time 0.09))) 0.12))))

(defun camera-of (s)
	; (camera-of s) -> (x y z yaw pitch)
	;where a session is seen from, and which way: the runner's eyes, that
	;bob with their step, and are shaken by a blow and kicked by a shot
	(defq g (get :game s) time (get :clock s))
	(if (menu? s) (title-camera time)
		(dbls (defq shake (min 1.0 (get :shake g)) shake (* shake shake) bob (if (= (get :rise g) 0.0) (- 1.0 (* 0.7 (get :aim g))) 0.0))
			(list (+ (get :x g) (* 0.05 shake (sin (* time 53.0))))
				(+ (eye-height g) (* bob 0.035 (abs (sin (get :bob g)))) (* 0.04 shake (sin (* time 61.0))))
				(+ (get :z g) (* 0.05 shake (cos (* time 47.0))))
				(+ (get :yaw g) (* 0.03 shake (sin (* time 37.0))))
				(+ (get :pitch g) (* 0.05 shake (sin (* time 43.0)))
					(* 0.2 (get :flash_time g) (if (eql (get :weapon g) :scatter) 1.5 0.5)))))))

(defun mood-of (s)
	; (mood-of s) -> (hurt grey fade exposure)
	(defq g (get :game s) fade (get :fade s))
	(dbls (if (menu? s) (dvec 0.0 0.0 fade 0.85)
			(defq health (get :health g) lost (eql (get :status g) :lost))
			(dvec
				(min 1.0 (+ (* 0.7 (get :damage_time g)) (if (< 0 health 35) (* 0.35 (+ 1.0 (sin (* 6.0 (get :clock s))))) 0.0)))
				(if lost (min 0.85 (get :outcome_time s)) 0.0) (max fade (transit-fade g)) 1.0))))

(defun waterline (g)
	; (waterline g) -> height
	;how high the water of the sector stands, its pools' or the surge
	(dbls (max (get :flood g) (- (* 0.46 (get :water_level g)) 0.14))))

(defq +lamp_names (list quote (map! (# (sym (cat "lamp" (str (!))))) '() 0 +scene_lamps))
	+hue_names (list quote (map! (# (sym (cat "hue" (str (!))))) '() 0 +scene_lamps)))

(defun lamp-vals (lamps)
	; (lamp-vals lamps) -> ((name val) ...)
	;the sixteen lamps' inputs, those there are not dark
	(defq out (list) dark (const (list quote (list (fill (cap 4 (doubles)) 4 +double_0) (fill (cap 3 (doubles)) 3 +double_0)))))
	(times +scene_lamps
		(defq i (!))
		(bind '(at hue) (cond ((< i (length lamps)) (defq l (elem-get lamps i)) (list (slice l 0 4) (slice l 4 7))) (dark)))
		(push out (list (elem-get +lamp_names i) at) (list (elem-get +hue_names i) hue)))
	out)

(defun instances (mesh sheet)
	;a mesh, an instance for each on a sheet
	(list mesh (nums-convert sheet (floats))))

(defun draws-of (kinds)
	;the draws of those (mesh sheet vvals pvals files [cull]) with anything
	;on their sheet
	(map (lambda ((mesh sheet vvals pvals files &optional cull))
			(cat (list (instances mesh sheet) vvals pvals '() files) (if cull (list cull) '())))
		(filter (# (nempty? (second %0))) kinds)))

(defun weapon-draws (s eye right up forward lens pvals)
	;the weapon held, at the front of all, with its own light
	(sheets-new)
	(weapon-draw (get :game s) (get :sway_x s) (get :sway_y s))
	(defq stand (mat4x4-axes right up forward eye) view (list (list 'stand stand) (list 'lens (mat4x4-mul +to_front lens)))
		pvals (cat (list (list 'held +double_1) (list 'torch +double_0)) pvals))
	;its ways are not a right hand's, so every triangle of it is drawn
	(draws-of (list (list +mesh_cube *boxes* view pvals *box_files* :none) (list +mesh_globe *balls* view pvals *box_files* :none)
		(list +mesh_cube *glows* view pvals *glow_files* :none))))

(defun scene-draws (s fx dress dress_mesh w h raw)
	;a session's scene for a frame of a size, raw 1 for light and 0 for a
	;picture graded as it is drawn
	(defq g (shown-game s) time (get :clock s) sector (game-sector g) menu (menu? s))
	(bind '(x y z yaw pitch) (camera-of s))
	(dbls (defq cy (cos yaw) sy (sin yaw) cp (cos pitch) sp (sin pitch) eye (dvec x y z) right (dvec cy 0.0 sy)
			forward (dvec (* cp sy) sp (- 0.0 (* cp cy))) up (dvec (- 0.0 (* sp sy)) cp (* sp cy))
			spread (/ 1.0 (+ +focal (if menu 0.0 (* +focal_aim (get :aim g)))))
			lens (view-matrix (view-lens (view-spread spread w h) spread +near +far) (view-look right up forward) eye)
			theme (elem-get +themes (get :theme sector)) fog (slice theme 0 3) flash (get :flash fx) water (waterline g)))
	(sheets-new)
	(scene-draw g fx time dress)
	(defq grading (list (list 'raw raw) (list 'time time) (list 'frame (doubles (n2d w) (n2d h))) (list 'mood (mood-of s)))
		pvals (cat grading (list (list 'eye eye) (list 'look_way forward) (list 'right_way right) (list 'fog fog)
				(list 'sky (slice theme 3 6)) (list 'ground (slice theme 6 9)) (list 'thick (elem-get theme 9)) (list 'tide (elem-get theme 10))
				(list 'flash flash) (list 'water water) (list 'torch (if menu +double_0 +torch)) (list 'held +double_0))
			(lamp-vals (lamps-chosen *lamps* dress x z)))
		view (list (list 'stand +unity) (list 'lens lens)) waves (list (list 'lens lens) (list 'time time)
			(list 'breaker (doubles (ifn (get :wave_front g) (const (dbl -1000))) (ifn (get :wave_dir g) +double_1) +wave_height)))
		;the specks have their own time, that stands still in a pause
		thrown (list (list 'lens lens) (list 'time (get :time fx)) (list 'water water)))
	(cat (list (list +mesh_square '() (cat (list (list 'fog fog) (list 'flash flash)) grading) '() *haze_files* :none)
			(list (list +mesh_cube dress_mesh) view pvals '() *box_files*))
		(draws-of (list (list +mesh_cube *boxes* view pvals *box_files*) (list +mesh_globe *balls* view pvals *box_files*)
			(list +mesh_cube (get :solid fx) thrown pvals *speck_files*)))
		(if (or menu (eql (get :status g) :lost)) '() (weapon-draws s eye right up forward lens pvals))
		(draws-of (list (list +mesh_cube *wet* view pvals *box_files*) (list +mesh_grid *seas* waves pvals *water_files* :none)
			(list +mesh_cube *glows* view grading *glow_files*) (list +mesh_cube (get :light fx) thrown grading *spark_files*)))))

(defun ink-draws (ink w h)
	; (ink-draws ink w h) -> draws
	;what is written over it, all of it in front of the weapon held, the
	;last written nearest
	(defq step (/ (dbl 0.03) (n2d (max 1 (length ink)))))
	(draws-of (list (list +mesh_quad ink (list (list 'frame (doubles (n2d w) (n2d h) step))) '() *ink_files* :none))))

(defun glow-passes (w h)
	; (glow-passes w h) -> passes
	;the bright of the scene, of a size, spread across and down, twice: at
	;half the size and at an eighth
	(defq part (lambda (n) (list (max 1 (/ w n)) (max 1 (/ h n)))) half (part 2) wide (part 8)
		step (lambda (across size) (list (list 'step (if across (doubles (recip (n2d (first size))) +double_0) (doubles +double_0 (recip (n2d (second size))))))))
		pass (lambda (name size pvals from files)
			(list name (first size) (second size) :nil (list (list +mesh_square '() pvals (list (cat "p " from)) files)))))
	(list (pass "bright" half (list (list 'texel (doubles (recip (n2d w)) (recip (n2d h))))) "scene" *bright_files*)
		(pass "near_across" half (step :t half) "bright" *blur_files*)
		(pass "near" half (step :nil half) "near_across" *blur_files*)
		(pass "wide_across" wide (step :t wide) "near" *blur_files*)
		(pass "wide" wide (step :nil wide) "wide_across" *blur_files*)))

(defun picture-frame (s fx dress dress_mesh ink size gpu scale)
	; (picture-frame s fx dress dress_mesh ink size gpu scale) -> (draws passes)
	;a session as it is now, its sector's dressing, (dressing-make), its
	;boxes the mesh of that number, and what is written over it: the draws
	;of a frame of a size, and for the GPU the passes under them, the scene
	;drawn at a part of the size, in 100
	(bind '(w h) size)
	(cond
		(gpu
			(defq sw (max 8 (/ (* w scale) 100)) sh (max 8 (/ (* h scale) 100)))
			(list (cat (list (list +mesh_square '() (list (list 'mood (mood-of s)) (list 'time (get :clock s))) '("p scene" "p near" "p wide") *finish_files*))
					(ink-draws ink w h))
				(cat (list (list "scene" sw sh :t (scene-draws s fx dress dress_mesh sw sh +double_1))) (glow-passes sw sh))))
		(:t (list (cat (scene-draws s fx dress dress_mesh w h +double_0) (ink-draws ink w h)) '()))))

;module
(export-symbols '(*box_files* ink-draws *water_files* *glow_files* *speck_files* *spark_files* *ink_files* *haze_files* *bright_files* *blur_files* *finish_files*
	cube-verts ball-verts grid-verts picture-meshes camera-of mood-of waterline lamp-vals glow-passes picture-frame ink-draws))
(env-pop)
