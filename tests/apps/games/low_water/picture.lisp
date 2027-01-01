;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")
(import "apps/games/low_water/picture.inc")
(import "apps/games/low_water/pages.inc")

(report-header "Low Water: a frame put together")

(defq s (session-make (progress-make)) fx (fx-make) dress (dressing-make 0 0) size '(64 36))
(mission-start s)
(defq g (get :game s))

;the meshes: each triangle goes round so it is seen from outside
(defun outward? (verts stride)
	; (outward? verts stride) -> :nil | :t
	;is every triangle that has an area, of a shape about 0
	(every (lambda (tri)
			(bind '(a b c) (map (# (nums-convert (slice %0 0 3) (doubles))) (partition tri stride)))
			(bind '((ax ay az) (bx by bz) (cx cy cz)) (list a (nums-sub b a) (nums-sub c a)))
			;the way it faces, by its two sides, is not in toward 0
			(>= (+ (* ax (- (* by cz) (* bz cy))) (* ay (- (* bz cx) (* bx cz))) (* az (- (* bx cy) (* by cx)))) (/ +double_-1 (const (n2d 1000000)))))
		(partition verts (* 3 stride))))
(assert-eq "a cube is twelve triangles" (* 36 6) (length (cube-verts)))
(assert-true "seen from outside" (outward? (cube-verts) 6))
(assert-true "a ball too" (outward? (ball-verts 8 6) 6))
(assert-eq "a grid is two a square" (* 9 6 2) (length (grid-verts 3)))

;the eye
(defun eye-now (&rest vals)
	; (eye-now [key val] ...) -> (x y z yaw pitch)
	;with the game so, and as it was after
	(defq was (map (# (list %0 (get %0 g))) (map (const first) (partition vals 2))))
	(if (nempty? vals) (apply (const def) (cat (list g) vals)))
	(defq eye (camera-of s))
	(each (lambda ((key val)) (def g key val)) was)
	eye)
(assert-list-eq "the runner's eyes" (list (get :x g) (eye-height g) (get :z g) (get :yaw g) (get :pitch g)) (eye-now))
(assert-true "bob as they walk" (> (second (eye-now :bob +double_1)) (second (eye-now))))
(assert-true "but not in the air" (eql (second (eye-now :bob +double_1 :rise +double_1)) (second (eye-now :rise +double_1))))
(assert-true "a shot kicks them up" (> (last (eye-now :flash_time (dbl 0.1))) (last (eye-now))))
(assert-true "a scattergun's more" (> (last (eye-now :flash_time (dbl 0.1) :weapon :scatter)) (last (eye-now :flash_time (dbl 0.1)))))
(assert-true "a blow shakes them" (nql (eye-now :shake +double_1) (eye-now)))

;the mood
(defun mood-now (key val)
	(defq was (get key g))
	(def g key val)
	(defq mood (mood-of s))
	(def g key was)
	mood)
(def s :fade +double_0)
(assert-true "calm is not hurt" (= (first (mood-of s)) +double_0))
(assert-true "a blow is" (> (first (mood-now :damage_time +double_1)) (dbl 0.5)))
(assert-true "nearly dead is" (> (first (mood-now :health 1)) +double_0))
(def s :outcome_time +double_5)
(assert-true "lost is grey" (> (second (mood-now :status :lost)) (dbl 0.8)))
(def s :outcome_time +double_0)
(assert-true "the deeper of the pool and the surge" (> (progn (def g :flood +double_1) (waterline g)) (dbl 0.99)))
(def g :flood +double_0)

;the lamps: all sixteen are given, however few there are
(defq vals (lamp-vals (list (dvec 1 2 3 4 5 6 7))))
(assert-eq "sixteen of two" 32 (length vals))
(assert-list-eq "a lamp's reach is with its place" (list (dvec 1 2 3 4) (dvec 5 6 7)) (map! (const second) (list vals) 0 2))
(assert-true "the rest are dark" (some! (# (every (# (= %0 +double_0)) (second %0))) (list vals) :t 2 -1))

;the draws
(page-new (first size) (second size))
(page-draw s)
(defun files-of (draw) (elem-get draw 4))
(bind '(draws passes) (picture-frame s fx dress 9 *ink* size :t 50))
(assert-list-eq "the passes in the order they are read" '("scene" "bright" "near_across" "near" "wide_across" "wide") (map (const first) passes))
(assert-list-eq "the scene a part of the size" '(32 18) (slice (first passes) 1 3))
(assert-list-eq "over them the picture and what is written" (list *finish_files* *ink_files*) (map files-of draws))
(defq scene (elem-get (first passes) 4))
(assert-eq "the dressing is a mesh the render has" 9 (second (first (second scene))))
(assert-true "the weapon is drawn" (some (# (and (list? (second %0)) (= 6 (length %0)))) scene))
(bind '(flat none) (picture-frame s fx dress 9 *ink* size :nil 50))
(assert-list-eq "the nodes have no passes" '() none)
(assert-true "and no draw that reads one" (every (# (empty? (elem-get %0 3))) flat))
(assert-eq "but draw the same" (+ (length scene) 1) (length flat))
(def g :status :lost)
(assert-true "no weapon once lost" (< (length (first (picture-frame s fx dress 9 *ink* size :nil 50))) (length flat)))
(def g :status :playing)

;a frame of it drawn, here, by the shaders
(defq canvas (canvas-shared (first size) (second size) 1) render (Render-tris canvas (first *box_files*) (second *box_files*)))
(. render :mode :cpu)
(picture-meshes render)
(. render :mesh 9 (first dress) (first *box_files*))
(defun shown (draws)
	; (shown draws) -> (argb ...)
	;the pixels of a frame of them, 4 bytes each
	(. render :frame draws)
	(while (. render :busy) (. render :read (list (mail-mbox)) 0))
	(pixmap-write (getf canvas +canvas_pixmap 0) (defq stream (memory-stream)) 32)
	(stream-seek stream 0 0)
	(partition (read-blk stream (* 4 (first size) (second size))) 4))
(defq seen (list))
(each (# (unless (find %0 seen) (push seen %0))) (shown flat))
(assert-true "it is a picture" (> (length seen) 200))

;what is written later is over what was before, however little nearer
(defq pixel (lambda (x y) (elem-get (shown (ink-draws *ink* (first size) (second size))) (+ x (* y (first size))))))
(page-new (first size) (second size))
(rect 0 0 20 20 +red) (rect 5 5 10 10 +teal)
(defq under (pixel 2 2) over (pixel 10 10))
(assert-true "a rectangle over another" (nql under over))
(times 400 (rect 0 0 20 20 +red)) (rect 5 5 10 10 +teal)
(assert-list-eq "over four hundred" (list under over) (list (pixel 2 2) (pixel 10 10)))
(. render :close)
