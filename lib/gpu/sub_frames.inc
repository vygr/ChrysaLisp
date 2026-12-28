;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Sub-frames, all of a frame smoothed when the GPU draws it: the frame
; drawn as two, three or four passes, each moved a part of a pixel its
; own way round the pixel's middle, and shown as their mean,
; lib/gpu/shaders/frames_mean.shader, drawn over all of the frame. Each
; pass is all of the scene, so whatever changes within a pixel is
; smoothed, not only the edges of things: fine grain and patterns, a
; sheen's glints, thin things, the edges of shade. They sit evenly round
; a ring, turned half the way between two of them each frame, so in two
; frames a pixel is caught at twice as many places and the eye sees
; their mean.
;
; The scene is sent the once: the first pass has the draws, those after
; are :same, and each is moved by the GPU, its jitter, (gpu-frame-jitter),
; all of it however the app made its view. A pixel shader that reads a
; picture of the frame's own pixels can read it moved the same, (jitter);
; one of the world, a sun's map, is read where the place is, which the
; jitter has moved already, so the edges of the shade are smoothed too.
; The pictures the passes drew are kept by the GPU's child, and read by
; the mean.
;
; An app's GPU ladder has +sub_frames_rungs rungs on top of its own,
; (Details) of lib/gpu/detail.inc: four sub-frames at the first, then
; three, then two, then one from there on down, (sub-frames-rung).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./render_farm.inc")
(import "./shapes.inc")

;module
(env-push)

;the most sub-frames, and the rungs of a ladder they take; how far from
;the pixel's middle each is, of a pixel, and the ring's turn; the names
;of their passes and of what each drew, as a picture; and the pair the
;mean is drawn with
(defq +sub_frames_most 4 +sub_frames_rungs 3 +sub_frames_reach (n2d 0.35) +sub_frames_tilt (n2d 0.4636)
	+sub_frames_names ''("f0" "f1" "f2" "f3") +sub_frames_pictures ''("p f0" "p f1" "p f2" "p f3")
	+sub_frames_files ''("lib/gpu/shaders/sky_vertex.shader" "lib/gpu/shaders/frames_mean.shader"))

(defun sub-frames-rung (rung)
	; (sub-frames-rung rung) -> num
	;how many sub-frames at a rung of the GPU's ladder, 0 all of it
	(max 1 (- +sub_frames_most rung)))

(defun sub-frames-past (rung)
	; (sub-frames-past rung) -> num
	;the rung of the app's own ladder at a rung of the GPU's, the rungs of
	;the sub-frames being on top
	(max 0 (- rung +sub_frames_rungs)))

(defun sub-frames-turns (n frame)
	; (sub-frames-turns n frame) -> (angle ...)
	;the way round the ring of each of n sub-frames, frame the count of
	;frames, whose oddness turns them half the way between two
	(defq step (/ +double_2pi (n2d n)) turn (+ +sub_frames_tilt (* (n2d (% frame 2)) step +double_1/2)))
	(map! (lambda () (+ turn (* (n2d (!)) step))) '() 0 n))

(defun sub-frames-mesh (render mesh)
	; (sub-frames-mesh render mesh) -> render
	;the square over all of the frame the mean is drawn on, as the mesh of
	;that number of the render's
	(. render :mesh mesh (sky-verts) (first +sub_frames_files)))

;the mean of n sub-frames, over the square mesh
(defun mean-draw (mesh n)
	(list mesh '()
		;those past n not counted: what each last drew is read but not drawn
		;again. A picture is named the once in a draw, one named twice and
		;the GPU draws none of it
		(list (list 'third (if (>= n 3) +double_1 +double_0))
			(list 'fourth (if (>= n 4) +double_1 +double_0)))
		+sub_frames_pictures +sub_frames_files))

(defun over-draw (mesh n over)
	; (over-draw mesh n (files pvals pictures draws)) -> draw
	;the mean by the app's own shader, told of each but the first if it is
	;counted, and its own pictures after the four
	(bind '(files pvals pictures &ignore) over)
	(list mesh '()
		(cat (map (# (list %0 (if (> n (inc (!))) +double_1 +double_0))) '(second third fourth)) pvals)
		(cat +sub_frames_pictures pictures) files))

(defun sub-frames-frame (render draws passes n frame mesh &optional over)
	; (sub-frames-frame render draws passes n frame mesh [over]) -> :nil | :t
	;a frame given to the render, (. render :frame), as the mean of n
	;sub-frames if the GPU draws it and n is more than one, after the
	;passes, else as it is: no sub-frames on the CPU. mesh is the number of
	;the render's square, (sub-frames-mesh), frame the count of frames.
	;The draws are as (. render :frame) takes them, their blocks made or
	;not; each is named the render's files, a pass having no pair of its
	;own, and one whose blocks are made all the rows. over, for the GPU
	;alone, is (files pvals pictures draws), to change the whole picture
	;before it is shown, one sub-frame or more: the mean drawn by files, a
	;pixel shader with textures for the four and then for pictures, and
	;floats second third fourth, 1 for each counted, and then draws, over it
	(cond
		((and (or over (> n 1)) (. render :gpu?))
			(bind '(w h) (. render :size))
			(defq files (. render :files) cull (get :cull render)
				draws (map (lambda (d)
						(bind '(id vv pv &optional a b c e f &rest _) d)
						(if (str? vv)
							;(id vblock pblock [y y1 pictures files cull])
							(cat (list id vv pv 0 h (ifn c '()) (ifn e files)) (if f (list f) '()))
							;(id vvals pvals [pictures files cull])
							(cat (list id vv pv (ifn a '()) (ifn b files)) (if c (list c) '()))))
					draws))
			(. render :frame (if over (cat (list (over-draw mesh n over)) (elem-get over 3)) (list (mean-draw mesh n)))
				(cat passes (map (lambda (a name)
						(list name w h cull (if (= (!) 0) draws :same)
							(list (* +sub_frames_reach (cos a)) (* +sub_frames_reach (sin a)))))
					(sub-frames-turns n frame) (slice +sub_frames_names 0 n)))))
		((. render :frame draws passes))))

(defun sub-frames-status (render n)
	; (sub-frames-status render n) -> str
	;how many sub-frames a frame is the mean of, for a line of status:
	;", AA n" or ", AA off" when the GPU draws, else ""
	(if (. render :gpu?) (cat ", AA " (if (> n 1) (str n) "off")) ""))

;module
(export-symbols '(sub-frames-rung sub-frames-past sub-frames-turns sub-frames-mesh
	sub-frames-frame sub-frames-status))
(export-symbols '(+sub_frames_most +sub_frames_rungs +sub_frames_files))
(env-pop)
