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
; A sub-frame moves every input of a draw's vertex shader named lens,
; the whole of the view, by a part of a pixel on the screen, however the
; app made it; an app may name inputs of its own to move as well, each
; its own way, a sun's map's lens say. Its pictures are kept by the GPU's
; child, (. render :frame draws passes), and read by the mean.
;
; An app's GPU ladder has +sub_frames_rungs rungs on top of its own,
; (Details) of lib/gpu/detail.inc: four sub-frames at the first, then
; three, then two, then one from there on down, (sub-frames-rung).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/matrix.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")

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

(defun sub-frames-draws (draws moves files)
	; (sub-frames-draws draws moves files) -> draws
	;the draws of a frame as a sub-frame sees them, a pass: each input of
	;their vertex shaders named in moves, a list of (name mat4), given that
	;mat4 times it, and each named its files, the render's if none, a pass
	;having no pair of its own. Draws that share a list of inputs share
	;the sub-frame's too, made the once, so the pass packs it the once
	(defq names (map (const first) moves) was :nil now :nil)
	(map (lambda (d)
			(bind '(id vv pv &optional pics own cull &rest _) d)
			(cond
				((eql vv was) (setq vv now))
				((and (list? vv) (some (lambda (p) (find (first p) names)) vv))
					(setq was vv vv (map (lambda (p)
							(if (defq at (find (first p) names))
								(list (first p) (mat4x4-mul (second (elem-get moves at)) (second p))) p)) vv)
						now vv)))
			(defq out (list id vv pv (ifn pics '()) (ifn own files)))
			(if cull (push out cull) out))
		draws))

;the mean of n sub-frames, over the square mesh
(defun mean-draw (mesh n)
	(list mesh '()
		;those past n not counted: what each last drew is read but not drawn
		;again. A picture is named the once in a draw, one named twice and
		;the GPU draws none of it
		(list (list 'third (if (>= n 3) +double_1 +double_0))
			(list 'fourth (if (>= n 4) +double_1 +double_0)))
		+sub_frames_pictures +sub_frames_files))

(defun sub-frames-give (render passes n frame mesh fn)
	;the frame as n sub-frame passes after passes and their mean, each
	;pass's draws (fn a dx dy), a the way round the ring, dx and dy how far
	;it moves, in pixels. A pass culls as the render's frame does, else
	;the backs of what is see through are drawn and show
	(bind '(w h) (. render :size))
	(. render :frame (list (mean-draw mesh n))
		(cat passes (map (lambda (a name)
				(list name w h (get :cull render) (fn a (* +sub_frames_reach (cos a)) (* +sub_frames_reach (sin a)))))
			(sub-frames-turns n frame) (slice +sub_frames_names 0 n)))))

(defun sub-frames-frame (render draws passes n frame mesh &optional more)
	; (sub-frames-frame render draws passes n frame mesh [more]) -> :nil | :t
	;a frame given to the render, (. render :frame), as the mean of n
	;sub-frames if the GPU draws it and n is more than one, after the
	;passes, else as it is: no sub-frames on the CPU. mesh is the number of
	;the render's square, (sub-frames-mesh), frame the count of frames.
	;more, if given, is (more angle) -> ((name mat4) ...), inputs of the
	;app's own each sub-frame moves, and how, the way round the ring it is
	(cond
		((and (> n 1) (. render :gpu?))
			(bind '(w h) (. render :size))
			(defq px (/ +double_2 (n2d w)) py (/ +double_2 (n2d h)) files (. render :files))
			(sub-frames-give render passes n frame mesh (lambda (a dx dy)
				(sub-frames-draws draws (cat (list (list 'lens (mat4x4-translate (* px dx) (* py dy) +double_0)))
					(if more (more a) '())) files))))
		((. render :frame draws passes))))

(defun sub-frames-made (render draws_of passes n frame mesh)
	; (sub-frames-made render draws_of passes n frame mesh) -> :nil | :t
	;as (sub-frames-frame), for an app that makes each sub-frame's draws
	;itself, its view moved, as a strip takes them, their blocks made:
	;(draws_of dx dy) -> draws, dx and dy how far the view moves, in
	;pixels, 0 and 0 for a frame of none. Each is named the render's files
	;and all its rows, a pass having no pair of its own
	(cond
		((and (> n 1) (. render :gpu?))
			(defq files (. render :files) h (second (. render :size)))
			(sub-frames-give render passes n frame mesh (lambda (a dx dy)
				(map (lambda (d)
						(bind '(id vb pb &optional y y1 pics own cull &rest _) d)
						(cat (list id vb pb 0 h (ifn pics '()) (ifn own files)) (if cull (list cull) '())))
					(draws_of dx dy)))))
		((. render :frame (draws_of +double_0 +double_0) passes))))

(defun sub-frames-status (render n)
	; (sub-frames-status render n) -> str
	;how many sub-frames a frame is the mean of, for a line of status:
	;", AA n" or ", AA off" when the GPU draws, else ""
	(if (. render :gpu?) (cat ", AA " (if (> n 1) (str n) "off")) ""))

;module
(export-symbols '(sub-frames-rung sub-frames-past sub-frames-turns sub-frames-mesh
	sub-frames-draws sub-frames-frame sub-frames-made sub-frames-status))
(export-symbols '(+sub_frames_most +sub_frames_rungs))
(env-pop)
