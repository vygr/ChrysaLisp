;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The whole frame bent round the black hole bomb, a pixel shader, of
; sky_reversed_vertex.shader's square over all of it: the mean of its
; sub-frames, as lib/gpu/shaders/frames_mean.shader is, each read where the
; way out at a pixel is bent to, hole_bend.shader, so the ships, the
; station, what is adrift, the planet and the sky are bent alike, whatever
; is behind it and what it is in. What is well in front of it is not, the
; picture front has how well, hole_front.shader, nor is it seen bent: a
; pixel whose way is bent to it is as it was. Nor is a shot, front's red. Its edge is soft, as much
; of each as is round a pixel. (sub-frames-frame) draws it, its over.
; And bent by the ripples on the shields, ./ripple.shader, and lit by them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/hole_bend.shader")
(import "apps/demos/fleet/ripple.shader")

(deftexture frame_a)
(deftexture frame_b)
(deftexture frame_c)
(deftexture frame_d)
(deftexture front)

;1 for a sub-frame counted, else 0
(definput :float second third fourth)
;the eye's ways, how wide and high the frame is at a distance of 1, and
;the bomb, the way to it and how wide its ring is seen
(definput :vec3 forward right up)
(definput :vec2 spread)
(definput :vec4 hole)
;the ripples, (ripple-vals), the way to each and how wide it is seen, and
;how strong each is, 0 none
(definput :vec4 ripple0 ripple1 ripple2 ripple3 ripple4 ripple5 ripple6 ripple7 strong_a strong_b)
;how wide and high a pixel of front, and of a sub-frame, is
(definput :vec2 front_pixel)

(defvarying :vec2 screen)

(defun folded :float (:float x)
	;a place off the picture, one as far in from that edge of it
	(- 1.0 (abs (- 1.0 (- x (* 2.0 (floor (* x 0.5))))))))

(defun held :float (:vec2 at :float shots)
	;how much what is at a place in the picture is not to be bent, for how
	;well in front it is, and if shots is 1 as it is a shot
	(defq c (texture front at))
	(max (:w c) (* (:x c) shots)))

(defun in_front :vec2 (:vec2 at :float shots)
	;(held) of a place in the picture, the most of five places close round
	;it, and how much of them there is of it, 1 for half or more
	(defq a (held at shots) b (held (+ at (* front_pixel (vec2 -1.5 -0.5))) shots) c (held (+ at (* front_pixel (vec2 0.5 -1.5))) shots)
		d (held (+ at (* front_pixel (vec2 1.5 0.5))) shots) e (held (+ at (* front_pixel (vec2 -0.5 1.5))) shots)
		most (max a (max (max b c) (max d e))))
	(vec2 most (clamp (/ (+ a b c d e) (* 2.5 (max most 0.004))) 0.0 1.0)))

(defun frames :vec4 (:vec2 at)
	;the mean of the sub-frames at a pixel of the picture
	(/ (+ (texture frame_a at) (* (texture frame_b at) second)
			(* (texture frame_c at) third) (* (texture frame_d at) fourth))
		(+ 1.0 second third fourth)))

(defun between :vec4 (:vec2 at)
	;the mean of the sub-frames at a place in the picture, the four pixels
	;round it by how near it is to each: a picture is read a whole pixel at
	;a time, which where it is bent wide would be seen as blocks
	(defq p (- (/ at front_pixel) (vec2 0.5)) i (floor p) f (- p i) a (* (+ i (vec2 0.5)) front_pixel)
		across (vec2 (:x front_pixel) 0.0) down (vec2 0.0 (:y front_pixel)))
	(mix (mix (frames a) (frames (+ a across)) (:x f)) (mix (frames (+ a down)) (frames (+ a across down)) (:x f)) (:y f)))

(defun main :vec4 (:vec2 frag)
	;the place in a picture of the place on the screen, y down in a picture;
	;what is in front bent the less the further in front, its edge the two
	;mixed, never a place between them, which would bend a thin thing
	(defq uv (vec2 (+ 0.5 (* 0.5 (:x screen))) (- 0.5 (* 0.5 (:y screen))))
		way (normalize (+ forward (* (:x screen) (:x spread) right) (* (:y screen) (:y spread) up)))
		r0 (ripple_ring way ripple0 (:x strong_a)) r1 (ripple_ring way ripple1 (:y strong_a))
		r2 (ripple_ring way ripple2 (:z strong_a)) r3 (ripple_ring way ripple3 (:w strong_a))
		r4 (ripple_ring way ripple4 (:x strong_b)) r5 (ripple_ring way ripple5 (:y strong_b))
		r6 (ripple_ring way ripple6 (:z strong_b)) r7 (ripple_ring way ripple7 (:w strong_b))
		glow (* ripple_colour (min 1.0 (+ r0 r1 r2 r3 r4 r5 r6 r7)))
		bent_a (hole_bend way hole)
		bent_b (ripple_bend (ripple_bend (ripple_bend (ripple_bend bent_a ripple0 r0) ripple1 r1) ripple2 r2) ripple3 r3)
		d (ripple_bend (ripple_bend (ripple_bend (ripple_bend bent_b ripple4 r4) ripple5 r5) ripple6 r6) ripple7 r7)
		ahead (max (dot d forward) 0.05)
		x (/ (dot d right) (* ahead (:x spread))) y (/ (dot d up) (* ahead (:y spread)))
		bent (vec2 (folded (+ 0.5 (* 0.5 x))) (folded (- 0.5 (* 0.5 y)))))
	;where nothing is bent, as it is
	(defq off (- bent uv))
	(if (< (dot off off) "0.00000001")
		(progn (defq o (frames uv)) (return (vec4 (+ (/ (:xyz o) (max (:w o) 0.004)) glow) (:w o)))))
	(defq here (in_front uv 1.0) there (in_front bent 0.0)
		m (mix (between bent) (between (mix bent uv (max (:x here) (:x there)))) (max (:y here) (:y there))))
	(vec4 (+ (/ (:xyz m) (max (:w m) 0.004)) glow) (:w m)))
