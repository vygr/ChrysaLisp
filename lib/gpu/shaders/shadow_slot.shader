;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; One map of the shade, lib/gpu/shadows.inc, read: functions for
; ./shadows.shader to import under the name of each of its maps, its
; picture and its inputs with it, which that library gives.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shadow_read.shader")
(import "./kind.shader")
(import "lib/gpu/shadow_kinds.inc")

(deftexture @_map)

;the light's view the map was drawn with; and of the map, +shadow_val, how
;many pixels across it is, 0 if there is none, how far out from a face
;lying along the light a place is looked up, 1 if it is of the same
;casters as the map before it, 0 if of others, and how much it counts, 1
;all, less as it comes and goes; then +shadow_how, how its edge is read,
;+shadow_soft, and how quickly it is all there in from its edge
(definput :mat4 @_lens)
(definput :vec4 @_vals)
(definput :vec2 @_how)

;1 if nothing nearer the light than d is at pixel i of the map, else 0: a
;pixel nothing was drawn on is open, however far off a place is
(defun @-open :float (:vec2 i :float texels d)
	(defq open 1.0 far (shadow-far (texture @_map (/ (+ i (vec2 0.5 0.5)) texels))))
	(if (and (< far 1.0) (> d far)) (setq open 0.0))
	open)

;a row of four pixels of the map, from i j, how open each is, weighed as
;the edge of a box three pixels wide
(defun @-row :float (:float i j texels d fx)
	(+ (* (- 1.0 fx) (@-open (vec2 i j) texels d)) (@-open (vec2 (+ i 1.0) j) texels d)
		(@-open (vec2 (+ i 2.0) j) texels d) (* fx (@-open (vec2 (+ i 3.0) j) texels d))))

;how open the map is at p, in its pixels: a box of three about it
(defun @-three :float (:vec2 p :float texels d)
	(defq i (floor p) f (- p i) x (- (:x i) 1.0) y (:y i) fx (:x f) fy (:y f))
	(/ (+ (* (- 1.0 fy) (@-row x (- y 1.0) texels d fx)) (@-row x y texels d fx)
		(@-row x (+ y 1.0) texels d fx) (* fy (@-row x (+ y 2.0) texels d fx))) 9.0))

;the four pixels round p, as much of each as it is near
(defun @-one :float (:vec2 p :float texels d)
	(defq i (floor p) f (- p i))
	(mix (mix (@-open i texels d) (@-open (+ i (vec2 1.0 0.0)) texels d) (:x f))
		(mix (@-open (+ i (vec2 0.0 1.0)) texels d) (@-open (+ i (vec2 1.0 1.0)) texels d) (:x f)) (:y f)))

;four places round p, two near and two far, turned by chance at each
;place and on by each sub-frame, (jitter), the nearest pixel to each
(defun @-dither :float (:vec2 p :float texels d)
	(defq q (+ p (vec2 0.5 0.5)) t (shadow-turn p) a (vec2 (cos t) (sin t)) b (vec2 (- 0.0 (:y a)) (:x a)))
	(* 0.25 (+ (@-open (floor (+ q (* a 1.4))) texels d) (@-open (floor (- q (* a 0.5))) texels d)
		(@-open (floor (+ q (* b 1.0))) texels d) (@-open (floor (- q (* b 1.4))) texels d))))

;what is known of the light at a place once this map is read, of what was
;before it, s: how much of it gets by the casters of this layer, where a
;map of theirs has been read; how much of the place is yet to be read of
;them, the sharper maps of a layer coming first; and how much gets by
;every layer before
(defun @-step :vec3 (:vec3 s at facing :float slant)
	(defq texels (:x @_vals))
	(if (<= texels 0.0) (return s))
	(defq lit (:x s) rest (:y s) all (:z s))
	(if (<= (:z @_vals) 0.0)
		(setq all (* all (+ lit rest)) lit 0.0 rest 1.0))
	(if (<= rest 0.0) (return (vec3 lit rest all)))
	(defq p (:xyz (* @_lens (vec4 (+ at (* facing (* slant (:y @_vals)))) 1.0))) in (* rest (:w @_vals) (shadow-in p (:y @_how))))
	(if (<= in 0.0) (return (vec3 lit rest all)))
	(defq q (- (* (vec2 (+ 0.5 (* 0.5 (:x p))) (- 0.5 (* 0.5 (:y p)))) texels) (vec2 0.5 0.5)) d (:z p) soft (:x @_how) got 1.0)
	(cond
		((kind-from soft +shadow_soft_dither) (setq got (@-dither q texels d)))
		((kind-from soft +shadow_soft_three) (setq got (@-three q texels d)))
		(:t (setq got (@-one q texels d))))
	;past its far face what it has still casts, but there may be more between
	;that is not on it: dark is dark, and what is open is for the next map
	(if (> d 1.0) (setq in (* in (- 1.0 got)) got 0.0))
	(vec3 (+ lit (* in got)) (- rest in) all))
