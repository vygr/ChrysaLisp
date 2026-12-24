;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the snow that flies in a globe, a vertex shader for ./flake.shader:
; ./shape.inc's (shape-flakes), each where it lies, and from there lifted,
; sent to a side and taken round by as much as is stirred up, ./roll.inc's
; (roll-flurry), so as that goes down each is back where it lay. position
; is where it lies, its y how soon it is shaken up; normal which corner,
; and how high it goes; mark how far round, and how big.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model lens)
(definput :vec3 eye)
;how far it has gone east and south, how much of it flies, and how far round
;it has gone
(definput :vec4 flurry)

(defattr :vec3 position normal mark)

(defvarying :vec2 on)
(defvarying :float strong)

(defun main :vec4 ()
	(defq up (clamp (/ (- (:z flurry) (* 0.62 (:y position))) 0.36) 0.0 1.0) lift (* up up (- 3.0 (* 2.0 up)))
		turn (+ (* 6.2832 (:x mark)) (* (:w flurry) (+ 0.55 (* 0.9 (:z normal))))) wide (* lift (+ 0.15 (* 0.75 (:x mark))))
		high (+ 0.014 (* lift (+ 0.2 (* 1.5 (:z normal)) (* 0.12 (sin (+ (* 1.7 turn) (* 9.0 (:y mark))))))))
		;what is higher is sent further
		sent (* lift (+ 0.35 (* 0.65 (:z normal))))
		at (* model (vec4 (+ (:x position) (* wide (cos turn)) (* sent (:x flurry))) high (+ (:z position) (* wide (sin turn)) (* sent (:y flurry))) 1.0))
		to (- eye (:xyz at)) far (length to) way (/ to (max far 0.001))
		;square to the eye, whichever way that is
		across (normalize (cross (if (> (abs (:z way)) 0.9) (vec3 0.0 1.0 0.0) (vec3 0.0 0.0 1.0)) way)) over (cross way across)
		big (* (+ 0.022 (* 0.035 (:y mark) (:y mark))) (+ 0.75 (* 0.65 lift))))
	(setq on (vec2 (:x normal) (:y normal))
		;one by the ball would hide all else from it
		strong (* (clamp (/ (- far 0.35) 0.5) 0.0 1.0) (+ 0.75 (* 0.25 lift))))
	(* lens (vec4 (+ (:xyz at) (* big (+ (* across (:x normal)) (* over (:y normal))))) 1.0)))
