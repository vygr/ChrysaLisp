;;;;;;;;;;; Imported first of all, before what has functions of the app's own, whose
; names may then be any but those of this.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The shade of the light, lib/gpu/shadows.inc, for a pixel shader to
; import: how much of the light reaches a place, by up to four maps of
; it. Their inputs and pictures are here with it, and are given by that
; library, (:vals) and (:pictures); a shader that imports this has only
; to ask, and its vertex shader knows nothing of it.
;
; The maps are in layers, each of its own casters, what is still and what
; moves say, and in a layer the sharpest comes first. A place takes all
; it can of the sharpest it is on, eased to the next over its edge, and
; what gets by one layer is what may get by the next.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shadow_slot.shader" shadow0)
(import "./shadow_slot.shader" shadow1)
(import "./shadow_slot.shader" shadow2)
(import "./shadow_slot.shader" shadow3)

;how much of the light reaches a face at a place, 1 all of it to 0 none,
;facing the way it faces and way the way to the light, each of length 1:
;none of a face turned from it. A face is looked up out along its normal
;by as much as the reads of a map reach along it, more the more it slants,
;so a flat one is never in its own shade however low the light
(defun shadows-reach :float (:vec3 at facing way)
	(defq toward (dot facing way))
	(if (<= toward 0.0) (return 0.0))
	(defq slant (sqrt (max 0.0 (- 1.0 (* toward toward)))) s (shadow0-step (vec3 0.0 1.0 1.0) at facing slant))
	(setq s (shadow1-step s at facing slant))
	(setq s (shadow2-step s at facing slant))
	(setq s (shadow3-step s at facing slant))
	(* (:z s) (+ (:x s) (:y s))))
