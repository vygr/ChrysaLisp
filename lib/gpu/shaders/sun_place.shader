;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where a corner is looked up in a map of the sun, for a vertex shader to
; import: by the map's lens, (sun-lens) of lib/gpu/sun.inc, a varying for
; the pixel shader's ./sun_map.shader to be asked at,
;
;	(setq sun_at (:xyz (* sun_lens (sun-place place facing sun_push))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a place looked up push out from its face, along its normal, facing, a
;pixel and a half of the map, so a face slanted along the light does not
;fall into its own place in the map, stripes of shade that ripple as the
;sun moves
(defun sun-place :vec4 (:vec3 at facing :float push)
	(vec4 (+ at (* facing push)) 1.0))
