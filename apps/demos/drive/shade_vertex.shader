;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees' shade on the land, a vertex shader, for shade_lit.shader.
;
; A point of a tree's strip of shade, chunk.inc, where it is in the
; world, where on the strip, -1 to 1 along and across, and the normal
; of what it lies on. The pixel shader is handed where on the strip, how
; far off it is, gone before the land there is brought to its coarser
; shape, which it was not laid on, and whether it is seen from above what
; it lies on, none from under it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

;how the world is seen, and where from
(definput lens :mat4)
(definput eye :vec3)

(defattr position :vec4)
(defattr spot :vec2)
(defattr up :vec3)

(defvarying on :vec2)
(defvarying fade :float)
(defvarying seen :float)

;from how far off a shade fades, and is gone, before the land is brought
;to the level up's shape, (land_vertex.shader)
(defconst shade_near 150.0)
(defconst shade_far 200.0)

(defun main :vec4 ()
	(setq on spot fade (ease shade_near shade_far (length (- (:xyz position) eye)))
		seen (min 1.0 (max 0.0 (* 100.0 (dot (- eye (:xyz position)) up)))))
	(* lens position))
