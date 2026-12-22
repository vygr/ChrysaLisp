;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the corvette's hull of blocks that can be shot apart,
; ./hull_wreck.inc: so far its forward hull, four decks of compartments,
; the rest of it still ./corvette.inc's one mesh.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/hull_wreck.inc")

(defun corvette-blocks (seed)
	; (corvette-blocks seed) -> (block ...)
	;its blocks, its compartments by the seed
	(list (block-make 12 7 +fore_half +fore_deep (const (- +corvette_mid +corvette_fore)) (const (n2d 0.4)) +double_2
		(list +double_9 +fore_deep (const (n2d 17))) +double_2 +double_0 +kind_windows '(2 1 1) '(2 1 1)
		(fit-rooms '(:bridge :quarters :galley :weapons :engine :stores) seed) (const fit-strip))))

(defun corvette-blocks-in (p place)
	; (corvette-blocks-in p place) -> doubles
	;a place in the world in the frame of its blocks, the corvette's place
	;(at turn), (corvette-blocks-model) undone
	(bind '(at turn) place)
	(bind '(x y z) (quat-vec3-rot (quat-conj turn) (nums-sub p at)))
	(doubles (- z +corvette_fore) (+ y +fore_deep) (neg x)))

(defun corvette-blocks-way (way place &optional out)
	; (corvette-blocks-way way place [out]) -> doubles
	;a way in the world in the frame of its blocks, or if out one in that
	;frame in the world
	(cond
		(out (bind '(x y z) way)
			(quat-vec3-rot (second place) (doubles (neg z) y x)))
		(:t (bind '(x y z) (quat-vec3-rot (quat-conj (second place)) way))
			(doubles z y (neg x)))))

(defun corvette-blocks-out (p place)
	; (corvette-blocks-out p place) -> doubles
	;a place in the frame of its blocks in the world
	(nums-add (first place) (corvette-blocks-way (nums-add p (const (doubles +corvette_fore (neg +fore_deep) +double_0))) place :t)))

(defun corvette-blocks-model (place)
	; (corvette-blocks-model place) -> mat4
	;the frame of its blocks, x aft from the first's front, y up from their
	;lower face, z across, as the corvette is at its place, (at turn)
	(bind '(at turn) place)
	(bind '(x y z) (quat-axes turn))
	(mat4x4-axes z y (nums-scale x +double_-1)
		(nums-add at (nums-add (nums-scale z +corvette_fore) (nums-scale y (const (neg +fore_deep)))))))
