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
		(fit-rooms '(:bridge :quarters :galley :weapons :engine :stores) seed) (const fit-strip) (const fit-deck))))

(defun corvette-blocks-frame (place)
	; (corvette-blocks-frame place) -> (at turn)
	;the frame of its blocks, x aft from the first's front, y up from their
	;lower face, z across, as the corvette is at its place, (at turn)
	(frame-on place (const `'(,(doubles +double_0 (neg +fore_deep) +corvette_fore) ,(quat-axis-angle (doubles +double_0 +double_1 +double_0) (neg +double_hpi))))))

;the batteries that stand on its blocks, by their rows of +corvette_guns,
;and where, a little into the hull, in the frame of the blocks
(defq *corvette_block_guns* (filter (# (< (const (* +corvette_fore +double_10)) (n2d (third (elem-get +corvette_guns %0))) (const (* +corvette_mid +double_10))))
		(map! (const !) '() 0 (length +corvette_guns)))
	*corvette_block_ats* (map (lambda (row)
			(bind '(at up) (battery-mount (elem-get +corvette_guns row)))
			(frame-in (nums-sub at (nums-scale up +double_1/5)) (corvette-blocks-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity)))))
		*corvette_block_guns*))
