;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's liveries, the colours of its cars, for Drive and Telemetry: a
; driver's colour is its own wherever it is shown, so both give a car of a
; grid its colour the one way.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the colours of the cars as the app paints them, black, the user's, then
;its liveries in its order, each as one colour: a driver's colour wherever
;it is shown, and of a colour said, the livery the app paints its car; and
;a car of each named by its colour
(defq +livery_argbs ''(0xff101010 0xffb81010 0xff1030a0 0xffff6a05 0xff008478 0xffbdbfc6 0xfff2c705 0xff00471f)
	+livery_names ''("Black" "Red" "Blue" "Orange" "Teal" "Silver" "Yellow" "Green"))

(defun livery-take (used want)
	; (livery-take used want) -> argb
	;the colour a car of a grid is given, its driver's, want, unless that is
	;taken already, one of used, or it has none, then the first free; the
	;colour given used from then on
	(if (or (not want) (find want used))
		(setq want (some (# (unless (find %0 used) %0)) +livery_argbs)))
	(push used want)
	want)

(defun livery-grid (argbs)
	; (livery-grid argbs) -> (argb ...)
	;the colours a roster's drivers race in, argbs their own in its order,
	;the user's car driven in auto: the last drives it, its colour first,
	;black if it has none, then each before it in order, (livery-take)
	(cond
		((empty? argbs) (list))
		(:t (defq mine (ifn (last argbs) (first +livery_argbs)) used (list mine))
			(push (map! (# (livery-take used %0)) (list argbs) 0 -2) mine))))
