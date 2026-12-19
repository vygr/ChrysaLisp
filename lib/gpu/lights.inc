;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lights that come and go, bolts, flashes, a missile's motor, on what an
; app draws, the nearest eight of them: lib/gpu/shaders/lights.shader,
; imported by the app's pixel shader, has their light, and these make the
; inputs it is given
;
; A light is (far at bright colour), how far it is from the eye, where,
; how bright, 0 none, and its colour. An app takes the nearest of each
; sort it has, so a blast far off is lit however many bolts fly near.
;
;	(lights-vals (cat (lights-near bolt_lights 4) (lights-near flash_lights 4)))
;
; A beacon, a lamp with a beam that turns in it, is (far at bright beam
; colour), the way its beam is after how bright, as long as it reaches,
; where it is half as bright: lib/gpu/shaders/beacon.shader has its
; light.
;
;	(beacons-vals (lights-near beacons 4))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")

;module
(env-push)

(defq +light_none `'(,+double_0 ,(doubles +double_0 +double_0 +double_0) ,+double_0 ,(doubles +double_0 +double_0 +double_0)))

(defun light-of (eye at bright colour)
	; (light-of eye at bright colour) -> light
	(list (vec-length (nums-sub at eye)) at bright colour))

(defun lights-near (lights n)
	; (lights-near lights n) -> lights
	;the nearest n of them, none as many as short
	(setq lights (slice (sort (cat lights) (lambda (a b) (if (< (first a) (first b)) -1 1))) 0 (min n (length lights))))
	(while (< (length lights) n) (push lights +light_none))
	lights)

(defun lights-vals (lights)
	; (lights-vals lights) -> ((name val) ...)
	;eight lights as the inputs of lights.shader
	(cat (map (lambda (name (& at k &ignore)) (list name (doubles (first at) (second at) (third at) k)))
			'(light0 light1 light2 light3 light4 light5 light6 light7) lights)
		(map (lambda (name (& & & colour)) (list name colour))
			'(hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7) lights)
		(list (list 'lights_on (if (some (lambda ((& & k &ignore)) (> k +double_0)) lights) +double_1 +double_0)))))

(defun beacons-vals (beacons)
	; (beacons-vals beacons) -> ((name val) ...)
	;four beacons, (push (light-of eye at bright beam) colour), as the
	;inputs of beacon.shader
	(cat (map (lambda (name (& at k &ignore)) (list name (doubles (first at) (second at) (third at) k)))
			'(beacon0 beacon1 beacon2 beacon3) beacons)
		(map (lambda (name (& & & beam &ignore)) (list name beam))
			'(beam0 beam1 beam2 beam3) beacons)
		(map (lambda (name (& & & beam &optional colour)) (list name (ifn colour beam)))
			'(tone0 tone1 tone2 tone3) beacons)
		(list (list 'beacons_on (if (some (lambda ((& & k &ignore)) (> k +double_0)) beacons) +double_1 +double_0)))))

;module
(export-symbols '(light-of lights-near lights-vals beacons-vals))
(env-pop)
