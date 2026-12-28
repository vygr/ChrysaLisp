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
;
; An app of few of them, a squad's say, may have them all, each its own
; inputs by names of its own, and none comes or goes as others come near:
;
;	(beacons-as beacons '((ray0 ray_way0 ray_tone0) ...))
;
; A lamp, one that stays, is (at reach colour): there is none of its light
; past its reach, so what does not move is given the four nearest it the
; once, each mesh its own, and any number of them light a town:
; lib/gpu/shaders/lamps.shader.
;
;	(lamps-vals lamps at)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")

;module
(env-push)

(defq +light_none `'(,+double_0 ,(doubles +double_0 +double_0 +double_0) ,+double_0 ,(doubles +double_0 +double_0 +double_0)))

(defun light-of (eye at bright colour)
	; (light-of eye at bright colour) -> light
	(list (vec-length (nums-sub at eye)) at bright colour))

(defun flashes-left (flashes seconds)
	; (flashes-left flashes seconds) -> flashes
	;those not yet out, of (at born life bright [colour]) each: where, when, how
	;many seconds it lasts, and how bright it starts
	(filter (lambda ((& born life &ignore)) (< (- seconds born) life)) flashes))

(defun flashes-lights (flashes eye seconds &optional colour)
	; (flashes-lights flashes eye seconds [colour]) -> lights
	;each as a light, (light-of), dying away, of its own colour or of one
	(map (lambda ((at born life bright &optional own))
			(light-of eye at (* bright (- +double_1 (/ (- seconds born) life))) (ifn own colour))) flashes))

(defun lights-near (lights n)
	; (lights-near lights n) -> lights
	;the nearest n of them, none as many as short
	(setq lights (slice (sort (cat lights) (# (if (< (first %0) (first %1)) -1 1))) 0 (min n (length lights))))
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

(defun beacons-as (beacons names)
	; (beacons-as beacons ((at_name beam_name tone_name) ...)) -> ((name val) ...)
	;each beacon as its own inputs of (beacon-one), by an app's names for
	;them, none for those names there is no beacon for
	(apply (const cat) (map (lambda ((at_name beam_name tone_name) (& at k beam &optional colour))
			(list (list at_name (cat at (doubles k))) (list beam_name beam) (list tone_name (ifn colour beam))))
		names (cat beacons (map! (const (lambda (&ignore) +light_none)) (list names) (min (length beacons) (length names)))))))

(defun lamps-row (lamps at)
	; (lamps-row lamps at) -> doubles
	;the same as numbers of an instance, for a shader that hands them on to
	;its pixels, so what is lit by other lamps is still of the one draw: x
	;y z reach of each of the four, then their colours
	(defq near (lights-near (map (lambda ((lamp_at reach colour)) (list (vec-sdist lamp_at at) lamp_at reach colour)) lamps) 4) out (doubles))
	(each (lambda ((& (x y z) reach &ignore)) (push out x y z reach)) near)
	(each (lambda ((& & & (r g b))) (push out r g b)) near)
	out)

(defun lamps-vals (lamps at)
	; (lamps-vals lamps at) -> ((name val) ...)
	;the four of the lamps nearest a place, as the inputs of lamps.shader,
	;none for as many as there are short
	(defq near (lights-near (map (lambda ((lamp_at reach colour)) (list (vec-sdist lamp_at at) lamp_at reach colour)) lamps) 4))
	(cat (map (lambda (name (& (x y z) reach &ignore)) (list name (doubles x y z reach))) '(lamp0 lamp1 lamp2 lamp3) near)
		(map (lambda (name (& & & colour)) (list name colour)) '(tone0 tone1 tone2 tone3) near)))

;module
(export-symbols '(lamps-vals lamps-row light-of flashes-left flashes-lights lights-near lights-vals beacons-vals beacons-as))
(env-pop)
