(report-header "Space: a near light on what it is by, as the shaders of the buoys, the rocks and the visitor have it")
;makes the native code of its two functions the first time a CPU meets them

(import "lib/gpu/vp.inc")
(import "lib/consts/numbers.inc")

;a file of functions, asked on the CPU
(defq nl_file (shader-load "apps/demos/space/nav_lights.shader")
	nl_light (shader-vp-func nl_file 'nav-light) nl_glint (shader-vp-func nl_file 'nav-glint)
	nl_here (doubles +double_0 +double_0 +double_0) nl_up (doubles +double_0 +double_0 +double_1)
	nl_colour (doubles +double_1 +double_1/2 +double_0)
	;how far off it is half as bright, and what is near enough of a single
	+nl_reach (n2d 80) +nl_reach_neg (n2d -80) +nl_near (n2d 0.0001))

(defun nl-near? (want got)
	; (nl-near? want got) -> :t | :nil
	;the colour at a strength is that much of it
	(every (# (< (abs (- (* %0 want) %1)) +nl_near)) nl_colour got))

(assert-true "right over a face, half of 1.35 of it so far off: all of it, and the wrap's 0.35"
	(nl-near? (const (n2d 0.675)) (nl_light nl_here nl_up (doubles +double_0 +double_0 +nl_reach) nl_colour)))
(assert-true "twice as far, a fifth of it"
	(nl-near? (const (n2d 0.27)) (nl_light nl_here nl_up (doubles +double_0 +double_0 (* +nl_reach +double_2)) nl_colour)))
(assert-true "off its side, only what wraps round it, 0.35 of 0.6 in 1.6"
	(nl-near? (const (n2d 0.0656)) (nl_light nl_here nl_up (doubles +nl_reach +double_0 +double_0) nl_colour)))
(assert-true "and none behind it"
	(nl-near? +double_0 (nl_light nl_here nl_up (doubles +double_0 +double_0 +nl_reach_neg) nl_colour)))

(assert-true "in polished metal, three times its light where the bounce goes to it, half that so far off"
	(nl-near? (const (n2d 1.5)) (nl_glint nl_here nl_up (doubles +double_0 +double_0 +nl_reach) nl_colour)))
(assert-true "a small glint, none of it 60 degrees round from there nor behind"
	(every (# (nl-near? +double_0 (nl_glint nl_here nl_up %0 nl_colour)))
		(list (doubles (const (n2d 69.28)) +double_0 (const (n2d 40))) (doubles +double_0 +double_0 +nl_reach_neg))))
