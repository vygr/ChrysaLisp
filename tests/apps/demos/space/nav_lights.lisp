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
	+nl_reach 80d +nl_reach_neg -80d +nl_near 0.0001d)

(defun nl-near? (want got)
	; (nl-near? want got) -> :t | :nil
	;the colour at a strength is that much of it
	(every (# (< (abs (- (* %0 want) %1)) +nl_near)) nl_colour got))

(assert-true "right over a face, half of 1.35 of it so far off: all of it, and the wrap's 0.35"
	(nl-near? 0.675d (nl_light nl_here nl_up (doubles +double_0 +double_0 +nl_reach) nl_colour)))
(assert-true "twice as far, a fifth of it"
	(nl-near? 0.27d (nl_light nl_here nl_up (doubles +double_0 +double_0 (* +nl_reach +double_2)) nl_colour)))
(assert-true "off its side, only what wraps round it, 0.35 of 0.6 in 1.6"
	(nl-near? 0.0656d (nl_light nl_here nl_up (doubles +nl_reach +double_0 +double_0) nl_colour)))
(assert-true "and none behind it"
	(nl-near? +double_0 (nl_light nl_here nl_up (doubles +double_0 +double_0 +nl_reach_neg) nl_colour)))

(assert-true "in polished metal, three times its light where the bounce goes to it, half that so far off"
	(nl-near? 1.5d (nl_glint nl_here nl_up (doubles +double_0 +double_0 +nl_reach) nl_colour)))
(assert-true "a small glint, none of it 60 degrees round from there nor behind"
	(every (# (nl-near? +double_0 (nl_glint nl_here nl_up %0 nl_colour)))
		(list (doubles 69.28d +double_0 40d) (doubles +double_0 +double_0 +nl_reach_neg))))
