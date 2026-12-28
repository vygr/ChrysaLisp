;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a circuit's plan, lib/nav/race_plan.inc: the circuit seen from above as the
; app's map draws it and as a race sends it to any that watch, the same
;
; The gravel traps as deep as they are, the road with a dark edge, its
; bridges with a red one, its tunnels dim and dashed, the kerbs red and
; white along its edges, the road over at each crossing again on top, and
; the start: metres, its corner +plan_pad out from the road's middle.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./chunk.inc")
(import "lib/nav/race_plan.inc")

;a circuit's plan, (circuit-plan), as lib/nav/race_plan.inc has it, and more,
;where its corner is, (x z), and as the map keeps it, its circuit's seed
(enums +map_plan +race_plan_size
	(enum lo seed))

(defq
	;how far out round the road's middle the plan goes, metres; its colours,
	;the road's edge, the road, the gravel, the start, a bridge's edge, red
	;as its parapets, a tunnel's road, dim, and a kerb's red and white;
	;how wide the road is drawn at least, pixels; how far either way of a
	;crossing the road over is drawn again on top, samples; how far across
	;the road the start's bar reaches, of its width; the dashes along a
	;tunnel, how long and how far apart, samples, and how wide, of the
	;road; a kerb's dash, how long, metres, and how wide, of the road
	+plan_pad (n2d 40)
	+plan_edge 0xc0202020 +plan_road 0xe0d8d8d8 +plan_gravel 0xf0d8b878 +plan_start 0xffe03030
	+plan_bridge 0xffd03030 +plan_tunnel 0xf0383838 +plan_kerb_red 0xffe03030 +plan_kerb_white 0xfff4f4f4
	+plan_road_least 1.2 +plan_over 40 +plan_start_wide (n2d 0.9)
	+plan_dash 6 +plan_dash_apart 12 +plan_dash_wide 0.45 +plan_kerb_dash (n2d 20) +plan_kerb_wide 0.4)

(defun plan-edge (c i off lo_x lo_z)
	; (plan-edge c i off lo_x lo_z) -> (x y)
	;the place off the middle of the road at sample i, plus to the left, on
	;the plan, fixeds
	(defq n (. c :find :n) i (% (+ i n) n) tx (elem-get (. c :find :txs) i) tz (elem-get (. c :find :tzs) i))
	(list (n2q (- (elem-get (. c :find :xs) i) (* tz off) lo_x)) (n2q (- (+ (elem-get (. c :find :zs) i) (* tx off)) lo_z))))

(defun plan-line (c i0 i1 step off lo_x lo_z)
	; (plan-line c i0 i1 step off lo_x lo_z) -> path
	;the road from sample i0 to i1, every step, so far off its middle
	(defq out (path) i i0)
	(while (<= i i1)
		(bind '(x y) (plan-edge c i off lo_x lo_z))
		(push out x y)
		(setq i (+ i step)))
	out)

(defun plan-runs (flags)
	; (plan-runs flags) -> ((i0 i1) ...)
	;the runs of samples whose flag is on, one at the loop's start in two
	(defq out (list) at :nil)
	(each (lambda (f)
			(cond
				((and (> f +double_0) (not at)) (setq at (!)))
				((and (<= f +double_0) at) (push out (list at (dec (!)))) (setq at :nil))))
		flags)
	(if at (push out (list at (dec (length flags)))))
	out)

(defun circuit-plan (c)
	; (circuit-plan c) -> plan
	;the plan of a circuit, (:plan width height layers), lib/nav/race_plan.inc
	(defq xs (. c :find :xs) zs (. c :find :zs) n (. c :find :n) width (. c :find :width)
		w (n2q width) hw (* +double_1/2 width)
		lo_x (- (reduce (const min) xs) +plan_pad) lo_z (- (reduce (const min) zs) +plan_pad)
		hi_x (+ (reduce (const max) xs) +plan_pad) hi_z (+ (reduce (const max) zs) +plan_pad)
		step (max 1 (/ n 400)) layers (list)
		bridges (chunk-bridges c) tunnels (first (chunk-tunnels c)))
	(defq road (lambda (line edge)
		(push layers
			(list :stroke edge w (if (= edge +plan_edge) 1.0 2.0) (+ +plan_road_least (if (= edge +plan_edge) 1.0 2.0)) :round :round line)
			(list :stroke +plan_road w 0.0 +plan_road_least :round :round line))))
	;gravel, each trap from the road's edge out as deep as it is there,
	;(circuit-gravel-depth), deepest at the turn in
	(each (lambda (trap)
			(bind '(i0 i1 side &ignore) trap)
			(defq out (path) back (list) i i0 way (n2d side))
			(while (<= i i1)
				(bind '(x y) (plan-edge c i (* way hw) lo_x lo_z))
				(push out x y)
				(push back (plan-edge c i (* way (+ hw (circuit-gravel-depth trap i n))) lo_x lo_z))
				(setq i (+ i step)))
			(reach (lambda ((x y)) (push out x y)) back)
			(push layers (list :fill +plan_gravel out)))
		(chunk-traps c))
	(road (plan-line c 0 n step +double_0 lo_x lo_z) +plan_edge)
	;the bridges, a red edge
	(each (lambda ((i0 i1)) (road (plan-line c i0 i1 1 +double_0 lo_x lo_z) +plan_bridge)) (plan-runs bridges))
	;the tunnels, the road dim, dashes along its middle
	(each (lambda ((i0 i1))
			(push layers (list :stroke +plan_tunnel w 0.0 +plan_road_least :round :butt (plan-line c i0 i1 1 +double_0 lo_x lo_z)))
			(defq i i0)
			(while (<= i i1)
				(push layers (list :stroke +plan_road (* w +plan_dash_wide) 0.0 (* +plan_road_least +plan_dash_wide) :round :butt
					(plan-line c i (min i1 (+ i +plan_dash)) 1 +double_0 lo_x lo_z)))
				(setq i (+ i +plan_dash_apart))))
		(plan-runs tunnels))
	;the kerbs, red and white dashes along the road's edge through each bend
	(defq dash (max 1 (n2i (/ +plan_kerb_dash (. c :find :step)))))
	(each (lambda ((i0 i1 side))
			(defq off (* (n2d side) hw) i i0 red :t)
			(while (< i i1)
				(defq j (min i1 (+ i dash)))
				(push layers (list :stroke (if red +plan_kerb_red +plan_kerb_white) (* w +plan_kerb_wide) 0.0 1.0 :round :butt
					(plan-line c i j 1 off lo_x lo_z)))
				(setq i j red (not red))))
		(. c :find :kerbs))
	;the road over at each crossing, again on top
	(each (lambda ((i j))
			(defq hs (. c :find :hs) over (if (>= (elem-get hs i) (elem-get hs j)) i j))
			(road (plan-line c (- over +plan_over) (+ over +plan_over) 1 +double_0 lo_x lo_z)
				(if (> (elem-get bridges (% (+ over n) n)) +double_0) +plan_bridge +plan_edge)))
		(. c :find :crosses))
	;the start, a bar across the road
	(defq s (. c :find :start) across (* width +plan_start_wide))
	(bind '(ax ay) (plan-edge c s across lo_x lo_z))
	(bind '(bx by) (plan-edge c s (neg across) lo_x lo_z))
	(push layers (list :stroke +plan_start 0.0 1.2 1.2 :miter :square (path ax ay bx by)))
	(list :plan (n2i (- hi_x lo_x)) (n2i (- hi_z lo_z)) layers (list lo_x lo_z)))
