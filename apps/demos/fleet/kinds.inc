;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the kinds that Fleet's Lisp gives and its shaders test: what a face is
; of, and the colours of the squads. Names only. ./station.inc,
; ./block.inc, ./fittings.inc, ./craft.inc, ./carrier.inc, ./fighters.inc
; and ./shield.inc import it, and ./station_lit.shader,
; ./block_vertex.shader, ./section_vertex.shader and ./hull_round.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the kinds of a face. Plain hull, a side wall with its windows, deck over
;deck, a solar wing's cells, the dark of a dock's mouth, a gun, painted
;white, its warning stripe down it, its end faces, its lens, black, the
;bulkhead warning livery, gloss red, an engine's plasma, gloss white, a
;stripe on the red, and a ship's name plate, plain hull its name on it.
;Then those of a leaf, marked by where it is on it, most inside a hull and
;lit by the strips while the power is on: a screen and a strip, which
;shine, gloss white, bare steel, the red of a seat and black; what an
;energy cell holds, that shines of itself, on or off its ship; and green,
;of what grows; and of a fighter its squad's colour, gloss, a +squad, and
;the glass of its canopy. And the dome of a shield, and of one that can be
;shot down now
(enums +face 0
	(enum hull windows solar dock gun lens red plasma white name)
	(group leaf
		(enum screen strip white_leaf steel red_leaf dark cell green squad canopy))
	(enum shield ready))

;the squads' colours
(enums +squad 0
	(enum white black red blue yellow green))
