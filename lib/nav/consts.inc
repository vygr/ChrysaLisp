;what ./flood.inc and ./lisp.vp both go by

;a flood: what each step adds; what has been come to, a +flood_visit each, one
;after another; where in those each state is, -1 not come to, or less, never
;to be; the steps gone by, an +flood_edge each; the most of the last step's uses
;each state was come to with, but for those; its numbers, a +flood_param each; and
;how many have been gone on from
(enums +flood 0
	(enum adds visits came edges lefts params at))
;a state come to: its number, which it was first come to from and by which
;step, -1 the first; and the last edge to it, -1 none
(enums +flood_visit 0
	(enum state from step head))
;a step gone by: which state it is from, and the edge before it to the same
(enums +flood_edge 0
	(enum from before))
(enums +flood_param 0
	(enum nodes unit most opens held spend_a spend_b edged))

;how many steps there are from a node but the last, and with that, the two
;that are uses wasted and one spare, a row
(defq +flood_ways 4 +flood_row 8
	;what a step adds is not known yet, or not the same for each state
	+flood_ask (neg (<< 1 60)) +flood_each (inc +flood_ask))
