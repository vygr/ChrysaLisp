;the bits of a body's rank in a Collide world, which leads a pair: of its
;:every, the most it may be in them, and of its id. Shared by
;lib/physics/collide.inc and its natives, lib/physics/lisp.vp
(defq +collide_every_bits 20 +collide_every_most 0xfffff +collide_id_bits 32)
;a mask of every type there is, what meets all
(defq +collide_all -1)
;a body's spin, how fast it turns about each way, then how it is turned, a
;quaternion
(enums +whirl 0
	(group rate (enum x y z))
	(group turn (enum w i j k)))
;the kind of a bound, (:sphere r) or (:box hx hy hz), in the natives
(enums +bound 0
	(enum ball box))
;the grid of a Collide's broad phase, a list: its cell, a doubles of one,
;and eight nums, its dims, then where each slot's run begins in items, and
;how far it is filled as they are filed; the bodies a slot after another;
;each body's cells, six numbers; its flag; the wide ones; and the stamp of
;the last look to see each
(enums +grid 0
	(enum cell dims starts fill items ranges flags wide stamps))
;the dims of a grid: the cells round the world each way, 0 a way it does
;not wrap; how many slots its table has; the most cells a body is filed
;in; the stamp of the last look; and which bodies it holds
(enums +grid_dim 0
	(enum nx ny nz slots limit stamp holds))
;which bodies a grid holds: all, those that are not still, those that are
(enums +grid_holds 0
	(enum all moving still))
;the flag of a body in a grid: filed in the table, a wide one, that covers
;more cells than the limit, or gone
(enums +grid_flag 0
	(enum filed wide gone))
;where a pair of two kinds goes, (. collide :routes): under 0 two boxes to
;kick apart, +route_boxes less +route_way_size for each rule before
;theirs; none, no handler nor gather of them; told, listed for a handler;
;from gather on into a nums, +route_way_size for each nums before theirs.
;One of the boxes less, and one of a gather more, by its +route_way
(enums +route -1
	(enum boxes none told gather))
;do the two of a pair go as the kinds of its rule or gather do, or the
;other way round
(enums +route_way 0
	(enum same other))
;a rule of two kinds of boxes, doubles, (. physics :boxes)
(enums +box_rule 0
	(enum bounce grind lean bias most))
;how a thing of a world is made, (. physics :add), kept to make its body
;again by
(enums +form 0
	(enum shape scale mask turn follow type every))
