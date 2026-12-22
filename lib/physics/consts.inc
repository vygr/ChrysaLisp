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
;how a thing of a world is made, (. physics :add), kept to make its body
;again by
(enums +form 0
	(enum shape scale mask turn follow type every))
