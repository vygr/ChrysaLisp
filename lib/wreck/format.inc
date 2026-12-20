;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The numbers what can be wrecked is given in, wreck.inc: its leaves as
; instances of shapes, and its tree of parts as it is sent.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "./consts.inc")

;an instance, +leaf_inst numbers: its place, from 0, its turn, x y z from
;4 and w at 7, its size from 8, its kind, 11, and the faces it hides, 15,
;the rest the app's; of a tree sent, how many names a leaf may have, its
;key's step past them, where an instance is in its key's buffer, its
;key's step past it, and the numbers of a section; how far under its
;ground the trunk of what is planted starts
(defq +parts_names 256 +parts_at 0x100000000 +parts_sec 5 +tree_sink (n2d 0.3))
