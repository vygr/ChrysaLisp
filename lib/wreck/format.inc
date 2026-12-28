;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The numbers what can be wrecked is given in, wreck.inc: its leaves as
; instances of shapes, and its tree of parts as it is sent; and the box
; round some sections of it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./consts.inc")

;the tree an app builds, (wreck-tree), of nodes, each a list: its name,
;its vertices, 0, its box lo to hi, its parts, and a leaf's faces; a
;leaf goes on with its link, (key inst), its shape's key and its instance
;of it, +inst_size numbers, a section with its bys, of each of its leaves
;which other hides each of its faces, -1 none
(enums +built 0
	(enum name verts hidden lo hi parts faces))
(enums +built_leaf +built_size
	(enum link))
(enums +built_sec +built_size
	(enum bys))

;a tree made flat, (wreck-tree), as it is sent, (:build): the keys of
;its leaves' shapes, their names, the sheets of them an app adds, its
;masses, and the names of their sections; and each of those masses, what
;is seen of it far off on its end
(enums +wreck_tree 0
	(enum keys names sheets masses snames))
(enums +wreck_mass 0
	(enum bufs hidden secs slots lohi boxes lkeys lplaces cut runs shown rows rboxes))

;of a tree sent, a section's numbers: its name + 1, 0 where there is
;none, where its slots start and how many numbers, its first leaf and
;how many; and a box, lo then hi
(enums +sec 0
	(enum name at slots first leaves))
;a section's slots, one after another, a run of its leaves of one shape
;each: the shape's key, and where their instances start in its buffer and
;how many
(enums +sec_run 0
	(enum key at count))
(enums +lohi 0
	(group lo
		(enum x0 y0 z0))
	(group hi
		(enum x1 y1 z1)))

;an instance, +inst_size numbers, +inst of consts.inc; of a tree sent,
;how many names a leaf may have, its key's step past them, where an
;instance is in its key's buffer and its key's step past it; how far
;under its ground the trunk of what is planted starts
(defq +parts_names 256 +parts_at 0x100000000 +tree_sink (n2d 0.3))

(defun wreck-box (lohi ps)
	; (wreck-box lohi ps) -> :nil | (lo hi)
	;the box round sections ps of a mass, of the boxes of them all, six
	;numbers each, :nil if there are none
	(defq lo :nil hi :nil)
	(each (lambda (p)
			(defq o (* p +lohi_size) a (slice lohi o (+ o +lohi_hi_first)) b (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size)))
			(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
		ps)
	(if lo (list lo hi)))

(defun wreck-inst-turn (inst)
	; (wreck-inst-turn inst) -> doubles
	;an instance's turn, x y z w in it, as (quat-vec3-rot) takes one, w x y
	;z: of an instance of doubles
	(enum-bind +inst inst qx qy qz qw)
	(doubles qw qx qy qz))
