;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What can be wrecked, its tree of parts made flat, as wreck.inc takes
; it: small to keep in a cache or to send from a farm's child, and read
; in one go, a section made as a list only when it is wanted.
;
; The tree as an app builds it, of nodes (name verts hidden lo hi parts
; link bys): the whole, its parts its masses, each of storeys, each of
; sections, the bays of its walls then the bay squares of its floors. A
; section is of leaves: its box lo to hi, its leaves its parts, and bys,
; of each leaf which other leaf hides each of its faces, -1 none. Of a
; leaf only its name, its box and its link are asked, (key inst), the key
; of its shape and its instance of it, +leaf_inst numbers.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./format.inc")

;module
(env-push)

(defun wreck-inst (at turn size kind id start u0 v0 ci cj)
	; (wreck-inst at turn size kind id start u0 v0 ci cj) -> doubles
	;an instance of a shape: where its corner is, its turn, a quaternion,
	;its size and kind and its building's number; the rest the app's
	;shaders', where it starts on each axis, its own start of each mark,
	;and its bay and storey
	(doubles (first at) (second at) (third at) id (second turn) (third turn) (elem-get turn 3) (first turn)
		(first size) (second size) (third size) kind (first start) (second start) (third start) +double_0 u0 v0 ci cj))

(defun wreck-mask (inst shown)
	; (wreck-mask inst shown) -> doubles
	;an instance of a shape hiding its faces not of the bits of shown, 0
	;none, as its vertex shaders are to
	(defq out (cat inst))
	(elem-set out 15 (n2d (logand (lognot shown) 63)))
	out)

(defun wreck-tree (nodes sizes)
	; (wreck-tree nodes sizes) -> (keys names masses snames)
	;the masses of a tree of parts made flat, of each (floors perim n), how
	;many storeys, and how many sections of wall and bay squares of floor a
	;storey: the keys of their leaves' shapes; the names of their leaves;
	;the masses; and the names of their sections. Of each mass, (bufs hidden
	;secs slots lohi boxes lkeys lplaces), which the app is to put itself
	;seen far off on the end of, floats, an instance a section of its shape
	;"far", of no size where there is no section, or none: of each key the
	;instances of its
	;sections' leaves, a section's together, and those of leaves none of
	;whose faces are seen; and its sections in the order of its wall cells,
	;storey by storey, then of its floors' bay squares, +parts_sec numbers
	;each, its name + 1, 0 where there is none, where its slots start in
	;slots and how many numbers, and its leaves, the first of the mass's
	;and how many, in order; its slots (key at count ...) of its leaves'
	;instances in the bufs; its box, lo then hi, six numbers each; of each
	;leaf its box, lo then hi, its key whole and name, key * +parts_names +
	;name, and where its instance is, (key + 1) * +parts_at + at, key -1 of
	;hidden
	(defq keys (list) key_at (Fmap 101) names (list) name_at (Fmap 11) snames (list) sname_at (Fmap 11)
		key-of (lambda (k)
			(unless (defq i (. key_at :find k)) (. key_at :insert k (setq i (length keys))) (push keys k))
			i)
		name-of (lambda (k)
			(unless (defq i (. name_at :find k)) (. name_at :insert k (setq i (length names))) (push names k))
			i)
		sname-of (lambda (k)
			(unless (defq i (. sname_at :find k)) (. sname_at :insert k (setq i (length snames))) (push snames k))
			i))
	(defq masses (map (lambda (node (floors perim n))
			(defq walls (* perim floors) total (+ walls (* n floors)) bufs (list) hidden (list) boxes (list)
				secs (fill (nums) (* total +parts_sec) 0) sl (nums) lohi (fill (doubles) (* total 6) +double_0)
				lkeys (nums) lplaces (nums) count 0)
			(each (lambda (storey)
					(defq j (!))
					(each (lambda (sec)
							(defq c (!) groups (Fmap 11) order (list) first_leaf count places (list))
							(each (lambda (leaf by)
									(bind '(base inst) (elem-get leaf 7))
									(defq mask 0)
									(each (# (if (< %0 0) (setq mask (logior mask (<< 1 (!)))))) by)
									(push boxes (elem-get leaf 3) (elem-get leaf 4))
									(push lkeys (+ (* (key-of base) +parts_names) (name-of (first leaf))))
									(setq count (inc count))
									(cond
										((= mask 0)
											(push places (list -1 (length hidden)))
											(push hidden inst))
										(:t (defq k (key-of base))
											(unless (defq g (. groups :find k)) (push order k) (. groups :insert k (setq g (list))))
											(push places (list k (length g)))
											(push g (wreck-mask inst mask)))))
								(elem-get sec 5) (elem-get sec 7))
							;its leaves' instances in their keys' buffers, a run each
							(defq slots (nums) starts (Fmap 11))
							(each (lambda (k)
									(while (<= (length bufs) k) (push bufs (list)))
									(defq b (elem-get bufs k) g (. groups :find k))
									(. starts :insert k (length b))
									(push slots k (length b) (length g))
									(each (# (push b %0)) g))
								order)
							(each (lambda ((k j))
									(push lplaces (if (< k 0) j (+ (* (inc k) +parts_at) (. starts :find k) j))))
								places)
							(defq p (if (< c perim) (+ (* j perim) c) (+ walls (* j n) (- c perim))) b (* p +parts_sec))
							(elem-set secs b (inc (sname-of (first sec))))
							(elem-set secs (+ b 1) (length sl))
							(elem-set secs (+ b 2) (length slots))
							(elem-set secs (+ b 3) first_leaf)
							(elem-set secs (+ b 4) (- count first_leaf))
							(each (# (push sl %0)) slots)
							(each (# (elem-set lohi (+ (* p 6) (!)) %0)) (cat (elem-get sec 3) (elem-get sec 4))))
						(elem-get storey 5)))
				(elem-get node 5))
			(list (map (# (nums-convert (if (nempty? %0) (apply (const cat) %0) (doubles)) (floats))) bufs)
				(nums-convert (if (nempty? hidden) (apply (const cat) hidden) (doubles)) (floats)) secs sl lohi
				(nums-convert (if (nempty? boxes) (apply (const cat) boxes) (doubles)) (floats)) lkeys lplaces))
		nodes sizes))
	(list keys names masses snames))

;module
(export-symbols '(wreck-inst wreck-mask wreck-tree))
(env-pop)
