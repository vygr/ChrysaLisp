;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What can be wrecked, its tree of parts made flat, as wreck.inc takes
; it: small to keep in a cache or to send from a farm's child, and read
; in one go, a section made as a list only when it is wanted.
;
; The tree as an app builds it, of nodes, +built of format.inc, (name
; verts hidden lo hi parts faces) and a leaf's link or a section's bys:
; the whole, its parts its masses, each of storeys, each of
; sections, the bays of its walls then the bay squares of its floors. A
; section is of leaves: its box lo to hi, its leaves its parts, and bys,
; of each leaf which other leaf hides each of its faces, -1 none. Of a
; leaf only its name, its box and its link are asked, (key inst), the key
; of its shape and its instance of it, +inst_size numbers.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./format.inc")
(import "././collections/fmap.inc")
(import "././math/quaternion.inc")

;module
(env-push)

;places nearer than one over this, metres, are one, (wreck-join)
(defq +join_near (n2d 1024))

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
	(elem-set out +inst_hide (n2d (logand (lognot shown) 63)))
	out)

(defun wreck-join (insts axes)
	; (wreck-join insts axes) -> insts
	;instances of a box a unit across from its corner, (wreck-inst), as few
	;as cover the same: those end to end along one of axes, 0 x, 1 y, 2 z,
	;their own, alike in all else, turn, size across, kind and the app's
	;numbers, made one, the first of them that much longer, starting where
	;it did. For an app whose shaders lay its look by where a thing stood,
	;not by which leaf it is, so the one looks as they did
	(each (lambda (axis)
			(defq rows (Fmap 101) order (list) out (list) across (filter (# (/= %0 axis)) '(0 1 2)))
			(each (lambda (inst)
					(defq p (quat-vec3-rot (quat-conj (wreck-inst-turn inst)) (slice inst +inst_at_first (const (inc +inst_at_last)))) size (slice inst +inst_dims_first (const (inc +inst_dims_last)))
						key (str (list (map (# (n2i (floor (+ (* (elem-get p %0) +join_near) +double_1/2)))) across) (map (# (elem-get size %0)) across)
							(slice inst +inst_id +inst_sx) (slice inst +inst_kind (const (inc +inst_kind))) (slice inst +inst_hide -1)))
						row (. rows :find key))
					(unless row (. rows :insert key (setq row (list))) (push order row))
					(push row (list (elem-get p axis) (elem-get size axis) inst)))
				insts)
			(each (lambda (row)
					(defq end :nil)
					(each (lambda ((from long inst))
							(cond
								((and end (< (* (abs (- from end)) +join_near) +double_1))
									(defq one (last out) i (+ +inst_sx axis))
									(elem-set one i (+ (elem-get one i) long)))
								((push out (cat inst))))
							(setq end (+ from long)))
						(sort row (# (if (< (first %0) (first %1)) -1 1)))))
				order)
			(setq insts out))
		axes)
	insts)

(defun wreck-tree (nodes cuts)
	; (wreck-tree nodes cuts) -> (keys names masses snames)
	;the masses of a tree of parts made flat, of each how it is cut into
	;sections, (floors perim bays ni nj): how many storeys, how many bays
	;of wall round each, and the bay squares of its floors, each (middle
	;dims at), ni by nj a storey, the roof last: the keys of their leaves' shapes; the names of their leaves;
	;the masses; and the names of their sections. Of each mass, (bufs hidden
	;secs slots lohi boxes lkeys lplaces cut runs shown rows rboxes), which the app is to put itself
	;seen far off on the end of, floats, an instance a section of its shape
	;"far", of no size where there is no section, or none, and after that,
	;if it has it, its look while nothing of it is lost, ((key insts) ...),
	;fewer instances of the same shapes, those not seen from outside left
	;out and those that may be joined, (wreck-join): of each key the
	;instances of its
	;sections' leaves, a section's together, and those of leaves none of
	;whose faces are seen; and its sections in the order of its wall cells,
	;storey by storey, then of its floors' bay squares, +sec_size numbers
	;each, its name + 1, 0 where there is none, where its slots start in
	;slots and how many numbers, and its leaves, the first of the mass's
	;and how many, in order; its slots (key at count ...) of its leaves'
	;instances in the bufs; its box, lo then hi, six numbers each; of each
	;leaf its box, lo then hi, its key whole and name, key * +parts_names +
	;name, and where its instance is, (key + 1) * +parts_at + at, key -1 of
	;hidden; how it is cut, (floors perim ni nj square slabs), where its
	;first bay square starts and how big it is, x z of each, and the box of
	;each square's slab, lo then hi; of each key the runs of its sections'
	;instances, (p at count ...), all of a wall's and of a floor's but its
	;slab's pieces; is each section there, 1, or of no leaves, 0; and of
	;each storey its sections that are, and the box round them,
	;(wreck-box), :nil if none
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
	(defq masses (map (lambda (node (floors perim bays ni nj))
			(defq n (* ni nj) walls (* perim floors) total (+ walls (* n floors)) bufs (list) hidden (list) boxes (list)
				secs (fill (nums) (* total +sec_size) 0) sl (nums) lohi (fill (doubles) (* total +lohi_size) +double_0)
				lkeys (nums) lplaces (nums) count 0)
			(each (lambda (storey)
					(defq j (!))
					(each (lambda (sec)
							(task-slice)
							(defq c (!) groups (Fmap 11) order (list) first_leaf count places (list))
							(each (lambda (leaf by)
									(bind '(base inst) (elem-get leaf +built_leaf_link))
									(defq mask 0)
									(each (# (if (< %0 0) (setq mask (logior mask (<< 1 (!)))))) by)
									(push boxes (elem-get leaf +built_lo) (elem-get leaf +built_hi))
									(push lkeys (+ (* (key-of base) +parts_names) (name-of (elem-get leaf +built_name))))
									(setq count (inc count))
									(cond
										((= mask 0)
											(push places (list -1 (length hidden)))
											(push hidden inst))
										(:t (defq k (key-of base))
											(unless (defq g (. groups :find k)) (push order k) (. groups :insert k (setq g (list))))
											(push places (list k (length g)))
											(push g (wreck-mask inst mask)))))
								(elem-get sec +built_parts) (elem-get sec +built_sec_bys))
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
							(defq p (if (< c perim) (+ (* j perim) c) (+ walls (* j n) (- c perim))) b (* p +sec_size))
							(elem-set secs (+ b +sec_name) (inc (sname-of (elem-get sec +built_name))))
							(elem-set secs (+ b +sec_at) (length sl))
							(elem-set secs (+ b +sec_slots) (length slots))
							(elem-set secs (+ b +sec_first) first_leaf)
							(elem-set secs (+ b +sec_leaves) (- count first_leaf))
							(each (# (push sl %0)) slots)
							(each (# (elem-set lohi (+ (* p +lohi_size) (!)) %0)) (cat (elem-get sec +built_lo) (elem-get sec +built_hi))))
						(elem-get storey +built_parts)))
				(elem-get node +built_parts))
			(defq runs (map (lambda (&) (nums)) bufs))
			(each! (lambda ()
					(defq p (!) b (* p +sec_size) i (elem-get secs (+ b +sec_at)) end (+ i (elem-get secs (+ b +sec_slots))))
					(while (< i end)
						(push (elem-get runs (elem-get sl i)) p (elem-get sl (+ i +sec_run_at)) (elem-get sl (+ i +sec_run_count)))
						(setq i (+ i +sec_run_size))))
				'() 0 walls)
			(each! (lambda ()
					(defq p (!) b (* p +sec_size) i (elem-get secs (+ b +sec_first)) end (+ i (elem-get secs (+ b +sec_leaves))))
					(while (< i end)
						(defq place (elem-get lplaces i))
						(unless (or (< place +parts_at) (eql (elem-get names (% (elem-get lkeys i) +parts_names)) :slab))
							(push (elem-get runs (dec (/ place +parts_at))) p (% place +parts_at) 1))
						(setq i (inc i))))
				'() walls total)
			(defq shown (nums))
			(times total (push shown (if (> (elem-get secs (+ (* (!) +sec_size) +sec_leaves)) 0) 1 0)))
			(defq row (lambda (out p n) (times n (if (= (elem-get shown p) 1) (push out p)) (++ p)) out)
				rows (map! (# (row (row (nums) (* (!) perim) perim) (+ walls (* (!) n)) n)) '() 0 floors)
				half (# (nums-scale (second %0) +double_1/2)) first_bay (first bays))
			(list (map (# (nums-convert (if (nempty? %0) (apply (const cat) %0) (doubles)) (floats))) bufs)
				(nums-convert (if (nempty? hidden) (apply (const cat) hidden) (doubles)) (floats)) secs sl lohi
				(nums-convert (if (nempty? boxes) (apply (const cat) boxes) (doubles)) (floats)) lkeys lplaces
				(list floors perim ni nj
					(doubles (first (third first_bay)) (second (third first_bay)) (first (second first_bay)) (third (second first_bay)))
					(apply (const cat) (map (# (cat (nums-sub (first %0) (half %0)) (nums-add (first %0) (half %0)))) bays)))
				runs shown rows (map (# (wreck-box lohi %0)) rows)))
		nodes cuts))
	(list keys names masses snames))

(defun wreck-tree-moved (flat by id &optional step)
	; (wreck-tree-moved flat by id [step]) -> flat
	;a mass's tree made flat, (wreck-tree)'s, so far over and of so much
	;higher a number, what is the same in both shared: many alike are one
	;made and the rest moved. It and its look while whole, if it has one,
	;as seen far off. An instance has by added to where it is and where it
	;stood, and id to its number; or step, a floats an instance long, if an
	;app keeps other things in one
	(bind '(bufs hidden secs sl lohi boxes lkeys lplaces (floors perim ni nj square slabs) runs shown srows sboxes &rest seen) flat)
	(defq twice (cat by by) on (ifn step (fill (floats) +inst_size +float_0))
		over (lambda (v step)
			;step added to each run of its length
			(if (empty? v) v
				(defq all (cat step))
				(while (< (length all) (length v)) (setq all (cat all all)))
				(nums-add v (slice all 0 (length v))))))
	(unless step
		(each (lambda (at i) (elem-set on at (n2f (elem-get by i)))) (list +inst_x +inst_y +inst_z +inst_ux +inst_uy +inst_uz) '(0 1 2 0 1 2))
		(elem-set on +inst_id (n2f id)))
	(cat (list (map (# (over %0 on)) bufs) (over hidden on) secs sl (over lohi twice) (over boxes (nums-convert twice (floats))) lkeys lplaces
			(list floors perim ni nj (nums-add square (doubles (first by) (third by) +double_0 +double_0)) (over slabs twice))
			runs (cat shown) srows (map (lambda (box) (if box (map (# (nums-add %0 by)) box))) sboxes))
		(map (lambda (far) (if (list? far) (map (lambda ((key insts)) (list key (over insts on))) far) (over far on))) seen)))

;module
(export-symbols '(wreck-inst wreck-mask wreck-join wreck-tree wreck-tree-moved))
(env-pop)
