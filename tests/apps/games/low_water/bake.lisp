(import "apps/games/low_water/bake.inc")
(import "lib/mesh/check.inc")
(import "./rooms.inc")

(report-header "Low Water: a sector baked")

(defun tl-checked (verts)
	; (tl-checked verts) -> doubles
	;a block's vertices as lib/mesh/check.inc has them, a place, one that is
	;not used, and a normal, seven to a vertex
	(defq verts (nums-convert verts (doubles)) out (list))
	(times (/ (length verts) +bake_vert_size)
		(defq at (* (!) +bake_vert_size))
		(push out (slice verts at (+ at 3)) (const (doubles 0d)) (slice verts (+ at 3) (+ at 6))))
	(apply (const cat) out))

(defq tl_blocks (bake-sector tl_plan) tl_verts (map (# (tl-checked (elem-get %0 +block_verts))) tl_blocks) tl_open 0)
(plan-each tl_plan (lambda (column row) (++ tl_open)))

(assert-list-eq "the gate's door is closed, with an inside and an outside" '(0 0) (mesh-edges (first tl_verts) 7))
(assert-eq "no triangle of any block goes round against its normal" 0
	(reduce (# (+ %0 (mesh-misturned %1 7))) tl_verts 0))
(assert-eq "each tile that is open is of one block" tl_open
	(reduce! (# (+ %0 (length (elem-get %1 +block_tiles)))) (list tl_blocks) 0 1 -1))
(assert-list-eq "the door is seen from before it and behind it, and not from in the walls" '((3 2) (3 4))
	(sort (cat (elem-get (first tl_blocks) +block_tiles)) (lambda (a b) (- (second a) (second b)))))
(assert-true "a block's box holds all of it"
	(every (lambda ((& lo hi &ignore) verts)
			(defq fits :t)
			(times (/ (length verts) 7)
				(defq at (* (!) 7))
				(unless (every (# (<= (- %1 0.001d) %0 (+ %2 0.001d))) (slice verts at (+ at 3)) lo hi) (setq fits :nil)))
			fits)
		tl_blocks tl_verts))
