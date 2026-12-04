(report-header "Mesh kit: a spine's frame, solids wound by their normals, sweeps closed")

(import "lib/mesh/sweep.inc")
(import "lib/mesh/check.inc")

;a circle of a path round the origin, level and unbanked, and one of a
;hill and banked; a vertex drawn with how far along, across and its kind
(defq +tk_n 200 +tk_r (n2d 100) +tk_half (n2d 5) +tk_stride 10 +tk_bank (n2d 0.1) +tk_hill (n2d 4)
	+tk_one (n2d 1) +tk_two (n2d 2) +tk_four (n2d 4) +tk_lift (n2d 1.5) +tk_wave (n2d 7) +tk_kerb (n2d 0.1) +tk_grow (n2d 20) +tk_t0 (n2d 0.3) +tk_t1 (n2d 0.6))

(defun tk-path (hill bank)
	(defq xs (doubles) zs (doubles) hs (doubles) txs (doubles) tzs (doubles) banks (doubles))
	(times +tk_n
		(defq a (/ (* +double_2pi (n2d (!))) (n2d +tk_n)))
		(push xs (* +tk_r (cos a)))
		(push zs (* +tk_r (sin a)))
		(push hs (* hill (sin (* +double_2 a))))
		(push txs (neg (sin a)))
		(push tzs (cos a))
		(push banks bank))
	(path-make xs zs hs txs tzs banks (/ (* +double_2pi +tk_r) (n2d +tk_n)) +tk_half))

(defun tk-attrs (along d kind)
	(doubles along d kind))

(defun tk-closed (name s)
	(defq verts (solid-verts s))
	(assert-list-eq (cat name ": closed, no edge open or doubled") '(0 0) (mesh-edges verts +tk_stride))
	(assert-eq (cat name ": every triangle turned as its normal says") 0 (mesh-misturned verts +tk_stride)))

(defq flat (tk-path +double_0 +double_0) hilly (tk-path +tk_hill +tk_bank)
	box (list (list (neg +tk_one) +tk_one +double_1) (list +tk_one +tk_one +double_1)
		(list +tk_one (neg +tk_one) +double_1) (list (neg +tk_one) (neg +tk_one) +double_1))
	ell (list (list (neg +tk_two) +tk_one +double_1) (list +tk_two +tk_one +double_1) (list +tk_two +double_0 +double_1)
		(list +double_0 +double_0 +double_1) (list +double_0 (neg +tk_two) +double_1) (list (neg +tk_two) (neg +tk_two) +double_1)))

;the section of a box, d -1 to 1, up 0 to 2, counter clockwise looking
;back along: d to the left is x, up is y
(assert-true "a box section goes counter clockwise" (> (sweep-area box) +double_0))
(assert-true "an L section goes counter clockwise" (> (sweep-area ell) +double_0))
(assert-eq "a convex section of four is two ears" 2 (length (sweep-ears box)))
(assert-eq "an L of six is four triangles" 4 (length (sweep-ears ell)))

(defq s (solid-make))
(sweep-along s flat 10 30 (const (lambda (i) box)) tk-attrs)
(tk-closed "a box swept along a level spine and capped" s)

(defq s (solid-make))
(sweep-along s hilly 150 199 (const (lambda (i) ell)) tk-attrs)
(tk-closed "an L swept over a hill, banked, and capped" s)

(defq s (solid-make))
(sweep-along s hilly 0 40 (lambda (i)
		(defq h (* +tk_two (+ +tk_lift (sin (/ (n2d i) +tk_wave)))))
		(list (list (neg +tk_one) +double_0 +double_1) (list +tk_one +double_0 +double_1)
			(list +tk_one (neg h) +double_1) (list (neg +tk_one) (neg h) +double_1)))
	tk-attrs)
(tk-closed "a wall rising and falling along the way, capped" s)

(defq s (solid-make))
(sweep-along s flat 0 +tk_n (const (lambda (i) box)) tk-attrs :t)
(tk-closed "a box swept all the way round, a ring, no caps" s)

(defq s (solid-make) t (solid-make))
(sweep-along s flat 0 20 (const (lambda (i) box)) tk-attrs)
(sweep-along t flat 20 40 (const (lambda (i) box)) tk-attrs)
(tk-closed "the first of two sweeps end to end" s)
(tk-closed "the second, each closed on its own, their caps back to back" t)
(bind '(lo hi) (solid-box s))
(assert-true "its box holds it, out to the spine's radius and a metre"
	(and (<= (elem-get hi 0) (+ +tk_r +tk_one (n2d 0.001))) (>= (elem-get hi 0) +tk_r)))

;a road's section, its top many points in a line, and a kerb at its left
;edge of no width at the start, growing to full width and height along it
(defun tk-road (i)
	(defq w (* +tk_one (/ (n2d (- i 60)) +tk_grow)) l (* w +tk_kerb))
	(list (list (neg +tk_four) +tk_one +double_1) (list +tk_four +tk_one +double_1)
		(list +tk_four +double_0 +double_1) (list (+ +tk_two w) +double_0 +double_1) (list (+ +tk_two w) (neg l) +double_2)
		(list +tk_two (neg l) +double_0) (list +tk_two +double_0 +double_0) (list +double_0 +double_0 +double_0)
		(list (neg +tk_two) +double_0 +double_0) (list (neg +tk_four) +double_0 +double_1)))
(defq s (solid-make))
(sweep-along s hilly 60 80 tk-road tk-attrs)
(tk-closed "a road with a kerb growing from nothing, its top points in a line" s)

;started and ended between samples, there the places and the section the
;straight between its samples'
(defq s (solid-make))
(sweep-along s hilly 10 20 (const (lambda (i) box)) tk-attrs :nil +tk_t0 +tk_t1)
(tk-closed "a box from a third of the way into its first segment to most of its last" s)
(defq s (solid-make))
(sweep-along s hilly 70 71 tk-road tk-attrs :nil +tk_t0 +tk_t1)
(tk-closed "a road begun and ended within one segment" s)

;a height field of fewer triangles, (mesh-reduce): a flat grid of 8 by 8
;cells to the two triangles of its border's fan, no place moved; a bump
;more than the tolerance high in its middle kept, the plane round it
;reduced; its border kept, so it meets its neighbour
(import "lib/mesh/reduce.inc")
(defun tk-field (bump)
	(defq verts (list) tris (list) locked (list) w 9)
	(times (* w w)
		(defq i (% (!) w) j (/ (!) w) y (if (and (= i 4) (= j 4)) bump +double_0))
		(push verts (doubles (n2d i) y (n2d j)))
		(push locked (or (= i 0) (= j 0) (= i 8) (= j 8))))
	(times 8 (defq j (!))
		(times 8 (defq i (!) q (+ (* j w) i))
			(push tris (list q (+ q w) (+ q w 1)) (list q (+ q w 1) (inc q)))))
	(list verts tris locked))
(bind '(tk_v tk_t tk_l) (tk-field +double_0))
(defq tk_r (mesh-reduce tk_v tk_t tk_l (/ +double_1 (n2d 100)) '(0 2) '(1)))
(assert-true "a flat field reduced to a fan of its border, its 32 border vertices kept"
	(and (< (length tk_r) 40)
		(= 32 (length (reduce (lambda (s (a b c)) (each (# (unless (find %0 s) (push s %0))) (list a b c)) s) tk_r (list))))))
(bind '(tk_v tk_t tk_l) (tk-field +double_1))
(defq tk_r (mesh-reduce tk_v tk_t tk_l (/ +double_1 (n2d 100)) '(0 2) '(1)))
(assert-true "a bump over the tolerance kept, the plane round it reduced"
	(and (some (lambda ((a b c)) (or (= a 40) (= b 40) (= c 40))) tk_r) (< (length tk_r) (length tk_t))))
