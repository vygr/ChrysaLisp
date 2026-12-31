;assures lib/mesh/reduce lib/mesh/path
(report-header "Mesh kit: a spine's frame, solids wound by their normals, sweeps closed")

(import "lib/mesh/sweep.inc")
(import "lib/mesh/check.inc")
(import "lib/mesh/member.inc")
(import "lib/consts/numbers.inc")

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
	(assert-list-eq (cat name ": closed, no edge open or doubled, every triangle turned as its normal says") '((0 0) 0)
		(list (mesh-edges verts +tk_stride) (mesh-misturned verts +tk_stride))))

(defq flat (tk-path +double_0 +double_0) hilly (tk-path +tk_hill +tk_bank)
	box (list (list (neg +tk_one) +tk_one +double_1) (list +tk_one +tk_one +double_1)
		(list +tk_one (neg +tk_one) +double_1) (list (neg +tk_one) (neg +tk_one) +double_1))
	ell (list (list (neg +tk_two) +tk_one +double_1) (list +tk_two +tk_one +double_1) (list +tk_two +double_0 +double_1)
		(list +double_0 +double_0 +double_1) (list +double_0 (neg +tk_two) +double_1) (list (neg +tk_two) (neg +tk_two) +double_1)))

;the section of a box, d -1 to 1, up 0 to 2, counter clockwise looking
;back along: d to the left is x, up is y
(assert-true "an L section goes counter clockwise" (> (sweep-area ell) +double_0))
(assert-eq "an L of six is four ears" 4 (length (sweep-ears ell)))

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
(tk-closed "the second of two sweeps end to end, each closed on its own, their caps back to back" t)
(bind '(lo hi) (solid-box s))
(assert-true "its box holds it, out to the spine's radius and a metre"
	(and (<= (first hi) (+ +tk_r +tk_one (const (n2d 0.001)))) (>= (first hi) +tk_r)))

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
(defq tk_r (mesh-reduce tk_v tk_t tk_l (/ +double_1 (const (n2d 100))) '(0 2) '(1)))
(assert-true "a flat field reduced to a fan of its border, its 32 border vertices kept"
	(and (< (length tk_r) 40)
		(= 32 (length (reduce (lambda (s (a b c)) (each (# (unless (find %0 s) (push s %0))) (list a b c)) s) tk_r (list))))))
(bind '(tk_v tk_t tk_l) (tk-field +double_1))
(defq tk_r (mesh-reduce tk_v tk_t tk_l (/ +double_1 (const (n2d 100))) '(0 2) '(1)))
(assert-true "a bump over the tolerance kept, the plane round it reduced"
	(and (some (lambda ((a b c)) (or (= a 40) (= b 40) (= c 40))) tk_r) (< (length tk_r) (length tk_t))))

;the scanner's measures, lib/mesh/check.inc, of meshes made by hand, each
;vertex its place, 1, and an up
(defq +tk_hand 7)
(defun tk-mesh (tris)
	(defq out (doubles))
	(each (lambda (tri) (each (lambda ((x y z)) (push out (n2d x) (n2d y) (n2d z) +double_1 +double_0 +double_1 +double_0)) tri)) tris)
	out)
(defq tk_crest (tk-mesh '(((-1 0 1) (0 2 1) (0 2 0)) ((0 2 0) (0 2 1) (1 0 0))))
	tk_valley (tk-mesh '(((-1 0 1) (0 -2 1) (0 -2 0)) ((0 -2 0) (0 -2 1) (1 0 0))))
	tk_flat (tk-mesh '(((-1 0 1) (0 0 1) (0 0 0)) ((0 0 0) (0 0 1) (1 0 0)))))
(assert-true "a triangle rising 2 in 1 is 2 steep" (< (abs (- (mesh-slope tk_crest 0 +tk_hand) +double_2)) (const (n2d 0.0001))))
(assert-list-eq "the steep kept, not the gentle nor the wall" '(1)
	(mesh-steep (tk-mesh '(((0 0 0) (0 0 1) (2 1 0)) ((0 0 0) (0 0 1) (1 3 0)) ((0 0 0) (0 5 0) (0 0 1)))) +tk_hand (const (n2d 1.6))))
(assert-list-eq "a knife edge's crest is a fold, a valley is not, nor is the flat" '(1 0 0) (list
	(length (mesh-folds tk_crest +tk_hand +double_0))
	(length (mesh-folds tk_valley +tk_hand +double_0))
	(length (mesh-folds tk_flat +tk_hand +double_0))))
(assert-list-eq "two vertices 5 mm apart a hair, a triangle of no width a sliver" '(1 1)
	(mesh-hairs (tk-mesh '(((0 0 0) (0 0 1) (1 0 0)) ((0.005 0 0) (1 0 1) (1 0 0.5)) ((3 0 0) (4 0 0) (5 0 0)))) +tk_hand (const (n2d 0.01))))
(defq tk_cell (tk-mesh '(((0 0 0) (0 0 1) (0.5 1 0.5)) ((0 0 1) (1 0 1) (0.5 1 0.5)) ((1 0 1) (1 0 0) (0.5 1 0.5)) ((1 0 0) (0 0 0) (0.5 1 0.5)))))

;a caller's own names, those the sweep has for its own among them, are what
;its functions find
(defun tk-named ()
	; (tk-named) -> doubles
	(defq s (solid-make) section (list (list +double_1 +double_0 +double_1) (list +double_0 +double_-1 +double_1) (list +double_-1 +double_0 +double_1)) at +double_3 t0 +double_5)
	(sweep-along s (member-spine (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_4) (doubles +double_0 +double_1 +double_0)) 0 1 (lambda (i) section)
		(lambda (along d kind) (doubles at t0)))
	(solid-verts s))
(defq tk_named (tk-named))
(assert-true "a section and marks by names the sweep has too" (every (lambda (v) (and (= (elem-get v +solid_vert_size) +double_3) (= (last v) +double_5)))
	(partition tk_named (+ +solid_vert_size 2))))
(assert-list-eq "a point a metre over its cell's corners stands out, but not by more than 2 m" '(1 0) (list
	(length (filter (# (= (second %0) +double_1)) (mesh-overshoot tk_cell +tk_hand +double_0 +double_0 +double_1 +double_1/2)))
	(length (mesh-overshoot tk_cell +tk_hand +double_0 +double_0 +double_1 +double_2))))

;a place off the spine: its bank lifts it as far as half across and no more, either side; not
;banked it is so far across and up, and a sample past the last is the first
(assert-list-eq "a bank lifts as far as half across, and level past that" (list (* +tk_bank +tk_half) (* +tk_bank (neg +tk_half)))
	(map (# (path-lift hilly 0 (n2d %0))) '(7 -7)))
(assert-list-eq "so far across and up from the first again, and its up" '((98.0 3.0 0.0) (0.0 1.0 0.0))
	(map (# (map (const n2q) %0)) (path-level flat +tk_n +tk_two +double_3)))
