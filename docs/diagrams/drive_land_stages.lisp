;docs/apps/drive.md: the land round a portal at each stage of its making, as seen in front of the
;portal. Real land, its numbers made once by apps/demos/drive/bake_land_stages.lisp, in cm
(import "docs/diagrams/drive_land_stages.inc")
(bind '(st_face_x st_face_z st_wx st_wz) (map (# (/ (n2q %0) %1)) st_face '(100.0 100.0 10000.0 10000.0)))
(defq st_ax (neg st_wz) st_az st_wx
	st_tops (map (lambda ((l h)) (list (/ (n2q l) 100.0) (/ (n2q h) 100.0))) (partition st_tops 2)))

(defq s (dia-scene) ink 0xff202428 dim 0xff9aa4ae paper 0xfffbfaf6 green 0xffdff0d8 green_ink 0xff7fa66d
	wall_fill 0xffc8ccd2 ceil_ink 0xff5b8fc7 floor_ink 0xffe0a030 hard_ink 0xffc0392b road_ink 0xff303438
	v 25 sc 2.6 mid 48.0 mid_y 22.0 none 999000 up 1.3
	light_x -0.45 light_y 0.75 light_z 0.48
	;the view: from in front of the portal, turned 40 degrees, looking down 30
	way_x st_wx way_z st_wz turn 0.7 cs (cos turn) sn (sin turn)
	w_x (- (* (neg way_x) cs) (* (neg way_z) sn)) w_z (+ (* (neg way_x) sn) (* (neg way_z) cs))
	u_x (neg w_z) u_z w_x)

(defun put-shape (d &rest kv) (push (second s) (apply (const cwb-shape) (cat (list d) kv))))
(defun to-x (x z) (+ (* (- x mid) u_x) (* (- z mid) u_z)))
(defun to-w (x z) (+ (* (- x mid) w_x) (* (- z mid) w_z)))
(defun proj (ox oy x y z)
	;a place in metres to a point of a panel whose middle is at ox oy
	(list (+ ox (* sc (to-x x z))) (+ oy (* sc (- (* 0.5 (to-w x z)) (* up (- y mid_y)))))))
(defun at (a i j) (/ (n2q (elem-get a (+ (* j v) i))) 100.0))
(defun set? (a i j) (< (abs (elem-get a (+ (* j v) i))) none))

(defun mix (a b t)
	;a colour between a and b, t of the way
	(defq out 0xff000000)
	(each (lambda (sh) (setq out (logior out (<< (+ (logand (>> a sh) 0xff) (n2i (* t (n2q (- (logand (>> b sh) 0xff) (logand (>> a sh) 0xff)))))) sh))))
		'(16 8 0))
	out)
(defun lit (ex ey ez fx fy fz dark light)
	;the colour of a face of edges e f by how it faces the light
	(defq nx (- (* ey fz) (* ez fy)) ny (- (* ez fx) (* ex fz)) nz (- (* ex fy) (* ey fx)))
	(if (< ny 0.0) (setq nx (neg nx) ny (neg ny) nz (neg nz)))
	(defq len (sqrt (+ (* nx nx) (* ny ny) (* nz nz))))
	(if (<= len 0.0001) light
		(mix dark light (max 0.0 (min 1.0 (/ (+ (* nx light_x) (* ny light_y) (* nz light_z)) len))))))

(defun cells-far-first ()
	;each cell (i j), the farthest from the eye first
	(defq out (list))
	(times (dec v) (defq j (!)) (times (dec v) (push out (list (!) j))))
	(sort out (lambda ((i j) (k l))
		(if (< (to-w (* 4.0 (+ (n2q i) 0.5)) (* 4.0 (+ (n2q j) 0.5))) (to-w (* 4.0 (+ (n2q k) 0.5)) (* 4.0 (+ (n2q l) 0.5)))) -1 1))))
(defq cells (cells-far-first))

(defun surface (ox oy a fill stroke &optional lo hi dark)
	;a grid of heights as its cells, filled and edged, far first; with lo
	;hi only the cells all of whose heights are between them, unfilled
	(each (lambda ((i j))
			(when (and (set? a i j) (set? a (inc i) j) (set? a i (inc j)) (set? a (inc i) (inc j)))
				(defq hs (list (at a i j) (at a (inc i) j) (at a (inc i) (inc j)) (at a i (inc j))))
				(when (or (not lo) (every (lambda (h) (<= lo h hi)) hs))
					(defq pts (list))
					(each (lambda ((di dj) h) (bind '(x y) (proj ox oy (* 4.0 (n2q (+ i di))) h (* 4.0 (n2q (+ j dj))))) (push pts x y))
						'((0 0) (1 0) (1 1) (0 1)) hs)
					(put-shape (cwb-d-points pts :t) :stroke stroke :width 0.4
						:fill (if dark (lit 4.0 (- (third hs) (first hs)) 4.0 4.0 (- (second hs) (elem-get hs 3)) -4.0 dark fill) fill)))))
		cells))

(defun dots (ox oy a color hi)
	;a mark at each place a has, under hi
	(times (* v v) (defq i (% (!) v) j (/ (!) v))
		(when (and (set? a i j) (<= (at a i j) hi))
			(bind '(x y) (proj ox oy (* 4.0 (n2q i)) (at a i j) (* 4.0 (n2q j))))
			(put-shape (cwb-d-ellipse x y 1.7) :fill color :stroke 0))))

(defun mesh (ox oy)
	;the final triangles, far first, a wall grey
	(defq ts (partition (map (# (/ (n2q %0) 100.0)) st_tris) 9))
	(sort ts (lambda (p q)
		(if (< (to-w (+ (elem-get p 0) (elem-get p 3) (elem-get p 6)) (+ (elem-get p 2) (elem-get p 5) (elem-get p 8)))
				(to-w (+ (elem-get q 0) (elem-get q 3) (elem-get q 6)) (+ (elem-get q 2) (elem-get q 5) (elem-get q 8)))) -1 1)))
	(each (lambda ((xa ya za xb yb zb xc yc zc))
			(defq ex (- xb xa) ey (- yb ya) ez (- zb za) fx (- xc xa) fy (- yc ya) fz (- zc za)
				nx (- (* ey fz) (* ez fy)) ny (- (* ez fx) (* ex fz)) nz (- (* ex fy) (* ey fx))
				steep (< (* (abs ny) 3.0) (sqrt (+ (* nx nx) (* nz nz)))) pts (list))
			(each (lambda ((x y z)) (bind '(px py) (proj ox oy x y z)) (push pts px py)) (list (list xa ya za) (list xb yb zb) (list xc yc zc)))
			(put-shape (cwb-d-points pts :t) :fill (if steep wall_fill (lit ex ey ez fx fy fz 0xff8fb87a 0xffe6f4dd)) :stroke green_ink :width 0.3))
		(filter (lambda ((xa ya za xb yb zb xc yc zc)) (every (lambda (q) (<= 0.0 q 96.0)) (list xa za xb zb xc zc))) ts)))

(defun overlay (ox oy)
	;the road's edges, dashed in the tunnel, and the tops of the block and its wings
	(each (lambda (side)
			(defq solid (list) dashed (list))
			(each (lambda ((tun x h z lx lz rx rz))
					(bind '(px py) (proj ox oy (/ (n2q (if (= side 0) lx rx)) 100.0) (/ (n2q h) 100.0) (/ (n2q (if (= side 0) lz rz)) 100.0)))
					(push (if (= tun 1) dashed solid) px py))
				(partition st_road 8))
			(if (> (length solid) 2) (put-shape (cwb-d-points solid) :stroke road_ink :width 1.6))
			(if (> (length dashed) 2) (put-shape (cwb-d-points dashed) :stroke road_ink :width 0.8)))
		'(0 1))
	(defq pts (list))
	(each (lambda ((l h)) (bind '(px py) (proj ox oy (+ st_face_x (* st_ax l)) h (+ st_face_z (* st_az l)))) (push pts px py))
		st_tops)
	(put-shape (cwb-d-points pts) :stroke hard_ink :width 2.0))

(defun panel (ox oy title line)
	(dia-say s title (- ox 182.0) (- oy 112.0) 12 :t ink)
	(dia-say s line (- ox 182.0) (+ oy 118.0) 11 :nil ink))

(defq x1 195.0 x2 585.0 y1 130.0 y2 400.0 y3 670.0)
(dia-say s "the land of one portal, stage by stage" 0 0 13 :t ink)
(surface x1 y1 st_noise 0xfff4f5f6 0xffb8bec4 :nil :nil 0xffb0b6bd) (overlay x1 y1)
(panel x1 y1 "1. the noise" "the ground of the seed, nothing done to it")
(surface x2 y1 st_noise paper 0xffe4e7ea)
(dots x2 y1 st_cseed ceil_ink 40.0) (dots x2 y1 st_fseed floor_ink 40.0)
(dots x2 y1 st_hlo hard_ink 40.0) (dots x2 y1 st_hhi hard_ink 40.0) (overlay x2 y1)
(panel x2 y1 "2. the carve's seeds" "ceilings blue, floors gold, hard bounds red")
(surface x1 y2 st_noise paper 0xffe4e7ea)
(surface x1 y2 st_floor 0 floor_ink 12.0 34.0) (surface x1 y2 st_ceil 0 ceil_ink 12.0 34.0) (overlay x1 y2)
(panel x1 y2 "3. the spread" "a ceiling and a floor at every place, no steeper")
(surface x2 y2 st_fit 0xffe6f4dd green_ink :nil :nil 0xff8fb87a) (overlay x2 y2)
(panel x2 y2 "4. the fit" "the noise held between them, the hard bounds last")
(mesh x1 y3) (overlay x1 y3)
(panel x1 y3 "5. the mesh" "cut along the face, its wall grey, then reduced")
(dia-say s "Real land: the patch is 96 m square round the" (+ x2 -182.0) (- y3 80.0) 11 :nil ink)
(dia-say s "first portal of the circuit \qlion\q, the heights each" (+ x2 -182.0) (- y3 62.0) 11 :nil ink)
(dia-say s "stage of (land-grid) made, 4 m apart, drawn as" (+ x2 -182.0) (- y3 44.0) 11 :nil ink)
(dia-say s "seen from in front of the portal, heights 1.5 times." (+ x2 -182.0) (- y3 26.0) 11 :nil ink)
(dia-say s "The road's edges in black, dashed in the bore; in" (+ x2 -182.0) (- y3 2.0) 11 :nil ink)
(dia-say s "red the tops of the block and its wings, the cut's" (+ x2 -182.0) (+ y3 16.0) 11 :nil ink)
(dia-say s "heights behind. The noise is never changed: the" (+ x2 -182.0) (+ y3 34.0) 11 :nil ink)
(dia-say s "carve only bounds it, and the earth over the tube" (+ x2 -182.0) (+ y3 52.0) 11 :nil ink)
(dia-say s "and the cutting in front are the fit to the bounds." (+ x2 -182.0) (+ y3 70.0) 11 :nil ink)
(diagram "drive_land_stages" (dia-scene-doc s))
