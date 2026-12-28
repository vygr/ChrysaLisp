;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land of a portal at each stage of its making, for the docs, made once and
; kept: docs/diagrams/drive_land_stages.inc, the numbers the picture of
; docs/diagrams/drive_land_stages.lisp is drawn from, so make docs makes no
; land and needs nothing of Drive. A patch 25 by 25 places 4 m apart round the
; first portal of the circuit "lion": the ground, the carve's bounds, the
; spread, the fit, as (land-grid) makes them, its stages; the road; and the
; mesh of the chunks under it, no skirt. Run it again after a change to how
; the land is made:
;
;	lisp -r (import "apps/demos/drive/bake_land_stages.lisp")
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./circuit.inc")
(import "./chunk.inc")

(defq +st_cm (n2d 100) +st_far (n2d 9999) +st_near (n2d 0.001))
(import "./circuit.inc")
(import "./chunk.inc")
(import "lib/consts/numbers.inc")
(defq st_c (circuit-make (rnd-name-seed "lion")) st_f (first (chunk-faces st_c)) st_w (first (chunk-wings st_c))
	st_v 25 st_cell +double_4 st_fx (first st_f) st_fz (second st_f) st_wx (third st_f) st_wz (elem-get st_f 3)
	st_gx (* st_cell (floor (/ (- st_fx (* st_wx +double_10) (const (n2d 48))) st_cell)))
	st_gz (* st_cell (floor (/ (- st_fz (* st_wz +double_10) (const (n2d 48))) st_cell)))
	st_size (* st_cell (n2d (dec st_v))) st_stages (list))
(land-grid st_c st_gx st_gz st_cell st_v :nil st_stages)
(defun st-cm (a)
	;metres to whole cm, none past 9999 m
	(n2i (* +st_cm (max (neg +st_far) (min +st_far a)))))
(bind '(st_noise st_cseed st_fseed st_hlo st_hhi st_ceil st_floor st_fit)
	(map (lambda (a) (map (const st-cm) a)) st_stages))
;the road's middle and edges, each sample in the patch, and if in a tunnel
(bind '(st_xs st_zs st_txs st_tzs st_hs) (map (# (. st_c :find %0)) '(:xs :zs :txs :tzs :hs)))
(defq st_hw (* (. st_c :find :width) +double_1/2) st_tun (first (chunk-tunnels st_c)) st_road (list))
(each (lambda (x z tx tz h t)
		(when (and (< (- st_gx +double_8) x (+ st_gx st_size +double_8)) (< (- st_gz +double_8) z (+ st_gz st_size +double_8)))
			(push st_road (if (> t +double_0) 1 0))
			(each (# (push st_road (st-cm %0)))
				(list (- x st_gx) h (- z st_gz) (- (- x (* tz st_hw)) st_gx) (- (+ z (* tx st_hw)) st_gz)
					(- (+ x (* tz st_hw)) st_gx) (- (- z (* tx st_hw)) st_gz)))))
	st_xs st_zs st_txs st_tzs st_hs st_tun)
;the mesh's triangles of the patch, of each chunk of level 0 under it, no skirt
(defq st_tris (list) st_tri (* 3 +land_floats) st_chunk +chunk_base
	st_cx0 (n2i (floor (/ st_gx st_chunk))) st_cz0 (n2i (floor (/ st_gz st_chunk)))
	st_cx1 (n2i (floor (/ (+ st_gx st_size) st_chunk))) st_cz1 (n2i (floor (/ (+ st_gz st_size) st_chunk))))
(defun st-border? (a)
	;on a chunk's border
	(defq r (- a (* st_chunk (floor (/ a st_chunk)))))
	(or (< r +st_near) (> r (- st_chunk +st_near))))
(each! (lambda ()
		(defq cx (!))
		(each! (lambda ()
				(defq cz (!) verts (second (chunk-land st_c 0 cx cz)))
				(times (/ (length verts) st_tri)
					(defq b (* (!) st_tri) ps (map (# (slice verts (+ b (* +land_floats %0)) (+ b (* +land_floats %0) 3))) '(0 1 2))
						mx (/ (reduce (# (+ %0 (first %1))) ps +double_0) +double_3)
						mz (/ (reduce (# (+ %0 (third %1))) ps +double_0) +double_3))
					(and (<= st_gx mx (+ st_gx st_size)) (<= st_gz mz (+ st_gz st_size))
						(notevery (# (st-border? (first %0))) ps) (notevery (# (st-border? (third %0))) ps)
						(each (lambda ((x y z)) (push st_tris (st-cm (- x st_gx)) (st-cm y) (st-cm (- z st_gz)))) ps))))
			'() st_cz0 (inc st_cz1)))
	'() st_cx0 (inc st_cx1))
;the face in the patch, in cm, the way into it, in ten thousandths, and the tops of the block and its
;wings, across it from its middle, left of the way in then right, in cm
(defq st_face (map (const st-cm) (list (- st_fx st_gx) (- st_fz st_gz) (* st_wx +st_cm) (* st_wz +st_cm)))
	st_tops (list))
(each (lambda ((l h)) (push st_tops (st-cm l) (st-cm h)))
	(cat (reverse (map (lambda ((l h)) (list (neg l) h)) (second st_w))) (first st_w)))

;written as Lisp, a list of whole numbers to each name
(defq st_out (file-stream "docs/diagrams/drive_land_stages.inc" +file_open_write))
(write-line st_out ";made by apps/demos/drive/bake_land_stages.lisp, the data of docs/diagrams/drive_land_stages.lisp: do not edit")
(each (lambda (name vals per)
		(write-line st_out (cat "(defq " name " (list"))
		(each! (lambda (row) (write-line st_out (cat "\t" (join (map (const str) row) " "))))
			(list (partition vals per)))
		(write-line st_out "\t))"))
	'("st_noise" "st_cseed" "st_fseed" "st_hlo" "st_hhi" "st_ceil" "st_floor" "st_fit" "st_road" "st_tris" "st_face" "st_tops")
	(list st_noise st_cseed st_fseed st_hlo st_hhi st_ceil st_floor st_fit st_road st_tris st_face st_tops)
	'(25 25 25 25 25 25 25 25 8 9 4 2))
(stream-flush st_out)
(print "docs/diagrams/drive_land_stages.inc: " (length st_tris) " numbers of triangles")
