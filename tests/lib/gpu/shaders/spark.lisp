(report-header "Shader spark: a spark's glow, and the edge of a shard")

(import "./shade_kit.inc")

;tests/lib/gpu/particles.lisp has where a shard's edge is and its cover
(defq kg_prog (shader-load (sk-file "spark")))
(bind '(kg_glow kg_edge) (map (# (shader-vp-func kg_prog %0)) '(spark-glow shard-edge)))
(defun kg-at (n fade)
	(sk-call kg_glow '(1.0 0.5 0.1) n '(0.0 0.0 1.0) fade))
(defq +kg_face ''(0.0 0.0 1.0) +kg_edge ''(1.0 0.0 0.0))

(assert-true "new and facing the eye, white" (sk-near? '(1.0 1.0 1.0) (kg-at +kg_face 1.0)))
(assert-true "edge on, its colour a little brighter" (sk-near? '(1.0 0.65 0.13) (kg-at +kg_edge 1.0)))
(assert-true "dimmer as it goes, and none when it is gone" (and (sk-near? '(0.65 0.325 0.065) (kg-at +kg_edge 0.5))
	(sk-near? '(0.0 0.0 0.0) (kg-at +kg_face 0.0))))
;half as bright is a sixteenth of the way to white
(assert-true "and less white" (sk-near? '(0.6719 0.3672 0.1234) (kg-at +kg_face 0.5)))

;a third of a turn, cosine a half less than 0 and sine 0.8660
(assert-true "a shard's edge is the same of each of its three corners, and across it" (every (lambda ((x y))
		(defq at (sk-call kg_edge (list x y) 0.15))
		(and (sk-near? at (sk-call kg_edge (list (- (* -0.5 x) (* 0.866 y)) (- (* 0.866 x) (* 0.5 y))) 0.15))
			(sk-near? at (sk-call kg_edge (list (neg x) y) 0.15))))
	'((0.0 0.7) (0.3 0.4) (0.9 -0.2) (-0.1 0.05) (0.6 0.9))))
