(report-header "Shader spark_lit: a shower's shards, metal in the sun, and its streaks, that glow")

(import "./shade_kit.inc")
(import "lib/gpu/kinds.inc")

(defq kl_px (sk-pixel "spark_lit"))
(defun kl-at (form facing local eye)
	(sk-lit kl_px (list (list 'form (n2q form)) (list 'facing facing) (list 'local local) (list 'eye eye)
		'(place (0.0 0.0 0.0)) '(fade 1.0) '(sun (0.0 1.0 0.0)) '(daylight (0.5 0.5 0.5)) '(above (0.25 0.25 0.25))
		'(tone (1.0 0.5 0.2)) '(hot (0.2 0.4 0.5)))))
(defq +kl_middle ''(0.0 0.0 0.0) +kl_side ''(9.0 0.0 0.0))

;the sun's 0.5, 0.8 of the sky's 0.25 and 0.04
(assert-list-eq "a shard facing the sun, of its tone, one facing down, a little of the sky's, it glints where the sun is mirrored to the eye" '(:t :t :t) (list
	(if (sk-near? '(0.74 0.37 0.148 1.0) (kl-at +particle_shard '(0.0 2.0 0.0) +kl_middle +kl_side)) :t)
	(if (sk-near? '(0.09 0.045 0.018 1.0) (kl-at +particle_shard '(0.0 -2.0 0.0) +kl_middle +kl_side)) :t)
	(if (sk-near? '(1.0 1.0 0.548 1.0)
	(kl-at +particle_shard '(0.0 1.0 0.0) +kl_middle '(0.0 9.0 0.0))) :t)))
(assert-list-eq "its corners rounded off, a hard edge, a streak glows of its own colour, edge on and face on, to its corners" '(:t :t) (list
	(if (sk-near? '(0.0 1.0) (map (# (last (kl-at +particle_shard '(0.0 1.0 0.0) %0 +kl_side)))
		'((0.0 0.95 0.0) (0.0 0.65 0.0)))) :t)
	(and (sk-near? '(0.26 0.52 0.65 1.0) (kl-at +particle_streak '(0.0 1.0 0.0) '(0.0 0.95 0.0) +kl_side))
		(sk-near? '(0.3063 0.55 0.6719 1.0) (kl-at +particle_streak '(1.0 0.0 0.0) '(0.0 0.95 0.0) +kl_side)) :t)))
