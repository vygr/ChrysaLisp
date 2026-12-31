(report-header "Shader day_sky: the haze, the blue above, the sun, the moon, the hills and the stars")

(import "./shade_kit.inc")

(defq ds_px (sk-pixel "day_sky") +ds_haze ''(0.5 0.4 0.3 1.0) +ds_above ''(0.1 0.2 0.3 1.0))
(defun ds-look (forward &rest vals)
	;the sky a way, the sun and the moon where they are not seen from there,
	;unless vals has them
	(sk-lit ds_px (cat vals (list (list 'forward forward)) '((right (1.0 0.0 0.0)) (up (0.0 1.0 0.0)) (screen (0.0 0.0))
		(sun (0.0 0.0 1.0)) (moon (0.0 -1.0 0.0)) (haze (0.5 0.4 0.3)) (above (0.1 0.2 0.3)) (spread (0.5 0.5))
		(night 0.0) (starry 0.0) (time 0.0) (hills 0.0) (trees 0.0)))))

(assert-list-eq "the haze at the horizon, and under it, the blue straight up" '(:t :t :t) (list
	(if (sk-near? +ds_haze (ds-look '(0.0 0.0 -1.0))) :t)
	(if (sk-near? +ds_haze (ds-look '(0.0 -0.8 -0.6))) :t)
	(if (sk-near? +ds_above (ds-look '(0.0 2.0 0.0))) :t)))
(assert-list-eq "the sun's disc is white, brighter than can be, no sun, well away from it" '(:t :t) (list
	(if (sk-near? '(1.0 1.0 1.0 1.0) (ds-look '(0.0 1.0 0.0) '(sun (0.0 1.0 0.0)))) :t)
	(if (sk-near? +ds_haze (ds-look '(0.0 0.0 -1.0) '(sun (0.0 1.0 0.0)))) :t)))
;the moon's glow is a fifth of its colour, 0.75 0.82 1
(assert-list-eq "the moon glows by night, and not by day" '(:t :t) (list
	(if (sk-near? '(0.25 0.364 0.5 1.0)
	(ds-look '(0.0 1.0 0.0) '(moon (0.0 1.0 0.0)) '(night 1.0))) :t)
	(if (sk-near? +ds_above (ds-look '(0.0 1.0 0.0) '(moon (0.0 1.0 0.0)))) :t)))
(assert-true "a place on the frame is a way by how wide it is" (sk-near?
	(ds-look '(0.0 0.0 -1.0) '(screen (1.0 0.5)) '(spread (2.0 0.8)) '(sun (0.6 0.0 -0.8)))
	(ds-look '(2.0 0.4 -1.0) '(sun (0.6 0.0 -0.8)))))
(assert-list-eq "the hills, below where they reach, their green into the haze, the trees, nearer, more of theirs" '(:t :t) (list
	(if (sk-near? '(0.32 0.49 0.21 1.0) (ds-look '(0.0 -0.8 -0.6) '(hills 0.3) '(hill_green (0.1 0.6 0.1)))) :t)
	(if (sk-near? '(0.28 0.51 0.19 1.0) (ds-look '(0.0 -0.8 -0.6) '(trees 0.1) '(tree_green (0.1 0.6 0.1)))) :t)))
(assert-true "no hill higher than the most they reach"
	(sk-near? (ds-look '(0.0 0.8 -0.6)) (ds-look '(0.0 0.8 -0.6) '(hills 0.3) '(trees 0.1))))

;stars, ways over a piece of the sky a few of its cells across: some have
;one and most do not. The stars are fixed in the sky, and this is a piece
;that has a few
(defq ds_ways (map! (# (list (/ (n2q (+ 60 (% (!) 20))) 150.0) 1.0 (/ (n2q (+ 40 (/ (!) 20))) 150.0))) '() 0 400)
	ds_dark (map (# (ds-look %0 '(night 1.0))) ds_ways) ds_starry (map (# (ds-look %0 '(night 1.0) '(starry 1.0))) ds_ways)
	ds_stars (filter identity (map (# (if (sk-near? %0 %1) :nil %2)) ds_dark ds_starry ds_ways)))
(assert-list-eq "by night some of it is stars, and most is not, which only add light, none by day" '(:t :t :t) (list
	(< 0 (length ds_stars) 200)
	(if (every (# (every (const <=) %0 %1)) ds_dark ds_starry) :t)
	(if (every (# (sk-near? (ds-look %0) (ds-look %0 '(starry 1.0)))) ds_stars) :t)))
