(report-header "Shader particle_vertex: a streak, a speck, a disc and a puff, each where its way has taken it")

(import "./shade_kit.inc")
(import "lib/gpu/kinds.inc")

;tests/lib/gpu/particles.lisp has a shard, gravity and a world that wraps.
;Where it is put, then place, facing, local, fade, shade and form
(defq vq_native (sk-vertex "particle_vertex"))
(defun vq-at (form corner from vel axis size &rest vals)
	;a second after it was thrown, of the two it lasts, the eye 10 along z
	(first (sk-place vq_native (list (cat corner '(0.0 0.0 1.0) (list (n2q form)) from vel axis (list 0.0 size 0.0)))
		(cat vals (list (list 'lens +sk_unity)) '((eye (1.0 2.0 13.0)) (right (1.0 0.0 0.0)) (up (0.0 1.0 0.0))
			(gravity (0.0 0.0 0.0)) (wrap (0.0 0.0 0.0)) (seconds 1.0) (life 2.0) (pixel 0.0) (pixels 0.0) (long 3.0))))))
(defq +vq_still ''(0.0 0.0 0.0) +vq_from ''(1.0 2.0 3.0) +vq_top ''(0.0 1.0 0.0) +vq_low ''(1.0 -1.0 0.0) +vq_corner ''(1.0 1.0 0.0)
	+vq_z ''(0.0 0.0 2.0))

;a puff of size 0.5: a triangle about a circle of that, its corners twice
;as far out
(defq vq_puff (vq-at +particle_puff +vq_top +vq_from +vq_still +vq_z 0.5))
(assert-list-eq "a puff's top is up from its middle, it faces the eye, its low corner a third of a turn round" '(:t :t :t) (list
	(if (sk-near? '(1.0 3.0 3.0 1.0 1.0 3.0 3.0) (slice vq_puff 0 7)) :t)
	(if (sk-near? '(0.0 0.0 1.0) (slice vq_puff 7 10)) :t)
	(if (sk-near? '(1.866 1.5 3.0) (slice (vq-at +particle_puff +vq_low +vq_from +vq_still +vq_z 0.5) 4 7)) :t)))
(assert-list-eq "a disc is square to its axis, and faces along it, one whose axis is up lies flat" '(:t :t) (list
	(if (progn
	(defq disc (vq-at +particle_disc +vq_top +vq_from +vq_still +vq_z 0.5))
	(and (sk-near? '(1.0 1.0 3.0) (slice disc 4 7)) (sk-near? '(0.0 0.0 1.0) (slice disc 7 10)))) :t)
	(if (every (# (sk-near? 2.0
	(elem-get (vq-at +particle_disc %0 +vq_from +vq_still +vq_top 0.5) 5))) (list +vq_top +vq_low '(-1.0 -1.0 0.0))) :t)))
(assert-list-eq "a speck is a square by its size, and no less than so many pixels as far off as it is" '(:t :t) (list
	(if (sk-near? '(1.1 2.1 3.0) (slice (vq-at +particle_speck +vq_corner +vq_from +vq_still +vq_z 0.1) 4 7)) :t)
	(if (sk-near? '(1.4 2.4 3.0)
	(slice (vq-at +particle_speck +vq_corner +vq_from +vq_still +vq_z 0.1 '(pixel 0.01) '(pixels 4.0)) 4 7)) :t)))
;gone 1 along x, its way: its tail half of 3 behind it, half its life gone
(assert-list-eq "a streak is along its way, half of its size to each side, how much is left of it, its own number and what it is" '(:t :t) (list
	(if (sk-near? '(0.5 1.8 2.8)
	(slice (vq-at +particle_streak '(1.0 1.0 -1.0) +vq_from '(1.0 0.0 0.0) +vq_z 0.4) 4 7)) :t)
	(if (sk-near? (list 0.5 0.1 (n2q +particle_puff))
	(slice (vq-at +particle_puff +vq_top +vq_from +vq_still '(0.1 0.2 0.0) 0.5) 13 16) 0.003) :t)))
