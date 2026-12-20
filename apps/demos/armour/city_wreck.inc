;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour's city as what can be wrecked, lib/wreck/wreck.inc: the class
; Wreck given the city's ground, and what its trees and lamps are made of.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/wreck/wreck.inc")
(import "./trees.inc")

;module
(env-push)

(defun city-land-rim (this bi bj x0 z0 x3 z3 xs zs)
	; (city-land-rim this bi bj x0 z0 x3 z3 xs zs)
	;the rim of the city outside a block at its edge, (city-rim), in the
	;world: the outer half of the road at the ground, its pavement a kerb up,
	;those across x out to the corners
	(defq end (const (dec +blocks)) west (= bi 0) east (= bi end)
		xs (cat (list (neg +rim_out) (neg +rim_kerb)) xs (list +rim_kerb +rim_out))
		zs (cat (list (neg +rim_out) (neg +rim_kerb)) zs (list +rim_kerb +rim_out)))
	(when west
		(wreck-tiles this xs zs (neg +rim_kerb) z0 x0 z3 +double_0)
		(wreck-tiles this xs zs (neg +rim_out) z0 (neg +rim_kerb) z3 +kerb))
	(when east
		(wreck-tiles this xs zs x3 z0 +rim_kerb z3 +double_0)
		(wreck-tiles this xs zs +rim_kerb z0 +rim_out z3 +kerb))
	(defq from (if west (neg +rim_out) x0) to (if east +rim_out x3))
	(when (= bj 0)
		(wreck-tiles this xs zs from (neg +rim_kerb) to z0 +double_0)
		(wreck-tiles this xs zs from (neg +rim_out) to (neg +rim_kerb) +kerb))
	(when (= bj end)
		(wreck-tiles this xs zs from z3 to +rim_kerb +double_0)
		(wreck-tiles this xs zs from +rim_kerb to +rim_out +kerb)))

(defun city-land-block (this plan bi bj)
	; (city-land-block this plan bi bj)
	;block bi bj's ground in the world, as city.inc draws it: half of each
	;road round it and its junctions' quarters at the ground, and all
	;inside its kerbs, its pavement and its own ground, a kerb up
	(bind '(lanes_x lanes_z &ignore) plan)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq x3 (+ x0 +block) z3 (+ z0 +block)
		lw (elem-get lanes_x bi) le (elem-get lanes_x (inc bi)) ln (elem-get lanes_z bj) ls (elem-get lanes_z (inc bj))
		x1 (+ x0 (city-half-road lw)) x2 (- x3 (city-half-road le))
		z1 (+ z0 (city-half-road ln)) z2 (- z3 (city-half-road ls))
		xs (city-cuts x0 lw le) zs (city-cuts z0 ln ls))
	(wreck-tiles this xs zs x0 z0 x1 z3 +double_0)
	(wreck-tiles this xs zs x2 z0 x3 z3 +double_0)
	(wreck-tiles this xs zs x1 z0 x2 z1 +double_0)
	(wreck-tiles this xs zs x1 z2 x2 z3 +double_0)
	(wreck-tiles this xs zs x1 z1 x2 z2 +kerb)
	(if (or (= bi 0) (= bj 0) (= bi (dec +blocks)) (= bj (dec +blocks))) (city-land-rim this bi bj x0 z0 x3 z3 xs zs)))

(defclass City-wreck (plan render box_files ids &optional vertex shape) (Wreck render box_files ids vertex shape)
	; (City-wreck plan render box_files ids [vertex shape]) -> wreck
	;the buildings of a plan made live, (Wreck), and which of its blocks'
	;ground is in the world yet
	(def this :plan plan :ground_blocks (fill (nums) (* +blocks +blocks) 0) :kind_plain +kind_trim)

	(defmethod :height (x z) (city-height (get :plan this) x z))

	(defmethod :steep () +wave_steep)

	(defmethod :foot (x0 z0 x1 z1) (foot-of (get :plan this) x0 z0 x1 z1))

	(defmethod :top (m) (mass-top m))

	(defmethod :leafy? (kind) (tree-leafy? kind))

	(defmethod :pole? (kind) (= kind +kind_post))

	(defmethod :felled_kind (kind) (if (= kind +kind_head) +kind_head_dark kind))

	(defmethod :land (x0 z0 x1 z1 &optional most)
		;the blocks from x0 z0 to x1 z1, each not yet made,
		;(city-land-block); kept for good, of all the buildings; no more
		;than most of them if said, :t if it made as many
		(defq made (get :ground_blocks this)
			bi0 (max 0 (n2i (floor (/ (+ x0 +city_half) +block)))) bi1 (min (dec +blocks) (n2i (floor (/ (+ x1 +city_half) +block))))
			bj (max 0 (n2i (floor (/ (+ z0 +city_half) +block)))) bj1 (min (dec +blocks) (n2i (floor (/ (+ z1 +city_half) +block)))))
		(setq most (ifn most (* +blocks +blocks)))
		(while (and (<= bj bj1) (> most 0))
			(defq bi bi0)
			(while (and (<= bi bi1) (> most 0))
				(when (= (elem-get made (defq k (+ bi (* bj +blocks)))) 0)
					(elem-set made k 1) (-- most)
					(city-land-block this (get :plan this) bi bj))
				(++ bi))
			(++ bj))
		(= most 0))
	)

;module
(export-classes '(City-wreck))
(env-pop)
