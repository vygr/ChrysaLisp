;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, how far a runner has come, from Anthony Green's
; progress.lisp: the missions open to them, the best time and the most
; caches of each, the upgrades earned, the difficulty chosen, and how loud
; the music and the effects are, 0 to 10. An Emap, kept from one run to the
; next as any app's settings are, lib/files/config.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./levels.inc")
(import "./state.inc")
(import "lib/collections/collections.inc")

;the version of what is kept, 100 the least (config-kept) reads back
(defq +progress_version 100)

;module
(env-push)

(defq +volume_most 10)

(defun progress-make ()
	; (progress-make) -> progress
	;a runner new to it: the first mission, no best times
	(defq none (length *missions*))
	(scatter (Emap) :version +progress_version :unlocked 1 :best (fill (cap none (list)) none :nil)
		:caches (fill (cap none (list)) none 0) :upgrades (list) :difficulty :standard
		:music +volume_most :effects +volume_most))

(defun whole (val least most default)
	;a whole number from least to most, else the default
	(if (and (num? val) (<= least val most)) val default))

(defun progress-sound (progress)
	; (progress-sound progress) -> progress
	;what was read back made fit to use, whatever the file said
	(defq fresh (progress-make) count (length *missions*))
	(bind '(unlocked best caches upgrades difficulty music effects)
		(gather progress :unlocked :best :caches :upgrades :difficulty :music :effects))
	(scatter fresh
		:unlocked (whole unlocked 1 count 1)
		:music (whole music 0 +volume_most +volume_most) :effects (whole effects 0 +volume_most +volume_most)
		:difficulty (if (some (# (eql (first %0) difficulty)) +difficulties) difficulty :standard)
		:upgrades (if (list? upgrades) (filter (lambda (u) (some (# (eql (get :upgrade %0) u)) *missions*)) upgrades) (list)))
	(and (list? best) (= (length best) count)
		(. fresh :insert :best (map (# (whole %0 1 0x7fffffff :nil)) best)))
	(and (list? caches) (= (length caches) count)
		(. fresh :insert :caches (map (# (whole %0 0 99 0)) caches)))
	fresh)

(defun mission-open? (progress index)
	; (mission-open? progress index) -> :nil | :t
	(< -1 index (min (length *missions*) (. progress :find :unlocked))))

(defun mission-done (progress index seconds caches)
	; (mission-done progress index seconds caches) -> :nil | :t
	;a mission won in so many whole seconds with so many of its caches: the
	;next one open, its upgrade earned if that was all of them, and is it
	;the best time yet
	(bind '(best most upgrades unlocked) (gather progress :best :caches :upgrades :unlocked))
	(defq m (elem-get *missions* index) was (elem-get best index) record (or (not was) (< seconds was)))
	(. progress :insert :caches (elem-set (cat most) index (max caches (elem-get most index))))
	(and (> (get :caches m) 0) (>= caches (get :caches m)) (not (find (get :upgrade m) upgrades))
		(. progress :insert :upgrades (cat upgrades (list (get :upgrade m)))))
	(if record (. progress :insert :best (elem-set (cat best) index seconds)))
	(. progress :insert :unlocked (min (length *missions*) (max unlocked (+ index 2))))
	record)

;module
(export-symbols '(progress-make progress-sound mission-open? mission-done))
(env-pop)
