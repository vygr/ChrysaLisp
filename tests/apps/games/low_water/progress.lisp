;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/progress.inc")

(report-header "Low Water: how far a runner has come")

(defq p (progress-make))
(assert-eq "the first mission is open" :t (mission-open? p 0))
(assert-eq "the second is not" :nil (mission-open? p 1))
(assert-eq "nor one there is not" :nil (mission-open? p -1))
(assert-true "a first win is a best time" (mission-done p 0 900 1))
(assert-eq "a slower one is not" :nil (mission-done p 0 950 0))
(assert-true "a quicker is" (mission-done p 0 800 0))
(assert-list-eq "kept, with the most caches" '(800 1) (list (first (. p :find :best)) (first (. p :find :caches))))
(assert-eq "the next is open" 2 (. p :find :unlocked))
(assert-list-eq "an upgrade is all the caches" '() (. p :find :upgrades))
(times 2 (mission-done p 0 990 2))
(assert-list-eq "earned the once" '(:extended_magazine) (. p :find :upgrades))
(mission-done p 3 100 0)
(assert-eq "after the last there are no more" (length *missions*) (. p :find :unlocked))

;what is read back is only as good as the file
(defq sound (progress-sound p))
(each (# (assert-list-eq (cat "good " (str %0) " is left alone") (list (. p :find %0)) (list (. sound :find %0))))
	'(:unlocked :best :caches :upgrades :difficulty :music :effects))
(defq sound (progress-sound (scatter (Emap) :unlocked 99 :best "x" :caches '(1) :upgrades '(:wings) :difficulty :easy
	:music -4 :effects 3)))
(assert-list-eq "bad is as new" '(1 :standard 10 3) (gather sound :unlocked :difficulty :music :effects))
(assert-list-eq "no such upgrade" '() (. sound :find :upgrades))
(assert-eq "a list for each" (length *missions*) (length (. sound :find :best)))
(assert-list-eq "with nothing in it" '(0 0 0 0) (. sound :find :caches))
