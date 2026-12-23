;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/levels.inc")

(report-header "Low Water: its missions, each sector whole")

(test-cases
	(map (# (length (get :sectors %0))) *missions*) '(6 5 5 5)
	(map (# (length (get :rates %0))) *missions*) '(6 5 5 5)
	(map (# (get :code %0)) *missions*) '("M1" "M2" "M3" "M4")
	(map (# (length (get :briefing %0))) *missions*) '(5 5 5 5)
	(map (# (get :upgrade %0)) *missions*) '(:extended_magazine :choke :quick_reload :plating)
	(map (# (get :caches %0)) *missions*) '(2 2 2 2))

;every sector has a gate, a control, a start, and a way out, a hatch in a
;wall near its start and its exit, and routes that end at the last two
(defq sectors (apply (const cat) (map (# (get :sectors %0)) *missions*)))
(defun lacking (key)
	; (lacking key) -> (label ...)
	(map (# (get :label %0)) (filter (# (not (get key %0))) sectors)))
(assert-list-eq "a gate each" '() (lacking :gate))
(assert-list-eq "a control each" '() (lacking :panel))
(assert-list-eq "a start each" '() (lacking :start))
(assert-list-eq "an exit each" '() (lacking :exit))
(each (lambda (s)
		(each (lambda (kind)
				(bind '(x z nx nz) (sector-hatch s kind))
				(assert-true (cat (get :label s) " " (str kind) " hatch is by it")
					(< (flat-dist x z (first (get kind s)) (second (get kind s))) +double_4)))
			'(:start :exit)))
	sectors)
(each (lambda (s)
		(assert-true (cat (get :label s) " routes end at its control and its exit")
			(every (lambda ((route end))
					(bind '(x z &ignore) (last (get route s)))
					(= (flat-dist x z (first (get end s)) (second (get end s))) +double_0))
				'((:panel_route :panel) (:exit_route :exit)))))
	(filter (# (nempty? (get :panel_route %0))) sectors))
