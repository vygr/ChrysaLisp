;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;the missions played from first step to last by the pilot, so each sector
;is known to be one that can be got through: its routes, its controls, its
;machines and its water together
(import "./pilot.inc")

(report-header "Low Water: each mission played through")

;half as many again as the longest takes: one stuck somewhere, who came free
;as the water rose, is a fault too
(defq +most_steps 5200)
(defun played (index)
	; (played index) -> (status sector)
	(defq g (mission-begin index) p (pilot-make) left +most_steps)
	(while (and (eql (get :status g) :playing) (> (-- left) 0))
		(game-step g +pilot_step (pilot-input p g)))
	(list (get :status g) (get :sector g)))

(each (# (assert-list-eq (cat (get :name %0) " can be won") (list :won (dec (length (get :sectors %0)))) (played (!))))
	*missions*)
