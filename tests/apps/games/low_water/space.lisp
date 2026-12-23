;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/space.inc")

(report-header "Low Water: its boxes and the sums on them")

(defq crate (box-make (dbl 4) (dbl 0.5) (dbl -8) (dbl 2) (dbl 1) (dbl 4) +mat_olive)
	eye (doubles (dbl 4) (dbl 0.5) +double_0) down (doubles +double_0 +double_0 +double_-1))

(assert-list-eq "its least corner" (doubles +double_3 +double_0 (dbl -10)) (first crate))
(assert-list-eq "and its most" (doubles +double_5 +double_1 (dbl -6)) (second crate))
(assert-eq "what it is of" +mat_olive (third crate))
(assert-eq "its top" +double_1 (box-top crate))

(defun near? (a b)
	; (near? a b) -> :nil | :t
	(< (abs (- a b)) (dbl 0.0002)))

(assert-true "a thing by its side is clear of it" (not (box-over? (dbl 5.5) (dbl -8) (dbl 0.4) crate)))
(assert-true "one wider is over it" (box-over? (dbl 5.5) (dbl -8) (dbl 0.6) crate))
(assert-true "touching is not over" (not (box-over? (dbl 5.5) (dbl -8) +double_1/2 crate)))

(assert-eq "a way down the hall meets it 6 on" (dbl 6) (box-ray eye down crate (dbl 20)))
(assert-eq "not if that is too far" :nil (box-ray eye down crate (dbl 5)))
(assert-eq "nor looking the other way" :nil (box-ray eye (doubles +double_0 +double_0 +double_1) crate (dbl 20)))
(assert-eq "nor over it" :nil (box-ray (doubles (dbl 4) (dbl 1.5) +double_0) down crate (dbl 20)))

(assert-eq "up by no more than the change" +double_1 (approach +double_0 +double_5 +double_1))
(assert-eq "and never past" +double_5 (approach (dbl 4.5) +double_5 +double_1))
(assert-eq "down the same" (dbl 4) (approach +double_5 +double_0 +double_1))

(assert-true "an angle is wrapped" (near? (turn-wrap (dbl 7)) (- (dbl 7) +double_2pi)))
(assert-true "and one below" (near? (turn-wrap (dbl -4)) (- +double_2pi (dbl 4))))
(assert-true "minus z is ahead" (near? (heading +double_0 +double_-1) +double_0))
(assert-true "x is a quarter to the right" (near? (heading +double_1 +double_0) +double_hpi))
(assert-eq "3 4 5" +double_5 (flat-dist +double_1 +double_1 +double_4 +double_5))
(assert-eq "and squared" (dbl 25) (flat-dist2 +double_1 +double_1 +double_4 +double_5))
