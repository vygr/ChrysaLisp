;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
(import "apps/games/low_water/scene.inc")
(import "apps/games/low_water/bodies.inc")
(import "apps/games/low_water/dressing.inc")
(import "apps/games/low_water/fx.inc")

(report-header "Low Water: how its world is drawn")

(sheets-new)
(defun drawn (what)
	; (drawn what) -> ((boxes balls wet glows seas) lamps)
	;how many of each a (lambda () ...) draws, and its lamps
	(setq *boxes* (doubles) *balls* (doubles) *wet* (doubles) *glows* (doubles) *seas* (doubles) *lamps* (list) *threat* +double_0)
	(what)
	(list (map (# (/ (length %0) +instance_size)) (list *boxes* *balls* *wet* *glows* *seas*)) *lamps*))
(defun boxes-of (what) (first (first (drawn what))))
(defun total (what) (reduce (const +) (first (drawn what)) 0))

;the sheets, by what a thing is of
(test-cases
	(first (drawn (lambda () (box 1 2 3 4 5 6 +mat_wall)))) '(1 0 0 0 0)
	(first (drawn (lambda () (ball 1 2 3 4 5 6 +mat_wall)))) '(0 1 0 0 0)
	(first (drawn (lambda () (box 1 2 3 4 5 6 +mat_water)))) '(0 0 1 0 0)
	(first (drawn (lambda () (box 1 2 3 4 5 6 +mat_cyan_glow)))) '(0 0 0 1 0)
	(first (drawn (lambda () (sea 1 2 3 4 5 6 :nil +double_1)))) '(0 0 0 0 1))

;the sums it is made with
(assert-eq "a hash is the same each time" (hash01 1 2 3) (hash01 1 2 3))
(assert-true "and in 0 to 1" (every (# (<= +double_0 (hash01 %0 7) +double_1)) '(0 1 2 3 4 5 6 7 8 9)))
(assert-list-eq "a dash is one run of dots" '((3 0 5)) (glyph-runs "-"))
(assert-list-eq "a space none" '() (glyph-runs " "))

;every sector there is
(defq sectors (list) fx (fx-make))
(each (lambda (m) (defq mission (!)) (times (length (get :sectors m)) (push sectors (list mission (!))))) *missions*)
(each (lambda ((mission sector))
		(defq name (str mission "/" sector " ") g (mission-begin mission) dress (dressing-make mission sector))
		(while (< (get :sector g) sector) (sector-skip g (inc (get :sector g))))
		(bind '(boxes lamps keys vents top) dress)
		(assert-eq (cat name "is whole boxes") 0 (% (length boxes) +instance_size))
		(assert-true (cat name "is furnished") (> (length boxes) (* 100 +instance_size)))
		(assert-true (cat name "is lit") (nempty? lamps))
		(assert-eq (cat name "has soft light if it has a roof") (not (sector-sky? (game-sector g))) (nempty? keys))
		(assert-true (cat name "has a ceiling") (> top +double_2))
		(def g :gate_open :t)
		(defq all (drawn (lambda () (scene-draw g fx +double_1 dress))))
		(assert-true (cat name "has moving things") (> (first (first all)) 5))
		(assert-true (cat name "is lit by no more than there is room for")
			(<= 1 (length (lamps-chosen (second all) dress (get :x g) (get :z g))) +scene_lamps)))
	sectors)

;the ways a sector goes on
(defq g (mission-begin 0) s (game-sector g))
(assert-list-eq "first the gate's control" (get :panel s) (way-forward g))
(def g :gate_open :t)
(assert-true "then the hatch" (nql (get :panel s) (way-forward g)))

;the lamps of the moment before the fixed ones
(defq mine (doubles 1 2 3 4 5 6 7) dress (dressing-make 0 0))
(assert-eq "one of the moment is the first" mine (first (lamps-chosen (list mine) dress +double_0 +double_0)))

;the machines, at all they do
(each (lambda (kind)
		(each (lambda (vals)
				(defq m (apply (const machine-make) (cat (list kind +double_3 (dbl -3) :health 3 :awake :t) vals)))
				(if (find :dead vals) (def m :health 0 :death_time (dbl 0.3)))
				(assert-true (cat "a " (str kind) " is seen, " (str vals)) (> (total (lambda () (machine-draw g m +double_1))) 3)))
			(list '() (list :mode :windup :mode_time (dbl 0.3)) (list :mode :vent :mode_time (dbl 0.3))
				(list :charging :t :attack_time (dbl 0.3)) (list :dead :t))))
	'(:crawler :skitter :warden :drone :sentinel))

;the weapons
(each (lambda (weapon)
		(def g :weapon weapon :has_scatter :t :has_harpoon :t)
		(assert-true (cat "the " (str weapon) " is seen") (> (boxes-of (lambda () (weapon-draw g +double_0 +double_0))) 15)))
	'(:sidearm :carbine :scatter :harpoon))
(def g :harpoon 0)
(defq bare (boxes-of (lambda () (weapon-draw g +double_0 +double_0))))
(def g :harpoon 1)
(assert-true "a loaded harpoon has its bolt" (> (boxes-of (lambda () (weapon-draw g +double_0 +double_0))) bare))

;what flies about
(defun specks (fx) (/ (+ (length (get :solid fx)) (length (get :light fx))) +speck_size))
(defq fx (fx-make) g (mission-begin 0) dress (dressing-make 0 0))
(spray fx :spark 5 +double_1 +double_1 +double_1 +double_1 +double_1 +double_1 (dbl 0.02))
(assert-list-eq "sparks are light" (list 5 0) (list (/ (length (get :light fx)) +speck_size) (length (get :solid fx))))
(spray fx :debris 3 +double_1 +double_1 +double_1 +double_1 +double_1 +double_1 (dbl 0.02))
(assert-eq "and bits solid" (* 3 +speck_size) (length (get :solid fx)))
(times 80 (fx-step fx g (dbl 0.05) dress))
(assert-eq "all of them go" 0 (length (get :solid fx)))
(flash fx +double_1 +double_1 +double_1 +double_2 +double_1 +double_1 +double_1 (dbl 0.1))
(assert-eq "a flash is a lamp" 1 (length (second (drawn (lambda () (lamps-flash fx))))))
(times 3 (fx-step fx g (dbl 0.05) dress))
(assert-eq "that goes out" 0 (length (second (drawn (lambda () (lamps-flash fx))))))
(defq fx (fx-make) thunder 0 bright 0)
(times 1200
	(if (storm-step fx (dbl 0.05)) (++ thunder))
	(if (> (get :flash fx) (dbl 0.5)) (++ bright)))
(assert-true "a minute's storm has its lightning, and its thunder after it" (and (> bright 1) (> thunder 1)))
(assert-true "a main lands further out the harder" (nql (main-fall +double_0 +double_1) (main-fall +double_0 +double_0)))
(defq fx (fx-make))
(def g :effects (list (list :pickup +double_1 +double_1 :ammo)))
(fx-effects fx g)
(assert-true "what is picked up is seen to be" (> (specks fx) 0))
