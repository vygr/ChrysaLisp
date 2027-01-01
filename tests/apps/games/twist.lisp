(report-header "Twist")
(import "apps/games/twist/match.inc")
(import "apps/games/twist/sets.inc")
(import "apps/games/twist/solve.inc")
(import "apps/games/twist/board.inc")
(import "lib/nest/nest.inc")
(import "./././lib/gpu/shaders/shade_kit.inc")

(defq m (Match))

(defun twist-order (kind way)
	; (twist-order kind str) -> num
	;how many times turns are made, one after the other, till the puzzle is as it was
	(. m :start (list kind '()) '())
	(defq turns (map (# (. m :turn_named %0)) (split way " ")) many 1)
	(each (# (. m :play %0)) turns)
	(while (notevery (# (= %0 0)) (get :mind m))
		(++ many)
		(each (# (. m :play %0)) turns))
	many)

;what is known of a cube: the order of some turns of it. The last two are 63 and 105 of its corners and edges, and four
;times that till the middles are as they were as well
(assert-list-eq "orders of a 3x3x3" '(4 6 252 420) (map (# (twist-order 1 %0)) '("R" "R U R' U'" "R U'" "R U")))

(defun twist-unsolved (kind turn_it many)
	; (twist-unsolved kind :t|:nil num) -> (str ...)
	;of so many puzzles mixed, and if so then all their layers turned, the middle ones too, those the solver leaves unsolved
	(filter (const identity) (map! (lambda ()
		(. (. m :start (list kind '()) '()) :start :mixed '())
		(if turn_it (times 30 (. m :play (random (length (get :turns m))))))
		(defq mixed (. m :write))
		(each (# (. m :play %0)) (twist-solve kind (get :mind m) 0))
		(if (twist-solved? (get :pieces m) (get :mind m)) :nil mixed)) '() 0 many)))

(assert-list-eq "a 2x2x2 solved" '() (twist-unsolved 0 :t 3))
(assert-list-eq "a 3x3x3 solved" '() (twist-unsolved 1 :nil 3))
(assert-list-eq "a 3x3x3 solved, however it is held" '() (twist-unsolved 1 :t 3))
;one of each, as they take seconds: their sides, their edges, and what no smaller cube can come to
(assert-list-eq "a 4x4x4 solved" '() (twist-unsolved 2 :t 2))
(assert-list-eq "a 5x5x5 solved, however it is held" '() (twist-unsolved 3 :t 1))

;the shade of a puzzle on the table is no lighter for a layer that has begun to turn, by a light along where the layers
;meet and by one aslant: what the darkest of the boxes that cast it covers, at places across it. By its edge it is a
;little, as the corner that casts that has gone round
(defq shade_program (shader-from-text (cat (shader-text "lib/nest/nest.shader") {
(defbuffer places :float :read)
(defbuffer answers :float :write)
(definput :vec3 sun)
(defun main :void (:int i)
	(defq head (nest-four (* +nest_in_shades +nest_run_size)) things (int (:w head)) many (/ (+ (int (:y head)) 1) 2)
		from (vec3 (elem-get places (* i 2)) 0.0 (elem-get places (+ (* i 2) 1))) way (normalize sun) covered 0.0)
	(for (n 0 8)
		(if (< n many) (setq covered (max covered (- 1.0 (:x (thing-lets from way (+ things (* n +nest_thing_size)) 0.0 2000.0 0.05 0.0 1000.0)))))))
	(elem-set answers i covered))
})) shade_native (shader-vp-kernel shade_program))

(defun twist-shade (board sun part places)
	; (twist-shade board vec3 part floats) -> floats
	(. board :clear)
	(. board :pieces_at (get :mind m) (quat-unity) part)
	(defq none (list (floats) (floats) (doubles)) shades (get :shades board) many (/ (length places) 2) out (fill (floats) many 0f))
	(shader-vp-run shade_program shade_native (shader-vp-frame shade_program shade_native (list (list 'sun sun))) 0 many
		(list (get :shapes (get :kit board)) (nest-sent (list none none none (scenery-run (get :spans shades) (get :things shades)))) places out))
	out)

(assert-list-eq "no lighter for a layer that is turned a little" '() (reduce (lambda (out kind)
		(. m :start (list kind '()) '())
		(defq board (Twist-board m) edge (dec (elem-get (elem-get *twist_kinds* kind) +kind_side)))
		(each (lambda (sun)
				(defq places (floats))
				(times 15 (push places (n2f (- (* 12d (n2d (- (!) 7))) (* 168d (first sun)))) (n2f (- 5d (* 168d (last sun))))))
				(defq still (twist-shade board sun :nil places))
				(each (lambda (way)
						(each (lambda (shade was) (if (> (- was shade) 0.2f) (push out (list kind sun way (!) was shade))))
							(twist-shade board sun (list way edge edge 0.02d) places) still))
					(list (nums -1 0 0) (nums 0 -1 0) (nums 0 0 -1))))
			(list (doubles 0.02d 1d 0.03d) (doubles 0.6d 1d 0.5d)))
		out) '(0 1 3) (list)))
