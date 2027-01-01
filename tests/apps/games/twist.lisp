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
(assert-list-eq "a pyraminx solved, however it is held" '() (twist-unsolved 4 :t 6))
(assert-list-eq "a skewb solved, however it is held" '() (twist-unsolved 5 :t 6))
;two, as they take seconds: their sides, their edges, and what no smaller cube can come to
(assert-list-eq "a 4x4x4 solved" '() (twist-unsolved 2 :t 2))
;held another way, and one whose last four sides the search does not find from where it is, so that it begins again
(. m :read "5x5x5 | F 2B U2 2U' R 2U2 2D R 2B2 2D' 2L2 F2 U2 B U 2F 2B2 2L' 2U' B 2L 2U L2 2L2 2F2 D 2F' U B2 F' 2D 2B' L' 2D' F2 2L' B' D2 B' F R2 2L2 B 2F' L2 B' R2 B' R D' 2D' B 2B 2R' D2 2B 2R2 F2 2L2 F' | 2F' 2L2 2L 2R' R B U2 D2 3L' 2F' L U' 2F' 2L2 2U2 2B' F2 2B2 3L' D2 3F' 3D2 2U' 2R' 3F' 2U' 3F 3L R2 U'")
(each (# (. m :play %0)) (twist-solve 3 (get :mind m) 0))
(assert-true "a 5x5x5 solved that is not found the first time" (twist-solved? (get :pieces m) (get :mind m)))

;the ball that just fits in a puzzle is in it however far round a layer is, so the middle of its shade is as dark as can
;be, where the sun is along a cut as well, and a little across it, which the two sides of that by themselves are not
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

(defq *spread* (map (# (/ (n2d %0) 10d)) '(-10 -8 -6 -5 -4 -3 -2 -1 0 1 2 3 4 5 6 8 10)))

(defun twist-shade (board sun part places)
	; (twist-shade board vec3 part floats) -> floats
	(. board :clear)
	(. board :pieces_at (get :mind m) (quat-unity) part)
	(defq none (list (floats) (floats) (doubles)) shades (get :shades board) many (/ (length places) 2) out (fill (floats) many 0f))
	(shader-vp-run shade_program shade_native (shader-vp-frame shade_program shade_native (list (list 'sun sun))) 0 many
		(list (get :shapes (get :kit board)) (nest-sent (list none none none (scenery-run (get :spans shades) (get :things shades)))) places out))
	out)

(assert-list-eq "the middle of the shade is dark however a layer is turned" '() (reduce (lambda (out kind)
		(. m :start (list kind '()) '())
		(bind '(way far) (first (twist-sides kind)))
		(defq board (Twist-board m) ball (* 0.6d (/ (* (get :unit board) (n2d far)) (vec-length (nums-convert way (doubles))))))
		(each (lambda (sun)
				(defq places (floats) way (vec-norm sun))
				;round the place the sun through its middle comes to, what is so near that line
				(each (lambda (x) (each (lambda (z)
						(defq off (doubles (* x 2d ball) 0d (* z 2d ball)))
						(if (<= (vec-length (nums-sub off (nums-scale way (nums-dot off way)))) ball) (push places (n2f (- (first off) (* +cube_up (first sun)))) (n2f (- (last off) (* +cube_up (last sun)))))))
					*spread*)) *spread*)
				(each (lambda (layer) (each (lambda (angle)
						(defq least (reduce (const min) (twist-shade board sun (list layer angle) places) 1f))
						(if (< least 0.7f) (push out (list kind sun layer angle least)))) '(0.02d 0.35d 0.47d)))
					(map! (const !) '() 0 (length (twist-layers kind)))))
			(list (doubles 0.02d 1d 0.03d) (doubles 0.6d 1d 0.5d) (doubles 0.04d 1d -0.67d) (doubles 0.23d 1d -0.76d)))
		out) '(0 1 3 4 5) (list)))
