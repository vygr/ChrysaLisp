;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, its scenes: of each what stands still, leaves put here and there,
; lib/nest/scenery.inc, about the middle of its floor, the top of that at 0;
; and what is loose in it, a set of things that stand themselves up again,
; ./stander.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./clock.inc")
(import "./traffic.inc")
(import "lib/math/curve.inc")

;what is said of a scene: what puts its leaves in a scenery, what is loose in
;it, :nil for nothing, what is about it, a +vox_sky, how far it goes round along x, y and z,
;0 a way it does not, :nil for none of them, and where it is entered, the way that is faced there
(enums +scene 0
	(enum leaves loose sky round place facing))

(defun scene-at (x y z)
	; (scene-at x y z) -> doubles
	(doubles (n2d x) (n2d y) (n2d z)))

(defun scene-turn (axis deg)
	; (scene-turn :x | :y | :z num) -> turn
	;turned so many degrees about a way
	(quat-axis-angle (case axis
			(:x (const (doubles +double_1 +double_0 +double_0)))
			(:y (const (doubles +double_0 +double_1 +double_0)))
			(:t (const (doubles +double_0 +double_0 +double_1))))
		(* (n2d deg) (const (/ +double_pi (n2d 180))))))

(defun scene-block (scenery stuff half at &optional round turn)
	; (scene-block scenery stuff (x y z) (x y z) [round turn])
	;a block, there the once
	(. scenery :put (. scenery :shape (nest-shape (nest-block stuff half round))) (apply (const scene-at) at) :turn (ifn turn (quat-unity)) :also 1))

(defun scene-lamp (scenery stuff size at)
	; (scene-lamp scenery stuff size (x y z))
	;a lamp and the ball that is seen of it, of the one number, by which it comes on
	(defq at (apply (const scene-at) at) own (length (get :lamps scenery)))
	(. scenery :lamp at stuff size +vox_lamp_reach own)
	(. scenery :put (. scenery :shape (nest-shape (nest-part +nest_kind_ball stuff (list size)))) at :own own))

(defun scene-arch (stuff wide high deep at)
	; (scene-arch stuff wide high deep (x y z)) -> shape
	;an opening, half so wide and half so high to where its round head springs, that goes
	;through along z
	(bind '(x y z) at)
	(nest-shape (nest-part +nest_kind_box stuff (list wide high deep) at)
		(nest-part +nest_kind_rod stuff (list wide deep) (list x (+ y high) z) +nest_join_add 0 (scene-turn :x 90))))

(defun scene-hall (scenery back)
	; (scene-hall scenery back)
	;a great hall, its middle so far back, its long sides to the front and the back:
	;walls with four windows to a side, their glass the castle's, a round one in
	;each end, buttresses, and a roof on pillars
	(defq ash +vox_mat_ashlar lime +vox_mat_limestone
		put (lambda (shape x y z &rest props) (apply (const .) (cat (list scenery :put shape (scene-at x (n2d y) (+ (n2d back) (n2d z)))) props)))
		shape (# (. scenery :shape %0))
		bays *hall_lights*
		wall (shape (nest-solid (list (nest-shape (nest-part +nest_kind_box ash '(112 55 4) '(0 53 0))))
			(map (# (scene-arch lime 11 32 6 (list %0 48 0))) bays)))
		;the stone round a window
		ring (shape (nest-solid (list (scene-arch lime 13 34 5.5 '(0 46 0))) (list (scene-arch lime 9.6 32 7 '(0 48 0)))))
		buttress (shape (nest-shape (nest-part +nest_kind_box ash '(5 40 8) '(0 40 0)) (nest-part +nest_kind_wedge ash '(5 8 8) '(0 88 0))))
		end (lambda (more) (shape (nest-solid (list (nest-shape (nest-part +nest_kind_box ash '(4 54 56) '(0 54 0)))
				(nest-shape (nest-part +nest_kind_wedge ash '(4 21 28) '(0 129 28))) (nest-shape (nest-part +nest_kind_wedge ash '(4 21 28) '(0 129 -28) :nil :nil (scene-turn :y 180))))
			(cat (list (nest-shape (nest-part +nest_kind_rod lime '(18 6) (list 0 +rose_high 0) :nil :nil (scene-turn :z 90)))) more))))
		;through the end that has the door, turned as an arch goes along z
		door (nest-shape (nest-part +nest_kind_box lime '(6 24 14) '(0 22 0)) (nest-part +nest_kind_rod lime '(14 6) '(0 46 0) :nil :nil (scene-turn :z 90)))
		rose (shape (nest-shape (nest-part +nest_kind_ring lime '(19.5 2.5)))) roof (shape (nest-shape (nest-block +vox_mat_slate '(118 2 42))))
		pillar (shape (nest-shape (nest-part +nest_kind_rod +vox_mat_satin_green '(4 40) '(0 42 0))
			(nest-part +nest_kind_box lime '(5 2 5) '(0 4 0) :nil :nil :nil 1) (nest-part +nest_kind_box lime '(5 2 5) '(0 84 0) :nil :nil :nil 1)))
		beam (shape (nest-shape (nest-block +vox_mat_oak '(3 3 54)))))
	(scene-block scenery +vox_mat_satin_cream '(106 1 50) (list 0 0 back))
	(each (lambda (to)
			(put wall 0 0 (* to +hall_side) :also 1)
			(each (# (put ring %0 0 (* to +hall_side))) bays)
			(each (# (put buttress %0 0 (* to (+ +hall_side 11)) :turn (scene-turn :y (if (> to 0) 0 180)) :also 1)) '(-104 -48 0 48 104))
			(put roof 0 129 (* to 33) :turn (scene-turn :x (* to 37)))
			(put (end (if (> to 0) (list door) '())) (* to +rose_end) 0 0 :also 1)
			(put rose (* to +rose_end) +rose_high 0 :turn (scene-turn :z 90))
			(each (# (put pillar %0 0 (* to 32))) '(-48 0 48)))
		'(-1 1))
	(each (# (put beam %0 89 0)) '(-48 0 48))
	(each (# (scene-lamp scenery +vox_mat_lamp_warm 4 (list %0 76 back))) '(-72 -24 24 72)))

(defun scene-castle (scenery)
	; (scene-castle scenery)
	;a yard with a tower to each corner, a gate, and a hall
	(defq ash +vox_mat_ashlar lime +vox_mat_limestone
		;a round tower, so big at the foot and its head, a slit to each of four sides
		tower (lambda (foot top head) (. scenery :shape (nest-solid
				(list (nest-shape (nest-part +nest_kind_cone ash (list foot (/ top 2) (- foot 2)) (list 0 (/ top 2) 0)))
					(nest-shape (nest-part +nest_kind_cone lime (list (- foot 2) 5 head) (list 0 (- top 17) 0)) (nest-part +nest_kind_rod lime (list head 6) (list 0 (- top 6) 0))))
				(list (nest-shape (nest-part +nest_kind_box lime (list 1.6 11 50) (list 0 (/ (* top 2) 3) 0)) (nest-part +nest_kind_box lime (list 50 11 1.6) (list 0 (/ (* top 2) 3) 0)))))))
		keep (tower 37 +keep_top (+ +keep_teeth 5)) gate (tower 31 +gate_top (+ +gate_teeth 5)))
	(scene-block scenery +vox_mat_grass '(640 8 640) '(0 -8 0))
	(each (lambda (x) (each (# (. scenery :put keep (scene-at x 0 %0))) (list (neg +keep_wall) +keep_wall))) (list (neg +keep_wall) +keep_wall))
	(each (# (. scenery :put gate (scene-at %0 0 +keep_wall)) (scene-lamp scenery +vox_mat_street_lamp 4 (list (/ (* %0 2) 5) 84 (+ +keep_wall 20)))) (list (neg +gate_side) +gate_side))
	;what is over the gate, with an arch through it, and its way in
	(. scenery :put (. scenery :shape (nest-solid (list (nest-shape (nest-part +nest_kind_box ash '(30 54 12) '(0 54 0)))) (list (scene-arch lime 17 29 14 '(0 29 0))))) (scene-at 0 0 +keep_wall) :also 1)
	(scene-block scenery +vox_mat_concrete_pale '(16 0.4 100) '(0 0 224))
	(scene-hall scenery +hall_back))

(defun scene-marbles (scenery)
	; (scene-marbles scenery)
	;a hall of arches, open to the sky on its other sides, for the machine of them
	(defq pillar (. scenery :shape (nest-shape
			(nest-part +nest_kind_rod +vox_mat_satin_green '(8 92) '(0 100 0)) (nest-part +nest_kind_cone +vox_mat_satin_cream '(12 5 9) '(0 5 0))
			(nest-part +nest_kind_cone +vox_mat_satin_cream '(9 6 13) '(0 196 0)))))
	(scene-block scenery +vox_mat_satin_cream '(280 10 250) '(0 -10 0))
	(scene-block scenery +vox_mat_walnut '(286 9 256) '(0 -11 0))
	(. scenery :put (. scenery :shape (nest-solid (list (nest-shape (nest-part +nest_kind_box +vox_mat_plaster '(280 112 6) '(0 112 0))))
		(map (# (scene-arch +vox_mat_limestone 30 58 8 (list %0 70 0))) '(-210 -126 -42 42 126 210)))) (scene-at 0 0 -200) :also 1)
	(scene-block scenery +vox_mat_limestone '(284 5 12) '(0 228 -200) 1)
	(each (lambda (x) (. scenery :put pillar (scene-at x 0 200))) '(-240 -80 80 240))
	(scene-block scenery +vox_mat_limestone '(262 8 14) '(0 210 200) 1)
	(each (# (scene-lamp scenery +vox_mat_lamp_warm 6 (list %0 214 -120))) '(-200 0 200)))

(defun scene-clock (scenery)
	; (scene-clock scenery)
	;the clock's cabinet, of walnut, its back and its sides for glass, and its dial
	(defq wood +vox_mat_walnut_up high 180 out +panes_out
		post (. scenery :shape (nest-shape (nest-block wood (list 9 high 9) 1.5))) bar (. scenery :shape (nest-shape (nest-block +vox_mat_walnut (list (+ out 4) 7 7) 1.5)))
		mullion (. scenery :shape (nest-shape (nest-block wood (list 6 high 5) 1))) mark (. scenery :shape (nest-shape (nest-part +nest_kind_box +vox_mat_lacquer '(2.4 9 1) '(0 98 0)))))
	(scene-block scenery +vox_mat_stone_green '(420 8 420) '(0 -9 0))
	(scene-block scenery +vox_mat_oak '(196 4 196) '(0 -4 0) 1)
	(each (lambda (x) (each (# (. scenery :put post (scene-at x high %0))) (list (neg out) out))) (list (neg out) out))
	;the back and the sides: a bar between their two rows of lights, one over them, and one up the middle
	(each (lambda ((x z deg))
			(defq turn (scene-turn :y deg))
			(each (# (. scenery :put bar (scene-at x %0 z) :turn turn)) '(176 358))
			(. scenery :put mullion (scene-at x high z) :turn turn))
		(list (list 0 out 0) (list out 0 90) (list (neg out) 0 90)))
	;the front, a board with a round of the dial's, and an opening under it with a door's bars
	(. scenery :put (. scenery :shape (nest-solid (list (nest-shape (nest-part +nest_kind_box wood (list out 136 6) '(0 222 0))))
		(list (nest-shape (nest-part +nest_kind_rod +vox_mat_brass '(114 8) (list 0 +dial_up 0) :nil :nil (scene-turn :x 90)))))) (scene-at 0 0 (neg out)))
	(. scenery :put (. scenery :shape (nest-shape (nest-part +nest_kind_rod +vox_mat_satin_cream '(113 1.5)) (nest-part +nest_kind_ring +vox_mat_brass '(113 3)))) (scene-at 0 +dial_up (- 3 out)) :turn (scene-turn :x 90))
	(times 12 (. scenery :put mark (scene-at 0 +dial_up (- 0 out)) :turn (scene-turn :z (* 30 (!)))))
	(scene-block scenery +vox_mat_walnut (list (+ out 18) 7 (+ out 18)) (list 0 (+ (* 2 high) 6) 0) 2)
	(scene-block scenery +vox_mat_walnut (list out 8 out) (list 0 (+ (* 2 high) 18) 0) 2)
	(each (# (scene-lamp scenery +vox_mat_lamp_warm 6 (list %0 340 0))) '(-90 90)))

(defun scene-chance (x y z)
	; (scene-chance x y z) -> double
	;a number from 0 to 1 of a place, whole numbers, always the same: (lattice3) of
	;lib/gpu/shaders/noise.shader
	(defq mixed (# (% (* (inc (* 34 %0)) %0) 289)))
	(/ (n2d (mixed (+ (mixed (+ (mixed (% x 289)) (% y 289))) (% z 289)))) (const (n2d 289))))

;the sea of shapes: how far apart they are and how far it goes round; how many tries
;there are at a lamp in each room of it, how many rooms may have one, how far from
;its sides and off what is there, the least and the most
(enums +shape 0
	(enum ball ring cube cut melt))
(defq +shape_apart 256 +shapes_across 4 +shapes_round (* +shape_apart +shapes_across)
	+shape_rooms 8 +shape_room (/ +shapes_round +shape_rooms) +shape_tries 8 +shape_seed 115 +shape_lamps (n2d 0.45) +shape_near (n2d 14) +shape_far (n2d 44)
	;the chance over which one is another, and a block hollow, not bored
	+shape_other (n2d 0.66) +shape_hollow (n2d 0.83))

(defun shape-off (kind at)
	; (shape-off kind at) -> double
	;how far a place is off one of them, by where it is from its middle
	(bind '(x y z) at)
	(defq far (vec-length at) crate (# (defq q (nums-sub (nums-abs at) (scene-at %0 %0 %0)))
			(+ (vec-length (nums-max q (const (doubles +double_0 +double_0 +double_0)))) (min (max (first q) (max (second q) (third q))) +double_0)))
		round (# (- (vec-length (doubles (- (vec-length (doubles x +double_0 z)) (n2d %1)) (- y (n2d %0)) +double_0)) (n2d %2))))
	(case kind
		(+shape_ball (- far (const (n2d 68))))
		(+shape_ring (round 0 64 22))
		(+shape_cube (crate 56))
		(+shape_cut (max (crate 60) (- (const (n2d 76)) far)))
		(:t (min (- (vec-dist at (const (scene-at 0 28 0))) (const (n2d 44))) (round -28 60 18)))))

(defun scene-shapes (scenery)
	; (scene-shapes scenery)
	;a sea of shapes with no end to it, nor a floor: balls, rings, cubes, some cut to
	;slats and some run together, some on their side, and lamps between them. And a few of
	;them are others: glass, two rings each through the other, a block bored through each way
	;and one with a ball taken out of the inside of it, and in each of those a ball
	(defq shape (lambda (&rest parts) (. scenery :shape (apply (const nest-shape) parts)))
		white +vox_mat_white jade +vox_mat_jade half (/ +shapes_round 2) aside (scene-turn :x 90)
		shapes (list (shape (nest-part +nest_kind_ball +vox_mat_chrome '(68))) (shape (nest-part +nest_kind_ring +vox_mat_gold '(64 22)))
			(shape (nest-part +nest_kind_box +vox_mat_lined '(56 56 56)))
			;every other one of its slats is none, and a ball is cut out of all of it
			(. scenery :shape (nest-solid (list (apply (const nest-shape) (cat (map (# (nest-part +nest_kind_box white '(60 4 60) (list 0 %0 0))) '(-52 -36 -20 -4 12 28 44))
					(list (nest-part +nest_kind_box white '(60 2 60) '(0 58 0))))))
				(list (nest-shape (nest-part +nest_kind_ball white '(76))))))
			(shape (nest-part +nest_kind_ball jade '(44) '(0 28 0)) (nest-part +nest_kind_ring jade '(60 18) '(0 -28 0) +nest_join_melt 32)))
		links (shape (nest-part +nest_kind_ring +vox_mat_gold '(44 13) '(-26 0 0)) (nest-part +nest_kind_ring +vox_mat_chrome '(44 13) '(26 0 0) :nil :nil aside))
		hollow (. scenery :shape (nest-solid (list (nest-shape (nest-block +vox_mat_lacquer '(56 56 56) 5)))
			(list (nest-shape (nest-part +nest_kind_ball +vox_mat_copper '(68)))) 0 14))
		bored (. scenery :shape (nest-solid (list (nest-shape (nest-block +vox_mat_stone_blue '(56 56 56) 5)))
			(list (nest-shape (nest-part +nest_kind_rod +vox_mat_gold '(42 60)) (nest-part +nest_kind_rod +vox_mat_gold '(42 60) '(0 0 0) :nil :nil aside)
				(nest-part +nest_kind_rod +vox_mat_gold '(42 60) '(0 0 0) :nil :nil (scene-turn :z 90))))))
		;one of a few, by a chance and how much of it each has
		one_of (lambda (chance &rest most) (some (lambda ((stuff share)) (if (< chance (n2d share)) stuff)) most))
		kind_at (lambda (x y z) (min (n2i (* (scene-chance x y z) (const (n2d +shape_size)))) (dec +shape_size)))
		lies (lambda (x y z) (> (apply (const scene-chance) (map (# (% (+ %0 7) +shapes_across)) (list x y z))) +double_1/2)))
	(times (* +shapes_across +shapes_across +shapes_across)
		(defq i (!) x (% i +shapes_across) y (/ i (* +shapes_across +shapes_across)) z (% (/ i +shapes_across) +shapes_across)
			kind (kind_at x y z) pick (scene-chance (+ x 13) (+ y 13) (+ z 13)) other (> pick +shape_other)
			block (and other (= kind +shape_cube) (if (> pick +shape_hollow) hollow bored))
			at (apply (const scene-at) (map (# (- (+ (* %0 +shape_apart) (/ +shape_apart 2)) half)) (list x y z))))
		(if block (. scenery :put (first shapes) at :big +double_1/2))
		(. scenery :put (cond (block) ((and other (= kind +shape_melt)) links) ((elem-get shapes kind))) at
			:turn (if (and (/= kind +shape_cut) (lies x y z)) aside (quat-unity))
			:stuff (case kind
				(+shape_ball (one_of pick (list +vox_mat_chequer 0.4) (list +vox_mat_chrome 0.6) (list +vox_mat_copper 0.72) (list +vox_mat_lacquer 0.82) (list +vox_mat_ruby 0.91) (list +vox_mat_sapphire 1)))
				(+shape_ring (one_of pick (list +vox_mat_gold 0.4) (list +vox_mat_chrome 0.7) (list +vox_mat_copper 1)))
				(:t 0))))
	(times (* +shape_rooms +shape_rooms +shape_rooms)
		(defq i (!) x (% i +shape_rooms) y (/ i (* +shape_rooms +shape_rooms)) z (% (/ i +shape_rooms) +shape_rooms)
			chance (# (scene-chance (+ x +shape_seed %0) (+ y +shape_seed %0) (+ z +shape_seed %0))))
		(when (< (chance 5) +shape_lamps)
			(defq place :nil n 0)
			(while (and (not place) (< n +shape_tries))
				(defq at (map (lambda (room more) (+ (* room +shape_room) +vox_lamp_halo (n2i (* (chance (+ (* n 11) more)) (const (n2d (- +shape_room (* 2 +vox_lamp_halo)))))))) (list x y z) '(0 3 7))
					cell (map (# (/ %0 +shape_apart)) at) from (map (# (- (% %0 +shape_apart) (/ +shape_apart 2))) at))
				(bind '(cx cy cz) cell)
				(bind '(fx fy fz) from)
				(defq off (shape-off (kind_at cx cy cz) (if (lies cx cy cz) (scene-at fx fz fy) (scene-at fx fy fz))))
				(if (< +shape_near off +shape_far) (setq place (map (# (- %0 half)) at)))
				(++ n))
			(if place (scene-lamp scenery (+ +vox_mat_hung_first (min (n2i (* (chance 9) +double_4)) (- +vox_mat_hung_last +vox_mat_hung_first))) +vox_lamp_big place)))))

;the hall of pillars: how many bays there are between two wells and how many wells across it,
;how far it goes round; how high its pillars are, its roof, how big round a barrel of its vault
;is, a well, a dome, the hole into that and the eye of it; how deep its floor is and how far down
;the water; and how many of its bays have a lamp
(defq +wells_across 2 +well_apart (* 4 +vox_bay_big) +pillars_round (* +wells_across +well_apart) +bay_half (/ +vox_bay_big 2)
	+pillar_high 132 +pillar_roof 240 +vault_big 54 +well_big 104 +dome_big 50 +dome_way 40 +dome_eye 13 +hall_deep 12 +water_down 8
	+hall_lamps (n2d 0.6) +hall_lamp_up 150
	;how far one slab of the roof goes into the next, that no light is seen between them
	+slab_laps (n2d 0.1))

(defun scene-pillars (scenery)
	; (scene-pillars scenery)
	;a hall with no end to it along the floor: pillars, each four of them a bay with two barrels
	;across each other for a roof, wells that are open to the sky over a pool, and domes with an eye
	(defq shape (# (. scenery :shape %0)) aside (scene-turn :x 90) along (scene-turn :z 90)
		thick (/ (- +pillar_roof +pillar_high) 2) up (+ +pillar_high thick) well (+ +well_big 1)
		;a slab over some bays, by half how wide, with barrels under it along both ways, and what else is out of it
		vault (lambda (half middles &rest more) (shape (nest-solid
			(list (nest-shape (nest-part +nest_kind_box +vox_mat_limestone (list (+ (n2d half) +slab_laps) thick (+ (n2d half) +slab_laps)) (list 0 up 0))))
			(list (apply (const nest-shape) (cat more (reduce (# (push %0
						(nest-part +nest_kind_rod +vox_mat_vaulted (list +vault_big (inc half)) (list %1 +pillar_high 0) :nil :nil aside)
						(nest-part +nest_kind_rod +vox_mat_vaulted (list +vault_big (inc half)) (list 0 +pillar_high %1) :nil :nil along)))
					middles (list))))))))
		plain (vault +bay_half '(0))
		domed (vault +bay_half '(0) (nest-part +nest_kind_rod +vox_mat_plaster (list +dome_way thick) (list 0 (+ up 4) 0)))
		open (vault (* 2 +bay_half) (list (neg +bay_half) +bay_half) (nest-part +nest_kind_rod +vox_mat_limestone (list +well_big (* 2 thick)) (list 0 up 0)))
		dome (shape (nest-solid (list (nest-shape (nest-part +nest_kind_ball +vox_mat_copper (list +dome_big))))
			(list (nest-shape (nest-part +nest_kind_ball +vox_mat_plaster (list (- +dome_big 4))) (nest-part +nest_kind_box +vox_mat_copper (list +dome_big +dome_big +dome_big) (list 0 (neg +dome_big) 0))
				(nest-part +nest_kind_rod +vox_mat_gold (list +dome_eye +dome_big) (list 0 +dome_big 0))))))
		floor_well (shape (nest-solid (list (nest-shape (nest-part +nest_kind_box +vox_mat_tiled (list (* 2 +bay_half) +hall_deep (* 2 +bay_half)))))
			(list (nest-shape (nest-part +nest_kind_rod +vox_mat_stone_blue (list +well_big (* 2 +hall_deep)))))))
		pool (shape (nest-shape (nest-part +nest_kind_rod +vox_mat_water (list well 2)))) rim (shape (nest-shape (nest-part +nest_kind_ring +vox_mat_gold (list (+ +well_big 2) 4))))
		pillar (shape (nest-shape (nest-part +nest_kind_rod +vox_mat_stone_sand '(10 60) '(0 62 0)) (nest-part +nest_kind_cone +vox_mat_gold '(16 5 11) '(0 5 0))
			(nest-part +nest_kind_rod +vox_mat_gold '(12 2.5) '(0 111 0)) (nest-part +nest_kind_cone +vox_mat_stone_sand '(10 9 15) '(0 121 0))
			(nest-part +nest_kind_box +vox_mat_limestone '(14 3 14) '(0 131 0))))
		chain (shape (nest-shape (nest-block +vox_mat_gold '(0.5 16 0.5)))) half (/ +pillars_round 2)
		spots (map (# (- (+ (* %0 +vox_bay_big) +bay_half) (* 2 +vox_bay_big))) '(0 1 2 3)) wells (list (neg (/ +well_apart 2)) (/ +well_apart 2)))
	(each (lambda (wx) (each (lambda (wz)
			(defq put (lambda (kind x y z) (. scenery :put kind (scene-at (+ wx x) y (+ wz z)) :also 1)))
			(put floor_well 0 (neg +hall_deep) 0)
			(put open 0 0 0)
			(put pool 0 (- -2 +water_down) 0)
			(put rim 0 0 0)
			(each (lambda (to)
					(defq to (* to 3 +bay_half))
					(scene-block scenery +vox_mat_tiled (list (* 4 +bay_half) +hall_deep +bay_half) (list wx (neg +hall_deep) (+ wz to)))
					(scene-block scenery +vox_mat_tiled (list +bay_half +hall_deep (* 2 +bay_half)) (list (+ wx to) (neg +hall_deep) wz)))
				'(-1 1))
			(each (lambda (x) (each (lambda (z)
					;a pillar to each corner but the one in the well, and what is over each bay that is not
					(defq px (- x +bay_half) pz (- z +bay_half) far_x (> (abs x) (* 2 +bay_half)) far_z (> (abs z) (* 2 +bay_half)))
					(unless (= px pz 0) (put pillar px 0 pz))
					(cond
						((and far_x far_z) (put domed x 0 z) (put dome x (dec +pillar_roof) z))
						((or far_x far_z)
							(put plain x 0 z)
							(when (< (scene-chance (+ wx x half) 5 (+ wz z half)) +hall_lamps)
								(put chain x (+ +hall_lamp_up 20) z)
								(scene-lamp scenery (if (< (scene-chance (+ wx x half) 9 (+ wz z half)) (const (n2d 0.8))) +vox_mat_candle +vox_mat_moonlit) 5 (list (+ wx x) +hall_lamp_up (+ wz z)))))))
				spots)) spots)) wells)) wells))

;a city of towers: how far it goes round, half how wide the pavement of a plot is and how high;
;how many floors the lowest has, how many more the highest may, how many one has that goes in as
;it goes up, and one with a mast; how many of the low ones are of brick, and of the others of
;concrete and round; how many plots are parks, and which has the tall tower that swells
(defq +city_round (* +vox_plots +vox_plot_big) +city_pave (/ (- +vox_plot_big +vox_road_wide) 2) +city_kerb 1
	+city_floors 5 +city_more (n2d 45) +city_steps 20 +city_mast 34 +city_low 16
	+city_brick (n2d 0.75) +city_concrete (n2d 0.35) +city_rounds (n2d 0.62) +city_parks (n2d 0.12) *city_swell* '(4 5)
	;a bridge: how many floors both its towers have at least, how many there are of those
	;there may be, and half how wide it is
	+bridge_least 9 +bridge_share (n2d 0.65) +bridge_half 7
	;how far out a street lamp is from the middle of its plot, how high, and how big its ball; how
	;high its post is, up into the ball, where its collar is, and its hat, down over it; and how far a car
	;that is parked is from the middle of its road, and how many of the places for one have it
	+city_lamp_out 52 +city_lamp_up 34 +city_lamp_big 3 +city_post (- +city_lamp_up 2) +city_collar (- +city_lamp_up 3) +city_hat (+ (n2q +city_lamp_up) 3.5)
	+city_parked 19 +city_cars (n2d 0.55))

;what is said of a tower: which +vox_mat its front is, and each (half top) of it from the
;ground up, half how wide it is and how many floors are under its top. :nil for a park
(enums +tower 0
	(enum front tiers))

(defun city-level (floors)
	; (city-level num) -> num
	;how high the top of so many floors is
	(+ +vox_floor_first (* floors +vox_floor_high)))

(defun city-pick (chance things)
	; (city-pick double (thing ...)) -> thing
	(elem-get things (min (n2i (* chance (n2d (length things)))) (dec (length things)))))

(defun city-round? (front)
	(>= front +vox_mat_front_round))

(defun city-tower (x z)
	; (city-tower num num) -> :nil | tower
	;the tower of a plot, 0 to +vox_plots each way. Half how wide a front is, is so many of its bays
	(defq chance (# (scene-chance (+ x %0) %0 (+ z %0))) high (chance 3) floors (+ +city_floors (n2i (* +city_more high (sqrt high))))
		pick (chance 11) other (chance 17) tall (>= floors +city_steps)
		tiers (lambda (halves &optional ups) (if tall (map (# (list %0 (/ (* floors %1) 20))) halves (ifn ups '(11 16 20))) (list (list (first halves) floors)))))
	(cond
		((< (chance 23) +city_parks) :nil)
		((and (< floors +city_low) (< pick +city_brick))
			(list (city-pick other (list +vox_mat_front_red +vox_mat_front_buff +vox_mat_front_brown)) (list (list (city-pick (chance 29) '(36 48)) floors))))
		((< pick +city_concrete) (list (city-pick other (list +vox_mat_front_concrete +vox_mat_front_pale)) (tiers '(48 32) '(13 20))))
		((< pick +city_rounds) (list (city-pick other (list +vox_mat_front_round +vox_mat_front_round_pale)) (tiers '(44 38 30))))
		(:t (list (city-pick other (list +vox_mat_front_dark +vox_mat_front_light)) (tiers (city-pick (chance 29) '((48 40 32) (40 32 24))))))))

(defun city-half (tower floor)
	; (city-half tower num) -> num
	;half how wide it is at a floor
	(first (some (# (if (< floor (second %0)) %0)) (elem-get tower +tower_tiers))))

(defun scene-city (scenery)
	; (scene-city scenery)
	;a city with no end to it: a tower to a plot, or a park, with streets between them
	(defq shape (# (. scenery :shape %0)) dark +vox_mat_dark pale +vox_mat_concrete_pale
		part (lambda (kind stuff size &optional at turn) (nest-part kind stuff size at :nil :nil turn))
		half (/ +city_round 2) middle (# (- (+ (* %0 +vox_plot_big) (/ +vox_plot_big 2)) half))
		put (lambda (id x y z &rest props) (apply (const .) (cat (list scenery :put id (scene-at x y z) :also 1) props)))
		;what is on the roofs
		tank (shape (apply (const nest-shape) (cat (map (# (part +nest_kind_box dark '(0.6 5 0.6) (list %0 5 %1))) '(-5 5 -5 5) '(-5 -5 5 5))
			(list (part +nest_kind_rod +vox_mat_oak '(8 7) '(0 17 0)) (part +nest_kind_cone +vox_mat_slate '(9 3 0.5) '(0 27 0))))))
		mast (shape (apply (const nest-shape) (cat (list (part +nest_kind_box dark '(6 3 6) '(0 3 0)))
			(map (# (part +nest_kind_rod (if (= (logand (!) 1) 0) +vox_mat_red +vox_mat_white) (list (- 2.0 (* (n2q (!)) 0.25)) 7) (list 0 %0 0))) '(13 27 41 55 69)))))
		plant (shape (nest-shape (part +nest_kind_box +vox_mat_concrete '(8 4 5) '(-3 4 4)) (part +nest_kind_box dark '(4 3 4) '(8 3 -7)) (part +nest_kind_rod +vox_mat_chrome '(2 6) '(-7 6 -8))))
		dome (shape (nest-solid (list (nest-shape (part +nest_kind_ball +vox_mat_copper '(24)))) (list (nest-shape (part +nest_kind_box +vox_mat_copper '(25 25 25) '(0 -25 0))))))
		spire (shape (nest-shape (part +nest_kind_cone +vox_mat_slate '(27 34 0.5) '(0 34 0)) (part +nest_kind_ball +vox_mat_gold '(2) '(0 69 0))))
		;what is in the streets
		post (shape (nest-shape (part +nest_kind_rod dark (list 0.9 (/ +city_post 2)) (list 0 (/ +city_post 2) 0)) (part +nest_kind_cone dark '(2.4 2 1) '(0 2 0))
			(part +nest_kind_cone dark '(0.9 0.8 1.8) (list 0 +city_collar 0)) (part +nest_kind_cone dark '(4 1.5 0.5) (list 0 +city_hat 0))))
		cars (map (# (shape (car-shape %0))) *car_coats*)
		tree (lambda (leaf) (shape (nest-shape (part +nest_kind_rod +vox_mat_bark '(1.1 6) '(0 6 0)) (part +nest_kind_ball leaf '(7) '(0 16 0)) (part +nest_kind_ball leaf '(5) '(4.5 13 2)) (part +nest_kind_ball leaf '(5.4) '(-3.5 14 -3.5)))))
		trees (map tree (list +vox_mat_leaf +vox_mat_leaf_pale +vox_mat_leaf +vox_mat_blossom))
		pave (shape (nest-shape (part +nest_kind_box +vox_mat_concrete (list +city_pave +city_kerb +city_pave))))
		lawn (shape (nest-shape (part +nest_kind_box +vox_mat_grass (list (- +city_pave 6) 0.5 (- +city_pave 6)))))
		path (shape (nest-shape (part +nest_kind_box +vox_mat_sand (list (- +city_pave 6) 0.3 4)) (part +nest_kind_box +vox_mat_sand (list 4 0.3 (- +city_pave 6)))))
		pond (shape (nest-shape (part +nest_kind_rod +vox_mat_water '(17 0.8)) (part +nest_kind_ring +vox_mat_limestone '(17.5 1.4))))
		;a roof with a wall round it, that is a ledge where the tower goes on up out of it
		roof (lambda (half round floor)
			(defq kind (if round +nest_kind_rod +nest_kind_box) size (# (if round (list %0 %1) (list %0 %1 %0))))
			(shape (nest-solid (list (nest-shape (part kind pale (size (+ (n2q half) 1.5) 3) '(0 1 0)))) (list (nest-shape (part kind floor (size (- (n2q half) 2.5) 3) '(0 4 0)))))))
		ways (list) towers (list))
	(times +vox_plots (push ways (!)))
	(setq towers (map (lambda (x) (map (lambda (z) (if (eql (list x z) *city_swell*) :nil (city-tower x z))) ways)) ways))
	(scene-block scenery +vox_mat_street (list half 8 half) '(0 -8 0))
	(each (lambda (across) (defq x (!)) (each (lambda (tower)
			(defq z (!) mx (middle x) mz (middle z) chance (# (scene-chance (+ x %0 40) %0 (+ z %0 40))) swell (and (= x (first *city_swell*)) (= z (second *city_swell*))))
			(put pave mx 0 mz)
			(put post (+ mx +city_lamp_out) +city_kerb (+ mz +city_lamp_out))
			(scene-lamp scenery +vox_mat_street_lamp +city_lamp_big (list (+ mx +city_lamp_out) (+ +city_lamp_up +city_kerb) (+ mz +city_lamp_out)))
			;the cars by its kerbs, along one road and the other
			(each (lambda (to)
					(if (< (chance (+ 50 (!))) +city_cars)
						(put (city-pick (chance (+ 60 (!))) cars) (+ mx to) 0 (- mz (/ +vox_plot_big 2) (neg +city_parked)) :turn (scene-turn :y (if (> to 0) 0 180))))
					(if (< (chance (+ 70 (!))) +city_cars)
						(put (city-pick (chance (+ 80 (!))) cars) (- mx (/ +vox_plot_big 2) (neg +city_parked)) 0 (+ mz to) :turn (scene-turn :y 90))))
				'(-30 0 30))
			(cond
				(swell
					;tall, and round, and wider half way up than at its foot, of cones
					(defq rounds '(34 41 45 44 38 28 16 1) ups '(0 6 14 22 29 35 39 42))
					(put (shape (apply (const nest-shape) (map! (lambda (r1 r2 u1 u2)
							(defq y1 (if (= u1 0) 0 (city-level u1)) y2 (city-level u2))
							(part +nest_kind_cone +vox_mat_front_round (list r1 (/ (n2d (- y2 y1)) +double_2) r2) (list 0 (/ (n2d (+ y1 y2)) +double_2) 0)))
						(list (most rounds) (rest rounds) (most ups) (rest ups))))) mx 0 mz)
					(put mast mx (- (city-level (last ups)) 6) mz))
				((not tower)
					(put lawn mx +city_kerb mz) (put path mx (+ (n2q +city_kerb) 0.4) mz) (put pond mx (+ +city_kerb 1) mz)
					(each (lambda ((tx tz))
							(put (city-pick (chance (+ 90 (!))) trees) (+ mx tx) +city_kerb (+ mz tz) :turn (scene-turn :y (* 40 (!))) :big (+ 0.9 (n2q (chance (+ 110 (!)))))))
						'((-38 -36) (-14 -38) (15 -35) (37 -39) (-37 -13) (38 -14) (-39 15) (36 16) (-36 38) (-13 36) (14 39))))
				(:t
					(bind '(front tiers) tower)
					(defq from 0 round (city-round? front) wide (first (last tiers)) floors (second (last tiers)) pool :nil)
					(each (lambda ((wide floors))
							(defq to (city-level floors) up (/ (n2d (- to from)) +double_2) top (= (!) (dec (length tiers))))
							(setq pool (and top (not round) (< +city_low floors +city_mast) (< (chance 5) +double_1/2)))
							(put (shape (nest-shape (if round (part +nest_kind_rod front (list wide up)) (part +nest_kind_box front (list wide up wide))))) mx (+ (n2d from) up) mz)
							(put (roof wide round (if pool +vox_mat_white +vox_mat_concrete)) mx to mz)
							(if pool (put (shape (nest-shape (part +nest_kind_box +vox_mat_water (list (- wide 2) 1 (- wide 2))))) mx (+ (n2q to) 1.5) mz))
							(setq from to))
						tiers)
					(cond
						(pool)
						((>= floors +city_mast) (put mast mx (inc from) mz))
						(round (put (if (< (chance 5) +double_1/2) dome spire) mx (inc from) mz))
						((< front +vox_mat_front_concrete) (put tank (+ mx (/ wide 3)) (inc from) (- mz (/ wide 4))) (put plant (- mx 8) (inc from) (+ mz 10)))
						((>= wide 24) (put plant mx (inc from) mz)))
					;trees by the road, where there is the room
					(if (<= wide 40) (if (<= (first (first tiers)) 40)
						(each (lambda ((tx tz)) (put (city-pick (chance (+ 90 (!))) trees) (+ mx tx) +city_kerb (+ mz tz) :big 0.8)) '((-49 -30) (-49 0) (-49 30) (49 -30) (49 0)))))
					;and a bridge over it to the next
					(defq next (elem-get (elem-get towers (% (inc x) +vox_plots)) z))
					(when (and next (not round) (not (city-round? (first next))) (>= (defq low (min floors (second (last (second next))))) +bridge_least) (< (chance 7) +bridge_share))
						(defq floor (+ 2 (n2i (* (n2d low) (+ +double_1/5 (* (chance 9) (const (n2d 0.4))))))) one (+ mx (city-half tower floor)) two (- (+ mx +vox_plot_big) (city-half next floor))
							long (inc (/ (- two one) 2)))
						(put (shape (nest-shape (part +nest_kind_box pale (list long 1.2 +bridge_half) '(0 0 0)) (part +nest_kind_box +vox_mat_window (list long 4.6 (dec +bridge_half)) '(0 5.8 0)) (part +nest_kind_box pale (list long 1 +bridge_half) '(0 11.4 0))))
							(/ (+ one two) 2) (city-level floor) mz)))))
		across)) towers))

;a garden: how far it is to the next, how far out its sculptures are and how high their middles,
;how big round one is and how high the plinth under it; how big round its pool is and how far
;down the water; the knot over that, how high, how far round, how far out its strands are and
;how thick; the ropes over the ways to the next, and the hill at each corner, how big round,
;how high and how far down its middle is
(defq +garden_round 512 +garden_out 172 +garden_up 60 +garden_big 28 +garden_plinth 24 +pond_big 95 +pond_down 8
	+knot_up 116 +knot_out 62 +knot_wide 22 +knot_thick 10 +rope_out 66 +rope_wide 6.5 +rope_thick 6 +rope_turns 7 +hill_big 124 +hill_high 44 +hill_down 12
	;how high a lantern by the pool is, and how far under the top of a rope one hangs
	+garden_lamp_up 30 +garden_hang 20)

(defun scene-celled (stuff cells size)
	; (scene-celled stuff num num) -> (shape ...)
	;a quarter of a ball, x and z up from 0, in so many cells of a size out from its middle:
	;as many boxes as there are steps in it, a shape to as many as one may have
	(defq most (* 4 cells cells) deep (lambda (x y)
			;how many cells are in it along z there
			(defq n 0 over (lambda (i) (* (inc (* 2 i)) (inc (* 2 i)))))
			(while (<= (+ (over x) (over y) (over n)) most) (++ n)) n) boxes (list) half (/ (n2d size) +double_2))
	(times cells (defq x (!))
		(times cells (defq y (!) z (deep x y))
			;the highest of each depth stands for all those under it
			(and (> z 0) (/= z (deep x (inc y)))
				(push boxes (nest-part +nest_kind_box stuff (list half (* size (inc y)) (* half (n2d z)))
					(list (* half (n2d (inc (* 2 x)))) 0 (* half (n2d z))))))))
	(map (# (apply (const nest-shape) %0)) (partition boxes +nest_parts_most)))

(defun scene-garden (scenery)
	; (scene-garden scenery)
	;a garden of what a leaf can be, and no end to it: a pool with a knot over it, eight sculptures
	;on plinths round that, a rope over each way to the next, and a hill where four of them meet
	(defq shape (lambda (&rest parts) (. scenery :shape (apply (const nest-shape) parts))) solid (# (. scenery :shape %0)) part (const nest-part)
		aside (scene-turn :x 90) along (scene-turn :z 90) half (/ +garden_round 2) big +garden_big join_both +nest_join_both cut +nest_join_cut
		put (lambda (id x y z &rest props) (apply (const .) (cat (list scenery :put id (scene-at x y z)) props)))
		floor_pool (solid (nest-solid (list (nest-shape (part +nest_kind_box +vox_mat_tiled (list half 12 half) '(0 -12 0))))
			(list (nest-shape (part +nest_kind_rod +vox_mat_stone_blue (list +pond_big 30))))))
		;each by formula, as a ray that goes by eight of them, and in the floor, is a good deal quicker so
		cone (lambda (stuff foot half top y) (part +nest_kind_cone stuff (list foot half top) (list 0 y 0))) stone +vox_mat_stone_white
		plinth (shape (cone stone 28 1 27 1) (cone stone 25 1.5 21 3.5) (cone stone 21 2.5 18 7.5) (cone stone 18 5 16 15) (cone stone 16 1 18 21) (cone stone 19 1 19 23))
		;a quarter of a ball four ways, each in a corner of its own: smooth, cut, in cells and in big ones
		faces (map (# (part +nest_kind_box +vox_mat_blue (list (- big 2) (- big 2) (- big 2)) '(0 0 0) join_both 0 %0)) (list (scene-turn :x 45) (scene-turn :y 45) (scene-turn :z 45)))
		smooth (list (shape (part +nest_kind_ball +vox_mat_gold (list big)) (part +nest_kind_box +vox_mat_gold (list big big big) (list big 0 big) join_both)))
		gem (list (shape (part +nest_kind_box +vox_mat_blue (list (- big 2) (- big 2) (- big 2))) (first faces) (second faces) (third faces)
			(part +nest_kind_box +vox_mat_blue (list big big big) (list big 0 big) join_both)))
		fine (list (solid (nest-solid (scene-celled +vox_mat_red 7 4)))) coarse (list (solid (nest-solid (scene-celled +vox_mat_white 2 14))))
		sheet (shape (part +nest_kind_ball +vox_mat_copper (list big)) (part +nest_kind_sheet +vox_mat_copper '(21 1.06) '(0 0 0) join_both) (part +nest_kind_sheet +vox_mat_jade '(21 -1.06) '(0 0 0) cut))
		drops (apply shape (map (lambda ((size at)) (part +nest_kind_ball +vox_mat_chrome (list size) at (if (= size 13) +nest_join_add +nest_join_melt) 9))
			'((13 (0 0 0)) (9 (14 9 4)) (8 (-12 12 -6)) (8 (3 -17 8)) (7 (-10 -8 13)) (8 (10 -4 -15)))))
		post (shape (part +nest_kind_twist +vox_mat_stone_blue '(9 30 0.65) '(0 0 0) +nest_join_add 0 :nil 4))
		shell (lambda (stuff size thick way) (shape (part +nest_kind_ball stuff (list size)) (part +nest_kind_ball 0 '(0) '(0 0 0) +nest_join_shell thick)
			(part +nest_kind_rod 0 (list way (* 2 size)) '(0 0 0) cut) (part +nest_kind_rod 0 (list way (* 2 size)) '(0 0 0) cut 0 aside) (part +nest_kind_rod 0 (list way (* 2 size)) '(0 0 0) cut 0 along)))
		outer (shell +vox_mat_stone_white big 5 14) inner (shell +vox_mat_gold 19 4 9)
		band (shape (part +nest_kind_band +vox_mat_lacquer '(20 8 1.6 0.5)) (part +nest_kind_strands +vox_mat_gold '(20 8 1.6 0.5)))
		sponge (shape (part +nest_kind_sponge +vox_mat_brass '(27 3)) (part +nest_kind_ball 0 '(22) '(14 16 27) cut) (part +nest_kind_ball +vox_mat_red '(13) '(14 16 27)))
		bubble (shape (part +nest_kind_ball +vox_mat_pane (list big)) (part +nest_kind_ball 0 '(0) '(0 0 0) +nest_join_shell 1.5)) kept (shape (part +nest_kind_strands +vox_mat_gold '(12 5 3 1.5)))
		;a rope stands as a ring half in the ground, with a mound at each foot of it
		rope (shape (part +nest_kind_strands +vox_mat_stone_cream (list +rope_out +rope_wide +rope_thick +rope_turns) '(0 0 0) +nest_join_add 0 aside))
		mound (shape (part +nest_kind_ellipsoid +vox_mat_stone_cream '(24 12 20)))
		lantern (shape (part +nest_kind_cone +vox_mat_gold '(4 2 1.5) '(0 2 0)) (part +nest_kind_rod +vox_mat_gold (list 1 (/ +garden_lamp_up 2)) (list 0 (/ +garden_lamp_up 2) 0)))
		chain (shape (part +nest_kind_rod +vox_mat_gold (list 0.4 (/ +garden_hang 2)) (list 0 (/ +garden_hang -2) 0)))
		hill (shape (part +nest_kind_ellipsoid +vox_mat_leaf (list +hill_big (+ +hill_high +hill_down) +hill_big) (list 0 (neg +hill_down) 0)))
		tree (shape (part +nest_kind_cone +vox_mat_bark '(5 24 2.5) '(0 20 0)) (part +nest_kind_ball +vox_mat_blossom '(20) '(0 54 0)) (part +nest_kind_ball +vox_mat_blossom_pale '(15) '(15 46 6) +nest_join_melt 8)
			(part +nest_kind_ball +vox_mat_blossom '(14) '(-13 47 9) +nest_join_melt 8) (part +nest_kind_ball +vox_mat_blossom_pale '(14) '(-3 48 -15) +nest_join_melt 8)))
	(put floor_pool 0 0 0 :also 1)
	(put (shape (part +nest_kind_rod +vox_mat_water (list (inc +pond_big) 2))) 0 (- -2 +pond_down) 0 :also 1)
	(put (shape (part +nest_kind_ring +vox_mat_gold (list +pond_big 4.5))) 0 0 0)
	(put (shape (part +nest_kind_strands +vox_mat_gold (list +knot_out +knot_wide +knot_thick 1.5))) 0 +knot_up 0)
	(each (lambda (pieces)
			(defq a (* (n2d (!)) (const (/ +double_pi +double_4))) x (* (cos a) (const (n2d +garden_out))) z (* (sin a) (const (n2d +garden_out))))
			(put plinth x 0 z :also 1)
			(each (lambda ((id &optional turn dx dz)) (put id (+ x (n2d (ifn dx 0))) +garden_up (+ z (n2d (ifn dz 0))) :turn (ifn turn (quat-unity)))) pieces))
		(list (cat (map (# (list %0 (scene-turn :y 0) 2 2)) smooth) (map (# (list %0 (scene-turn :y 90) 2 -2)) gem) (map (# (list %0 (scene-turn :y 180) -2 -2)) fine) (map (# (list %0 (scene-turn :y 270) -2 2)) coarse))
			(list (list sheet)) (list (list drops)) (list (list post)) (list (list outer) (list inner (scene-turn :y 45)))
			(list (list band (scene-turn :x 70))) (list (list sponge)) (list (list bubble) (list kept (scene-turn :x 60)))))
	(scene-lamp scenery +vox_mat_lamp_warm 6 (list (neg +garden_out) +garden_up 0))
	(put rope 0 0 half) (put rope half 0 0 :turn (scene-turn :y 90))
	(each (lambda (x) (put mound x 0 half) (put mound half 0 x :turn (scene-turn :y 90))) (list +rope_out (neg +rope_out)))
	;a lantern on a post at each corner of the pool, and one hung from the top of each rope
	(each (lambda ((x z stuff)) (put lantern x 0 z) (scene-lamp scenery stuff 5 (list x +garden_lamp_up z)))
		(list (list 112 46 +vox_mat_lamp_warm) (list -46 112 +vox_mat_lamp_rose) (list -112 -46 +vox_mat_lamp_warm) (list 46 -112 +vox_mat_lamp_lime)))
	(each (lambda ((x z)) (put chain x +rope_out z) (scene-lamp scenery +vox_mat_lamp_cool 5 (list x (- +rope_out +garden_hang) z))) (list (list 0 half) (list half 0)))
	(put hill half 0 half) (put tree half (- +hill_high 2) half))

;a row of plinths and what is on them: how far apart, how high, and how big round
(defq +glass_apart 105 +glass_high 34 +glass_big 34)

;how a stone is cut: its block, half of that, and how far down the middle of that is, that is flat over and
;under; then its sides, a row to each two that face away from each other: which way round, how steep, in degrees,
;0 flat and 90 upright, and how far out from its middle each is as high as that, the one that faces up and the
;one that faces down. +cut_none is one there is not. It lies on the first, so that has one that faces down
(defq +cut_none 200
	;round, eight sides over and under, one that is long and in steps, one that is square, three
	;sided, and one as it grew, a point on six sides
	*cut_round* '((36 19 36) -7 (0 40 32 32) (45 40 32 32) (90 40 32 32) (135 40 32 32) (180 40 32 32) (225 40 32 32) (270 40 32 32) (315 40 32 32))
	*cut_steps* '((26 15 36) -5 (0 50 28 28) (180 50 28 28) (90 50 38 38) (270 50 38 38) (45 90 40 40) (135 90 40 40) (0 30 36 36) (180 30 36 36))
	*cut_square* '((28 18 28) -7 (0 45 31 31) (90 45 31 31) (180 45 31 31) (270 45 31 31) (45 38 41 41) (135 38 41 41) (225 38 41 41) (315 38 41 41))
	*cut_three* '((44 17 44) -6 (180 42 200 24) (300 42 200 24) (60 42 200 24) (0 42 24 200) (120 42 24 200) (240 42 24 200) (180 90 38 200) (300 90 38 200) (60 90 38 200))
	*cut_grown* '((20 36 20) 10 (0 90 17 17) (60 90 17 17) (120 90 17 17) (0 52 34 200) (60 52 34 200) (120 52 34 200) (180 52 34 200) (240 52 34 200) (300 52 34 200)))

(defun scene-cut (stuff cut)
	; (scene-cut stuff ((x y z) down (round steep over under) ...)) -> shape
	;a stone, what is in its block and between each two of its sides
	(bind '(block down &rest sides) cut)
	(apply (const nest-shape) (cat (list (nest-part +nest_kind_box stuff block (list 0 down 0)))
		(map (lambda ((round steep over under))
			(defq turn (quat-mul (scene-turn :y round) (scene-turn :z steep)) lean (sin (* (n2d steep) (const (/ +double_pi (n2d 180))))) over (* (n2d over) lean) under (* (n2d under) lean))
			(nest-part +nest_kind_box stuff (list +cut_none (/ (+ over under) +double_2) +cut_none)
				(quat-vec3-rot turn (doubles +double_0 (/ (- over under) +double_2) +double_0)) +nest_join_both 0 turn))
			sides))))

(defun scene-lie (cut)
	; (scene-lie ((x y z) down (round steep over under) ...)) -> (high turn)
	;how high the middle of a stone is that lies on the first of its sides that faces down, and how it is turned to
	(bind '(round steep & under) (third cut))
	(list (* (n2d under) (sin (* (n2d steep) (const (/ +double_pi (n2d 180)))))) (quat-mul (scene-turn :z (neg steep)) (scene-turn :y (neg round)))))

(defun shape-of-stone (cut scenery)
	; (shape-of-stone cut scenery) -> id
	;one of that cut, a diamond's till it is said what it is of
	(. scenery :shape (scene-cut +vox_mat_diamond cut)))

(defun scene-glass (scenery)
	; (scene-glass scenery)
	;what solid glass does to what is behind it: a ball, a block, a lens, a stone and a ring of it on
	;plinths, on a floor of chequers, before a wall of columns
	(defq shape (lambda (&rest parts) (. scenery :shape (apply (const nest-shape) parts))) part (const nest-part) big +glass_big
		put (lambda (id x y z &rest props) (apply (const .) (cat (list scenery :put id (scene-at x y z)) props)))
		plinth (shape (part +nest_kind_rod +vox_mat_stone_white (list 26 (/ +glass_high 2)))) up (+ +glass_high big)
		column (map (# (shape (part +nest_kind_rod %0 '(13 80)))) (list +vox_mat_stone_rose +vox_mat_gold +vox_mat_stone_blue +vox_mat_red +vox_mat_stone_green)))
	;its top is in the middle of a row of chequers, not where one ends
	(put (shape (part +nest_kind_box +vox_mat_chequer '(420 24 300))) 0 -24 0)
	(put (shape (part +nest_kind_box +vox_mat_brick_buff '(420 80 10))) 0 80 -260 :also 1)
	(times 13 (put (elem-get column (% (!) (length column))) (* 60 (- (!) 6)) 80 -200))
	(each (lambda ((id &optional turn)) (defq x (* +glass_apart (- (!) 2)))
			(put plinth x (/ +glass_high 2) 0) (put id x up 0 :turn (ifn turn (quat-unity))))
		(list (list (shape (part +nest_kind_ball +vox_mat_crystal (list big))))
			(list (shape (part +nest_kind_box +vox_mat_bottle '(25 33 25) '(0 0 0) :nil :nil :nil 2)) (scene-turn :y 30))
			(list (shape (part +nest_kind_ball +vox_mat_crystal '(60) '(0 0 -50)) (part +nest_kind_ball +vox_mat_crystal '(60) '(0 0 50) +nest_join_both)))
			(list (. scenery :shape (scene-cut +vox_mat_diamond *cut_round*)))
			(list (shape (part +nest_kind_ring +vox_mat_crystal '(24 9))) (scene-turn :x 75))))
	;three alike but for how much each bends, as water does, glass and a diamond, and one that is a mirror
	(each (# (put (shape (part +nest_kind_ball %0 '(18))) (- (* 50 (!)) 100) 18 90)) (list +vox_mat_drop +vox_mat_crystal +vox_mat_diamond))
	(put (shape (part +nest_kind_ball +vox_mat_chrome '(26))) 75 26 90)
	;what is behind the glass is lit by night, and three of a colour each are over it, by day too
	(each (# (scene-lamp scenery +vox_mat_street_lamp 5 (list %0 110 -150))) '(-180 -60 60 180))
	(each (# (scene-lamp scenery %0 5 (list (* 130 (- (!) 1)) 125 45))) (list +vox_mat_lamp_cool +vox_mat_lamp_warm +vox_mat_lamp_rose)))

;a cushion of velvet: half how far it is flat each way, how far its edges are rounded, and how far the
;dome of it goes along and up, all about its middle, which is as high as its edge is round
(defq +cushion_flat 120 +cushion_round 36 +cushion_dome 165 +cushion_up 58 +cushion_mid 37 +cushion_out (+ +cushion_flat +cushion_mid)
	;the stones strewn about: how far apart, how many each way of the middle, how far their
	;places are from even, how big they are, and how far one sinks in velvet
	+strewn_apart 36 +strewn_each 7 +strewn_uneven (n2d 10) +strewn_big 0.3 +strewn_sunk (n2d 1.5)
	;how far a cut stone is from its middle to its furthest corner, and a strewn one
	+cut_wide (n2d 56) +strewn_wide (n2d 17)
	;and how much of that a candle has
	+candle_room 0.35
	;the crown: how far round it is, how high its foot is, and how far out from that stones are strewn; and the table
	+crown_big 60 +crown_foot 88 +crown_clear (n2d 82) +table_big 275)

(defun cushion-top (x z)
	; (cushion-top x z) -> :nil | (at up)
	;the place on the cushion that is over there, or on the table if it is well past its edge, and the way
	;out of it, :nil where a stone would roll off
	(defq far (max (abs x) (abs z)) out (/ (+ (* x x) (* z z)) (const (n2d (* +cushion_dome +cushion_dome)))) up (if (< out +double_1) (* (const (n2d +cushion_up)) (sqrt (- +double_1 out))) +double_0))
	(cond
		((> far (const (n2d (+ +cushion_out 24)))) (list (doubles x +double_0 z) (doubles +double_0 +double_1 +double_0)))
		((> far (const (n2d (- +cushion_flat 4)))) :nil)
		((> up (const (n2d +cushion_mid)))
			(list (doubles x (+ up (const (n2d +cushion_mid))) z)
				(vec-norm (doubles (/ x (const (n2d (* +cushion_dome +cushion_dome)))) (/ up (const (n2d (* +cushion_up +cushion_up)))) (/ z (const (n2d (* +cushion_dome +cushion_dome))))))))
		((list (doubles x (const (n2d (* 2 +cushion_mid))) z) (doubles +double_0 +double_1 +double_0)))))

(defun cushion-over (x z size)
	; (cushion-over x z size) -> num
	;how high the middle of a ball so big is that lies there, on the cushion, on its round edge or on the table by it
	(defq far (max (abs x) (abs z)) round (+ size (const (n2d (+ +cushion_mid 2)))) past (max +double_0 (- far (const (n2d +cushion_flat)))))
	(cond
		((>= past round) size)
		((max (+ (const (n2d +cushion_mid)) (sqrt (- (* round round) (* past past))))
			(if (defq top (cushion-top x z)) (+ (second (first top)) size) +double_0)))))

(defun scene-string (places apart)
	; (scene-string (place ...) num) -> (place ...)
	;as many places as there is room for so far apart, evenly, along a line that ends where it began
	(defq longs (map! (const vec-dist) (list places (rest places))) total (reduce (const +) longs) n (n2i (/ total apart)) apart (/ total (n2d n)) at +double_0 out (list))
	(each! (lambda (from to long)
			(while (< at long)
				(push out (nums-add from (nums-scale (nums-sub to from) (/ at long))))
				(setq at (+ at apart)))
			(setq at (- at long)))
		(list places (rest places) longs))
	;by a hair it may come to its beginning again
	(slice out 0 n))

;a string of pearls: how big they are, and the way it lies, x and z, from its clasp on the table, up over the cushion's
;edge, behind the diamond there and down again
(defq +pearl_big (n2d 4.5) +pearl_steps 24
	*pearls_way* '((0 214) (26 206) (40 184) (34 150) (33 116) (22 88) (0 78) (-22 86) (-33 114) (-36 150) (-41 184) (-26 207) (0 214)))

(defun scene-crown (scenery)
	; (scene-crown scenery)
	;a crown, about its middle, z out of its front: a band with stones let into it, on ermine, four crosses, and between them
	;four points with a pearl to each, two arches of pearls over a cap of velvet, and an orb
	(defq shape (lambda (&rest parts) (. scenery :shape (apply (const nest-shape) parts))) part (const nest-part) gold +vox_mat_gold
		put (lambda (id round out high &rest props)
			;one so far out, that way round, its own z turned to face out, then as it is turned
			(defq a (* (n2d round) (const (/ +double_pi (n2d 180)))) turn (ifn (defq more (find :turn props)) (scene-turn :y round) (quat-mul (scene-turn :y round) (elem-get props (inc more)))))
			(apply (const .) (cat (list scenery :put id (doubles (* (n2d out) (sin a)) (+ (n2d high) (const (n2d +crown_foot))) (* (n2d out) (cos a)))) props (list :turn turn))))
		stone (shape-of-stone *cut_round* scenery) steps (shape-of-stone *cut_steps* scenery) flat (scene-turn :x 90) pearl (shape (part +nest_kind_ball +vox_mat_pearl '(3))))
	(put (shape (part +nest_kind_ring +vox_mat_ermine '(62 7))) 0 0 5)
	(put (. scenery :shape (nest-solid (list (nest-shape (part +nest_kind_rod gold '(62 11)))) (list (nest-shape (part +nest_kind_rod gold '(58 20)))))) 0 0 20)
	(defq bead (shape (part +nest_kind_ring gold '(62 2.2))))
	(put bead 0 0 10) (put bead 0 0 31)
	(put (shape (part +nest_kind_ellipsoid +vox_mat_velvet_red '(56 44 56))) 0 0 26)
	;the band's stones, a diamond at the front
	(each (lambda ((cut stuff big)) (put cut (* 30 (!)) 62 20.5 :turn flat :big big :stuff stuff))
		(list (list stone +vox_mat_diamond 0.3) (list steps +vox_mat_gem_emerald 0.22) (list stone +vox_mat_gem_ruby 0.2) (list steps +vox_mat_gem_sapphire 0.22)
			(list stone +vox_mat_diamond 0.2) (list steps +vox_mat_gem_emerald 0.22) (list stone +vox_mat_gem_ruby 0.26) (list steps +vox_mat_gem_sapphire 0.22)
			(list stone +vox_mat_diamond 0.2) (list steps +vox_mat_gem_emerald 0.22) (list stone +vox_mat_gem_ruby 0.2) (list steps +vox_mat_gem_sapphire 0.22)))
	(defq cross (shape (part +nest_kind_box gold '(4 13 2)) (part +nest_kind_box gold '(11 4 2))) point (shape (part +nest_kind_cone gold '(6 10 1))))
	(each (# (put cross %0 62 44) (put stone %0 64 44 :turn flat :big 0.17 :stuff +vox_mat_diamond)
			(put point (+ %0 45) 60 41) (put pearl (+ %0 45) 60 54 :big 1.5))
		'(0 90 180 270))
	;half a ring each, stood up
	(defq arch (shape (part +nest_kind_ring gold '(59 3)) (part +nest_kind_box gold '(70 8 35) '(0 0 35) +nest_join_cut)))
	(each (# (put arch %0 0 33 :turn flat)
			(each (lambda (deg) (defq a (* (n2d deg) (const (/ +double_pi (n2d 180)))))
				(put pearl (+ %0 90) (* (cos a) (const (n2d 63))) (+ (* (sin a) (const (n2d 63))) (const (n2d 33)))))
				'(38 50 62 74 106 118 130 142)))
		'(0 90))
	(put (shape (part +nest_kind_ball gold '(9))) 0 0 101)
	(put (shape (part +nest_kind_ring gold '(9 1.2))) 0 0 101)
	(put (shape (part +nest_kind_box gold '(2 9 2)) (part +nest_kind_box gold '(7 2 2) '(0 2 0))) 0 0 118)
	(put stone 0 3 120 :turn flat :big 0.09 :stuff +vox_mat_diamond))

(defun scene-gems (scenery)
	; (scene-gems scenery)
	;a crown on a cushion of purple velvet, on a table of pale marble, and cut stones strewn over them, and a string of pearls
	(defq shape (lambda (&rest parts) (. scenery :shape (apply (const nest-shape) parts))) part (const nest-part) gold +vox_mat_gold out +cushion_out flat +cushion_flat
		put (lambda (id x y z &rest props) (apply (const .) (cat (list scenery :put id (scene-at x y z)) props)))
		cuts (list *cut_round* *cut_steps* *cut_square* *cut_three*) shapes (map (# (shape-of-stone %0 scenery)) cuts) lies (map (const scene-lie) cuts)
		pearl (shape (part +nest_kind_ball +vox_mat_pearl (list +pearl_big)))
		string (scene-string (map (lambda ((x z)) (doubles x (cushion-over x z +pearl_big) z)) (curve-through *pearls_way* +pearl_steps)) (* +pearl_big +double_2))
		;where candles stand, and the room each has
		candles '((-210 100) (-165 190) (165 190) (210 100) (210 -110) (-210 -110))
		;the great ones, before the crown and by the cushion: a cut, of what, where, how far round and how big
		great (list (list 0 +vox_mat_diamond 0 108 200 0.55) (list 1 +vox_mat_gem_emerald -62 88 30 0.55) (list 0 +vox_mat_gem_ruby 72 86 80 0.5) (list 2 +vox_mat_gem_sapphire 100 50 250 0.5)
			(list 3 +vox_mat_gem_topaz -100 40 130 0.5) (list 0 +vox_mat_diamond -80 215 60 0.9) (list 3 +vox_mat_gem_aqua 70 212 20 0.8) (list 0 +vox_mat_gem_ruby 0 248 100 0.6) (list 1 +vox_mat_gem_amethyst 222 20 100 0.55))
		lay (lambda (cut stuff x z turned big)
			;one lying where it is, turned so far round, a little way in if that is velvet
			(when (defq top (cushion-top x z))
				(bind '(at up) top)
				(bind '(high turn) (elem-get lies cut))
				(. scenery :put (elem-get shapes cut) (nums-add at (nums-scale up (- (* high (n2d big)) (if (> (second at) +double_0) +strewn_sunk +double_0))))
					:turn (quat-mul (quat-between (const (doubles +double_0 +double_1 +double_0)) up) (quat-mul (scene-turn :y turned) turn)) :big big :stuff stuff))))
	(put (shape (part +nest_kind_rod +vox_mat_stone_white (list +table_big 6) '(0 -6 0))) 0 0 0 :also 1)
	(put (shape (part +nest_kind_ring gold (list +table_big 5) '(0 -5 0))) 0 0 0 :also 1)
	(put (shape (part +nest_kind_box +vox_mat_velvet_purple (list flat 1 flat) '(0 0 0) :nil :nil :nil +cushion_round)
		(part +nest_kind_ellipsoid +vox_mat_velvet_purple (list +cushion_dome +cushion_up +cushion_dome) '(0 0 0) +nest_join_melt 6)) 0 +cushion_mid 0)
	;a cord round its edge, and a tassel to each corner
	(defq cord (shape (part +nest_kind_rod gold (list 3 flat))) bend (shape (part +nest_kind_ring gold (list +cushion_mid 3)))
		tassel (shape (part +nest_kind_ball gold '(6) '(0 35 0)) (part +nest_kind_ring gold '(4 1.5) '(0 29 0)) (part +nest_kind_cone gold '(8 14 3) '(0 15 0))))
	(each (# (put cord 0 +cushion_mid (* %0 out) :turn (scene-turn :z 90)) (put cord (* %0 out) +cushion_mid 0 :turn (scene-turn :x 90))) '(-1 1))
	(each (lambda ((x z)) (put bend (* x flat) +cushion_mid (* z flat)) (put tassel (* x (+ flat 34)) 0 (* z (+ flat 34)))) '((-1 -1) (-1 1) (1 -1) (1 1)))
	(scene-crown scenery)
	(each (lambda ((cut stuff x z turned big)) (lay cut stuff (n2d x) (n2d z) turned big)) great)
	(each (# (. scenery :put pearl %0)) string)
	(. scenery :put (shape (part +nest_kind_ball gold '(5.5))) (first string))
	;then the small, wherever there is room, by the place alone
	(each! (lambda () (defq row (!))
		(each! (lambda ()
			(defq col (!) x (+ (n2d (* col +strewn_apart)) (* (- (scene-chance col row 1) +double_1/2) +strewn_uneven)) z (+ (n2d (* row +strewn_apart)) (* (- (scene-chance col row 2) +double_1/2) +strewn_uneven))
				away (sqrt (+ (* x x) (* z z))) pick (scene-chance col row 3))
			(and (< +crown_clear away (const (n2d (- +table_big 15))))
				(every (lambda ((& & gx gz & big)) (> (vec-length (doubles (- x (n2d gx)) (- z (n2d gz)))) (+ (* (n2d big) +cut_wide) +strewn_wide))) (cat great (map (lambda ((cx cz)) (list :nil :nil cx cz :nil +candle_room)) candles)))
				(every (lambda ((px & pz)) (> (vec-length (doubles (- x px) (- z pz))) (+ +pearl_big +strewn_wide))) string)
				(lay (n2i (* (scene-chance col row 4) (const (n2d 3.99)))) (+ +vox_mat_gem_first (n2i (* (scene-chance col row 5) (const (n2d 7.99))))) x z (n2i (* pick (const (n2d 360)))) +strewn_big)))
			'() (neg +strewn_each) (inc +strewn_each)))
		'() (neg +strewn_each) (inc +strewn_each))
	;candles about its edge, lit by night, each flame clear of its candle, whose shade is the wider the nearer it is
	(defq stick (shape (part +nest_kind_rod gold '(2 14) '(0 18 0)) (part +nest_kind_cone gold '(14 4 3) '(0 4 0)) (part +nest_kind_cone gold '(3 4 7) '(0 34 0))
			(part +nest_kind_rod +vox_mat_plaster '(3.5 9) '(0 47 0)) (part +nest_kind_rod +vox_mat_dark '(0.5 3) '(0 58 0)))
		flame (shape (part +nest_kind_ellipsoid +vox_mat_flame '(2.5 6 2.5))))
	(each (lambda ((x z)) (put stick x 0 z)
			;the flame is of the lamp's own number, by which it comes on
			(defq at (scene-at x 67 z) own (length (get :lamps scenery)))
			(. scenery :lamp at +vox_mat_flame 7 +vox_lamp_reach own) (. scenery :put flame at :own own)) candles)
	(each (lambda ((stuff x y z)) (scene-lamp scenery stuff 5 (list x y z)))
		(list (list +vox_mat_lamp_warm 0 245 105) (list +vox_mat_lamp_cool -125 190 50) (list +vox_mat_lamp_rose 125 190 50) (list +vox_mat_lamp_warm 0 215 -125))))

;all there are, by the keys they are on, 1 the first
(enums +vox_scene 0
	(enum shapes marbles clock castle pillars city garden glass gems))
(defq *scenes* (list
	(list scene-shapes :nil +vox_sky_air (list +shapes_round +shapes_round +shapes_round) '(-256 -256 -256) '(0.6 -0.1 0.8))
	(list scene-marbles Works +vox_sky_air :nil '(150 130 330) '(-0.45 -0.12 -0.9))
	(list scene-clock Clock +vox_sky_air :nil '(-330 190 -400) '(0.62 -0.06 0.78))
	(list scene-castle Castle +vox_sky_air :nil '(250 90 330) '(-0.62 -0.1 -0.78))
	(list scene-pillars :nil +vox_sky_air (list +pillars_round 0 +pillars_round) '(30 60 60) '(0.72 -0.1 0.69))
	(list scene-city Traffic +vox_sky_air (list +city_round 0 +city_round) '(0 150 -420) '(0.12 0.02 0.99))
	(list scene-garden :nil +vox_sky_air (list +garden_round 0 +garden_round) '(70 105 -290) '(-0.24 -0.16 0.96))
	(list scene-glass :nil +vox_sky_air :nil '(0 95 260) '(0 -0.12 -1))
	(list scene-gems :nil +vox_sky_air :nil '(0 215 330) '(0 -0.34 -1))))
