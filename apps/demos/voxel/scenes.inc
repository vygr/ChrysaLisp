;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, its scenes: of each what stands still, leaves put here and there,
; lib/nest/scenery.inc, about the middle of its floor, the top of that at 0;
; and what is loose in it, a set of things that stand themselves up again,
; ./stander.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./clock.inc")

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

;all there are, by the keys they are on, 1 the first
(enums +vox_scene 0
	(enum castle marbles clock shapes pillars))
(defq *scenes* (list
	(list scene-castle Castle +vox_sky_air :nil '(250 90 330) '(-0.62 -0.1 -0.78))
	(list scene-marbles Works +vox_sky_air :nil '(150 130 330) '(-0.45 -0.12 -0.9))
	(list scene-clock Clock +vox_sky_air :nil '(-330 190 -400) '(0.62 -0.06 0.78))
	(list scene-shapes :nil +vox_sky_air (list +shapes_round +shapes_round +shapes_round) '(-256 -256 -256) '(0.6 -0.1 0.8))
	(list scene-pillars :nil +vox_sky_air (list +pillars_round 0 +pillars_round) '(30 60 60) '(0.72 -0.1 0.69))))
