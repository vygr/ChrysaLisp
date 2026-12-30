(report-header "Voxel's fields: no cell of its halls, its station, its city, its chapel, its castle, its clock, its marbles or its garden is of more than the two colours it can have")

;its shaders are found by the folder as it runs
;stands on the files of apps/demos/voxel .shader
;assures apps/demos/voxel/field

(import "tests/lib/gpu/shaders/shade_kit.inc")
(import "apps/demos/voxel/grid.inc")

;how many colours what is there of a cell is of, 3 for more than its ink and its paper
(defq vf_shader (shader-from-text (cat (shader-text (cat +vox_root "field.shader")) {
(defun colours :int (:vec3 low :int scene)
	(defq one -1 two -1 more 0)
	(for (i 0 512)
		(defq at (+ low (vec3 (float (logand i 7)) (float (logand (>> i 3) 7)) (float (>> i 6))) 0.5))
		(when (< (field at scene) 0.0)
			(defq of (matter at scene))
			(if (and (/= of one) (/= of two))
				(if (< one 0) (setq one of) (if (< two 0) (setq two of) (setq more 1))))))
	(+ (if (< one 0) 0 1) (if (< two 0) 0 1) more))
}))
	vf_colours (shader-vp-func vf_shader 'colours))

(defun vf-row (scene from by n)
	; (vf-row scene from by n) -> ((num cell) ...)
	;how many colours each cell of a row has, so many of them from one on
	(defq out (list) at from)
	(while (>= (-- n) 0)
		(push out (list (vf_colours (apply (const doubles) (map (# (n2d (* %0 +vox_cell))) at)) scene) at))
		(setq at (map (const +) at by)))
	out)

(defun vf-true (msg scene &rest rows)
	; (vf-true msg scene [(from by n) ...])
	;has each of a world's rows anything there, and no cell of more than two colours: those with nothing, and the cells of more
	(defq by_row (map (lambda ((from by n)) (vf-row scene from by n)) rows))
	(assert-list-eq msg '(() ()) (list (filter (const nempty?) (map (# (if (some (# (> (first %0) 0)) %0) '() %1)) by_row rows))
		(map (const second) (filter (# (> (first %0) 2)) (apply (const cat) by_row))))))

;a well is 64 cells across with its middle at 32, its edge 13 from that, the
;pillars are at each 16, and a storey is 32 high with its floor on the second
(each (lambda (level)
		(defq floor_at (+ (* level 32) 1))
		(vf-true (cat "a floor and a well's rim over it, storey " (str (inc level))) +vox_scene_halls
			(list (list 8 floor_at 32) '(1 0 0) 24) (list (list 8 (inc floor_at) 32) '(1 0 0) 24) (list (list 16 floor_at 16) '(1 0 1) 16)
			(list (list 0 floor_at 17) '(1 0 0) 20))
		(vf-true "its rail and posts, and a pillar from its foot to the vault" +vox_scene_halls
			(list (list 19 (+ floor_at 1) 32) '(0 1 0) 7) (list (list 16 (- floor_at 1) 16) '(0 1 0) 32) (list (list 17 (- floor_at 1) 17) '(0 1 0) 32)))
	'(0 1 2))
(vf-true "a pool's edge" +vox_scene_halls (list '(16 0 32) '(1 0 0) 6) (list '(22 0 22) '(1 0 1) 4))
(vf-true "a tower, its foot to its tip, and its light" +vox_scene_halls (list '(0 98 0) '(0 1 0) 30) (list '(2 98 1) '(0 1 0) 30) (list '(3 98 0) '(0 1 0) 30))
(vf-true "a dome of the roof" +vox_scene_halls (list '(4 92 4) '(0 1 0) 10) (list '(2 98 8) '(1 0 0) 14))
;the station's middle is at 64 72 64, its ring and its towers 52 from that, its lower deck 32 under the upper
(vf-true "the station's ring, across it, and along its walls and windows" +vox_scene_station
	(list '(110 72 72) '(1 0 0) 14) (list '(110 68 72) '(1 0 0) 14) (list '(110 76 72) '(1 0 0) 14) (list '(120 72 40) '(0 0 1) 48) (list '(120 75 40) '(0 0 1) 48))
(vf-true "a spoke, where it goes in to the garden and to the ring" +vox_scene_station
	(list '(76 72 67) '(1 0 0) 40) (list '(76 67 64) '(1 0 0) 40) (list '(82 66 64) '(0 1 0) 12) (list '(83 66 67) '(0 1 0) 12))
(vf-true "the garden, its pool, and the dome's foot" +vox_scene_station (list '(44 67 66) '(1 0 0) 40) (list '(44 68 68) '(1 0 0) 40) (list '(44 69 70) '(1 0 0) 40))
(vf-true "the collar the dome stands in, the grass by it, and the frame of a spoke" +vox_scene_station
	(list '(58 67 45) '(1 0 0) 16) (list '(48 67 48) '(1 0 1) 32) (list '(48 69 48) '(1 0 1) 32) (list '(42 70 68) '(1 0 0) 44) (list '(80 64 69) '(0 1 0) 14))
(vf-true "the hall under it, its beds, its floor and its lights" +vox_scene_station
	(list '(44 37 72) '(1 0 0) 40) (list '(44 35 68) '(1 0 0) 40) (list '(72 34 72) '(0 1 0) 14))
(vf-true "the well's wall, from under the garden through the hall down to the hangar" +vox_scene_station (list '(67 28 64) '(0 1 0) 40) (list '(67 30 66) '(0 1 0) 4))
(vf-true "the hangar, and a pad of it" +vox_scene_station (list '(34 13 64) '(1 0 0) 60) (list '(82 13 46) '(0 0 1) 36) (list '(82 4 64) '(0 1 0) 28))
(vf-true "and a tower, its foot to its mast's tip, and its wings" +vox_scene_station
	(list '(116 24 116) '(0 1 0) 100) (list '(120 24 112) '(0 1 0) 64) (list '(94 100 115) '(1 0 0) 24) (list '(115 96 94) '(0 0 1) 24))
;the city's plots are 16 cells, a crossing at 8, a tower's middle at 0, its walls 3 to 5 from that
(vf-true "a street from wall to wall, its pavement, its road and its lamp" +vox_scene_towers
	(list '(0 2 0) '(1 0 0) 32) (list '(0 1 8) '(1 0 0) 32) (list '(5 1 5) '(0 1 0) 9) (list '(8 1 0) '(0 0 1) 32))
(vf-true "towers from their foot to over their roofs, by their corners, their windows and their middles" +vox_scene_towers
	(list '(3 1 2) '(0 1 0) 126) (list '(64 1 1) '(0 1 0) 126) (list '(67 1 3) '(0 1 0) 126) (list '(80 1 1) '(0 1 0) 126) (list '(48 1 48) '(0 1 0) 126))
(vf-true "a floor right through a row of them, and the bridges between" +vox_scene_towers
	(list '(0 30 1) '(1 0 0) 128) (list '(0 41 16) '(1 0 0) 128) (list '(0 20 34) '(1 0 0) 128))
;the chapel's middle is at 64 0 64, its floor on the fifth, its nave's walls 12 from that and its aisles' 24, a bay 16 long
(apply (const vf-true) (cat (list "a chapel, from side to side of it, its floor, its pews, its arches, its windows and its vaults" +vox_scene_chapel)
	(map (# (list (list 36 %0 72) '(1 0 0) 56)) '(4 5 8 12 20 26 30 36 44 48 56))
		(map (# (list (list 36 %0 64) '(1 0 0) 56)) '(12 26 31 36 44 52 60))))
(vf-true "its pillars, foot to vault, and from end to end of an arcade and of an aisle's windows" +vox_scene_chapel
	(list '(76 4 64) '(0 1 0) 70) (list '(77 4 65) '(0 1 0) 70) (list '(76 28 15) '(0 0 1) 100) (list '(89 14 15) '(0 0 1) 100) (list '(88 20 15) '(0 0 1) 100))
(apply (const vf-true) (cat (list "the great window, the altar under it, and the rose" +vox_scene_chapel)
	(map (# (list (list 50 %0 14) '(1 0 0) 28)) '(14 20 27 34 40 46)) (map (# (list (list 50 %0 15) '(1 0 0) 28)) '(5 6 24 44))
		(map (# (list (list 50 %0 113) '(1 0 0) 28)) '(12 34 38 42 46 51))
		(list (list '(50 5 22) '(1 0 0) 28) (list '(50 8 22) '(1 0 0) 28) (list '(50 5 30) '(1 0 0) 28))))
(assert-true "and its steps end at the wall, none of them out on the lawn"
	(every (# (= (first %0) 0)) (vf-row +vox_scene_chapel '(64 6 1) '(0 0 1) 12)))
(vf-true "a tower and its spire, a pier and the buttress from it, and the roofs" +vox_scene_chapel
	(list '(85 4 118) '(0 1 0) 112) (list '(80 4 115) '(0 1 0) 90) (list '(92 4 64) '(0 1 0) 50) (list '(74 48 64) '(1 0 0) 24) (list '(36 50 70) '(1 0 0) 56))
;the middle of the castle, the clock and the machine of marbles is at 64 64, the ground of
;the castle at 12 and of the others at 16, each on an island
(each (lambda ((name scene top))
		(vf-true (cat "the turf of " name " and the earth under it, out to its rim") scene
			(list (list 8 (- top 1) 64) '(1 0 0) 112) (list (list 64 (- top 1) 8) '(0 0 1) 112) (list (list 44 (- top 1) 24) '(1 0 0) 40)))
	(list (list "the castle" +vox_scene_castle 12) (list "the clock" +vox_scene_clock 16) (list "the marbles" +vox_scene_works 16)))
(vf-true "a castle's towers, foot to roof, its gate, and its hall from side to side" +vox_scene_castle
	(list '(39 12 39) '(0 1 0) 40) (list '(89 12 89) '(0 1 0) 40) (list '(50 14 89) '(1 0 0) 28) (list '(40 14 64) '(1 0 0) 48) (list '(52 12 64) '(0 1 0) 40))
(vf-true "a clock's cabinet, its floor, its dial and its top" +vox_scene_clock
	(list '(40 20 64) '(1 0 0) 48) (list '(40 19 64) '(1 0 0) 48) (list '(64 16 42) '(0 1 0) 70) (list '(42 20 42) '(0 1 0) 60) (list '(42 43 42) '(1 0 0) 44))
(vf-true "the hall of marbles, its floor, a wall and its deck" +vox_scene_works
	(list '(24 16 64) '(1 0 0) 80) (list '(24 20 64) '(1 0 0) 80) (list '(28 16 64) '(0 1 0) 40) (list '(64 16 28) '(0 1 0) 40))
;what is of cut stone has a face to each block, never two of them blended: the corner of a tower, its middle as far from both
(bind '(vf_faced vf_smooth vf_manner) (map (# (shader-vp-func (shader-load (cat +vox_root "field.shader")) %0)) '(way-faced way-off manner)))
(defq vf_corner (const (doubles (n2d 290) (n2d 320) (n2d 906))))
(defun vf-square? (way)
	; (vf-square? way) -> :t | :nil
	;is it square to the voxels
	(some! (# (> (abs %0) (const (n2d 0.9995)))) (list way) :nil 0 3))
(assert-list-eq "a block at the corner of a tower is of one of its faces, and smooth it is of both" '(:t :nil)
	(list (vf-square? (vf_faced vf_corner +vox_scene_chapel)) (vf-square? (vf_smooth vf_corner +vox_scene_chapel))))
(assert-list-eq "a buttress and a spire are cut, a window's roll is smooth, and a tower's wall is as its voxels are" (list +vox_is_cut +vox_is_cut +vox_is_smooth 0)
	(map (# (vf_manner (apply (const doubles) (map (const n2d) %0)) +vox_scene_chapel)) '((672 368 512) (680 752 960) (624 296 576) (680 200 968))))
;a rope over the way between two gardens, by a place in one of its strands: over the wall from that is no strand
(defq vf_field (shader-vp-func vf_shader 'field))
(assert-list-eq "the strands of a rope go round one another, the one side of the wall no mirror of the other" '(:t :nil)
	(map (# (< (vf_field (apply (const doubles) (map (const n2d) %0)) +vox_scene_garden) +double_0)) '((9 239 587) (1015 239 587))))
(vf-true "the floor by the feet of the things that stand at its corners" +vox_scene_garden
	(list '(88 15 35) '(1 0 0) 16) (list '(88 15 27) '(1 0 0) 12) (list '(24 15 92) '(1 0 0) 16) (list '(24 15 35) '(1 0 0) 16))
;the garden's middle is at 64 30 64, its floor at 15, and its things 43 out from that, their middles at 30
(vf-true "the garden's pool, its rim and its floor, and a thing's foot" +vox_scene_garden
	(list '(38 13 64) '(1 0 0) 60) (list '(38 14 64) '(1 0 0) 70) (list '(38 15 64) '(1 0 0) 74) (list '(107 14 64) '(0 1 0) 8))
(vf-true "its knot, and each of the things" +vox_scene_garden (list '(40 44 64) '(1 0 0) 48)
	(list '(98 30 62) '(1 0 0) 18) (list '(86 30 94) '(1 0 0) 18) (list '(56 30 107) '(1 0 0) 18) (list '(26 30 94) '(1 0 0) 18)
	(list '(13 30 64) '(1 0 0) 18) (list '(26 30 34) '(1 0 0) 18) (list '(56 26 21) '(1 0 0) 18) (list '(86 30 34) '(1 0 0) 18))
