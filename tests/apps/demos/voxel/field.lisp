(report-header "Voxel's fields: no cell of its halls, its station or its city is of more than the two colours it can have")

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
