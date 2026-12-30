(report-header "Voxel: its eye, which goes round the cube, and the worlds asked for")
(defq main :nil)
(import "apps/demos/voxel/app_impl.lisp")

(defun vx-near? (a b)
	; (vx-near? a b) -> :t | :nil
	(every (# (< (abs (- %0 %1)) (const (n2d 0.001)))) a b))

;an empty world, and then one of the one voxel
(setq world (vox-world))
(assert-true "a new world has nothing in it" (not (vox-solid? world 1 2 3)))
(elem-set world +vox_part_pool (vox-ints (* 2 +vox_ints)))
(enum-bind +vox_part world tree pool)
(defun vx-cell (paper ink)
	; (vx-cell paper ink)
	;the first cell has something in its first block, its voxels and inks kept
	(buf-set tree 0 +type_uint (+ paper (<< 1 +vox_blocks_at) (<< ink +vox_ink_at)))
	(buf-set tree +int_size +type_uint (+ +vox_has_voxels +vox_has_inks)))
(vx-cell +vox_mat_none +vox_mat_none)
(buf-set pool 0 +type_uint 1)
(assert-true "a voxel of no colour is seen through" (not (vox-solid? world 0 0 0)))
(vx-cell +vox_mat_none +vox_mat_red)
(assert-true "nor is one of paper there if only the ink has a colour" (not (vox-solid? world 0 0 0)))
(buf-set pool (* +vox_ints +int_size) +type_uint 1)
(assert-true "one of ink is" (vox-solid? world 0 0 0))
(vx-cell +vox_mat_red +vox_mat_none)
(assert-true "and is not if only the paper has" (not (vox-solid? world 0 0 0)))
(buf-set pool (* +vox_ints +int_size) +type_uint 0)
(assert-true "the lowest bit of the first int is the first voxel" (vox-solid? world 0 0 0))
(assert-true "and it alone" (notany (# (vox-solid? world (first %0) (second %0) (third %0))) '((1 0 0) (0 1 0) (0 0 1) (1023 0 0))))
(assert-true "the cube goes round, any way" (and (vox-solid? world +vox_side 0 0) (vox-solid? world 0 (neg +vox_side) 0) (vox-solid? world 0 0 (* 2 +vox_side))))
(buf-set tree +int_size +type_uint 0)
(assert-true "a cell that keeps no voxels is full of its paper" (every (# (vox-solid? world %0 %0 %0)) '(0 3 7)))
(buf-set tree +int_size +type_uint (+ +vox_has_voxels +vox_has_inks))

(assert-list-eq "the voxel a number is in, below 0 as well" '(0 1 -1 -1 -2) (map (const voxel-of) (list +double_1/2 +double_1 (neg +double_1/2) +double_-1 (const (n2d -1.5)))))

;the eye out by one face is in by the other
(setq eye (doubles (const (n2d 1023)) +double_4 +double_10))
(eye-go (doubles +double_2 +double_-10 +double_1))
(assert-true "the eye goes round the cube" (vx-near? eye (doubles +double_1 (const (n2d 1018)) (const (n2d 11)))))
;and is kept from a wall, here 4 by 4, the ways along it gone all the same
(buf-set pool 0 +type_uint 0xffff)
(setq eye (doubles +double_1/2 +double_1/2 (const (n2d -6.5))))
(defq vx_went (eye-go (doubles +double_1 +double_1 +double_2)))
(assert-true "a wall in the way is slid along, not gone into" (vx-near? eye (doubles (const (n2d 1.5)) (const (n2d 1.5)) (const (n2d 1017.5)))))
(assert-true "and which way it could not go is said" (vx-near? vx_went (doubles +double_1 +double_1 +double_0)))

(assert-list-eq "steps, none past the ends" '(0 1 5 5) (map (lambda ((at by)) (step-by *speeds* at by)) '((0 -1) (0 1) (5 1) (4 1))))
(assert-list-eq "a place to enter each world, and a stuff for all it may be of"
	(list +vox_scene_size +vox_mat_size) (list (length *entries*) (length *vox_stuffs*)))
(assert-true "each row of what they are is in the place of its own, all of it there"
	(every (# (and (= (first %0) (!)) (= (length %0) +vox_stuff_size))) *vox_stuffs*))
(assert-list-eq "a stuff is its colour, and how it shines over that" '(0x5aa63c 0xb1d4513c 0xffffff)
	(map (# (buf-get (vox-block (vox-colours (list %0))) 0 +type_uint)) '((0 0x5aa63c 0 0 0 0 0) (0 0xd4513c 1 11 0 0 0) (0 0xffffff 0 0 255 16 0))))
(scene-ask +vox_scene_garden)
(assert-eq "the last world is 0, as its key is" 0 (get :value *scene*))
(scene-ask +vox_scene_shapes)
(assert-list-eq "a world asked for is the spinner's too" (list +vox_scene_shapes (inc +vox_scene_shapes)) (list scene_want (get :value *scene*)))

;a place that is open
(defq vx_from (nums-scale (const (doubles +double_1 +double_1 +double_1)) (const (n2d 100))))

;left, and come back to: the eye, its turn, the lens and the rest
(setq *config* (scatter (config-default) :eye (doubles +double_1 +double_2 +double_3) :turn (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_1/2)
	:lens_step 7 :look +vox_look_steps :fly +fly_hand :speed 1))
(view-back)
(assert-true "the eye is where it was left" (vx-near? eye (doubles +double_1 +double_2 +double_3)))
(assert-true "turned as it was" (vx-near? turn (. *config* :find :turn)))
(assert-list-eq "its lens, how it is drawn, who flies and how fast" (list 7 (elem-get *lenses* 7) +vox_look_steps +fly_hand 1) (list lens_step lens look fly speed))
(setq *config* (scatter (config-default) :lens_step 99 :speed -3))
(view-back)
(assert-list-eq "a step past the last is the last, one before the first the first" (list (dec (length *lenses*)) 0) (list lens_step speed))
(scene-ask 99)
(assert-eq "and so is a world" (dec +vox_scene_size) scene_want)
(setq *config* (config-default))
(view-back)
(assert-true "and with none kept it is nowhere yet, so the world is entered" (vx-near? eye (doubles +double_0 +double_0 +double_0)))

(assert-true "its lamp is on till it is put out" lamp_on)
(lamp-set :nil)
(assert-true "out, it gives no light, and its button says so" (and (vx-near? (lamp-light) (doubles +double_0 +double_0 +double_0)) (not (first (. *lamp* :get_states)))))
(lamp-set :t)
(setq night +double_1)
(defq vx_night (lamp-light))
(setq night +double_0)
(assert-true "it is brighter by night than by day" (every (const >) vx_night (lamp-light)))
;hung out to the right in the open, and held in by a wall: the
;block of voxels at 0 0 0 is 4 by 4 by 1
(setq eye vx_from turn (quat-unity) lamp_out +double_0)
(assert-true "it goes out gently" (vx-near? (lamp-hang +double_0) eye))
(assert-true "to its place, at the right" (vx-near? (nums-sub (lamp-hang +double_1) eye) (doubles +lamp_right +double_0 +double_0)))
(defq vx_level (lamp-hang +double_0))
(setq turn (quat-axis-angle (doubles +double_1 +double_0 +double_0) +double_1/2))
(assert-true "tilting the eye does not move it, nor its shadows" (vx-near? (lamp-hang +double_0) vx_level))
(setq eye (doubles +double_-7 +double_2 +double_1/2) turn (quat-unity))
(assert-true "a wall there holds it in at once" (< (first (nums-sub (lamp-hang +double_0) eye)) +lamp_right))
(assert-true "and it is never in one" (not (solid-at? (lamp-hang +double_0))))

;flown by its own way, and by hand, from a place that is open
(defun vx-flown (by dir keys)
	; (vx-flown by dir keys) -> doubles
	;how far the eye goes in a second, flown so
	(setq fly by stick dir held keys eye vx_from turn (quat-unity)
		spin (doubles +double_0 +double_0 +double_0) vel (doubles +double_0 +double_0 +double_0))
	(times 20 (fly-on +double_1/20))
	(nums-sub eye vx_from))
(assert-true "it goes on by itself" (< (third (vx-flown +fly_auto :nil (list))) +double_-10))
(assert-true "by hand it stays till it is told" (vx-near? (vx-flown +fly_hand :nil (list)) (doubles +double_0 +double_0 +double_0)))
(bind '(vx_x vx_y vx_z) (vx-flown +fly_hand :nil (list +sc_w)))
(assert-true "W is on, the way it faces" (and (vx-near? (list vx_x vx_y) (list +double_0 +double_0)) (< vx_z +double_-10)))
(assert-true "S is back" (> (third (vx-flown +fly_hand :nil (list +sc_s))) +double_10))
(assert-true "D is to the right" (> (first (vx-flown +fly_hand :nil (list +sc_d))) +double_10))
(assert-true "A is to the left" (< (first (vx-flown +fly_hand :nil (list +sc_a))) +double_-10))
;held, a frame is no time at all: it neither goes nor turns, whatever is asked
(vx-flown +fly_hand :nil (list +sc_w))
(defq vx_was eye vx_turn turn stick (list +double_1 +double_1))
(fly-on +double_0)
(assert-true "held still" (and (vx-near? eye vx_was) (vx-near? turn vx_turn)))
(vx-flown +fly_hand (list +double_1 +double_0) (list))
(assert-true "the pointer to the right turns it to the right" (> (first (first (eye-ways))) +double_1/2))
(vx-flown +fly_hand (list +double_0 +double_1) (list))
(assert-true "and up, up" (> (second (first (eye-ways))) +double_1/2))
(setq lens (/ lens +double_4))
(vx-flown +fly_hand (list +double_0 +double_1) (list))
(assert-true "less so the nearer the lens" (< +double_0 (second (first (eye-ways))) +double_1/2))

;a world that ends may be gone out of by the walls it ends at, and any other goes round
(defun vx-at (at)
	(apply (const doubles) (map (const n2d) at)))
(defq scene_was scene vx_over (map (const vx-at) '((1030 40 40) (40 1030 40) (40 40 1030))))
(defun vx-out (of)
	(setq scene of)
	(map (# (n2i (out-by %0))) vx_over))
(assert-list-eq "the shapes go round every way" '(0 0 0) (vx-out +vox_scene_shapes))
(assert-list-eq "halls end only up and down" '(0 6 0) (vx-out +vox_scene_halls))
(assert-list-eq "and a station every way" '(6 6 6) (vx-out +vox_scene_station))
(assert-list-eq "there is nothing there, but no further out than it may go" '(0 0 1 1)
	(map (# (if (solid-at? (vx-at %0)) 1 0)) '((1030 512 512) (512 -900 512) (512 512 4000) (-3000 512 512))))

;out of the station, as long as it is not cut out, it turns for home and goes there, and does not go round it
(setq eye (vx-at '(512 512 1400)))
(assert-list-eq "from out of a station it goes on, and not to its side" (list +double_0 +double_0 (elem-get *speeds* speed)) (second (home-asked)))

;any of them cut out, and looked at from out of it
(setq scene +vox_scene_shapes)
(box-turn :t)
(assert-list-eq "it ends every way then, with its own air about it, and its button says so" '(6 6 6 :nil :t) (cat (vx-out +vox_scene_shapes) (list (in-space?) (first (. *box* :get_states)))))
(defq vx_middle (vx-at '(512 512 512)))
(assert-true "the eye is out of it, and looks at its middle"
	(and (> (out-by eye) +double_0) (> (nums-dot (first (eye-ways)) (vec-norm (nums-sub vx_middle eye))) (const (n2d 0.99)))))
(defq vx_first eye)
(times 100 (fly-on +double_1/10))
(assert-true "and by itself goes round it, as far off, still looking" (and (> (vec-length (nums-sub eye vx_first)) (const (n2d 200)))
	(< (abs (- (vec-length (nums-sub eye vx_middle)) +orbit)) (const (n2d 200))) (> (nums-dot (first (eye-ways)) (vec-norm (nums-sub vx_middle eye))) (const (n2d 0.9)))))

;voxels that are not as big each way: 2 across to 4 up and 6 deep, the least of them 1
(size-set '(2 4 6))
(assert-true "how big one is, to the least, and how many there are to 1" (and (vx-near? voxel_size (vx-at '(1 2 3)))
	(vx-near? (nums-mul voxel_size to_voxels) (vx-at '(1 1 1))) (= voxel_most +double_3)))
(world-enter)
(assert-true "one cut out is still looked at from as far off, by the most of it, and its middle looked at"
	(progn (defq vx_off (nums-mul (nums-sub vx_middle eye) voxel_size))
		(and (< (abs (- (vec-length vx_off) (* +orbit +double_3))) +double_1) (> (nums-dot (first (eye-ways)) (vec-norm vx_off)) (const (n2d 0.99))))))
(assert-true "no further out than it may go" (and (> (out-by eye) +double_0) (not (solid-at? eye))))
(assert-true "a ball thrown at it from there comes into it by its near side, and past it none is" (and (every (# (<= +double_0 %0 +side)) (ball-from (nums-mul (first (eye-ways)) to_voxels)))
	(not (ball-from (nums-mul (first (eye-ways)) (nums-scale to_voxels +double_-1))))))
(defq vx_was vx_from vx_from eye vx_deep (third (vx-flown +fly_hand :nil (list +sc_w))))
(size-set '(1 1 1))
(assert-true "and as fast is a third of the voxels, where they are three deep"
	(< (abs (- (* vx_deep +double_3) (third (vx-flown +fly_hand :nil (list +sc_w))))) +double_1/10))
(setq vx_from vx_was)
(box-turn :nil)
(assert-list-eq "put back, it goes round again, and the eye is in it" '(0 0 0 0) (push (vx-out +vox_scene_shapes) (n2i (out-by eye))))
(assert-true "and one is thrown from by the eye" (< (abs (- (vec-dist (ball-from (first (eye-ways))) eye) +fire_ahead)) +double_1/10))
(setq scene scene_was)
