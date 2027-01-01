;assures apps/demos/voxel/scenes lib/nest/stuff lib/nest/lit
(report-header "Voxel: its eye, that is kept out of what is there, and the scenes asked for")
(defq main :nil)
(import "apps/demos/voxel/app_impl.lisp")
(import "././untrue_kit.inc")

(defun vx-near? (a b)
	; (vx-near? a b) -> :t | :nil
	(every (# (< (abs (- %0 %1)) 0.001d)) a b))

(defun vx-world (&rest leaves)
	; (vx-world ((x y z) (x y z)) ...)
	;the app in a world of blocks, half how big each is and where
	(defq scenery (. tumble :scenery))
	(each (lambda ((half at)) (scene-block scenery +vox_mat_rock half at)) leaves)
	(bind '(low high) (. scenery :box))
	(setq world_low low world_high high)
	(. tumble :world scenery :t))

;a floor, and one block on it
(vx-world '((200 10 200) (0 -10 0)) '((10 20 10) (0 20 0)))
(assert-list-eq "a place in a block or near it is not open, and one well off it is" '(:t :t :nil) (map (# (if (solid-at? (apply (const scene-at) %0)) :t :nil)) '((0 20 0) (13 20 0) (40 40 0))))
(assert-list-eq "over the edge of the floor is open, but no further out than it may go" '(:nil :t) (map (# (if (solid-at? (apply (const scene-at) %0)) :t :nil)) '((600 50 0) (1300 50 0))))
(setq eye (scene-at 17 20 0))
(defq vx_went (eye-go (doubles -4d 1d 2d)))
(assert-true "a wall in the way is slid along, not gone into" (and (vx-near? eye (scene-at 17 21 2)) (vx-near? vx_went (doubles 0d 1d 1d))))
(setq eye (scene-at 0 20 0))
(eye-go (doubles 0d 0d 5d))
(assert-true "one that finds itself in one can get out of it" (vx-near? eye (scene-at 0 20 5)))
(setq eye (scene-at 0 20 100))
(assert-list-eq "how far a way is open, no more than is asked" '(90.0 50.0 192.0) (map (# (n2q (open-to (scene-at 0 0 %0) %1))) '(-1 -1 1) (list +ahead 50d +ahead)))

(assert-list-eq "steps, none past the ends" '(0 1 5 5) (map (lambda ((at by)) (step-by *speeds* at by)) '((0 -1) (0 1) (5 1) (4 1))))
(assert-list-eq "a row to each scene, and to each stuff a leaf may be of"
	(list +vox_scene_size +vox_mat_size) (list (length *scenes*) (length *vox_stuffs*)))
(assert-true "each row of what they are is in the place of its own, all of it there"
	(every (# (and (= (first %0) (!)) (= (length %0) +vox_stuff_size))) *vox_stuffs*))
(assert-list-eq "a stuff is its colour, and how it shines over that" '(0x5aa63c 0xb1d4513c 0xffffff)
	(map (# (buf-get (vox-block (vox-colours (list %0))) 0 +type_uint)) '((0 0x5aa63c 0 0 0 0 0) (0 0xd4513c 1 11 0 0 0) (0 0xffffff 0 0 255 16 0))))
(scene-ask +vox_scene_clock)
(assert-list-eq "a scene asked for is the spinner's too, by its key" (list +vox_scene_clock (inc +vox_scene_clock)) (list scene_want (get :value *scene*)))

;a place that is open, high up
(defq vx_from (scene-at 100 100 100))

;left, and come back to: the eye, its turn, the lens and the rest
(setq *config* (scatter (config-default) :place (doubles 1d 2d 3d) :faced (quat-axis-angle (doubles 0d 1d 0d) 0.5d)
	:lens_step 7 :smooth +lit_smooth_all :mirrors 3 :look +vox_look_unoccluded :fly +fly_hand :speed 1))
(view-back)
(assert-list-eq "the eye is where it was left, turned as it was, with its lens, how it is drawn, who flies and how fast" (list :t :t 7 (elem-get *lenses* 7) +vox_look_unoccluded +fly_hand 1)
	(list (vx-near? eye (doubles 1d 2d 3d)) (vx-near? turn (. *config* :find :faced)) lens_step lens look fly speed))
(assert-list-eq "what is smoothed, and how many mirrors are seen each in the last" (list +lit_smooth_all +lit_smooth_all 3) (list smooth (. *smooth* :get_selected) (get :value *mirrors*)))
(setq *config* (scatter (config-default) :lens_step 99 :speed -3))
(view-back)
(scene-ask 99)
(assert-list-eq "a step past the last is the last, a scene too, one before the first the first" (list (dec (length *lenses*)) 0 (dec +vox_scene_size)) (list lens_step speed scene_want))
(setq *config* (config-default))
(view-back)
(assert-true "and with none kept it is nowhere yet, so the scene is entered" (vx-near? eye (doubles 0d 0d 0d)))

(assert-true "its lamp is on till it is put out, then gives no light, and its button says so" (and lamp_on
	(progn (lamp-set :nil) (vx-near? (lamp-light) (doubles 0d 0d 0d))) (not (first (. *lamp* :get_states)))))
(lamp-set :t)
(assert-true "it is brighter by night than by day" (every (const >) (progn (setq night 1d) (lamp-light)) (progn (setq night 0d) (lamp-light))))
;hung out to the right in the open, and held in by a wall
(setq eye vx_from turn (quat-unity) lamp_out 0d)
(assert-list-eq "what the lamp does not do" '() (untrue
	"goes out gently" (vx-near? (lamp-hang 0d) eye)
	"to its place, at the right" (vx-near? (nums-sub (lamp-hang 1d) eye) (doubles +lamp_right 0d 0d))
	"stays, and its shadows, as the eye tilts" (progn (defq vx_level (lamp-hang 0d)) (setq turn (quat-axis-angle (doubles 1d 0d 0d) 0.5d))
		(vx-near? (lamp-hang 0d) vx_level))
	"held in at once by a wall, never in it" (progn (setq eye (scene-at -17 20 0) turn (quat-unity)) (< (first (lamp-hang 0d)) -10d))))

;flown by its own way, and by hand, from a place that is open
(defun vx-flown (by dir keys)
	; (vx-flown by dir keys) -> doubles
	;how far the eye goes in a second, flown so
	(setq fly by stick dir held keys eye vx_from turn (quat-unity)
		spin (doubles 0d 0d 0d) vel (doubles 0d 0d 0d))
	(times 20 (fly-on 0.05d))
	(nums-sub eye vx_from))
(assert-true "it goes on by itself" (< (third (vx-flown +fly_auto :nil (list))) -10d))
(assert-list-eq "by hand it stays till it is told, W is on, the way it faces, S back, D to the right and A to the left" '((0 0 0) (0 0 -1) (0 0 1) (1 0 0) (-1 0 0))
	(map (lambda (keys) (map (# (cond ((> %0 10d) 1) ((< %0 -10d) -1) ((< (abs %0) 0.001d) 0) (:t :part))) (vx-flown +fly_hand :nil keys)))
		(list (list) (list +sc_w) (list +sc_s) (list +sc_d) (list +sc_a))))
;held, a frame is no time at all: it neither goes nor turns, whatever is asked
(vx-flown +fly_hand :nil (list +sc_w))
(defq vx_was eye vx_turn turn stick (list 1d 1d))
(fly-on 0d)
(assert-true "held still" (and (vx-near? eye vx_was) (vx-near? turn vx_turn)))
(defq vx-turned (lambda (x y) (vx-flown +fly_hand (list x y) (list)) (first (eye-ways))))
(assert-list-eq "what the pointer does not do" '() (untrue
	"to the right turn it to the right" (> (first (vx-turned 1d 0d)) 0.5d)
	"and up, up" (> (second (vx-turned 0d 1d)) 0.5d)
	"less so the nearer the lens" (progn (setq lens (/ lens 4d)) (< 0d (second (vx-turned 0d 1d)) 0.5d))))

;leant over and let go of it comes slowly level, from upside down as well,
;but not while it is rolled, nor where there is no level, and a turn to a
;side does not lean it, though it looks up or down
(defun vx-leant (axis by dir keys secs)
	; (vx-leant axis angle dir keys num) -> (lean over)
	;how high its right side is, and its top, so long after it was turned so
	(setq fly +fly_hand stick dir held keys eye vx_from turn (quat-axis-angle axis by) spin (scene-at 0 0 0) vel (scene-at 0 0 0))
	(times (* secs 20) (fly-on 0.05d))
	(map! (const second) (list (eye-ways)) 1 -1))
(defq vx_across (doubles 1d 0d 0d) vx_back (doubles 0d 0d 1d))
(assert-list-eq "what one leant over does not do" '() (untrue
	"leant to a side come partly level in a second" (every (lambda (by) (< 0.5d (abs (first (vx-leant vx_back by :nil (list) 1))) (abs (sin by)))) (list 1d -1d))
	"all of it in twenty, whichever side, and from upside down" (every (lambda (by) (bind '(lean over) (vx-leant vx_back by :nil (list) 20)) (and (< (abs lean) 0.05d) (> over 0.99d)))
		(list 1d -1d 3d -3d +double_pi))
	"go over, rolled by its key" (< (second (vx-leant vx_back 0d :nil (list +sc_left) 1)) 0.5d)
	"stay as it is, looking straight up" (vx-near? (vx-leant vx_across (/ +double_pi 2d) :nil (list) 5) (list 0d 0d))
	"keep from leaning, turned to a side while it looks up or down" (every (lambda ((by way)) (bind '(lean &ignore) (vx-leant vx_across (n2d by) (list (n2d way) 0d) (list) 3)) (< (abs lean) 0.03d))
		'((0.8 1) (0.8 -1) (-0.8 1) (-0.8 -1)))))

;far out of the scene by itself it turns for home and goes there
(setq eye (scene-at 0 40 800) turn (quat-axis-angle (doubles 0d 1d 0d) +double_pi) fly +fly_auto spin (scene-at 0 0 0) vel (scene-at 0 0 0))
(times 200 (fly-on 0.1d))
(assert-true "left to itself far out it comes back" (< (out-by eye) 400d))

(assert-true "each cut of stone lies on a side that it has, not in the air"
	(every (lambda ((block & &rest sides)) (bind '(high &ignore) (scene-lie (cat (list block 0) sides))) (< high (n2d (apply (const max) block))))
		(list *cut_round* *cut_steps* *cut_square* *cut_three* *cut_grown*)))
(assert-list-eq "the scenes that are not entered, or not in the open, or without what is loose in them" '()
	(filter (const identity) (map (lambda ((& loose &ignore))
			(setq scene :nil scene_want (!) eye (scene-at 0 0 0))
			(scene-enter)
			(if (and (= scene (!)) (not (solid-at? eye)) (or (> (. tumble :count) 20) (not loose))) :nil (str "scene " (!))))
		*scenes*)))
;one that goes round along its floor alone: a ball falls to that, and up is out of it
(setq scene_want +vox_scene_pillars)
(scene-enter)
(setq eye (scene-at 512 60 0))
(assert-true "a floor that goes round has a top" (and (= (second world_round) 0d) (= (first (eye-home (scene-at 600 60 0))) -424d) (> (out-by (scene-at 5000 5000 0)) 0d) (= (out-by (scene-at 5000 60 -9000)) 0d)))
;and one that does every way: over its side it is in by the other, and there is no way out of it
(setq scene_want +vox_scene_shapes)
(scene-enter)
(setq eye (nums-scale world_round 0.4375d) fly +fly_hand stick :nil held (list) vel (scene-at 0 0 0) spin (scene-at 0 0 0))
(assert-true "past the side of a scene that goes round it is in by the other, and as far off as is liked not out of it" (and
	(vx-near? (nums-scale world_round -0.4375d) (eye-home (nums-add eye (nums-scale world_round 0.125d))))
	(= (out-by (scene-at 5000 -5000 9000)) 0d)))
(setq eye (apply (const scene-at) (elem-get (elem-get *scenes* scene) +scene_place)))
(defq vx_count (. tumble :count) turn (quat-frame (scene-at 0 1 0) (scene-at 0 0 1)))
(ball-fire)
(assert-eq "a ball is thrown from by the eye" (inc vx_count) (. tumble :count))
