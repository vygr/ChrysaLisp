;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What is heard of Voxel's loose things: the knock of one by what it is of,
; as loud as it was hard and near, the bigger the lower, from its side of
; the view. What knocked, and how hard, is ./tumble.inc's to say, and an
; app plays the loudest few of them every so often, (heard-knocks).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/lit_names.inc")
(import "lib/nest/names.inc")
(import "lib/consts/numbers.inc")
(import "lib/math/random.inc")
(import "service/audio/app.inc")

;module
(env-push)

;its recordings, of media/sounds/, by what is struck
(defq *heard_files* '((:stone "knocks/granite" "knocks/brick") (:wood "knocks/wood") (:metal "knocks/tin") (:tile "knocks/china") (:glass "knocks/ice"))
	;what each of the materials that a loose thing is of sounds as, by its number; all else is stone
	*heard_as* (list
		(list :metal +vox_mat_gold +vox_mat_chrome +vox_mat_copper +vox_mat_brass)
		(list :wood +vox_mat_walnut +vox_mat_walnut_up +vox_mat_oak +vox_mat_lacquer)
		(list :tile +vox_mat_domino_red +vox_mat_domino_copper +vox_mat_domino_gold +vox_mat_domino_jade +vox_mat_domino_blue +vox_mat_domino_plum)
		(list :glass +vox_mat_pane +vox_mat_ruby +vox_mat_sapphire +vox_mat_emerald +vox_mat_amber +vox_mat_violet +vox_mat_opal))
	;how far off one is half as loud, how hard one is that is as loud as any, and the least
	;loud that is worth a voice
	+heard_half (n2d 220) +heard_hard (n2d 260) +heard_least (n2d 0.03)
	;the most there are each time, the loudest of them, and how often that is, seconds: a
	;wall that comes down has a hundred knocks a frame, and is heard as well by a few
	+heard_most 3 +heard_every (n2d 0.04)
	;how big one is that sounds as it was recorded, and how far up and down from that one goes
	+heard_big (n2d 8) +heard_low (n2d 0.55) +heard_high (n2d 1.8)
	;how unlike two of the same are, of how high they sound
	+heard_unlike (n2d 0.16))

(defun heard-kind (stuff)
	; (heard-kind stuff) -> :stone | :metal | :wood | :tile | :glass
	;what a material sounds as
	(ifn (some (lambda ((kind &rest stuffs)) (if (find stuff stuffs) kind)) *heard_as*) :stone))

(defun heard-stuff (shape)
	; (heard-stuff shape) -> num
	;what a shape is of, by its first part, none for a solid
	(if (> (elem-get shape +nest_shape_parts) +float_0) (n2i (elem-get shape (+ +nest_shape_size +nest_part_stuff))) +vox_mat_none))

(defun heard-pitch (big)
	; (heard-pitch big) -> double
	;how high one so big sounds, of its recording
	(max +heard_low (min +heard_high (sqrt (/ +heard_big (max big +double_1))))))

(defun heard-knocks (knocks eye right)
	; (heard-knocks ((hard at kind big) ...) eye right) -> ((kind loud side pitch) ...)
	;what is heard of what knocked by an eye there, right its right: the loudest few, the
	;loudest first
	(defq out (filter (# (>= (second %0) +heard_least)) (map (lambda ((hard at kind big))
			(bind '(near side) (sfx-heard (nums-sub at eye) right +heard_half))
			(list kind (* near (min +double_1 (/ hard +heard_hard))) side (heard-pitch big))) knocks)))
	(setq out (sort out (# (cond ((> (second %0) (second %1)) -1) ((< (second %0) (second %1)) 1) (0)))))
	(slice out 0 (min +heard_most (length out))))

(defun heard-play (sounds heard)
	; (heard-play sounds ((kind loud side pitch) ...))
	;all of those played, no two of them quite alike
	(each (lambda ((kind loud side pitch)) (. sounds :play kind :volume loud :pan side :pitch (* pitch (+ +double_1 (* +heard_unlike (- (rnd-unit) +double_1/2)))))) heard))

;module
(export-symbols '(heard-kind heard-stuff heard-pitch heard-knocks heard-play))
(export-symbols '(*heard_files* *heard_as* +heard_most +heard_every))
(env-pop)
