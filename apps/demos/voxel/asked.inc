;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what Voxel asks of the child that carves its worlds, ./child.lisp, and is
; answered. The kernels take a while to build, the first time a machine has them
; most of all, and a world a while to carve, and the window is to go on all
; the while, the last world still flown through.
;
; A world is a lot of memory, so it is not sent: the answer is the key and
; the size of each part of it, that both then have. The child is the one that
; made them, so what draws can find them by their keys as long as it is
; there: it is asked to stay, each +carve_stay.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "./grid.inc")

;a world, num a +vox_scene; to stay, num the one on show, that it is to keep,
;and the answer has a num of +vox_scene_size if it has it not; or that a kernel is tried, num
;which of the vox_makers it is of: the first time a machine has them each
;takes seconds, so others do that side by side as the one that carves comes to them
(enums +carve_want 0
	(enum world stay kernel))
(structure +carve_ask +job_size
	(uint want num))
;and which it was, and where each part of it is, a +carve_key to each, and
;there are none if no GPU here can make it
(structure +carve_told +job_reply_size
	(uint want num)
	(offset parts))
(structure +carve_part 0
	(long key bytes))

;how many try the kernels beside it; how often the child is asked to stay, how
;long it does unasked, and how
;long a world is waited for, a kernel of it tried for a minute at the most
(defq +carve_tries 4 +carve_stay (* 5 +second) +carve_idle (* 30 +second) +carve_patience (* 180 +second))

(defun carve-ask (want num)
	; (carve-ask want num) -> job
	(setf-> (str-alloc +carve_ask_size) (+carve_ask_want want) (+carve_ask_num num)))

(defun carve-told (want num world)
	; (carve-told want num :nil | world) -> reply
	;the answer to that, its key for the child to put in
	(apply (const cat) (cat
			(list (setf-> (str-alloc +carve_told_parts) (+carve_told_want want) (+carve_told_num num)))
			(if world (map! (lambda (part)
						(setf-> (str-alloc +carve_part_size)
							(+carve_part_key (if (= (!) +vox_part_lamps) (canvas-key part) (buf-key part)))
							(+carve_part_bytes (if (= (!) +vox_part_lamps) 0 (buf-size part)))))
					(list world) +vox_part_lamps +vox_part_gen) '()))))

(defun carve-world (msg gen)
	; (carve-world msg gen) -> :nil | world
	;the world of an answer, a +vox_part each, that many made before it.
	;:nil if there is none, or a part can not be had
	(defq parts (map (lambda (part)
			(defq key (getf part +carve_part_key))
			(cond
				((/= (!) +vox_part_lamps) (buf (getf part +carve_part_bytes) key))
				((defq canvas (canvas-shared +vox_lamps_wide +vox_lamps 1 key)) (def canvas :picture_gen gen) canvas)))
		(partition (slice msg +carve_told_parts -1) +carve_part_size)))
	(and (= (length parts) +vox_part_gen) (every (const identity) parts) (cat parts (list gen))))
