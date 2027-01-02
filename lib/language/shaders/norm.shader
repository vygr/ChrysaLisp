;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; each stream of each token brought to the one size, by all its squares added up,
; and each number of it by a weight
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int from 0)
(definput :int stride 8192)
(definput :int much 0)
(definput :int to 0)
;how many streams each have a size of their own, and what is added to a weight
(definput :int streams 4)
(definput :float plus 1.0)

(defturns work +wide)

(defun place :int (:int i)
	(+ to (* i +wide) (* (/ i streams) +gap)))

(defun had :vec4 (:int i k)
	(work4 (+ from (* (/ i streams) stride) (* (mod i streams) +wide) k)))

(defun term :vec2 (:int i t :vec4 four :int k :vec4 by)
	(vec2 (dot four four) 0.0))

(defun change :vec2 (:int i t :vec2 sum)
	(vec2 (under-root (/ (:x sum) (float +wide))) 0.0))

(defun next :vec4 (:int i t :vec4 four :int k :vec4 by :vec2 size)
	(* four (:x size) (+ (vec4 plus) (halves4 (+ much (/ (+ (* (mod i streams) +wide) k) 2))))))
