;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the pieces of text say added to the streams, and what those of the last
; few tokens do together. An index for each number, which goes through the
; tokens, and keeps the last of them for those to come
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./parts.shader")

(definput :int tokens 1)
(definput :int from 0)
(definput :int plain 0)
(definput :int taps 0)
(definput :int kept 0)
(definput :int to 0)

(defun was :float (:int c t)
	(if (< t 0) (elem-get state (+ kept (* c +piece_back) +piece_back t)) (elem-get work (+ from (* t +streams_apart) c))))

(defun main :void (:int i)
	(for (t 0 +tokens_most)
		(when (>= t tokens) (break))
		(defq sum 0.0 at (+ (* t +streams_wide) i))
		(for (k 0 4) (setq sum (+ sum (* (half taps (+ (* i 4) k)) (was i (+ (- t +piece_back) (* k +piece_step)))))))
		(elem-set work (+ to at) (+ (elem-get work (+ to at)) (elem-get work (+ plain at)) (silu sum))))
	(for (k 0 +piece_back)
		(elem-set state (+ kept (* i +piece_back) k) (was i (+ (- tokens +piece_back) k)))))
