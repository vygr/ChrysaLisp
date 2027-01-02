(import "./parts.shader")

(definput :int tokens 1)
;the rows' parts, the values, the queries and the keys, and how much is let go of
(definput :int from 0)
(definput :int parts 1)
(definput :int values 0)
(definput :int units 0)
(definput :int rate 0)
(definput :int lean 0)
(definput :int kept 0)
(definput :int to 0)

(defturns state +head work)

(defun place :int (:int i)
	(+ kept (* i +head)))

(defun turns :int (:int i)
	tokens)

(defun unit-at :int (:int i t)
	;the query of a token for a column, and +keys_wide on its key
	(+ units (* t +heads_wide) (* (/ i (* 2 +head)) +head)))

(defun by :vec4 (:int i t k)
	;the key of each token, and after the last nothing
	(defq out (vec4 0.0))
	(if (< t tokens) (setq out (work4 (+ (unit-at i t) +keys_wide k))))
	out)

(defun term :vec2 (:int i t :vec4 four :int k :vec4 key)
	;what the token before finds in the column, and what the next one's key does
	(vec2 (if (> t 0) (dot four (work4 (+ (unit-at i (- t 1)) k))) 0.0) (dot four key)))

(defun change :vec2 (:int i t :vec2 sum)
	;how much of the column is kept, and how much of the token's key goes to it
	(defq head (/ i +head) rows (+ from (* t +delta_rows parts))
		a (+ (parts-sum (+ rows (* (+ +delta_forget head) parts)) parts) (half lean head))
		soft (if (> a 0.0) (+ a (log (+ 1.0 (exp (- a))))) (log (+ 1.0 (exp a))))
		keep (exp (- (* (exp (half rate head)) soft)))
		much (sigmoid (parts-sum (+ rows (* (+ +delta_write head) parts)) parts)))
	(vec2 keep (* much (- (elem-get work (+ values (* t +streams_wide) +heads_wide i)) (* (:y sum) keep)))))

(defun next :vec4 (:int i t :vec4 four :int k :vec4 key :vec2 much)
	(+ (* (:x much) four) (* (:y much) key)))

(defun tell :int (:int i t)
	(if (> t 0) (+ to (* (- t 1) +heads_wide) i) -1))
