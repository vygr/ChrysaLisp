;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; evolution strategies: a model's params bettered by trying them, no
; gradient worked out, for what has none to take, a race say
;
; Each step tries the params moved a little each way, plus and minus, by
; the noise of a seed, (es-trial), so a node given the params and a seed
; makes the same trial as any other and sends back only its score: the
; higher the better. The step then moves the params toward the trials
; that scored higher, (es-step): each pair's noise weighted by how far its
; plus scored above its minus, the scores taken by their ranks so one
; wild score does not run away with it.
;
; Of OpenAI's "Evolution Strategies as a Scalable Alternative to
; Reinforcement Learning", Salimans et al., 2017: antithetic pairs, scores
; by rank, noise of seeds shared.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")

(defun es-noise (params seed)
	; (es-noise params seed) -> vector
	;noise of a seed as many as params, spread 1, of their kind
	(defq out (rnd-normals seed (length params)))
	(if (floats? params) (nums-convert out (floats)) out))

(defun es-trial (params seed sigma sign)
	; (es-trial params seed sigma sign) -> params
	;the params moved by sigma times the noise of a seed, plus with sign 1,
	;minus with -1, a new vector
	(defq noise (es-noise params seed) by (if (> sign 0) sigma (neg sigma)))
	(nums-add params (nums-scale noise (if (floats? params) (n2f by) by) noise) noise))

(defun es-ranks (scores)
	; (es-ranks scores) -> doubles
	;each score as its rank among them all, from -1/2 for the least to 1/2
	;for the most
	(defq n (length scores) order (map! (lambda () (!)) '() 0 n) out (fill (doubles) n +double_0))
	(setq order (sort order (lambda (a b) (if (< (elem-get scores a) (elem-get scores b)) -1 1))))
	(each (lambda (i) (elem-set out i (if (> n 1) (- (/ (n2d (!)) (n2d (dec n))) +double_1/2) +double_0))) order)
	out)

(defun es-step (params trials sigma rate)
	; (es-step params trials sigma rate) -> params
	;the params moved toward the trials that scored higher, in place:
	;trials each (seed plus minus), the scores of its plus and minus
	;trial; each pair's noise by how far apart the ranks of its two
	;scores are, over sigma and twice how many pairs, by rate
	(defq n (length trials) ranks (es-ranks (apply (const doubles) (reduce (lambda (out (& p m)) (push out p m)) trials (list))))
		k (/ rate (* sigma +double_2 (n2d n))))
	(each (lambda ((seed &ignore))
			(defq w (* k (- (elem-get ranks (* 2 (!))) (elem-get ranks (inc (* 2 (!))))))
				noise (es-noise params seed))
			(nums-add params (nums-scale noise (if (floats? params) (n2f w) w) noise) params))
		trials)
	params)
