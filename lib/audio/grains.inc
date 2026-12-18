;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Grains of a recording played through a stream of the audio service: each
; a section of it from where it is said, as loud as said, from a side,
; risen over its attack, held, and dying away over its release, so many
; sounds are made of one long recording, rubble falling, tracks running, and
; no two the same. A section runs round from the end of the recording to
; its start, as long as it is said, so a recording cut to loop without a
; click gives one from anywhere in it, of any length. All those sounding at once are summed into the one
; stream, stereo, written ahead of what is heard a frame at a time,
; (audio-stream-need), and it is let run dry when none sound; the sum held
; to what a 16 bit sample holds. Each piece of
; a grain is eased by (audio-ramp) from its envelope at its first sample to
; its envelope at the next piece's, split where the envelope turns, so it
; is the envelope to the sample with no step, no click.
;
;	(Grains file rate peak) -> grains
;	(. grains :seconds) -> seconds
;	(. grains :play start length attack release gain pan) -> grains
;	(. grains :mix count) -> floats
;	(. grains :feed) -> grains
;	(. grains :close)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "service/audio/app.inc")
(import "./wav.inc")

;0 1 0 1 1 2 1 2 ..., as long as the longest piece made stereo yet,
;(grains-stereo)
(defq grains_pairs (nums))

;module
(env-push)

;how many sound at once at the most, the oldest let go of for a new one;
;the loudest a sample of the sum is, a 16 bit sample's
(defq +grains_most 16 +grains_loudest (n2f 32767))

(defun grains-gain (at b e attack release)
	; (grains-gain at b e attack release) -> gain
	;a grain's envelope at a sample: risen from b over attack, dying away to
	;e over release, 1 between
	(* (if (and (> attack 0) (< (- at b) attack)) (/ (n2d (- at b)) (n2d attack)) +double_1)
		(if (and (> release 0) (< (- e at) release)) (/ (n2d (- e at)) (n2d release)) +double_1)))

(defun grains-stereo (mono left right)
	; (grains-stereo mono left right) -> stereo
	;a piece as loud as left on the left and right on the right, each
	;sample once for each side in turn
	(defq n (length mono))
	(if (< (length grains_pairs) (* n 4))
		(reduce! (# (push %0 (!) (inc (!)) (!) (inc (!)))) '() grains_pairs (/ (length grains_pairs) 4) n))
	(splice (nums-scale mono (n2f left)) (nums-scale mono (n2f right)) (slice grains_pairs 0 (* n 4))))

(defclass Grains (file rate peak) :nil
	; (Grains file rate peak) -> grains
	;the grains of a recording, 16 bit mono at rate, made as loud as peak
	;at the most; one of no recording, not there or not that, is silent,
	;(:play) making none
	(def this :pcm (wav-load file rate peak) :rate rate :stream :nil :grains (list) :fed (pii-time))

	(defmethod :seconds ()
		; (. grains :seconds) -> seconds
		;how long the recording is
		(/ (n2d (length (ifn (get :pcm this) '()))) (n2d (get :rate this))))

	(defmethod :play (start length attack release gain pan)
		; (. grains :play start length attack release gain pan) -> grains
		;a grain: the section of the recording from start, seconds, as long
		;as length, round from its end to its start, risen over attack and
		;dying away over release, as loud as gain, from pan, -1 the left to
		;1 the right, as loud either side together whatever it is
		(when (and (defq pcm (get :pcm this)) (> (defq n (length pcm)) 0))
			(defq rate (n2d (get :rate this))
				samples (# (max 0 (n2i (floor (+ (* %0 rate) +double_1/2)))))
				b (% (samples start) n) e (+ b (samples length))
				turn (* (+ (max +double_-1 (min +double_1 pan)) +double_1) (const (/ +double_pi +double_4)))
				grains (get :grains this))
			(when (> e b)
				(if (>= (length grains) +grains_most) (setq grains (slice grains 1 -1)))
				(def this :grains (push grains (list b b e (min (- e b) (samples attack)) (min (- e b) (samples release))
					(* gain (cos turn)) (* gain (sin turn)))))))
		this)

	(defmethod :mix (count)
		; (. grains :mix count) -> floats
		;the next count frames of the grains sounding, summed, stereo, each
		;sample of the left then the right, held to what a 16 bit sample
		;holds; those that have ended let go of
		(defq pcm (get :pcm this) n (length pcm) grains (get :grains this) out (fill (floats) (* count 2) +float_0))
		(each (lambda (grain)
				(bind '(at b e attack release left right) grain)
				(defq k (min count (- e at)) mono (list) i at)
				;the piece in pieces, each from i to where the envelope next
				;turns, its attack over or its release begun, the recording
				;ends and runs round to its start, or the piece ends
				(while (< i (+ at k))
					(defq j (+ at k) round (* (inc (/ i n)) n) from (% i n))
					(if (< i (+ b attack) j) (setq j (+ b attack)))
					(if (< i (- e release) j) (setq j (- e release)))
					(if (< i round j) (setq j round))
					(push mono (audio-ramp (slice pcm from (+ from (- j i))) (grains-gain i b e attack release) (grains-gain j b e attack release)))
					(setq i j))
				(defq both (grains-stereo (apply (const cat) mono) left right))
				(setq out (if (< k count)
					(cat (nums-add (slice out 0 (* k 2)) both) (slice out (* k 2) -1))
					(nums-add out both)))
				(elem-set grain 0 (+ at k)))
			grains)
		(def this :grains (filter (# (< (first %0) (third %0))) grains))
		;so many at once do not wrap round
		(nums-min (nums-max out (fill (floats) (length out) (neg +grains_loudest)))
			(fill (floats) (length out) +grains_loudest)))

	(defmethod :feed ()
		; (. grains :feed) -> grains
		;the grains sounding written to the stream ahead of what is heard,
		;(:mix); the stream opened when there are any, and again if it was
		;lost, closed by the service when none have sounded a while
		(defq now (pii-time) gap (- now (get :fed this)) rate (get :rate this) grains (get :grains this))
		(def this :fed now)
		(and (nempty? grains) (not (get :stream this)) (def this :stream (audio-stream-open-rpc rate 2)))
		;the service asked only while there are any
		(and (nempty? grains) (defq stream (get :stream this))
			(cond
				((not (defq count (audio-stream-need stream rate gap)))
					(def this :stream :nil))
				((> count 0)
					(audio-stream-put stream (. this :mix count)))))
		this)

	(defmethod :close ()
		; (. grains :close) -> grains
		(if (defq stream (get :stream this)) (audio-stream-close-rpc stream))
		(def this :stream :nil :grains (list))
		this))

;module
(export-classes '(Grains))
(env-pop)
