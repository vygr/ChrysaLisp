;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A loop of a recording played through a stream of the audio service at a
; pitch, an engine, a thrust, as loud as it is wanted, written ahead of what
; is heard a frame at a time, (audio-stream-need).
;
; Read by two heads half the loop apart, fading from one to the other, and
; its pitch wobbling a little, so the loop is never heard come round; and
; heard again a little late, as off walls near, as loud as an echo is
; wanted. Each head eased from as loud as it was as the piece before ended,
; (audio-ramp), so a change of loudness does not step, a crackle. The loop
; read at the pitch by the kernel lib/audio/resample.shader, the mean of
; four samples across a step, so what is too high to be played at that
; rate is taken out.
;
;	(Loop file rate peak) -> loop
;	(. loop :feed gain pitch echo dt)
;	(. loop :close)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "service/audio/app.inc")
(import "./wav.inc")
(import "././gpu/shader.inc")
(import "././gpu/vp.inc")

;module
(env-push)

;how much the pitch wobbles and how fast, and how fast the two heads fade
;from one to the other, a second; how many samples late an echo is
(defq +loop_wobble (n2d 0.012) +loop_wobble_rate (n2d 4.4) +loop_heads_rate (n2d 1.4)
	+loop_echo_late (n2d 1300) +loop_second (n2d 1000000))

(defun loop-load (file rate peak)
	; (loop-load file rate peak) -> :nil | floats
	;a sound, 16 bit mono at rate, its samples as numbers as loud as peak at
	;the most; :nil if it is not there or not that
	(when (defq in (file-stream file))
		(bind '(r channels bits bytes) (WAV-info in))
		(when (and (= r rate) (= channels 1) (= bits 16) (defq data (read-blk in bytes)))
			(defq pcm (nums-convert (push (shorts) data) (doubles) :t)
				most (reduce (lambda (m v) (max m (abs v))) pcm +double_1))
			(nums-convert (nums-scale pcm (/ peak most)) (floats)))))

(defclass Loop (file rate peak) :nil
	; (Loop file rate peak) -> loop
	;a loop of a recording, 16 bit mono at rate, made as loud as peak at
	;the most, and the kernel that reads it at a pitch; one of no recording,
	;not there or not that, is silent, (:feed) writing nothing
	(defq prog (shader-load "lib/audio/resample.shader"))
	(def this :pcm (loop-load file rate peak) :rate rate :kernel (list prog (shader-vp-kernel prog))
		:stream :nil :at +double_0 :said (list +double_0 +double_0 +double_0)
		:wobble_at +double_0 :heads_at +double_0 :fed (pii-time))

	(defmethod :part (at step count)
		; (. loop :part at step count) -> floats
		;count samples of the loop played from at, step on each
		(bind '(prog native) (get :kernel this))
		(defq pcm (get :pcm this) out (fill (floats) count +float_0))
		(shader-vp-run prog native (shader-vp-frame prog native
				(list (list 'at (n2f at)) (list 'step (n2f step)) (list 'gain +float_1) (list 'long (length pcm))))
			0 count (list pcm out))
		out)

	(defmethod :feed (gain pitch echo dt)
		; (. loop :feed gain pitch echo dt) -> loop
		;the loop written to its stream ahead of what is heard, as loud as
		;gain, at pitch, 1 as it was made, and heard again late as loud as
		;echo; its stream opened the first time, and again if it was lost
		(defq now (pii-time) gap (- now (get :fed this)) rate (get :rate this))
		(def this :fed now :wobble_at (+ (get :wobble_at this) (* dt +loop_wobble_rate))
			:heads_at (+ (get :heads_at this) (* dt +loop_heads_rate)))
		(unless (or (get :stream this) (not (get :pcm this)))
			(def this :stream (audio-stream-open-rpc rate 1) :said (list +double_0 +double_0 +double_0)))
		(when (defq stream (get :stream this))
			(cond
				((not (defq count (audio-stream-need stream rate gap)))
					(def this :stream :nil))
				((> count 0)
					(defq long (n2d (length (get :pcm this))) at (get :at this) said (get :said this)
						step (* pitch (+ +double_1 (* +loop_wobble (sin (get :wobble_at this)))))
						fade (* +double_1/2 (+ +double_1 (sin (get :heads_at this))))
						gains (list (* gain (sqrt fade)) (* gain (sqrt (- +double_1 fade))) (* gain echo))
						mix (nums-add (audio-ramp (. this :part at step count) (first said) (first gains))
							(audio-ramp (. this :part (+ at (* long +double_1/2)) step count) (second said) (second gains))))
					(if (or (> (third gains) +double_0) (> (third said) +double_0))
						(setq mix (nums-add mix (audio-ramp (. this :part (- at (* +loop_echo_late step)) step count)
							(third said) (third gains)))))
					(setq at (+ at (* (n2d count) step)))
					(def this :said gains :at (- at (* long (floor (/ at long)))))
					(audio-stream-put stream mix))))
		this)

	(defmethod :close ()
		; (. loop :close) -> loop
		(if (defq stream (get :stream this)) (audio-stream-close-rpc stream))
		(def this :stream :nil)
		this))

;module
(export-symbols '(loop-load))
(export-classes '(Loop))
(env-pop)
