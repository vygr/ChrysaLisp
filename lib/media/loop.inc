;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; An engine: a loop of a recording, a sound of the audio service, kept going
; at a pitch, as loud as it is wanted, and never heard come round.
;
; Three voices of the one sound, (sfx-hold), the host's to play: two half
; the loop apart, fading from one to the other, and a third a little late,
; as off walls near, as loud as an echo is wanted. The pitch of all three
; wobbles a little. Told of each frame, and no more than that: nothing is
; fed, and one no longer told of is let go by the host.
;
;	(Loop file) -> loop
;	(. loop :feed gain pitch echo dt) -> loop
;	(. loop :close) -> loop
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "service/audio/app.inc")
(import "./wav.inc")

;module
(env-push)

;how much the pitch wobbles and how fast, and how fast the two heads fade
;from one to the other, a second; how many seconds late an echo is, and the
;least it is kept at, not heard, so it stays in step with the heads
(defq +loop_wobble (n2d 0.012) +loop_wobble_rate (n2d 4.4) +loop_heads_rate (n2d 1.4)
	+loop_echo_late (n2d 0.059) +loop_echo_least (n2d 0.0001))

(defclass Loop (file) :nil
	; (Loop file) -> loop
	;a loop of a recording, a .wav cut to loop; one that is not there is
	;silent
	(defq half +double_0)
	(when (defq info (sound-info file))
		(bind '(rate channels bits bytes) info)
		(setq half (/ (n2d bytes) (n2d (* 2 rate channels (/ bits 8))))))
	;its envelope, quickly up and not long to die away
	(def this :sound (sfx-load file) :half half :shape (list +double_1/20 +double_0 +double_1 +double_1/5) :voices (list :nil :nil :nil) :loud :nil
		:wobble_at +double_0 :heads_at +double_0)

	(defmethod :feed (gain pitch echo dt)
		; (. loop :feed gain pitch echo dt) -> loop
		;the loop as loud as gain, at pitch, 1 as it was made, and heard
		;again late as loud as echo of that, dt seconds since it was last told
		(defq wobble (+ (get :wobble_at this) (* dt +loop_wobble_rate)) heads (+ (get :heads_at this) (* dt +loop_heads_rate))
			step (* pitch (+ +double_1 (* +loop_wobble (sin wobble)))) fade (* +double_1/2 (+ +double_1 (sin heads)))
			loud? (> gain +double_0) sound (get :sound this) voices (get :voices this))
		(def this :wobble_at wobble :heads_at heads)
		;silent, and told so, there is nothing more to say
		(when (or loud? (get :loud this))
			(defq shape (get :shape this))
			(def this :loud loud? :voices (map (lambda (voice loud offset delay)
					(sfx-hold voice sound :volume (* gain loud) :pitch step :offset offset :delay delay :adsr shape))
				voices (list (sqrt fade) (sqrt (- +double_1 fade)) (max +loop_echo_least echo))
				(list +double_0 (get :half this) +double_0) (list +double_0 +double_0 +loop_echo_late))))
		this)

	(defmethod :close ()
		; (. loop :close) -> loop
		(each (const sfx-stop) (get :voices this))
		(sfx-free (get :sound this))
		(def this :sound :nil :voices (list :nil :nil :nil) :loud :nil)
		this))

;module
(export-classes '(Loop))
(env-pop)
