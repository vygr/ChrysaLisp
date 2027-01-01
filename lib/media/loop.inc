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

(import "service/audio/app.inc")
(import "./wav.inc")

;module
(env-push)

;how much the pitch wobbles and how fast, and how fast the two heads fade
;from one to the other, a second; how many seconds late an echo is, and the
;least it is kept at, not heard, so it stays in step with the heads
(defq +loop_wobble 0.012d +loop_wobble_rate 4.4d +loop_heads_rate 1.4d
	+loop_echo_late 0.059d +loop_echo_least 0.0001d)

(defclass Loop (file) :nil
	; (Loop file) -> loop
	;a loop of a recording, a .wav cut to loop; one that is not there is
	;silent
	(defq half 0d)
	(when (defq info (sound-info file))
		(bind '(rate channels bits bytes) info)
		(setq half (/ (n2d bytes) (n2d (* 2 rate channels (/ bits 8))))))
	;its envelope, quickly up and not long to die away
	(def this :sound (sfx-load file) :half half :shape (list 0.05d 0d 1d 0.2d) :voices (list :nil :nil :nil) :loud :nil
		:wobble_at 0d :heads_at 0d)

	(defmethod :feed (gain pitch echo dt)
		; (. loop :feed gain pitch echo dt) -> loop
		;the loop as loud as gain, at pitch, 1 as it was made, and heard
		;again late as loud as echo of that, dt seconds since it was last told
		(defq wobble (+ (get :wobble_at this) (* dt +loop_wobble_rate)) heads (+ (get :heads_at this) (* dt +loop_heads_rate))
			step (* pitch (+ 1d (* +loop_wobble (sin wobble)))) fade (* 0.5d (+ 1d (sin heads)))
			loud? (> gain 0d) sound (get :sound this) voices (get :voices this))
		(def this :wobble_at wobble :heads_at heads)
		;silent, and told so, there is nothing more to say
		(when (or loud? (get :loud this))
			(defq shape (get :shape this))
			(def this :loud loud? :voices (map (lambda (voice loud offset delay)
					(sfx-hold voice sound :volume (* gain loud) :pitch step :offset offset :delay delay :adsr shape))
				voices (list (sqrt fade) (sqrt (- 1d fade)) (max +loop_echo_least echo))
				(list 0d (get :half this) 0d) (list 0d 0d +loop_echo_late))))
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
