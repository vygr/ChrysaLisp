;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The music of a sector: a recording of Anthony Green's, fetched, fetch.inc,
; gone round and round as one voice of the host's, (sfx-hold). Told of now
; and then, (:feed), as a voice not heard of for a second is let go; so if
; the app goes, it does.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/audio/app.inc")

;module
(env-push)

(defq +score_volume +double_1/3 +score_release 0.5d)

(defclass Score () :nil
	; (Score) -> score
	(def this :sound :nil :voice :nil :on :nil)

	(defmethod :load (file)
		; (. score :load file) -> score
		;its recording, once it is there
		(unless (get :sound this) (def this :sound (sfx-load file)))
		this)

	(defmethod :play (on)
		; (. score :play on) -> score
		(and (not on) (get :voice this) (sfx-release (get :voice this) +score_release))
		(def this :on on :voice :nil)
		this)

	(defmethod :feed ()
		; (. score :feed) -> score
		(if (get :on this)
			(def this :voice (sfx-hold (get :voice this) (get :sound this) :volume +score_volume)))
		this)

	(defmethod :close ()
		; (. score :close) -> score
		(sfx-stop (get :voice this))
		(sfx-free (get :sound this))
		(def this :sound :nil :voice :nil :on :nil)
		this))

;module
(export-classes '(Score))
(env-pop)
