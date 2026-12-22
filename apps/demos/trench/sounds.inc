;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The sounds of Trench, the tree's own recordings, media/sounds/: the
; craft's laser, the turrets' zap, the salvoes' coming in, the bomb's
; launch, hits and blasts, explosions of three sizes, five of each, one
; picked at random each time, and the fighters' fly-bys, three, cut from
; RescopicSound's recording on Pixabay, media/sounds/engines/README.md,
; given to the audio service.
;
; Each heard from where it is, panned to its side and fainter as it is
; further, (sounds-heard), (sounds-play), or however far off it is,
; (sounds-boom); a voice that plays on moved to its side as it goes,
; (sounds-pan), or stopped, (sounds-stop).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "service/audio/app.inc")

;module
(env-push)

;the recordings, each its name and its file or files, one picked at
;random as it is played, quoted twice, a list kept being put where it is
;used as a form; how near a sound is heard all of it and
;over how far it fades, and how far to a side it is panned at most
(defq +sounds_kept ''(("shot" "media/sounds/weapons/laser.wav") ("gun" "media/sounds/weapons/zap.wav")
		("incoming" "media/sounds/weapons/incoming.wav")
		("launch" "media/sounds/engines/launch.wav")
		("flyby" "media/sounds/engines/flyby_1.wav" "media/sounds/engines/flyby_2.wav" "media/sounds/engines/flyby_3.wav")
		("hit" "media/sounds/impacts/crunch_3.wav") ("blast" "media/sounds/explosions/blast.wav")
		("boom" "media/sounds/explosions/boom.wav")
		("big" "media/sounds/explosions/big_1.wav" "media/sounds/explosions/big_2.wav" "media/sounds/explosions/big_3.wav"
			"media/sounds/explosions/big_4.wav" "media/sounds/explosions/big_5.wav")
		("mid" "media/sounds/explosions/mid_1.wav" "media/sounds/explosions/mid_2.wav" "media/sounds/explosions/mid_3.wav"
			"media/sounds/explosions/mid_4.wav" "media/sounds/explosions/mid_5.wav")
		("small" "media/sounds/explosions/small_1.wav" "media/sounds/explosions/small_2.wav" "media/sounds/explosions/small_3.wav"
			"media/sounds/explosions/small_4.wav" "media/sounds/explosions/small_5.wav"))
	+sounds_near (n2d 40) +sounds_fade (n2d 600))

(defun sounds-make ()
	; (sounds-make) -> Fmap
	;each sound, of its name to its handles, one a file; none with no audio
	;service
	(defq out (Fmap 11))
	(each (lambda ((name &rest paths))
			(defq handles (filter (const identity) (map (const sfx-load) paths)))
			(if (nempty? handles) (. out :insert name handles)))
		+sounds_kept)
	out)

(defun sounds-heard (at eye right &optional fade)
	; (sounds-heard at eye right [fade]) -> (pan loud)
	;how a sound from at is heard by the eye, right its way to the right:
	;panned to its side, -1 left to 1 right, and fainter as it is
	;further, 1 to 0, gone so far past +sounds_near, else +sounds_fade
	(setd fade +sounds_fade)
	(bind '(side far) (sfx-side (nums-sub at eye) right))
	(list side
		(max +double_0 (min +double_1 (- +double_1 (/ (- far +sounds_near) fade))))))

(defun sounds-voice (sounds what which pan loud)
	; (sounds-voice sounds what which pan loud) -> :nil | voice
	;which of a sound's files, or one at random if :nil, played from pan
	;as loud as loud: the voice it plays on, or :nil if none
	(and sounds (> loud +double_0) (defq handles (. sounds :find what))
		(sfx-play (elem-get handles (if which (min which (dec (length handles))) (random (length handles))))
			:pan pan :volume loud)))

(defun sounds-play (sounds what at eye right &optional fade)
	; (sounds-play sounds what at eye right [fade]) -> :nil | voice
	;a sound heard from at by the eye, (sounds-heard), one of its files at
	;random
	(bind '(pan loud) (sounds-heard at eye right fade))
	(sounds-voice sounds what :nil pan loud))

(defun sounds-boom (sounds what at eye right half)
	; (sounds-boom sounds what at eye right half) -> :nil | voice
	;a sound heard however far off it is, half as loud so far off as half,
	;(sfx-heard), as a missile's blast is, that flies further than the
	;rest are heard
	(bind '(heard side) (sfx-heard (nums-sub at eye) right half))
	(sounds-voice sounds what :nil side heard))

(defun sounds-pan (voice pan loud)
	; (sounds-pan voice pan loud)
	;a voice playing moved to pan, as loud as loud, nothing once it has
	;ended
	(sfx-change voice :pan pan :volume loud))

(defun sounds-stop (voice)
	; (sounds-stop voice)
	;a voice playing stopped
	(sfx-stop voice))

(defun sounds-close (sounds)
	; (sounds-close sounds)
	;the handles let go of
	(if sounds (. sounds :each (lambda (& handles) (each (const sfx-free) handles)))))

;module
(export-symbols '(sounds-make sounds-heard sounds-voice sounds-play sounds-boom sounds-pan sounds-stop sounds-close))
(env-pop)
