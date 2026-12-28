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
; (sounds-boom).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "service/audio/app.inc")

;module
(env-push)

;the recordings, (Sounds), each its name and its file or files of
;media/sounds/, one picked at random as it is played; how near a sound is heard all of it and
;over how far it fades, and how far to a side it is panned at most
(defq +recordings ''((:shot "weapons/laser") (:gun "weapons/zap") (:incoming "weapons/incoming") (:launch "engines/launch")
		(:flyby "engines/flyby_1" "engines/flyby_2" "engines/flyby_3") (:hit "impacts/crunch_3") (:blast "explosions/blast") (:boom "explosions/boom")
		(:big "explosions/big_1" "explosions/big_2" "explosions/big_3" "explosions/big_4" "explosions/big_5")
		(:mid "explosions/mid_1" "explosions/mid_2" "explosions/mid_3" "explosions/mid_4" "explosions/mid_5")
		(:small "explosions/small_1" "explosions/small_2" "explosions/small_3" "explosions/small_4" "explosions/small_5"))
	+sounds_near (n2d 40) +sounds_fade (n2d 600))

(defun sounds-heard (at eye right &optional fade)
	; (sounds-heard at eye right [fade]) -> (loud pan)
	;how a sound from at is heard by the eye, right its way to the right:
	;fainter as it is further, gone so far past +sounds_near, else
	;+sounds_fade, and panned to its side, (sfx-fade)
	(sfx-fade (nums-sub at eye) right +sounds_near (ifn fade +sounds_fade)))

(defun sounds-play (sounds what at eye right &optional fade)
	; (sounds-play sounds what at eye right [fade]) -> :nil | voice
	;a sound heard from at by the eye, (sounds-heard), one of its files at
	;random
	(bind '(loud pan) (sounds-heard at eye right fade))
	(if (> loud +double_0) (. sounds :play what :pan pan :volume loud)))

(defun sounds-boom (sounds what at eye right half)
	; (sounds-boom sounds what at eye right half) -> :nil | voice
	;a sound heard however far off it is, half as loud so far off as half,
	;(sfx-heard), as a missile's blast is, that flies further than the
	;rest are heard
	(bind '(loud pan) (sfx-heard (nums-sub at eye) right half))
	(. sounds :play what :pan pan :volume loud))

;module
(export-symbols '(+recordings sounds-heard sounds-play sounds-boom))
(env-pop)
