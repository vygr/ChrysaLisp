;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A level's sounds, of its WAD's own lumps: a door going up and coming
; down, fast or not, a lift going and stopping, a switch, a thing taken,
; a shot and a thing that moves falling, one waking, the player hurt, the
; player dying and sent by a teleport, a punch, a shotgun, a weapon picked
; up, a door of a key not held, what flies fired and bursting, the
; chainsaw, the super shotgun and a power picked up. A lump is a recording of bytes,
; a head of its rate and length, and 16 bytes of nothing each end; kept
; the once as a .wav of it, 8 bits a sample, under the tree's cache/loom/,
; and given to the audio service. Played from where it is: from its side
; of the eye, and fainter further off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/audio/app.inc")
(import "./wad.inc")
(import "lib/consts/numbers.inc")

;module
(env-push)

;what is heard, and the lump of each; a lump's head and the nothing at
;each end of it, bytes; where they are kept; how near a sound is all of it,
;and how much further off it is gone; how far a sound pans
(defq +sounds_lumps ''((:door_open "DSDOROPN") (:door_shut "DSDORCLS") (:fast_open "DSBDOPN")
		(:fast_shut "DSBDCLS") (:lift_start "DSPSTART") (:lift_stop "DSPSTOP") (:switch "DSSWTCHN") (:taken "DSITEMUP")
		(:shot "DSPISTOL") (:fall "DSPODTH1") (:wake "DSPOSIT1") (:pain "DSPLPAIN") (:death "DSPLDETH") (:teleport "DSTELEPT")
		(:punch "DSPUNCH") (:shotgun "DSSHOTGN") (:weapon "DSWPNUP") (:locked "DSOOF")
		(:rocket "DSRLAUNC") (:boom "DSBAREXP") (:plasma "DSPLASMA") (:zap "DSFIRXPL") (:bfg "DSBFG") (:bfg_boom "DSRXPLOD")
		(:saw "DSSAWFUL") (:ssg "DSDSHTGN") (:power "DSGETPOW"))
	+sounds_head 8 +sounds_pad 16 +sounds_folder "cache/loom/"
	+sounds_near (n2d 200) +sounds_fade (n2d 1000) +sounds_pan (n2d 255))

(defun sounds-wav (data)
	; (sounds-wav data) -> :nil | str
	;a lump as a .wav, its bytes as they are, 8 bits a sample, one channel
	(when (and (>= (length data) (+ +sounds_head (* 2 +sounds_pad))) (= (code data 2 0) 3))
		(defq rate (code data 2 2) n (- (code data 4 4) (* 2 +sounds_pad))
			from (+ +sounds_head +sounds_pad))
		(and (> n 0) (<= (+ from n) (length data))
			(cat "RIFF" (char (+ 36 n) 4) "WAVEfmt " (char 16 4) (char 1 2) (char 1 2)
				(char rate 4) (char rate 4) (char 1 2) (char 8 2) "data" (char n 4)
				(slice data from (+ from n))))))

(defun sounds-make (wad name)
	; (sounds-make wad name) -> Fmap
	;each sound the WAD has, of what is heard to its handle, the WAD by a
	;name of its own for where they are kept; none with no audio service
	(defq out (Fmap 11))
	(each (lambda ((what lump_name))
			(when (defq lump (wad-find wad lump_name))
				(defq path (cat +sounds_folder name "_" lump_name ".wav"))
				(unless (pii-fstat path)
					(if (defq wav (sounds-wav (wad-lump wad lump)))
						(save wav path)))
				(and (pii-fstat path) (num? (defq handle (audio-add-rpc path)))
					(. out :insert what handle))))
		+sounds_lumps)
	out)

(defun sounds-play (sounds what x y eye_x eye_y yaw)
	; (sounds-play sounds what x y eye_x eye_y yaw)
	;a sound heard from x y of the map, by the eye at eye_x eye_y facing
	;yaw: panned to its side, fainter as it is further
	(when (defq handle (. sounds :find what))
		(defq dx (- x eye_x) dy (- y eye_y) far (sqrt (+ (* dx dx) (* dy dy)))
			loud (max +double_0 (min +double_1 (- +double_1 (/ (- far +sounds_near) +sounds_fade)))))
		(when (> loud +double_0)
			(defq side (if (> far +double_1) (sin (- (atan2 dy dx) yaw)) +double_0))
			(audio-play-rpc handle (n2i (* (neg side) +sounds_pan)) loud))))

(defun sounds-close (sounds)
	; (sounds-close sounds)
	;the handles let go of
	(. sounds :each (lambda (& handle) (audio-remove-rpc handle))))

;module
(export-symbols '(sounds-wav sounds-make sounds-play sounds-close))
(env-pop)
