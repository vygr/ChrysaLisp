;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A level's sounds, of its WAD's own lumps: a door going up and coming
; down, fast or not, a lift going and stopping, a switch, a thing taken,
; a shot and a thing that moves falling, one waking, the player hurt, the
; player dying and sent by a teleport, a punch, a shotgun, a weapon picked
; up, a door of a key not held, what flies fired and bursting, the
; chainsaw, the super shotgun and a power picked up, and what those that
; move fire, claw, bite and charge with. A lump is a recording of bytes,
; a head of its rate and length; the game's own had 16 bytes each end, the
; first and last again, but Freedoom's are of the sound, so all are kept,
; its ends faded to nothing, never a click; kept the once as a .wav of it,
; 8 bits a sample, under the tree's cache/loom/, and given to the audio
; service. Played from where it is: from its side
; of the eye, and fainter further off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/audio/app.inc")
(import "./wad.inc")
(import "lib/consts/numbers.inc")
(import "lib/files/cache.inc")

;module
(env-push)

;what is heard, and the lump of each; a lump's head, bytes, how many
;samples each end are faded, and the silence of a sample; where they are
;kept, by a name of this way of making them, and the bytes kept there, a
;WAD's 700 KB; how near a sound is all of it,
;and how much further off it is gone; how far a sound pans
(defq +sounds_lumps ''((:door_open "DSDOROPN") (:door_shut "DSDORCLS") (:fast_open "DSBDOPN")
		(:fast_shut "DSBDCLS") (:lift_start "DSPSTART") (:lift_stop "DSPSTOP") (:switch "DSSWTCHN") (:taken "DSITEMUP")
		(:shot "DSPISTOL") (:fall "DSPODTH1") (:wake "DSPOSIT1") (:pain "DSPLPAIN") (:death "DSPLDETH") (:teleport "DSTELEPT")
		(:punch "DSPUNCH") (:shotgun "DSSHOTGN") (:weapon "DSWPNUP") (:locked "DSOOF")
		(:rocket "DSRLAUNC") (:boom "DSBAREXP") (:plasma "DSPLASMA") (:zap "DSFIRXPL") (:bfg "DSBFG") (:bfg_boom "DSRXPLOD")
		(:saw "DSSAWFUL") (:ssg "DSDSHTGN") (:power "DSGETPOW")
		(:fireball "DSFIRSHT") (:claw "DSCLAW") (:bite "DSSGTATK") (:skull "DSSKLATK") (:skel_fire "DSSKEATK")
		(:man_fire "DSMANATK") (:raise "DSSLOP") (:brain_spit "DSBOSPIT") (:brain_death "DSBOSDTH"))
	+sounds_head 8 +sounds_fade_ends 32 +sounds_silence 128 +sounds_folder "cache/loom/" +sounds_kept (* 16 1024 1024) +sounds_made "_whole"
	+sounds_near (n2d 200) +sounds_fade (n2d 1000) +sounds_pan (n2d 255))

(defun sounds-wav (data)
	; (sounds-wav data) -> :nil | str
	;a lump as a .wav, 8 bits a sample, one channel: all of its samples,
	;the first and last +sounds_fade_ends of them eased from and to silence,
	;or half of them each if fewer; none of one sample
	(when (and (> (length data) +sounds_head) (= (code data 2 0) 3))
		(defq rate (code data 2 2) n (min (code data 4 4) (- (length data) +sounds_head))
			samples (slice data +sounds_head (+ +sounds_head n)) ends (min +sounds_fade_ends (/ n 2)))
		(when (> n 1)
			(defq head (apply (const cat) (map! (lambda () (char (+ +sounds_silence
						(/ (* (- (code samples 1 (!)) +sounds_silence) (!)) ends)) 1)) '() 0 ends))
				tail (apply (const cat) (map! (lambda () (char (+ +sounds_silence
						(/ (* (- (code samples 1 (+ (- n ends) (!))) +sounds_silence) (- ends 1 (!))) ends)) 1)) '() 0 ends)))
			(cat "RIFF" (char (+ 36 n) 4) "WAVEfmt " (char 16 4) (char 1 2) (char 1 2)
				(char rate 4) (char rate 4) (char 1 2) (char 8 2) "data" (char n 4)
				head (slice samples ends (- n ends)) tail))))

(defun sounds-make (wad name)
	; (sounds-make wad name) -> Fmap
	;each sound the WAD has, of what is heard to its handle, the WAD by a
	;name of its own for where they are kept; none with no audio service.
	;The folder trimmed first, so what this WAD has is never let go of
	(defq out (Fmap 11))
	(cache-trim +sounds_folder +sounds_kept)
	(each (lambda ((what lump_name))
			(when (defq lump (wad-find wad lump_name))
				(defq path (cat +sounds_folder name "_" lump_name +sounds_made ".wav"))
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
	;yaw: panned to its side, fainter as it is further. None before there
	;are sounds, :nil: the pistol is held from the start, and a click on the
	;window while Freedoom is still being fetched fires it
	(when (and sounds (defq handle (. sounds :find what)))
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
