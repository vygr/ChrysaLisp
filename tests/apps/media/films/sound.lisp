(report-header "Films: which sound is heard, and the clock of it the pictures are kept to")
(import "apps/media/films/sound.inc")

(defun fs-track (kind codec) (scatter (Emap) :kind kind :codec codec))
(defun fs-heard (&rest tracks)
	; (fs-heard track ...) -> :nil | codec
	(if (defq track (sound-track (scatter (Emap) :tracks tracks))) (. track :find :codec)))
(assert-eq "the sound, not the picture before it" "mp4a" (fs-heard (fs-track "vide" "avc1") (fs-track "soun" "mp4a")))
(assert-eq "the first there is a decoder for" "ac-3" (fs-heard (fs-track "soun" "dtsc") (fs-track "soun" "ac-3") (fs-track "soun" "mp4a")))
(assert-eq "a picture is never heard, whatever its codec" :nil (fs-heard (fs-track "vide" "pcm")))
(assert-eq "none it can play is none" :nil (fs-heard (fs-track "soun" "dtsc")))
(assert-eq "nor has a reel with no tracks any" :nil (sound-track (Emap)))
(assert-eq "so a film with none has no sound" :nil (sound-of (scatter (Emap) :tracks (list (fs-track "vide" "avc1")))))

;the clock: where it was started and what of what was written is heard
(defun fs-sound (time written left &optional rate)
	(scatter (Emap) :time time :written written :left left :rate (ifn rate 44100)))
(assert-eq "as it starts it is where it was started" 90.5 (sound-clock (fs-sound 90.5 11025 11025)))
(assert-eq "half a second heard" 91.0 (sound-clock (fs-sound 90.5 33075 11025)))
(assert-eq "a quarter of one of 8000 a second" 0.25 (sound-clock (fs-sound 0.0 2000 0 8000)))
;20 hours, more samples than 2^31
(assert-eq "a book of 20 hours" 72001.0 (sound-clock (fs-sound 1.0 (* 72000 48000) 0 48000)))
(defq fs_long (* 72000 44100))
(assert-eq "and half a second on" 72000.5 (sound-clock (fs-sound 0.0 (+ fs_long 22050 999) 999)))

;the end: all of it written, and none left to hear
(defun fs-done (next left) (sound-done? (scatter (Emap) :next next :left left :track (scatter (Emap) :samples 10))))
(assert-list-eq "done when the last is heard, not when it is written" '(:nil :nil :nil :t)
	(list (fs-done 9 0) (fs-done 9 100) (fs-done 10 100) (fs-done 10 0)))

;the last of an MP3's frames decoded, for its pictures: a ring of them
(defq fs_kept (map! (lambda () :nil) '() 0 +sound_kept) fs_ring (scatter (Emap) :kept fs_kept))
(each (# (elem-set fs_kept (% %0 +sound_kept) (list %0 (list "left" %0)))) (list 0 1 2 (inc +sound_kept)))
(assert-list-eq "one kept, one written over by a later, the later, and one not decoded"
	(list '("left" 2) :nil (list "left" (inc +sound_kept)) :nil)
	(map (# (sound-kept fs_ring %0)) (list 2 1 (inc +sound_kept) 3)))
(assert-eq "a sound that keeps none has none" :nil (sound-kept (Emap) 0))

;the time pictures are shown at. Its anchor is long ago or just now, so no
;time that passes as this runs changes what it says
(defun fs-smooth (time written left ago began)
	(sound-smooth (scatter (fs-sound time written left) :anchor (- (pii-time) ago) :began (- (pii-time) began))))
(assert-eq "nothing written yet: where it starts, however long that takes" 12.0 (fs-smooth 12.0 0 0 (* 9 +second) (* 9 +second)))
(assert-eq "a stall, the system's clock an hour on: what is heard" 13.0 (fs-smooth 12.0 44100 0 (* 3600 +second) (* 3600 +second)))
(defq fs_stalled (scatter (fs-sound 12.0 (* 60 44100) 0) :anchor (- (pii-time) (* 3600 +second)) :began 0))
(sound-smooth fs_stalled)
(assert-true "and it is anchored again to go on from there, a minute before now"
	(<= (* 60 +second) (- (pii-time) (. fs_stalled :find :anchor)) (* 90 +second)))

;a sound with no stream open is fed nothing and stopped with no harm
(assert-list-eq "a sound not started is as it was" '(0 :nil)
	(progn (defq fs_none (scatter (Emap) :written 0 :handle :nil)) (sound-feed fs_none) (sound-stop fs_none) (sound-stop :nil)
		(gather fs_none :written :handle)))
