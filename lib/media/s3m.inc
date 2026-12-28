;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a module of Scream Tracker 3, an S3M, read into a song as
; lib/media/mod.inc has them, which lib/media/tracker.inc plays. Up to 32
; channels, samples of 8 or 16 bits each with its speed at C-4, patterns
; of 64 rows packed, a cell only of what a channel has, and the effects
; by letter, A 1 to Z 26
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./mod.inc")

;the flags of a sample, and what of a cell follows its channel
(bits +s3m_smp 0
	(bit loop stereo wide))
(bits +s3m_has 5
	(bit note vol fx))

;a cell's channel, the setting the head has of one, a side and a number,
;and a note of none and a cut one
(defq +s3m_channel 0x1f +s3m_setting 0x1f +s3m_note_none 255 +s3m_note_cut 254
	;the song's flag of slides each tick, and of its mix in stereo, as the
	;first files have it and as the rest
	+s3m_fast 0x40 +s3m_old_stereo 0x10 +s3m_stereo 0x80
	;the song has a table of pans, and a channel its own in it
	+s3m_pans 252 +s3m_pan_own 0x20)

(defun s3m-sample (data at signed bare)
	; (s3m-sample data at signed bare) -> sample
	;an instrument's header and its sample's bytes, signed or not: one not
	;of a sample, an Adlib's, is of none, and one past the file's end has
	;no name either
	(defq there (<= (+ at 80) (length data))
		sample (scatter (Emap) :name (if there (mod-text data (+ at 48) 28) "") :data "" :length 0
			:loop_start -1 :loop_end 0 :pingpong :nil :volume 0 :c2spd 8363))
	(when (and there (= (code data 1 at) 1))
		(defq flags (code data 1 (+ at 31)) wide (bits? flags +s3m_smp_wide)
			from (* 16 (logior (<< (code data 1 (+ at 13)) 16) (code data 2 (+ at 14))))
			n (mod-frames data from (code data 4 (+ at 16)) (if wide 2 1))
			ls (code data 4 (+ at 20)) le (min n (code data 4 (+ at 24))))
		(scatter sample :length n :volume (min 64 (code data 1 (+ at 28))) :c2spd (code data 2 (+ at 32))
			:data (mod-widen data from n (mod-widen-kind wide signed) bare))
		(if (and (bits? flags +s3m_smp_loop) (> le (inc ls)))
			(scatter sample :loop_start ls :loop_end le)
			(. sample :insert :loop_end n)))
	sample)

(defun s3m-pattern (data at channels)
	; (s3m-pattern data at channels) -> nums
	;the cells of a pattern unpacked, a row of channels after another: a
	;byte of which channel and what follows of it, 0 the row's end
	(defq cells (mod-cells 64 channels) row 0)
	;what is past the file's end reads as nothing, (byte-u8)
	(when (< 0 at (length data))
		(defq end (min (length data) (+ at (byte-u16 data at))) at (+ at 2))
		(while (and (< row 64) (< at end))
			(defq b (byte-u8 data at) c (logand b +s3m_channel) cell (* (+ (* row channels) c) +mod_cell_size)
				keep (< c channels))
			(setq at (inc at))
			(cond
				((= b 0) (setq row (inc row)))
				(:t (when (bits? b +s3m_has_note)
						(defq n (byte-u8 data at))
						(when keep
							(elem-set cells (+ cell +mod_cell_note) (cond ((= n +s3m_note_none) 0) ((= n +s3m_note_cut) +note_cut)
								((+ 1 (* 12 (>> n 4)) (logand n 15)))))
							(elem-set cells (+ cell +mod_cell_ins) (byte-u8 data (inc at))))
						(setq at (+ at 2)))
					(when (bits? b +s3m_has_vol)
						(if keep (elem-set cells (+ cell +mod_cell_vol) (byte-u8 data at)))
						(setq at (inc at)))
					(when (bits? b +s3m_has_fx)
						(when keep
							(elem-set cells (+ cell +mod_cell_fx) (byte-u8 data at))
							(elem-set cells (+ cell +mod_cell_param) (byte-u8 data (inc at))))
						(setq at (+ at 2)))))))
	cells)

(defun s3m-read (data &optional bare)
	; (s3m-read data [bare]) -> :nil | song
	;the song of an S3M's bytes, :nil if they are not one; bare, its
	;samples' bytes not had
	(when (and (>= (length data) 96) (eql (slice data 44 48) "SCRM") (= (code data 1 29) 16)
			(<= 1 (defq sign_kind (code data 2 42)) 2))
		(defq ordnum (code data 2 32) insnum (code data 2 34) patnum (code data 2 36)
			flags (code data 2 38) version (code data 2 40) gv (code data 1 48) mv (code data 1 51)
			;as many channels as the last of the 32 that is one
			channels (inc (reduce! (# (if (/= (code data 1 (+ 64 (!))) 255) (!) %0)) '() -1 0 32))
			orders (map! (# (byte-u8 data (+ 96 (!)))) '() 0 ordnum)
			patterns (min patnum (inc (reduce (lambda (top o) (if (< o 254) (max top o) top)) orders -1)))
			at (+ 96 ordnum) pans_at (+ at (* 2 insnum) (* 2 patnum)))
		;the mix's volume, and stereo or not, as each version of it says
		(defq stereo (bits? mv +s3m_stereo) mix (logand mv (const (dec +s3m_stereo))))
		(cond
			((= sign_kind 1) (setq mix (max 16 (min 127 (* 16 (inc (logand mv 15))))) stereo (bits? mv +s3m_old_stereo)))
			((find mv '(2 18)) (setq mix 32 stereo (bits? mv +s3m_old_stereo)))
			((= mix 0) (setq mix 48))
			((< mix 16) (setq mix 16)))
		(unless stereo (setq mix (/ (* mix 8) 11)))
		(and (> channels 0) (> patterns 0) (<= pans_at (length data))
			(scatter (Emap) :kind "S3M" :mode :st3 :pitch :st3 :title (mod-text data 0 28)
				:channels channels :orders orders :restart 0
				:samples (map! (# (s3m-sample data (* 16 (byte-u16 data (+ at (* 2 (!))))) (= sign_kind 1) bare)) '() 0 insnum)
				:patterns (map! (# (s3m-pattern data (* 16 (byte-u16 data (+ at (* 2 insnum) (* 2 (!))))) channels))
					'() 0 patterns)
				:rows (map! (# 64) '() 0 patterns)
				:speed (mod-speed (code data 1 49)) :tempo (mod-tempo (code data 1 50))
				;the volume the song starts at, as Scream Tracker has it: none
				;said by one before 3.20 is all of it
				:global (if (and (= gv 0) (< version 0x1320)) 64 (min 64 gv)) :mix mix :markers :t :fast (or (bits? flags +s3m_fast) (= version 0x1300))
				:pans (map! (lambda ()
						(defq x (logand (code data 1 (+ 64 (!))) +s3m_setting)
							pan (if (and stereo (< x 16)) (if (< x 8) 0x30 0xc0) 128))
						;its own of the table after the pointers, if there is one
						(and (= (code data 1 53) +s3m_pans) (< (+ pans_at (!)) (length data))
							(bits? (defq p (code data 1 (+ pans_at (!)))) +s3m_pan_own)
							(setq pan (* 16 (logand p 15))))
						pan)
					'() 0 channels)))))
