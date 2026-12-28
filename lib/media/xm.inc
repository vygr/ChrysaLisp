;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a module of FastTracker 2, an XM, read into a song as lib/media/mod.inc
; has them, which lib/media/tracker.inc plays. Up to 32 channels,
; patterns of 1 to 256 rows packed, and instruments: each a map of which
; of its samples plays each note, envelopes of volume and of pan, a fade
; once let go, and a vibrato of its own. A cell's volume is the byte of
; its volume column as it is, 0 none, and its effects are ProTracker's
; and FastTracker's, G 16 to X 33
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./mod.inc")

;the flags of a sample, its loop none, on or back and forth, of an
;envelope and of the song
(bits +xm_smp 0
	(bit loop pingpong none_2 none_3 wide stereo))
(bits +xm_env 0
	(bit on sus loop))
(bits +xm_song 0
	(bit linear))

;a cell packed, and the note of a key let go
(defq +xm_packed 0x80 +xm_key_off 97
	;the effects of no meaning to FastTracker
	+xm_none `'(,+ft2_none_i ,+ft2_none_j ,+ft2_none_m ,+ft2_none_n ,+ft2_none_o ,+ft2_none_q
		,+ft2_none_s ,+ft2_none_u ,+ft2_none_v ,+ft2_none_w))

(defun xm-pattern (data at channels)
	; (xm-pattern data at channels) -> (rows cells next)
	;a pattern's cells unpacked and where the next pattern is: a byte
	;with its top bit set says which of the five follow, else it is the
	;note and the other four do
	(defq head (byte-u32 data at) rows (byte-u16 data (+ at 5)) size (byte-u16 data (+ at 7))
		rows (if (= rows 0) 256 rows) cells (mod-cells rows channels 0) at (+ at head) end (+ at size))
	(when (> size 0)
		(defq c 0)
		(while (and (< at end) (< c (* rows channels)))
			(defq b (byte-u8 data at) cell (* c +mod_cell_size) fields (list 0 0 0 0 0))
			(cond
				((bits? b +xm_packed)
					(setq at (inc at))
					(each! (lambda ()
							(when (bits? b (<< 1 (!)))
								(elem-set fields (!) (byte-u8 data at))
								(setq at (inc at))))
						'() 0 +mod_cell_size))
				(:t (setq fields (map! (# (byte-u8 data (+ at (!)))) '() 0 +mod_cell_size) at (+ at +mod_cell_size))))
			(bind '(note ins vol effect param) fields)
			;a key off, and the effects of no meaning to it left out
			(if (find effect +xm_none) (setq effect 0 param 0))
			(if (> effect +ft2_extra_fine) (setq effect 0 param 0))
			(elem-set cells (+ cell +mod_cell_note) (cond ((= note +xm_key_off) +note_off) ((> note +xm_key_off) 0) (note)))
			(elem-set cells (+ cell +mod_cell_ins) ins)
			(elem-set cells (+ cell +mod_cell_vol) vol)
			(elem-set cells (+ cell +mod_cell_fx) effect)
			(elem-set cells (+ cell +mod_cell_param) param)
			(setq c (inc c))))
	(list rows cells end))

(defun xm-envelope (data at points flags sus ls le)
	; (xm-envelope data at points flags sus ls le) -> envelope
	;an envelope's points, tick and value of each, on if it says so and has
	;some, its sustain point and its loop
	(defq n (min points 12))
	(scatter (Emap) :on (and (bits? flags +xm_env_on) (> n 0))
		:sustain (if (bits? flags +xm_env_sus) sus -1) :loop (if (bits? flags +xm_env_loop) (list ls le) :nil)
		:points (map! (# (list (byte-u16 data (+ at (* 4 (!)))) (byte-u16 data (+ at (* 4 (!)) 2))))
			'() 0 n)))

(defun xm-read (data &optional bare)
	; (xm-read data [bare]) -> :nil | song
	;the song of an XM's bytes, :nil if they are not one; bare, its
	;samples' bytes not had
	(when (and (>= (length data) 80) (eql (slice data 0 17) "Extended Module: ")
			(>= (byte-u16 data 58) 0x104))
		(defq headsz (byte-u32 data 60) songlen (byte-u16 data 64) restart (byte-u16 data 66)
			channels (byte-u16 data 68) count (byte-u16 data 70) insnum (byte-u16 data 72)
			flags (byte-u16 data 74) at (+ 60 headsz) patterns (list) rows (list)
			samples (list) instruments (list))
		;what is past the file's end reads as nothing, (byte-u8): a file cut
		;short is the song as far as it goes
		(when (and (<= 1 channels 32) (<= songlen 256) (<= count 256) (<= insnum 256))
			;the patterns, and one empty one for the orders past them
			(times count
				(bind '(n cells next) (xm-pattern data at channels))
				(push rows n)
				(push patterns cells)
				(setq at next))
			(push rows 64)
			(push patterns (mod-cells 64 channels 0))
			;the instruments, each its samples' headers then their bytes
			(times insnum
				;one of no samples has a map of no sample for each of its 96
				;keys too, a note on it plays nothing
				(defq size (byte-u32 data at) nsamples (byte-u16 data (+ at 27)) nsamples (if (> nsamples 255) 0 nsamples)
					ins (scatter (Emap) :name (mod-text data (+ at 4) 22) :map (map! (lambda () -1) '() 0 96) :fade 0
						:volume (scatter (Emap) :on :nil) :pan (scatter (Emap) :on :nil)
						:vib_wave 0 :vib_sweep 0 :vib_depth 0 :vib_rate 0 :first -1))
				(cond
					((> nsamples 0)
						(defq first_sample (length samples))
						;its map, envelopes, vibrato and fade, if its header is long
						;enough to have them: one a packer has cut them from plays its
						;first sample for each key, as libxmp has it
						(if (>= size 241)
							(scatter ins :first first_sample
								:map (map! (# (if (< (defq s (byte-u8 data (+ at 33 (!)))) nsamples) (+ first_sample s) -1))
									'() 0 96)
								:volume (xm-envelope data (+ at 129) (byte-u8 data (+ at 225)) (byte-u8 data (+ at 233))
									(byte-u8 data (+ at 227)) (byte-u8 data (+ at 228)) (byte-u8 data (+ at 229)))
								:pan (xm-envelope data (+ at 177) (byte-u8 data (+ at 226)) (byte-u8 data (+ at 234))
									(byte-u8 data (+ at 230)) (byte-u8 data (+ at 231)) (byte-u8 data (+ at 232)))
								:vib_wave (byte-u8 data (+ at 235)) :vib_sweep (byte-u8 data (+ at 236))
								:vib_depth (byte-u8 data (+ at 237)) :vib_rate (byte-u8 data (+ at 238))
								:fade (* 2 (byte-u16 data (+ at 239))))
							(scatter ins :first first_sample :map (map! (lambda () first_sample) '() 0 96)))
						(defq shsize (byte-u32 data (+ at 29)) heads (+ at size) from (+ heads (* shsize nsamples)))
						(times nsamples
							(defq h (+ heads (* shsize (- (length samples) first_sample)))
								byte_count (byte-u32 data h) kind (byte-u8 data (+ h 14)) wide (bits? kind +xm_smp_wide)
								unit (if wide 2 1) n (/ byte_count unit)
								ls (/ (byte-u32 data (+ h 4)) unit) ll (/ (byte-u32 data (+ h 8)) unit)
								have (mod-frames data from n unit)
								sample (scatter (Emap) :name (mod-text data (+ h 18) 22) :length have
									:volume (min 64 (byte-u8 data (+ h 12)))
									:finetune (byte-s8 data (+ h 13)) :pan (byte-u8 data (+ h 15))
									:relative (byte-s8 data (+ h 16))
									:loop_start -1 :loop_end have :pingpong :nil
									:data (mod-widen data from have (if wide +widen_d16 +widen_d8) bare)))
							;a stereo sample's left half only
							(if (bits? kind +xm_smp_stereo) (scatter sample :length (setq have (/ have 2))))
							(and (bits? kind +xm_smp_loop +xm_smp_pingpong) (> ll 0) (< ls have)
								(scatter sample :loop_start ls :loop_end (min have (+ ls ll))
									:pingpong (bits? kind +xm_smp_pingpong)))
							(push samples sample)
							(setq from (+ from byte_count)))
						(setq at from))
					(:t (setq at (+ at size))))
				(push instruments ins))
			(scatter (Emap) :kind "XM" :mode :ft2 :pitch (if (bits? flags +xm_song_linear) :linear :amiga)
				:title (mod-text data 17 20) :channels channels :restart restart
				:orders (map! (# (min count (byte-u8 data (+ 80 (!))))) '() 0 songlen)
				:patterns patterns :rows rows :samples samples :instruments instruments
				:speed (mod-speed (byte-u16 data 76)) :tempo (mod-tempo (byte-u16 data 78))
				:global 64 :pans (map! (# 128) '() 0 channels)
				;FastTracker's own bugs, as those that made it with it
				:ft2bugs (or (eql (slice data 38 55) "FastTracker v2.00") (eql (slice data 38 46) "OpenMPT "))))))
