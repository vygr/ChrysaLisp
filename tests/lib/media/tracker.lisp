;assures lib/media/module lib/media/mod lib/media/it
(import "lib/media/module.inc")
(import "lib/media/tracker.inc")

(report-header "Media: Tracker Player")

;songs made here byte by byte, a MOD and an IT, none of anyone's music

(defun tt-bytes (vals)
	; (tt-bytes vals) -> str
	(apply (const cat) (map (# (char (logand %0 0xff) 1)) vals)))

(defun tt-le (n width)
	; (tt-le n width) -> str
	(char (logand n (dec (<< 1 (* 8 width)))) width))

(defun tt-be16 (n)
	; (tt-be16 n) -> str
	(tt-bytes (list (>> n 8) n)))

(defun tt-zeros (n)
	; (tt-zeros n) -> str
	(pad "" n "\x00"))

(defun tt-text (text n)
	; (tt-text text n) -> str
	(cat text (tt-zeros (- n (length text)))))

(defun tt-mod (cells)
	; (tt-mod cells) -> str
	;a MOD of 4 channels, one pattern, one sample of 32 bytes, its cells
	;((row channel period sample effect param) ...)
	(defq pattern (map! (# 0) '() 0 1024))
	(each (lambda ((row ch period smp fx param))
			(defq at (* 4 (+ (* row 4) ch)))
			(elem-set pattern at (logior (logand smp 0xf0) (>> period 8)))
			(elem-set pattern (+ at 1) (logand period 255))
			(elem-set pattern (+ at 2) (logior (<< (logand smp 15) 4) fx))
			(elem-set pattern (+ at 3) param))
		cells)
	(cat (tt-text "test" 20)
		(tt-zeros 22) (tt-be16 16) (tt-bytes '(0 64)) (tt-be16 0) (tt-be16 1)
		(tt-zeros (* 30 30))
		(tt-bytes '(1 127)) (tt-zeros 128) "M.K."
		(tt-bytes pattern) (tt-bytes (map! (# 64) '() 0 32))))

(defun tt-it (events &optional nna ifc ifr cwt cmwt param0)
	; (tt-it events [nna ifc ifr cwt cmwt param0]) -> str
	;an IT of one instrument, one sample of 64 bytes looped, one pattern of
	;4 rows, its events ((row channel note ins fx param) ...), note 60 C-5;
	;param0 the text of a MIDI macro of the song's own for SF0
	(setd nna 0 ifc 0 ifr 0 cwt 0x214 cmwt 0x214)
	(defq midi (if param0 (cat (tt-zeros (* 9 32)) (tt-text param0 32) (tt-zeros (* 143 32))) "")
		ins_at (+ 206 (length midi)) smp_at (+ ins_at 554) pat_at (+ smp_at 80) data "")
	(each! (lambda ()
			;the row, as (!) in the each is of the events
			(defq at_row (!))
			(each (lambda ((row ch note ins fx param))
					(when (= row at_row)
						(setq data (cat data (tt-bytes (list (logior (inc ch) 128) (if (> fx 0) 11 3) note ins))
							(if (> fx 0) (tt-bytes (list fx param)) "")))))
				events)
			(setq data (cat data (tt-bytes '(0)))))
		'() 0 4)
	(defq pattern (cat (tt-le (length data) 2) (tt-le 4 2) (tt-zeros 4) data))
	(cat "IMPM" (tt-text "test" 26) (tt-zeros 2)
		(tt-le 2 2) (tt-le 1 2) (tt-le 1 2) (tt-le 1 2) (tt-le cwt 2) (tt-le cmwt 2)
		(tt-le (if param0 (+ 13 128) 13) 2) (tt-le 0 2)
		(tt-bytes '(128 48 6 125 128 0)) (tt-le 0 2) (tt-le 0 4) (tt-le 0 4)
		(tt-bytes (map! (# 32) '() 0 64)) (tt-bytes (map! (# 64) '() 0 64))
		(tt-bytes '(0 255)) (tt-le ins_at 4) (tt-le smp_at 4) (tt-le pat_at 4)
		midi
		;the instrument
		"IMPI" (tt-zeros 13) (tt-bytes (list nna 0 0)) (tt-le 0 2) (tt-bytes '(0 0 128 128 0 0))
		(tt-zeros 4) (tt-text "ins" 26) (tt-bytes (list ifc ifr 0 0)) (tt-zeros 2)
		(tt-bytes (apply (const cat) (map! (# (list (!) 1)) '() 0 120)))
		(tt-zeros (+ (* 3 82) 4))
		;the sample, and the pattern, then its bytes
		"IMPS" (tt-zeros 13) (tt-bytes '(64 17 64)) (tt-text "smp" 26) (tt-bytes '(1 0))
		(tt-le 64 4) (tt-le 0 4) (tt-le 64 4) (tt-le 8363 4) (tt-le 0 4) (tt-le 0 4)
		(tt-le (+ pat_at (length pattern)) 4) (tt-zeros 4)
		pattern (tt-bytes (map! (# 64) '() 0 64))))

(defun tt-ticks (player n)
	; (tt-ticks player n) -> player
	(times n (tracker-tick player))
	player)

(defun tt-length (data) (tracker-length (module-read data) 44100))

(defun tt-played (song)
	; (tt-played song) -> frames
	;how long a song is played, every tick of every channel, as (tracker-length)
	;finds it with only the ticks that move the song on
	(defq player (tracker-player song 44100) frames 0)
	(until (. player :find :ended) (setq frames (+ frames (tracker-tick player))))
	frames)

(defun tt-off (make songs)
	; (tt-off make songs) -> (song ...)
	;those of what (make) makes a file of that are not measured as long as
	;they are played, by any reader and any player
	(filter (lambda (song)
			(defq song (module-read (make song)))
			(/= (tt-played song) (tracker-length song 44100)))
		songs))

; --- MOD ---
(defq song (module-read (tt-mod '())))
(assert-list-eq "MOD read, its title, its channels, and its sample" '("test" 4 32)
	(list (. song :find :title) (. song :find :channels) (. (first (. song :find :samples)) :find :length)))
(assert-list-eq "MOD length, 64 rows of 6 ticks of 882 frames, F03 speed 3, and D00 at row 15" '(338688 169344 84672)
	(map (# (tt-length (tt-mod %0))) '(() ((0 0 0 0 15 3)) ((15 0 0 0 13 0)))))
(defun tt-from (player frames)
	; (tt-from player frames) -> frames
	;how long a player goes on from so many frames in, to its end
	(until (. player :find :ended) (setq frames (+ frames (tracker-tick player))))
	frames)
(defq mod_song (module-read (tt-mod '((0 0 428 1 15 3)))) measure (tracker-measure mod_song 44100))
(until (tracker-measure-step measure 1000000))
(assert-eq "MOD order starts, the one order, before its row sets speed 3" "((0 0 0 6 125 64 0))" (str (. measure :find :starts)))
(assert-eq "MOD from an order start, as long" (tracker-length mod_song 44100)
	(tt-from (tracker-at mod_song 44100 (first (. measure :find :starts))) 0))
(assert-list-eq "MODs not measured as played" '() (tt-off tt-mod '(((15 0 428 1 13 0) (3 1 428 1 14 0xe2)))))
(assert-eq "MOD A01, a row's 5 slides down"
	59 (. (first (. (tt-ticks (tracker-player (module-read (tt-mod '((0 0 428 1 10 1)))) 44100) 6)
		:find :chans)) :find :volume))

; --- IT ---
(defq notes '((0 0 60 1 0 0) (1 0 62 1 0 0) (2 0 64 1 0 0)))
(setq song (module-read (tt-it notes)))
(assert-list-eq "IT read, its mode, and its length, 4 rows of 6 ticks" '(:it 21168) (list (. song :find :mode) (tracker-length song 44100)))
(assert-list-eq "ITs not measured as played: a break, C00 at row 1, and a note delay, SD3, with a tempo slide" '()
	(tt-off tt-it '(((0 0 60 1 0 0) (1 1 62 1 3 0)) ((1 0 60 1 19 0xd3) (2 1 62 1 20 0x12)))))
(defq player (tt-ticks (tracker-player (module-read (tt-it notes 1)) 44100) 7) one (length (. player :find :past)))
(assert-list-eq "IT past notes: none by NNA cut, by NNA continue one at the second note and two at the third, and one by S73, the note it is of cut" '(0 1 2 1)
	(list (length (. (tt-ticks (tracker-player song 44100) 13) :find :past)) one (length (. (tt-ticks player 6) :find :past))
		(length (. (tt-ticks (tracker-player (module-read (tt-it '((0 0 60 1 0 0) (1 0 62 1 19 0x73) (2 0 64 1 0 0)) 1)) 44100) 13) :find :past))))

;the filter, against libxmp 4.7.4's coefficients, within its float's last
(defun tt-near (a b) (<= (abs (- a b)) 1))
(setq player (tt-ticks (tracker-player (module-read (tt-it notes 0 (+ 128 64))) 44100) 1))
(defq chan (first (. player :find :chans)))
(assert-list-eq "IT filter, the instrument's cutoff 128, its a0, b0 and b1" '(:t :t :t)
	(map (# (tt-near (. chan :find %0) %1)) '(:fa0 :fb0 :fb1) '(51874 7846511 -3704081)))
(assert-list-eq "IT filter, given the voice, and none where there is none" (list (. chan :find :fa0) 0) (list (elem-get (. player :find :voices) +mix_fa0)
	(. (first (. (tt-ticks (tracker-player song 44100) 1) :find :chans)) :find :fa0)))
(assert-list-eq "IT Z40, the cutoff 128, and Z85, the resonance 80" '((:t 128) (:t 80))
	(map (lambda ((param key fa0))
			(defq chan (first (. (tt-ticks (tracker-player (module-read (tt-it (list (list 0 0 60 1 26 param)))) 44100) 1) :find :chans)))
			(list (tt-near (. chan :find :fa0) fa0) (. chan :find key)))
		'((0x40 :f_cutoff 51874) (0x85 :f_res 1490513))))
(setq song (module-read (tt-it '((0 0 60 1 26 0x40)) 0 0 0 0x214 0x214 "F0F001z")))
(assert-list-eq "IT macro of its own, SF0 the resonance, Z40 the resonance 128" '("F0F001z" 128)
	(list (first (first (. song :find :macros))) (. (first (. (tt-ticks (tracker-player song 44100) 1) :find :chans)) :find :f_res)))

;ModPlug Tracker 1.16's mix volume, turned down by its channels
(assert-list-eq "IT mix volume as it is, and of ModPlug 1.16, 16 channels, 48 by 96 over 160" '(48 28)
	(list (. (module-read (tt-it notes)) :find :mix) (. (module-read (tt-it '((0 15 60 1 0 0)) 0 0 0 0x217 0x200)) :find :mix)))

;the mixer's filter, a square of 8000 at cutoff 64, resonance 100, as
;libxmp's sums of it
(defq smp (apply (const cat) (map! (# (char (logand (if (< (% (!) 16) 8) 8000 -8000) 0xffff) 2)) '() 0 64))
	out (media-mix (str-alloc (* 4 8)) (fill (nums) 16 0) (list smp)
		(nums 0 0 65536 65536 65536 -1 64 0 9098 8310578 -4125373 0 0 0 -1 0 0)))
(assert-list-eq "media-mix filtered, as libxmp"
	'(17 51 102 170 253 352 465 593) (map! (# (code out 2 (* 4 (!)))) '() 0 8))

;the sample it is at, a MOD's, or the nearest, the others', at half speed
;round a loop of four
(defun tt-mix-round (round)
	; (tt-mix-round round) -> (left ...)
	(defq out (media-mix (str-alloc (* 4 8)) (fill (nums) 16 0)
		(list (apply (const cat) (map (# (char %0 2)) '(100 200 300 400))))
		(nums 0 0 32768 65536 65536 0 4 0 0 0 0 0 0 round -1 0 0)))
	(map! (# (code out 2 (* 4 (!)))) '() 0 8))
(assert-list-eq "media-mix the sample it is at, and the nearest" '((100 100 200 200 300 300 400 400) (100 200 200 300 300 400 400 100)) (map (const tt-mix-round) '(0 0x8000)))

;one that went back and forth, its last step past its sample's start, and has
;no step now: it is at its loop's start, not at what is before the sample
(defq out (media-mix (str-alloc (* 4 8)) (fill (nums) 16 0)
	(list (apply (const cat) (map (# (char %0 2)) '(100 200 300 400))))
	(nums 0 (* -40 65536) 0 65536 65536 1 3 (logior +mix_flag_pingpong +mix_flag_back) 0 0 0 0 0 0 -1 0 0)))
(assert-list-eq "media-mix back past the start, and still" '(200 200 200 200 200 200 200 200) (map! (# (code out 2 (* 4 (!)))) '() 0 8))

;an IT's packed samples that are anything at all: what they unpack to is of the
;length asked, and nothing past it is written
(ffi "lib/media/media_itunpack" tt-unpack)
(defq tt_seed 7 tt_wrong 0)
(defun tt-rnd (n) (setq tt_seed (logand (+ (* tt_seed 1103515245) 12345) 0x7fffffff)) (% (>> tt_seed 8) n))
(times 300
	(defq n (inc (tt-rnd 60)) packed (apply (const cat) (map! (lambda (&ignore) (char (tt-rnd 256))) (list (str-alloc 400)))))
	(unless (= (length (tt-unpack (str-alloc (* 2 n)) packed (tt-rnd 9) (tt-rnd 8))) (* 2 n)) (++ tt_wrong)))
(assert-eq "packed samples of damaged files" 0 tt_wrong)

;a ring, HivelyTracker's: a sample of 64 times a ring of 127 -128 64 0 at
;three steps a frame round the loop of four, a byte each, down 7
(defq out (media-mix (str-alloc (* 4 8)) (fill (nums) 16 0)
	(list (apply (const cat) (map (# (char (<< %0 8) 2)) '(64 64 64 64)))
		(apply (const cat) (map (# (char (logand (<< %0 8) 0xffff) 2)) '(127 -128 64 0))))
	(nums 0 0 65536 65536 65536 0 4 0 0 0 0 0 0 0 1 0 196608)))
(assert-list-eq "media-mix rung" '(16128 0 8192 -16384 16128 0 8192 -16384)
	(map! (# (defq v (code out 2 (* 4 (!)))) (if (> v 32767) (- v 65536) v)) '() 0 8))

; --- MED ---
(defun tt-be32 (n)
	; (tt-be32 n) -> str
	(tt-bytes (list (>> n 24) (>> n 16) (>> n 8) n)))

(defun tt-med (cells &optional rows tempo)
	; (tt-med cells [rows tempo]) -> str
	;an MMD1 of 4 tracks, one block of so many rows, one sample of 64 bytes
	;looped, its cells ((row track note ins cmd param) ...), speed 6
	(setd rows 4 tempo 125)
	(defq block (map! (# 0) '() 0 (* rows 16)) blocks 840 block_at 848 smpl_at (+ 860 (* rows 16)))
	(each (lambda ((row tr note ins cmd param))
			(defq at (* 4 (+ (* row 4) tr)))
			(elem-set block at note)
			(elem-set block (+ at 1) ins)
			(elem-set block (+ at 2) cmd)
			(elem-set block (+ at 3) param))
		cells)
	(cat "MMD1" (tt-be32 0) (tt-be32 52) (tt-zeros 4) (tt-be32 blocks) (tt-zeros 4) (tt-be32 (- smpl_at 4))
		(tt-zeros 4) (tt-be32 0) (tt-zeros 16)
		;the song: its one sample, looped and at 64, the rest none
		(tt-be16 0) (tt-be16 32) (tt-bytes '(0 0 64 0)) (tt-zeros (* 62 8))
		(tt-be16 1) (tt-be16 1) (tt-zeros 256) (tt-be16 tempo) (tt-bytes '(0 0 0 6))
		(tt-bytes (map! (# 64) '() 0 16)) (tt-bytes '(64 1))
		(tt-be32 block_at) (tt-zeros 4)
		(tt-be16 4) (tt-be16 (dec rows)) (tt-zeros 4) (tt-bytes block)
		(tt-be32 smpl_at) (tt-be32 64) (tt-be16 0) (tt-bytes (map! (# (if (< (!) 32) 64 -64)) '() 0 64))))

(defq song (module-read (tt-med '((0 0 13 1 0 0)))))
(bind '(tt_s & tt_v &ignore) (first (. (first (. song :find :instruments)) :find :subs)))
(defq tt_smp (elem-get (. song :find :samples) tt_s))
(assert-list-eq "MED read, its kind, mode and tracks, its sample looped, at 64" '("MMD1" :med 4 64 0 64 64)
	(list (. song :find :kind) (. song :find :mode) (. song :find :channels)
		(. tt_smp :find :length) (. tt_smp :find :loop_start) (. tt_smp :find :loop_end) tt_v))
;a tick is the rate times 2.64 times 250 over the bpm and 1000, in doubles
;as libxmp has it, whole frames: 232 at 125, 882 at 33
(assert-list-eq "MED length, 4 rows of 6 ticks of 232 frames, 0F21 a tempo of 33, 09 a speed of 3, F00 at row 1 the block's end, 1E02 at row 0 the row three times"
	(list 5568 (* 24 882) (* 12 232) (* 12 232) (* 36 232))
	(map (# (tt-length (tt-med %0))) '(((0 0 13 1 0 0)) ((0 0 0 0 15 0x21)) ((0 0 0 0 9 3)) ((1 0 0 0 15 0)) ((0 0 0 0 0x1e 2)))))
(assert-eq "MED FFF a cut of the note" +note_cut (elem-get (first (. (module-read (tt-med '((1 0 0 0 15 255)))) :find :patterns)) 20))
(assert-list-eq "MEDs not measured as played: a loop of a row twice, a jump on to the end, a tempo and a delay" '()
	(tt-off (# (tt-med %0 8)) '(((2 1 0 0 0x16 0) (3 1 0 0 0x16 2)) ((1 2 0 0 11 0)) ((0 0 13 1 15 0x40) (2 1 13 1 15 0xf2) (4 3 0 0 0x1e 1)))))
(assert-list-eq "MED commands as libxmp has them: 0D a volume slide, 15FF finetune -1, 0F10 a BPM of 16, 1F with no note none"
	'((10 0x12) (17 0x70) (23 16) (-1 0))
	(list (med-xlat 13 13 0x12 song) (med-xlat 13 0x15 0xff song) (med-xlat 13 15 0x10 song) (med-xlat 0 0x1f 0x12 song)))
(defq player (tt-ticks (tracker-player (module-read (tt-med '((0 0 13 1 0 0) (0 1 25 1 0x0c 0x20)))) 44100) 1)
	chans (. player :find :chans))
(assert-list-eq "MED a note's volume, its sample's, and 0C20 its own, and C-1 is an octave below C-2" (list 64 32 (* 2 (. (second chans) :find :period)))
	(list (. (first chans) :find :volume) (. (second chans) :find :volume) (. (first chans) :find :period)))

; --- AHX ---
(defun tt-ahx (steps)
	; (tt-ahx steps) -> str
	;an AHX of one position of 4 rows, voice 0 on track 1, the others on
	;track 0, none; one instrument, a saw; its steps ((row note ins fx param) ...)
	(defq trk (map! (# 0) '() 0 12))
	(each (lambda ((row note ins fx param))
			(defq at (* row 3))
			(elem-set trk at (logior (<< note 2) (>> ins 4)))
			(elem-set trk (inc at) (logior (<< (logand ins 15) 4) fx))
			(elem-set trk (+ at 2) param))
		steps)
	(cat "THX" (tt-bytes '(0 0 60 0x80 1 0 0 4 1 1 0 1 0 0 0 0 0 0 0)) (tt-bytes trk)
		(tt-bytes '(64 3 1 64 1 64 10 1 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 0 0 0)) "t\x00i\x00"))

(defq song (module-read (tt-ahx '((0 25 1 0 0)))))
(assert-list-eq "AHX read, its kind, mode, voices, title and instrument's name" '("AHX" :ahx 4 "t" "i")
	(list (. song :find :kind) (. song :find :mode) (. song :find :channels) (. song :find :title) (. (first (. song :find :samples)) :find :name)))
;the lengths HivelyTracker's replayer gives these, a frame 882 at 50 a second
(assert-list-eq "AHX length, 4 rows of 6 frames, F03 a speed of 3, D00 at row 1 the position's end" '(21168 10584 10584)
	(map (# (tt-length (tt-ahx %0))) '(((0 25 1 0 0)) ((0 0 0 15 3)) ((1 0 0 13 0)))))
(assert-list-eq "AHXs not measured as played: a speed, a break" '() (tt-off tt-ahx '(((0 25 1 15 3)) ((1 0 0 13 0)))))
(defq chans (. (tt-ticks (tracker-player song 44100) 2) :find :chans))
(assert-list-eq "AHX the note's voice sounds, the others not" '(:t :nil)
	(list (> (. (first chans) :find :volume_out) 0) (> (. (second chans) :find :volume_out) 0)))

; --- HivelyTracker ---
(defun tt-hvl (channels stereo steps &optional line)
	; (tt-hvl channels stereo steps [line]) -> str
	;a HivelyTracker module of one position of 4 rows, voice 0 on track 1,
	;the others on track 0, none; one instrument, a saw, its list's line
	;(fx0 fx1 param0 param1), and its steps ((row note ins fx param fxb paramb) ...),
	;a row of none a byte
	(defq rows (map! (# '(0x3f)) '() 0 4))
	(each (lambda ((row note ins fx param fxb paramb))
			(elem-set rows row (list note ins (logior (<< fx 4) fxb) param paramb)))
		steps)
	(bind '(f0 f1 p0 p1) (ifn line '(0 0 0 0)))
	(defq trk (apply (const cat) rows)
		pos (cat '(1 0) (map! (# 0) '() 0 (* 2 (dec channels))))
		body (cat pos trk '(64 3 1 64 1 64 10 1 0 0 0 0 0 0 0 0 0 0 0 0 1 1) (list f0 (logior (<< f1 3) 2) 0 p0 p1)))
	(cat "HVL" (tt-bytes (list 0 0 (+ 16 (length body)) 0x80 1 (<< (- channels 4) 2) 0 4 1 1 0 100 stereo))
		(tt-bytes body) "h\x00i\x00"))

(defq song (module-read (tt-hvl 6 4 '((0 25 1 0 0 0 0)))))
(assert-list-eq "HVL read, its kind, mode, voices and title, its gain, 100 of 256, and a row of none a byte" '("HivelyTracker" :ahx 6 "h" 256 0)
	(list (. song :find :kind) (. song :find :mode) (. song :find :channels) (. song :find :title) (. song :find :mixgain) (elem-get (second (. song :find :tracks)) 6)))
(assert-list-eq "HVL its voices' places, left right right left, and of a stereo of 0, the middle" '((0 255 255 0 0 255) (128 128 128 128))
	(list (. song :find :pans) (. (module-read (tt-hvl 4 0 '((0 25 1 0 0 0 0)))) :find :pans)))
(assert-eq "HVL F03 the second effect, a speed of 3" 10584 (tt-length (tt-hvl 6 4 '((0 25 1 0 0 15 3)))))
(assert-list-eq "HVLs not measured as played: a speed second, a break" '() (tt-off (# (tt-hvl 6 4 %0)) '(((0 25 1 0 0 15 3)) ((1 0 0 13 0 0 0)))))
(defq none (elem-get (. (tt-ticks (tracker-player song 44100) 2) :find :voices) +mix_ring))
;a ring of a sawtooth a fifth up from the track's note, 8 and 0x87
(defq player (tt-ticks (tracker-player (module-read (tt-hvl 6 4 '((0 25 1 0 0 0 0)) '(8 0 0x87 0))) 44100) 2))
(assert-list-eq "HVL no ring, and a ring, its buffer after the voices', its step a fifth over the voice's, periods 906 and 604" '(-1 6 :t)
	(list none (elem-get (. player :find :voices) +mix_ring)
		(<= (abs (- (* 2 (elem-get (. player :find :voices) +mix_ring_step)) (* 3 (elem-get (. player :find :voices) +mix_step)))) 2)))

;a seek moves a ring on as the mixer does: a song played three ticks and one
;sought to there have its voice and its ring at the same places
(defq ring_song (module-read (tt-hvl 6 4 '((0 25 1 0 0 0 0)) '(8 0 0x87 0)))
	played (tracker-player ring_song 44100) sought (tracker-player ring_song 44100))
(times 3 (tracker-next played))
(tracker-seek sought (* 3 882))
(defun tt-places (player) (map (# (elem-get (. player :find :voices) %0)) (list +mix_pos +mix_ring_pos)))
(assert-list-eq "HVL the ring has moved, and a seek has its voice and its ring where the mixer has them" (list :t (tt-places played))
	(list (> (elem-get (. played :find :voices) +mix_ring_pos) 0) (tt-places sought)))
;an instrument's name past the file's end is none, one with no 0 after it its letters
(assert-list-eq "AHX an instrument's name with no 0 after it, and none past the file's end" '("i" "")
	(map (# (. (first (. (module-read (slice (tt-ahx '((0 25 1 0 0))) 0 %0)) :find :samples)) :find :name)) '(-2 -3)))

; --- what the readers and the players share ---
(assert-list-eq "a text to its 0, of n at most, and what is not shown a space" '("ab" "abc" "a b")
	(list (mod-cstr "xab\x00cd" 1 5) (mod-cstr "xabcd" 1 3) (mod-text "a\x01b\x00c" 0 5)))
(assert-list-eq "mod-cells, a pattern of nothing, and of a tracker whose volume of none is 0" (list 0 0 +no_volume 0 0 0 0 0 0 0)
	(map (const identity) (cat (mod-cells 1 1) (mod-cells 1 1 0))))
(assert-list-eq "mod-pans, left right right left and round" '(0 256 256 0 0 256) (mod-pans 6 0 256))
(assert-list-eq "mod-speed and mod-tempo, a header's or the usual" '(6 3 125 125 140)
	(list (mod-speed 0) (mod-speed 3) (mod-tempo 0) (mod-tempo 31) (mod-tempo 140)))
(assert-list-eq "mod-frames, a sample cut short by the file's end" '(4 3 1 0)
	(list (mod-frames "0123456789" 2 4 1) (mod-frames "0123456789" 4 5 2) (mod-frames "0123456789" 9 5 1) (mod-frames "0123456789" 12 5 1)))
(assert-list-eq "mod-nearest, the note of a period" '(0 12 35) (list (mod-nearest 856) (mod-nearest 430) (mod-nearest 100)))
;a file cut short, at any place, is read as far as it goes or not at
;all, and is no error: each of these at every length it could be cut to
(assert-list-eq "a file of each cut short at any place is no error" '(:t :t :t :t :t)
	(map (lambda (data)
			(defq read 0)
			(each! (# (module-read (slice data 0 (!)) :t) (setq read (inc read))) '() 0 (length data))
			(= (length data) read))
		(list (tt-mod '((0 1 428 1 0 0))) (tt-it notes) (tt-med '((0 0 13 1 0 0))) (tt-ahx '((0 25 1 0 0)))
			(tt-hvl 6 4 '((0 25 1 0 0 0 0)) '(8 0 0x87 0)))))
(assert-list-eq "mod-bytes, fewer or none past the file's end" '("bc" "c" "" "")
	(list (mod-bytes "abc" 1 2) (mod-bytes "abc" 2 5) (mod-bytes "abc" 3 2) (mod-bytes "abc" 9 2)))
;a cell as its tracker shows it, and how wide: a MOD's, an IT's volume
;and effect by letter, a MED's effect of two digits
(defq mod_song (module-read (tt-mod '())) it_song (module-read (tt-it notes)) med_song (module-read (tt-med '((0 0 13 1 0 0)))))
(assert-list-eq "module-cell-text, of a MOD, an IT and a MED" '("C-1 01 C20" "--- .. ..." "D-2 0A 20 H81" "^^^ .. .. ..." "C-1 01 0C20")
	(list (module-cell-text mod_song '(13 1 255 12 0x20)) (module-cell-text mod_song '(0 0 255 0 0))
		(module-cell-text it_song '(27 10 32 8 0x81)) (module-cell-text it_song (list +note_cut 0 255 0 0))
		(module-cell-text med_song '(13 1 255 12 0x20))))
(assert-list-eq "module-cell-width, with the space after" '(11 14 12)
	(list (module-cell-width mod_song) (module-cell-width it_song) (module-cell-width med_song)))
;the samples that sound: a MOD's on its right channel too
(defq player (tt-ticks (tracker-player (module-read (tt-mod '((0 1 428 1 0 0)))) 44100) 1))
(assert-list-eq "tracker-playing, a MOD's sample on a right channel, an AHX's instrument, and none before a note" '((0) (0) ())
	(list (tracker-playing player) (tracker-playing (tt-ticks (tracker-player (module-read (tt-hvl 6 4 '((0 25 1 0 0 0 0)))) 44100) 2))
		(tracker-playing (tracker-player (module-read (tt-mod '())) 44100))))
;an order of 255 ends a song of a tracker that marks its end so, an S3M
;or an IT, :markers, and is a pattern of one that does not, an XM of 256
;patterns: three orders, the second 255, are one pattern long or three
(defun tt-orders (markers)
	; (tt-orders markers) -> frames
	(defq it_song (module-read (tt-it notes)) pattern (first (. it_song :find :patterns)))
	(scatter it_song :orders (list 0 255 0) :markers markers
		:patterns (map! (# pattern) '() 0 256) :rows (map! (# 4) '() 0 256))
	(tracker-length it_song 44100))
(assert-list-eq "an order of 255 ends a song that marks its end, and is a pattern of one that does not" (list 21168 (* 3 21168)) (list (tt-orders :t) (tt-orders :nil)))

;an XM whose instrument has no samples, and a note on it: the map of such
;an instrument is of no sample for each key, as libxmp has it, where it
;was empty and the note's look in it failed, sweet flavour.xm
(defun tt-xm (insnum instruments)
	; (tt-xm insnum instruments) -> str
	;an XM of so many instruments, their bytes
	(cat "Extended Module: " (tt-zeros 20) (char 0x1a) (tt-zeros 20) (char 0x104 2)
		;its header: 276 bytes, a song of 1 order, 1 channel, 1 pattern and
		;its instruments, linear, speed 6, tempo 125, its orders
		(char 276 4) (char 1 2) (char 0 2) (char 1 2) (char 1 2) (char insnum 2) (char 1 2) (char 6 2)
		(char 125 2) (tt-zeros 256)
		;a pattern of 1 row, its cell note 55 of instrument 1
		(char 9 4) (char 0) (char 1 2) (char 5 2) (char 55) (char 1) (char 0) (char 0) (char 0)
		instruments))
;the instrument, its 29 bytes, no samples
(defq xm_song (module-read (tt-xm 1 (cat (char 29 4) (tt-zeros 22) (char 0) (char 0 2)))))
(assert-list-eq "an XM instrument of no samples, a map of 96 keys, and a note on it, the song measured" '(96 :t)
	(list (length (. (first (. xm_song :find :instruments)) :find :map)) (> (tracker-length xm_song 44100) 0)))
;an XM instrument a packer has cut the map and the envelopes from, its
;header 33 bytes and a sample after it: each key plays that sample, and
;what is after it is read from the right place, the next instrument's name
(defq xm_song (module-read (tt-xm 2 (cat
		(char 33 4) (tt-text "cut" 22) (char 0) (char 1 2) (char 40 4)
		;the sample's header, of 4 bytes, volume 64, and its bytes
		(char 4 4) (char 0 4) (char 0 4) (char 64) (char 0) (char 0) (char 128) (char 0) (char 0) (tt-text "smp" 22)
		(tt-bytes '(1 2 3 4))
		(char 29 4) (tt-text "second" 22) (char 0) (char 0 2))))
	xm_cut (first (. xm_song :find :instruments)))
(assert-list-eq "an XM instrument of a short header, its sample had, the instrument after it read from its place" '(1 4 0 "second")
	(list (length (. xm_song :find :samples)) (. (first (. xm_song :find :samples)) :find :length) (. xm_cut :find :first)
		(. (second (. xm_song :find :instruments)) :find :name)))
(assert-list-eq "each of its keys that sample" (map! (# 0) '() 0 96) (. xm_cut :find :map))
;an IT's pattern that says it has no rows is an empty one of 64, as one of
;no place in the file is: the rows of the pattern of (tt-it) are at 842
(defq it_bytes (tt-it notes) it_song (module-read (cat (slice it_bytes 0 842) (tt-le 0 2) (slice it_bytes 844 -1))))
(assert-list-eq "an IT pattern of no rows is one of 64, and the song is measured" '((64) :t) (list (. it_song :find :rows) (> (tracker-length it_song 44100) 0)))
;an S3M's volume, the byte of its header the song starts at: none said by
;a Scream Tracker before 3.20 is all of it, and more than 64 is 64
(defun tt-s3m (gv version)
	; (tt-s3m gv version) -> str
	;an S3M of one channel, one order, no instruments, an empty pattern
	(cat (tt-text "test" 28) (tt-bytes '(0x1a 16 0 0))
		(tt-le 1 2) (tt-le 0 2) (tt-le 1 2) (tt-le 0 2) (tt-le version 2) (tt-le 2 2) "SCRM"
		(tt-bytes (list gv 6 125 48 0 0)) (tt-zeros 10)
		(tt-bytes (cat '(0) (map! (# 255) '() 0 31)))
		;its order, where its pattern is, in 16s, and the pattern at 112
		(tt-bytes '(0)) (tt-le 7 2) (tt-zeros 13)
		(tt-le 66 2) (tt-zeros 64)))
(assert-list-eq "an S3M's volume, of its header" '("S3M" 32 64 0 64)
	(cat (list (. (module-read (tt-s3m 32 0x1320)) :find :kind))
		(map (# (. (module-read (tt-s3m (first %0) (second %0))) :find :global))
			'((32 0x1320) (0 0x1300) (0 0x1320) (100 0x1320)))))
(assert-eq "and the song starts at it" 32 (. (tracker-player (module-read (tt-s3m 32 0x1320)) 44100) :find :gvol))
;bytes of no tag are a Soundtracker's MOD if they could be one; those with
;another tracker's tag that its own reader would not take are damaged, no
;module: an S3M's tag on what is not one
(defq st_bytes (cat (tt-zeros 470) (tt-bytes '(1)) (tt-zeros 1153)))
(assert-list-eq "bytes of no tag that could be a Soundtracker's MOD are one, not those with an S3M's tag, nor an IT's, its volume more than any" '("MOD" :nil :nil)
	(list (. (module-read st_bytes) :find :kind) (module-read (cat (slice st_bytes 0 44) "SCRM" (slice st_bytes 48 -1)))
		(module-read (cat "IMPM" (slice st_bytes 4 48) (tt-bytes '(200)) (slice st_bytes 49 -1)))))
(assert-list-eq "module-tagged?, each tracker's that has one" '(:t :t :t :t :t :t :nil :nil :nil)
	(map (const module-tagged?) (list "IMPM" "Extended Module: " (cat (tt-zeros 44) "SCRM") "MMD1" "THX\x00" "HVL\x01"
		"MMDx" "THX sound" (tt-mod '()))))
