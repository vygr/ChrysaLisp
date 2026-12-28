;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; aac, the sound of films, AAC-LC, ISO/IEC 14496-3, our own decoder
;
; A packet of the sound of an mp4 is a raw data block: elements, each a
; channel, a pair of them, or something to step over, till END. A channel
; is its window, which bands of its spectrum are coded by which Huffman
; book, a scale for each band, and the spectrum, 1024 lines, or 8 short
; windows of 128. (aac-config setup) says what the setup of the track,
; its esds, says: the object type, the rate and the channels.
; (aac-decoder config) holds what a channel carries from one block to
; the next, (aac-decode decoder packet) gives the 1024 samples of each
; channel of a packet. Of more than two channels, 5.1 or 7.1, only the
; centre and the front pair are read, and made the front pair with the
; centre in each at 0.707, a downmix to two.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./huff.inc")
(import "./bits.inc")
(import "./mdct.inc")
(import "./noise.inc")
(import "./sbr.inc")
(import "./struct.inc")

;what the setup of a track says, (aac-config)
(enums +aac_config 0
	(enum type rate_index rate channels sbr ps))

;the most a core's rate may be for its SBR to be there and not said
(defq +aac_sbr_unsaid 24000)

;module
(env-push)

(import "./aac_tables.inc")

(ffi (path-to-absolute "./media_lpc") lpc-filter)
; (lpc-filter out start count step lpc) -> out
(ffi (path-to-absolute "./media_dequant") aac-native-dequant)
; (aac-native-dequant out q from to pow gain) -> out

;what the functions read as they run: a module's names are gone by then,
;and a + constant is put in the code as it is read, this one map
(defq +aac (Emap))

(defq *aac_rates* '(96000 88200 64000 48000 44100 32000 24000 22050 16000 12000 11025 8000 7350)
	;the object type of one of more than 5 bits, the index of a rate that is
	;given, and the syncs of the extensions after a config
	+aac_type_more 31 +aac_rate_given 15
	+aac_sync_sbr 0x2b7 +aac_sync_ps 0x548
	;the descriptors of an esds, and what the flags of the first say is there
	+aac_tag_stream 3 +aac_tag_decoder 4 +aac_tag_setup 5
	+aac_es_depends 0x80 +aac_es_url 0x40 +aac_es_clock 0x20
	;the kinds of fill that are SBR, with a sum or not
	+aac_fill_sbr 13 +aac_fill_sbr_crc 14
	;the lines of a short window, and where the first is in a block
	+aac_short 128 +aac_short_at 448
	;the kinds of element
	+aac_sce 0 +aac_cpe 1 +aac_cce 2 +aac_lfe 3 +aac_dse 4 +aac_pce 5 +aac_fil 6 +aac_end 7
	;the windows
	+aac_only_long 0 +aac_long_start 1 +aac_eight_short 2 +aac_long_stop 3
	;the books that are not Huffman books of the spectrum
	+aac_zero 0 +aac_noise 13 +aac_intensity2 14 +aac_intensity 15)

;;;;;;;;;;;;;;;;;
; the Huffman books
;;;;;;;;;;;;;;;;;

(defun aac-huff (in table)
	; (aac-huff reader table) -> index
	;the code next, what it stands for, by the native reader of a book's
	;table, lib/media/lisp.vp media_huff
	(bits-huff in table))

(defun aac-descriptor (s at)
	; (aac-descriptor str at) -> (tag len body_at)
	;a descriptor of an esds, its tag, and its length of 1 to 4 bytes of
	;7 bits each, the top bit set but in the last
	(defq tag (code s 1 at) len 0 more :t)
	(setq at (inc at))
	(while more
		(defq b (code s 1 at))
		(setq len (logior (<< len 7) (logand b 127)) at (inc at) more (/= 0 (logand b 128))))
	(list tag len at))

(defun aac-esds (s)
	; (aac-esds str) -> :nil | str
	;the AudioSpecificConfig of what is in an esds box, past its version
	(defq at 4 end (length s) found :nil)
	(while (and (not found) (< at end))
		(bind '(tag len body) (aac-descriptor s at))
		(case tag
			;ES_Descriptor: its id, flags, and what the flags say is there
			(+aac_tag_stream (defq flags (code s 1 (+ body 2)) at (+ body 3))
				(if (/= 0 (logand flags +aac_es_depends)) (setq at (+ at 2)))
				(if (/= 0 (logand flags +aac_es_url)) (setq at (+ at 1 (code s 1 at))))
				(if (/= 0 (logand flags +aac_es_clock)) (setq at (+ at 2))))
			;DecoderConfigDescriptor: 13 bytes, then what it holds
			(+aac_tag_decoder (setq at (+ body 13)))
			;DecoderSpecificInfo, the setup
			(+aac_tag_setup (setq found (slice s body (+ body len))))
			(:t (setq at (+ body len)))))
	found)

(defun aac-type (in)
	; (aac-type reader) -> type
	(defq type (bits-get in 5))
	(if (= type +aac_type_more) (+ 32 (bits-get in 6)) type))

(defun aac-config (setup)
	; (aac-config setup) -> :nil | (type rate_index rate channels sbr ps)
	;what an AudioSpecificConfig says: the object type, the index of its
	;rate, the rate, the channels, and if SBR and parametric stereo are
	;there, HE-AAC and its v2, the core then the type, ps :no if it is said
	;not to be, :nil if it is not said. They are said first, their types
	;before the core's, or after its config by the sync extensions, which a
	;decoder of AAC-LC alone does not read
	(when (>= (length setup) 2)
		(defq in (bits-of setup) end (* 8 (length setup)) type (aac-type in) sbr :nil ps :nil)
		(defq index (bits-get in 4)
			rate (if (= index +aac_rate_given) (bits-get in 24) (elem-get (. +aac :find :rates) (min index 12)))
			channels (bits-get in 4))
		(when (or (= type +aac_type_sbr) (= type +aac_type_ps))
			(setq sbr :t ps (= type +aac_type_ps))
			(if (= (bits-get in 4) +aac_rate_given) (bits-skip in 24))
			(setq type (aac-type in)))
		(when (= type +aac_type_lc)
			;the GASpecificConfig: frame length, depends on a core and its
			;delay, an extension flag
			(bits-skip in 1)
			(if (= (bits-1 in) 1) (bits-skip in 14))
			(bits-skip in 1)
			(and (not sbr) (>= (- end (bits-at in)) 16) (= (bits-get in 11) +aac_sync_sbr) (= (aac-type in) +aac_type_sbr)
				(= (bits-1 in) 1)
				(progn
					(setq sbr :t)
					(if (= (bits-get in 4) +aac_rate_given) (bits-skip in 24))
					;PS said there, or said not, :no
					(and (>= (- end (bits-at in)) 12) (= (bits-get in 11) +aac_sync_ps)
						(setq ps (if (= (bits-1 in) 1) :t :no))))))
		(list type index rate channels sbr ps)))

(defun aac-track-config (track)
	; (aac-track-config track) -> :nil | config
	;of a sound track of an mp4, from its esds, or one in a QuickTime wave,
	;or as Matroska has it, the AudioSpecificConfig alone, :asc
	(if (defq asc (. track :find :asc)) (aac-config asc)
		(defq config (. track :find :config)
			esds (some (# (if (eql (first %0) "esds") (second %0))) config))
		(unless esds
			(when (defq wave (some (# (if (eql (first %0) "wave") (second %0))) config))
				;the boxes of the wave, each its size, 4 bytes high first, and name
				(defq at 0)
				(while (and (not esds) (<= (+ at 8) (length wave)))
					(defq size (code-be wave 4 at))
					(if (eql (slice wave (+ at 4) (+ at 8)) "esds")
						(setq esds (slice wave (+ at 8) (min (length wave) (+ at size)))))
					(setq at (+ at (max size 8))))))
		(and esds (defq setup (aac-esds esds)) (aac-config setup))))

;;;;;;;;;;;;;;;;;;;;;
; a channel's window
;;;;;;;;;;;;;;;;;;;;;

(defun aac-ics-info (in rate_index)
	; (aac-ics-info reader rate_index) -> info
	;its window, its shape, how many bands are coded, and the groups of
	;short windows, how many windows in each, and the bands' bounds
	(bits-1 in)
	(defq sequence (bits-get in 2) shape (bits-1 in) info (Emap))
	(cond
		((= sequence +aac_eight_short)
			(defq max_sfb (bits-get in 4) grouping (bits-get in 7) lengths (list 1))
			;a 1 of the grouping puts the next window in the group before it
			(each! (lambda () (if (/= 0 (logand grouping (<< 1 (- 6 (!)))))
						(elem-set lengths -2 (inc (last lengths)))
						(push lengths 1))) '() 0 7)
			(scatter info :windows 8 :lengths lengths :bands (elem-get (. +aac :find :bands_short) rate_index)))
		(:t (defq max_sfb (bits-get in 6))
			;no prediction in AAC-LC
			(if (/= 0 (bits-1 in)) (throw "aac: prediction is not of AAC-LC" sequence))
			(scatter info :windows 1 :lengths (list 1) :bands (elem-get (. +aac :find :bands_long) rate_index))))
	(scatter info :sequence sequence :shape shape :max_sfb max_sfb))

(defun aac-sections (in info)
	; (aac-sections reader info) -> ((book ...) ...)
	;the book of each band of each group, in runs
	(defq short (= (. info :find :sequence) +aac_eight_short)
		bits (if short 3 5) escape (dec (<< 1 bits)) max_sfb (. info :find :max_sfb))
	(map (lambda (&ignore)
			(defq books (cap max_sfb (list)))
			(while (< (length books) max_sfb)
				(defq book (bits-get in 4) run 0 more escape)
				(while (= more escape)
					(setq more (bits-get in bits) run (+ run more)))
				(times run (push books book)))
			books)
		(. info :find :lengths)))

(defun aac-scales (in info sections global)
	; (aac-scales reader info sections global) -> ((scale ...) ...)
	;the scale of each band of each group: of a spectral book, from the
	;global gain by the differences; of intensity, its position; of noise,
	;its energy, the first of 9 bits of its own
	(defq scale global position 0 noise (- global 90) first_noise :t)
	(map (lambda (books)
			(map (lambda (book)
					(cond
						((= book +aac_zero) 0)
						((or (= book +aac_intensity) (= book +aac_intensity2))
							(setq position (+ position (- (aac-huff in (. +aac :find :sf)) 60))))
						((= book +aac_noise)
							(if first_noise
								(setq first_noise :nil noise (+ noise (- (bits-get in 9) 256)))
								(setq noise (+ noise (- (aac-huff in (. +aac :find :sf)) 60)))))
						(:t (setq scale (+ scale (- (aac-huff in (. +aac :find :sf)) 60))))))
				books))
		sections))

(defun aac-pulses (in)
	; (aac-pulses reader) -> (start (offset amp) ...)
	(defq count (inc (bits-get in 2)) start (bits-get in 6))
	(cat (list start) (map! (lambda () (list (bits-get in 5) (bits-get in 4))) '() 0 count)))

(defun aac-tns (in info)
	; (aac-tns reader info) -> (((length direction (coef ...)) ...) ...)
	;the filters of each window, each over so many bands down from the top,
	;its direction and its coefficients, as the indices they were sent as
	(defq short (= (. info :find :sequence) +aac_eight_short))
	(map! (lambda () (defq count (bits-get in (if short 1 2)) filters (list))
			(when (> count 0)
				(defq res (bits-1 in))
				(times count
					(defq len (bits-get in (if short 4 6)) order (bits-get in (if short 3 5)))
					(cond
						((> order 0)
							(defq direction (bits-1 in) compress (bits-1 in)
								bits (- (+ res 3) compress))
							(push filters (list len direction
									(map! (lambda () (bits-get in bits)) '() 0 order) res compress)))
						(:t (push filters (list len 0 (list) res 0))))))
			filters) '() 0 (. info :find :windows)))

;;;;;;;;;;;;;;;;;;;;;;;;;
; the spectrum of a channel
;;;;;;;;;;;;;;;;;;;;;;;;;

;each spectral book: values a code, signed or not, the largest, and the base
(defq *aac_book_kinds* '(
		(4 :t 1 3) (4 :t 1 3) (4 :nil 2 3) (4 :nil 2 3) (2 :t 4 9) (2 :t 4 9)
		(2 :nil 7 8) (2 :nil 7 8) (2 :nil 12 13) (2 :nil 12 13) (2 :nil 16 17)))

(defun aac-escape (in)
	; (aac-escape reader) -> num
	;a value of 16 or more of book 11: so many 1s and a 0, then 4 bits more
	;than there were 1s
	(defq ones 0)
	(while (= (bits-1 in) 1) (setq ones (inc ones)))
	(+ (<< 1 (+ ones 4)) (bits-get in (+ ones 4))))

(defun aac-values (in book)
	; (aac-values reader book) -> (value ...)
	;the 2 or 4 values of the next code of a book, signed
	(bind '(dims signed top base) (elem-get (. +aac :find :kinds) (dec book)))
	(defq index (aac-huff in (elem-get (. +aac :find :spectral) (dec book)))
		values (if (= dims 4)
			(list (/ index (* base base base)) (% (/ index (* base base)) base) (% (/ index base) base) (% index base))
			(list (/ index base) (% index base))))
	(cond
		(signed (map (# (- %0 top)) values))
		(:t ;a sign bit after the code for each that is not 0, then escapes
			(setq values (map (# (if (and (/= %0 0) (= (bits-1 in) 1)) (neg %0) %0)) values))
			(if (= book 11)
				(map (# (if (= (abs %0) 16) (* (if (< %0 0) -1 1) (aac-escape in)) %0)) values)
				values))))

(defun aac-book-values ((dims signed top base))
	; (aac-book-values kind) -> (values kind)
	;of a book, each code's values for the native reader, lib/media/lisp.vp
	;media_aac_values: 6 bits each and 16 more than it is, the first highest,
	;signed as the book has them; and what kind of book it is to that reader
	(list (reduce! (lambda (out) (defq index (!)) (push out (reduce (# (+ (<< %0 6) 16 (if signed (- %1 top) %1)))
						(if (= dims 4)
							(list (/ index (* base base base)) (% (/ index (* base base)) base) (% (/ index base) base) (% index base))
							(list (/ index base) (% index base)))
						0))) '() (nums) 0 (if (= dims 4) (* base base base base) (* base base)))
		(+ (if (= dims 4) 2 0) (if signed 4 0) (if (= base 17) 8 0))))

(defun aac-spectrum (in info sections)
	; (aac-spectrum reader info sections) -> nums
	;the 1024 quantised lines, of a long window, or of 8 short ones one
	;after the other, 128 each. A group's lines are sent band by band, each
	;band of each of its windows in turn
	;each band of each window by the native reader, lib/media/lisp.vp
	;media_aac_values, as aac-values reads them one code at a time
	(defq bands (. info :find :bands) window 0 max_sfb (. info :find :max_sfb)
		size (if (= (. info :find :sequence) +aac_eight_short) +aac_short +aac_frame) out (fill (nums) +aac_frame 0)
		native (. +aac :find :values) tables (. +aac :find :spectral) books_values (. +aac :find :book_values))
	(each (lambda (count books)
			(each! (lambda () (defq sfb (!)) (defq book (elem-get books sfb) from (elem-get bands sfb) to (elem-get bands (inc sfb))
						w window)
					(times count
						(when (<= 1 book 11)
							(bind '(values kind) (elem-get books_values (dec book)))
							(native in (elem-get tables (dec book)) values out (+ (* w size) from) (+ (* w size) to) kind))
						(setq w (inc w)))) '() 0 max_sfb)
			(setq window (+ window count)))
		(. info :find :lengths) sections)
	out)

(defun aac-channel (in info rate_index &optional common)
	; (aac-channel reader info rate_index [common]) -> channel
	;an individual channel stream: its gain, window, unless it has the one
	;of its pair, sections, scales, pulses, TNS and spectrum
	(defq ch (Emap) global (bits-get in 8))
	(unless common (setq info (aac-ics-info in rate_index)))
	(defq sections (aac-sections in info) scales (aac-scales in info sections global) pulses :nil tns :nil)
	(when (= (bits-1 in) 1)
		(if (= (. info :find :sequence) +aac_eight_short) (throw "aac: pulses in short windows" 0))
		(setq pulses (aac-pulses in)))
	(if (= (bits-1 in) 1) (setq tns (aac-tns in info)))
	(if (= (bits-1 in) 1) (throw "aac: gain control is not of AAC-LC" 0))
	(scatter ch :info info :sections sections :scales scales :pulses pulses :tns tns
		:spectrum (aac-spectrum in info sections)))

;;;;;;;;;;;;;;;;;;;
; a block of a packet
;;;;;;;;;;;;;;;;;;;

(defun aac-sbr (decoder element)
	; (aac-sbr decoder element) -> sbr
	;the SBR of an element, made as it is first wanted
	(defq sbrs (. decoder :find :sbr))
	(while (<= (length sbrs) element) (push sbrs (sbr-new (. decoder :find :rate) (. decoder :find :ps))))
	(elem-get sbrs element))

(defun aac-block (decoder packet)
	; (aac-block decoder packet) -> (channel ...) | :nil
	;the channels of a raw data block, the elements read till END, and how
	;many bits it took
	(defq in (bits-of packet) channels (list) rate_index (. decoder :find :rate_index)
		kind 0 element -1 element_kind 0)
	;of more than two channels only the centre and the front pair are wanted,
	;the elements to the first pair: what is after it is not read, its
	;blocks are its length
	(defq front (> (. decoder :find :channels) 2))
	(while (and (/= (setq kind (bits-get in 3)) +aac_end)
			;past the front pair a fill still read, its SBR after it
			(nand front (/= kind +aac_fil) (some (# (eql (. %0 :find :pair) :right)) channels)))
		(bits-get in 4)
		;each channel the element it is of, its SBR the data of a fill after it
		(if (or (= kind +aac_sce) (= kind +aac_cpe) (= kind +aac_lfe))
			(setq element (inc element) element_kind (if (= kind +aac_cpe) 1 0)))
		(cond
			((or (= kind +aac_sce) (= kind +aac_lfe))
				(push channels (scatter (aac-channel in :nil rate_index) :element element :kind 0)))
			((= kind +aac_cpe)
				(defq common (bits-1 in) info :nil ms :nil ms_mask :nil)
				(when (= common 1)
					(setq info (aac-ics-info in rate_index) ms (bits-get in 2))
					(if (= ms 1)
						(setq ms_mask (map (lambda (&ignore)
									(map! (lambda () (bits-1 in)) '() 0 (. info :find :max_sfb)))
								(. info :find :lengths)))))
				(defq left (aac-channel in info rate_index (= common 1))
					right (aac-channel in info rate_index (= common 1)))
				(scatter left :ms ms :ms_mask ms_mask :pair :left :element element :kind 1)
				(scatter right :ms ms :ms_mask ms_mask :pair :right :element element :kind 1)
				(push channels left right))
			((= kind +aac_dse)
				;data, stepped over: aligned or not, and its length
				(defq align (bits-1 in) count (bits-get in 8))
				(if (= count 255) (setq count (+ count (bits-get in 8))))
				(if (= align 1) (bits-seek in (* 8 (/ (+ (bits-at in) 7) 8))))
				(bits-skip in (* 8 count)))
			((= kind +aac_fil)
				;fill, its 4 bits of count were read as the tag: of a stream with
				;SBR, the SBR of the element before it, else stepped over
				(bits-skip in -4)
				(defq count (bits-get in 4))
				(if (= count 15) (setq count (+ count (bits-get in 8) -1)))
				(defq at (bits-at in))
				(when (and (> count 0) (>= element 0) (. decoder :find :sbr))
					(defq type (bits-get in 4))
					;SBR not said is taken from the first block only, as a player has
					;the rate of the first; after it the core's band alone
					(when (and (or (= type +aac_fill_sbr) (= type +aac_fill_sbr_crc)) (or (. decoder :find :sbr_on) (= (. decoder :find :blocks) 0)))
						(. decoder :insert :sbr_on :t)
						(sbr-read (aac-sbr decoder element) in (= type +aac_fill_sbr_crc) count element_kind)))
				(bits-seek in (+ at (* 8 count))))
			(:t (throw "aac: an element not of AAC-LC" kind))))
	(scatter decoder :bits (bits-at in) :blocks (inc (. decoder :find :blocks)))
	channels)

;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the spectrum to samples
;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun aac-power (x n)
	(defq p +double_1)
	(times n (setq p (* p x)))
	p)

(defun aac-root (x n)
	; (aac-root x n) -> double
	;the nth root of a double of 1 or more, by Newton's steps, from above it,
	;so each is less than the one before till it is there: a step that is
	;not less ends it, as the last bit may go to and fro
	(defq r (if (> x +double_1) x +double_1) last (+ r +double_1))
	(while (< r last)
		(setq last r r (/ (+ (* (n2d (dec n)) r) (/ x (aac-power r (dec n)))) (n2d n))))
	last)

(defun aac-windows (n)
	; (aac-windows n) -> (sine kbd)
	;the rising halves of the windows, alpha 4 for the long, 6 for the short
	(list (mdct-sine n) (mdct-kbd n (if (= n +aac_frame) 4 6))))

(defun aac-tables ()
	; (aac-tables) -> tables
	;made the once, as the first decoder is
	(unless (. +aac :find :made)
		(defq gain (cap 512 (doubles)) step (sqrt (sqrt +double_2)) g +double_1 pow (cap 8192 (doubles +double_0)))
		;2^(0.25 (i - 100)), i from 0 to 255, and 2^(0.25 i) from -100
		(times 100 (setq g (/ g step)))
		(times 512 (push gain g) (setq g (* g step)))
		;|v|^(4/3), to 8191
		(each! (# (defq v (n2d (!))) (push pow (* v (aac-root v 3)))) '() 1 8192)
		;the native reader of codes, taken now, not as this is read
		(. +aac :insert :values (ffi "lib/media/media_aac_values"))
		(. +aac :insert :made (scatter (Emap) :gain gain :pow pow
				:long (aac-windows +aac_frame) :short (aac-windows +aac_short)
				:dct_long (mdct-tables +aac_frame) :dct_short (mdct-tables +aac_short))))
	(. +aac :find :made))

;the bands TNS may filter at most, of a long window and a short, by rate
(defq *aac_tns_long* '(31 31 34 40 42 51 46 46 42 42 42 39 39)
	*aac_tns_short* '(9 9 10 14 14 14 14 14 14 14 14 14 14))

(defun aac-dequant (ch tables)
	; (aac-dequant channel tables) -> doubles
	;the 1024 lines of a channel, each |v|^(4/3) by the gain of its band,
	;the pulses added to them first; noise and intensity bands left 0
	(defq info (. ch :find :info) q (. ch :find :spectrum) bands (. info :find :bands)
		short (= (. info :find :sequence) +aac_eight_short) size (if short +aac_short +aac_frame)
		pow (. tables :find :pow) gain (. tables :find :gain) out (fill (doubles) +aac_frame +double_0) window 0)
	(when (defq pulses (. ch :find :pulses))
		(setq q (cat q))
		(defq k (elem-get bands (first pulses)))
		(each! (lambda ((offset amp))
				(setq k (+ k offset))
				(elem-set q k (if (> (elem-get q k) 0) (+ (elem-get q k) amp) (- (elem-get q k) amp))))
			(list pulses) 1 -1))
	(each (lambda (count books scales)
			(each! (lambda () (defq sfb (!)) (defq book (elem-get books sfb))
					(when (<= 1 book 11)
						(defq g (elem-get gain (elem-get scales sfb)) w window)
						;each window of the group, native, lib/media/lisp.vp media_dequant
						(times count
							(aac-native-dequant out q (+ (* w size) (elem-get bands sfb)) (+ (* w size) (elem-get bands (inc sfb))) pow g)
							(setq w (inc w))))) '() 0 (. info :find :max_sfb))
			(setq window (+ window count)))
		(. info :find :lengths) (. ch :find :sections) (. ch :find :scales))
	out)

(defun aac-noise (ch out tables decoder)
	; (aac-noise channel lines tables decoder)
	;each band of noise filled, random lines of the band's energy
	(defq info (. ch :find :info) bands (. info :find :bands) window 0
		size (if (= (. info :find :sequence) +aac_eight_short) +aac_short +aac_frame) seed (. decoder :find :seed))
	(each (lambda (count books scales)
			(each! (lambda () (defq sfb (!)) (when (= (elem-get books sfb) +aac_noise)
						(defq w window)
						(times count
							;the band's noise made once to know its energy, then again
							;from the same seed into the lines, by the scale it gives
							(defq from (+ (* w size) (elem-get bands sfb)) to (+ (* w size) (elem-get bands (inc sfb)))
								values (fill (doubles) (- to from) +double_0))
							(noise-fill values 0 (- to from) seed +double_1)
							(defq energy (nums-sum (nums-mul values values)))
							(setq seed (noise-fill out from to seed (if (> energy +double_0)
										(/ (elem-get (. tables :find :gain) (+ 100 (elem-get scales sfb))) (sqrt energy)) +double_0)))
							(setq w (inc w))))) '() 0 (. info :find :max_sfb))
			(setq window (+ window count)))
		(. info :find :lengths) (. ch :find :sections) (. ch :find :scales))
	(. decoder :insert :seed seed))

(defun aac-stereo (left right l r tables)
	; (aac-stereo left right l_lines r_lines tables)
	;of a pair: M/S, L = M + S and R = M - S, sent only with a common
	;window, :ms :nil without one; and intensity, R the L of the band by
	;its position, its sign by its book and by the M/S mask, by the right's
	;window, which is the left's when common
	(defq info (. right :find :info) bands (. info :find :bands) window 0
		size (if (= (. info :find :sequence) +aac_eight_short) +aac_short +aac_frame)
		ms (. left :find :ms) mask (. left :find :ms_mask) gain (. tables :find :gain))
	(each (lambda (count rbooks rscales)
			(defq g (!))
			(each! (lambda () (defq sfb (!)) (defq rbook (elem-get rbooks sfb)
						used (and ms (or (= ms 2) (and (= ms 1) (= 1 (elem-get (elem-get mask g) sfb))))) w window)
					(times count
						(defq from (+ (* w size) (elem-get bands sfb)) to (+ (* w size) (elem-get bands (inc sfb))))
						(cond
							((or (= rbook +aac_intensity) (= rbook +aac_intensity2))
								(defq scale (elem-get gain (- 100 (elem-get rscales sfb))))
								(if (= rbook +aac_intensity2) (setq scale (neg scale)))
								(and (= ms 1) used (setq scale (neg scale)))
								(each! (# (elem-set r (!) (* %0 scale))) (list l) from to))
							((and used (< (elem-get (elem-get (. left :find :sections) g) sfb) +aac_noise) (< rbook +aac_noise))
								(each! (lambda (m s)
										(elem-set l (!) (+ m s))
										(elem-set r (!) (- m s))) (list l r) from to)))
						(setq w (inc w)))) '() 0 (. info :find :max_sfb))
			(setq window (+ window count)))
		(. info :find :lengths) (. right :find :sections) (. right :find :scales)))

(defun aac-tns-apply (ch out rate_index)
	; (aac-tns-apply channel lines rate_index)
	;each filter of each window, its parcor coefficients to those of a
	;filter, run over its bands, up or down
	(when (defq tns (. ch :find :tns))
		(defq info (. ch :find :info) bands (. info :find :bands)
			short (= (. info :find :sequence) +aac_eight_short) size (if short +aac_short +aac_frame)
			top_bands (min (. info :find :max_sfb)
				(elem-get (if short (. +aac :find :tns_short) (. +aac :find :tns_long)) rate_index)
				(dec (length bands))))
		(each (lambda (filters)
				(defq w (!) top (dec (length bands)))
				(each (lambda ((len direction coefs res compress))
						(defq bottom (max 0 (- top len)) order (length coefs))
						(when (> order 0)
							;the coefficients, sign extended, to sines, to a filter
							(defq bits (- (+ res 3) compress) half (<< 1 (- (+ res 3) 1))
								iqm (/ (+ (n2d half) +double_1/2) (/ (. +aac :find :pi) +double_2))
								iqp (/ (- (n2d half) +double_1/2) (/ (. +aac :find :pi) +double_2))
								parcor (map (lambda (c)
										(if (>= c (<< 1 (dec bits))) (setq c (- c (<< 1 bits))))
										(sin (/ (n2d c) (if (>= c 0) iqp iqm))))
									coefs)
								lpc (doubles +double_1))
							(each! (lambda () (defq k (!)) (defq b (cat lpc) p (elem-get parcor k))
									(push lpc p)
									(each! (# (elem-set lpc (!) (+ %0 (* p (elem-get b (- (inc k) (!))))))) (list b) 1 (inc k))) '() 0 order)
							(defq from (+ (* w size) (elem-get bands (min bottom top_bands)))
								to (+ (* w size) (elem-get bands (min top top_bands))))
							;the filter over the lines, down them if the direction says,
							;native, lib/media/lisp.vp media_lpc
							(if (> to from)
								(if (= direction 1) (lpc-filter out (dec to) (- to from) -1 lpc) (lpc-filter out from (- to from) 1 lpc))))
						(setq top bottom))
					filters))
			tns)))

(defun aac-decoder (config)
	; (aac-decoder config) -> decoder
	;what a channel carries from one block to the next: the half of its
	;window that overlaps the next, and the shape of its window. The native
	;of the DCT-IV is taken now, not as this is read
	(defq tables (aac-tables) zeros (fill (doubles) +aac_frame +double_0))
	(scatter (Emap) :rate_index (elem-get config +aac_config_rate_index) :rate (elem-get config +aac_config_rate)
		:channels (elem-get config +aac_config_channels)
		;SBR said, or a core of +aac_sbr_unsaid or less that may have it unsaid, which
		;is taken from the first fill that holds it; PS said, or unless said
		;not of one channel, or of a program config's, which may be one: used
		;as its extension is found in the SBR of a block of one channel alone
		:sbr_on (and (> (length config) +aac_config_sbr) (elem-get config +aac_config_sbr)) :blocks 0
		:sbr (and (or (and (> (length config) +aac_config_sbr) (elem-get config +aac_config_sbr)) (<= (elem-get config +aac_config_rate) +aac_sbr_unsaid)) (list))
		:ps (and (> (length config) +aac_config_ps)
			(or (eql (elem-get config +aac_config_ps) :t) (and (not (elem-get config +aac_config_ps)) (<= (elem-get config +aac_config_channels) 1))))
		:tables tables :dct4 (ffi "lib/media/media_dct4") :seed 1
		:overlap (map! (lambda () (cat zeros)) '() 0 8) :shape (map! (lambda () 0) '() 0 8)
		:zeros zeros :ones (nums-add (nums-scale zeros +double_0) (fill (doubles) +aac_frame +double_1))))

(defun aac-unfold (decoder lines n)
	; (aac-unfold decoder lines n) -> doubles
	(mdct-imdct (. decoder :find :dct4) (. (. decoder :find :tables) :find (if (= n +aac_frame) :dct_long :dct_short)) lines n))

(defun aac-imdct (decoder lines info c)
	; (aac-imdct decoder lines info channel) -> doubles
	;the 1024 samples of a channel's lines: the IMDCT, windowed, its first
	;half added to what the block before left, its second half left
	(defq tables (. decoder :find :tables) sequence (. info :find :sequence)
		shape (. info :find :shape) before (elem-get (. decoder :find :shape) c)
		long_rise (elem-get (. tables :find :long) before) long_fall (reverse (elem-get (. tables :find :long) shape))
		short_rise (elem-get (. tables :find :short) before) short_cur (elem-get (. tables :find :short) shape)
		short_fall (reverse short_cur) zeros (. decoder :find :zeros) ones (. decoder :find :ones))
	(defq whole (cond
			((= sequence +aac_eight_short)
				;eight short windows, each at 448 and 128 on, the first rising by
				;the shape before, those after by this one
				(defq acc (cat zeros zeros))
				(each! (lambda () (defq w (!)) (defq x (nums-mul (aac-unfold decoder (slice lines (* w +aac_short) (* (inc w) +aac_short)) +aac_short)
								(cat (if (= w 0) short_rise short_cur) short_fall))
							at (+ +aac_short_at (* w +aac_short)))
						(each (# (elem-set acc (+ at (!)) (+ (elem-get acc (+ at (!))) %0))) x)) '() 0 8)
				acc)
			(:t (nums-mul (aac-unfold decoder lines +aac_frame)
					(cat (if (= sequence +aac_long_stop) (cat (slice zeros 0 +aac_short_at) short_rise (slice ones 0 +aac_short_at)) long_rise)
						(if (= sequence +aac_long_start) (cat (slice ones 0 +aac_short_at) short_fall (slice zeros 0 +aac_short_at)) long_fall))))))
	(defq overlap (. decoder :find :overlap) out (nums-add (slice whole 0 +aac_frame) (elem-get overlap c)))
	(elem-set overlap c (slice whole +aac_frame (* 2 +aac_frame)))
	(elem-set (. decoder :find :shape) c shape)
	out)

(defun aac-decode (decoder packet)
	; (aac-decode decoder packet) -> ((doubles) ...)
	;the 1024 samples of each channel of a packet
	(defq tables (. decoder :find :tables) rate_index (. decoder :find :rate_index)
		channels (. decoder :insert :last (aac-block decoder packet))
		channels (. decoder :find :last)
		lines (map (lambda (ch)
				(defq out (aac-dequant ch tables))
				(aac-noise ch out tables decoder)
				out)
			channels))
	;the pairs, M/S and intensity, before TNS
	(each (lambda (ch l)
			(and (eql (. ch :find :pair) :left)
				(aac-stereo ch (elem-get channels (inc (!))) l (elem-get lines (inc (!))) tables)))
		channels lines)
	(each (# (aac-tns-apply %0 %1 rate_index)) channels lines)
	(defq out (map (# (aac-imdct decoder %1 (. %0 :find :info) (!))) channels lines))
	;with SBR each element's channels at twice the rate, 2048 samples
	(when (. decoder :find :sbr_on)
		(defq doubled (list))
		(each (lambda (ch)
				(when (or (= (. ch :find :kind) 0) (eql (. ch :find :pair) :left))
					(defq i (!) e (. ch :find :element)
						chans (if (= (. ch :find :kind) 1) (slice out i (+ i 2)) (slice out i (inc i))))
					(setq doubled (cat doubled (sbr-apply (aac-sbr decoder e) (. ch :find :kind) chans (= (length channels) 1))))))
			channels)
		(setq out doubled))
	;of more than two channels, the front pair with the centre before it in
	;each at 0.707, as a downmix to two has it; a recording in the centre
	;alone is heard on both
	(cond
		((and (> (. decoder :find :channels) 2) (defq i (some (# (if (eql (. %0 :find :pair) :left) (!))) channels)))
			(defq left (elem-get out i) right (elem-get out (inc i)))
			(when (> i 0)
				(defq centre (nums-scale (elem-get out (dec i)) (. +aac :find :centre)))
				(setq left (nums-add left centre) right (nums-add right centre)))
			(list left right))
		(out)))

;what the functions read as they run
(scatter +aac :rates *aac_rates* :sf (huff-table *aac_sf_book*) :spectral (map (const huff-table) *aac_books*)
	:kinds *aac_book_kinds*
	:book_values (map (const aac-book-values) *aac_book_kinds*)
	:bands_long *aac_bands_long* :bands_short *aac_bands_short*
	:tns_long *aac_tns_long* :tns_short *aac_tns_short* :made :nil :pi (mdct-pi)
	:centre (sqrt (/ +double_1 +double_2)))

;module
(export-symbols '(aac-config aac-track-config aac-decoder aac-decode))
(env-pop)
