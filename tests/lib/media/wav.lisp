(report-header "Sound: WAV, its head read whatever chunks it has, and written")
(import "lib/media/wav.inc")

;files made and read through a pipeline are in tests/lib/media/stages

(defun wv-chunk (id body)
	; (wv-chunk id body) -> str
	;a chunk of RIFF, of an odd length a byte after it
	(cat id (char (length body) +int_size) body (if (= 1 (logand (length body) 1)) (char 0) "")))
(defun wv-fmt (kind channels rate bits)
	; (wv-fmt kind channels rate bits) -> str
	(defq frame (* channels (/ bits 8)))
	(wv-chunk "fmt " (cat (char kind +short_size) (char channels +short_size) (char rate +int_size)
		(char (* rate frame) +int_size) (char frame +short_size) (char bits +short_size))))
(defun wv-file (&rest chunks)
	; (wv-file chunk ...) -> str
	(defq body (apply (const cat) (cat (list "WAVE") chunks)))
	(cat "RIFF" (char (length body) +int_size) body))
(defun wv-info (data)
	; (wv-info data) -> ((rate channels bits byte_count) bytes_after)
	;what it is said to be, and what is left of the stream
	(defq stream (string-stream data))
	(list (WAV-info stream) (ifn (read-blk stream 100) "")))

(defq wv_pcm (wv-fmt 1 2 44100 16) wv_data (wv-chunk "data" "abcdefgh") wv_not '(-1 -1 -1 -1))
(assert-list-eq "PCM of 16 bit stereo, the stream left at its samples" '((44100 2 16 8) "abcdefgh")
	(wv-info (wv-file wv_pcm wv_data)))
(assert-list-eq "chunks of other things stepped over, one of an odd length too" '((44100 2 16 8) "abcdefgh")
	(wv-info (wv-file (wv-chunk "LIST" "odd") wv_pcm (wv-chunk "fact" "even") wv_data)))
(assert-list-eq "samples that are not PCM" wv_not (first (wv-info (wv-file (wv-fmt 3 2 44100 32) wv_data))))
(assert-list-eq "samples before what they are is said" wv_not (first (wv-info (wv-file wv_data wv_pcm))))
(assert-list-eq "none at all" wv_not (first (wv-info (wv-file wv_pcm))))
(assert-list-eq "RIFF of another kind" wv_not (first (wv-info (cat "RIFF" (char 4 +int_size) "AVI " wv_pcm wv_data))))
(assert-list-eq "a file cut short in its head" wv_not (first (wv-info (slice (wv-file wv_pcm wv_data) 0 30))))
(assert-list-eq "an empty one" wv_not (first (wv-info "")))
(assert-list-eq "and no stream" wv_not (WAV-info :nil))

;one written: a head of no length, the samples, then the length put in
(defq wv_out (memory-stream))
(WAV-head wv_out 16000)
(write-blk wv_out "123456")
(WAV-tail wv_out 16000 6)
(stream-seek wv_out 0 +from_start)
(assert-eq "written, it is byte for byte what the format says"
	(wv-file (wv-fmt 1 1 16000 16) (wv-chunk "data" "123456")) (read-blk wv_out 100))
(assert-eq "a .wav is read by this" ".wav" (first (sound-loader-of "a/b.wav")))
