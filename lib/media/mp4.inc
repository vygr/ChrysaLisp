;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; mp4, the films of phones and of the web, ISO base media and the
; QuickTime it came of, .mp4 .m4v .mov, as a reel, lib/media/reel.inc
;
; A file is boxes, each its size, 4 bytes high first, and a name of four
; letters, and a box may hold boxes. moov holds what the file is: a trak a
; track, its kind, vide or soun, its codec, avc1 hvc1 mp4a and the like,
; and the tables of its samples, where each is in the file, how long, its
; time, and which can be started from. mdat holds the samples, and may be
; before moov or after it. moov is read whole and the rest stepped over.
;
; (mp4-reel stream) gives the reel of the first video track: its packets
; are its samples in the order they are decoded, its rate the frames a
; second their times come to, and :shown when each is shown, which with
; B-frames is another order. :tracks says what every track is.
;
; The codec is the host's, src/host/video.cpp, for what it has one for,
; avc1 H.264 and hvc1 H.265, by VideoToolbox on macOS. (reel-codec) of a
; film it has none for gives :nil. Frame n is the one shown nth: the
; codec feeds the host the packets till that picture is out, and to go
; anywhere else it starts again from the key before it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/canvas/lisp.inc")
(import "service/gui/struct.inc")
(import "./reel.inc")

;module
(env-push)

(defun mp4-boxes (s at end)
	; (mp4-boxes str at end) -> ((name body end) ...)
	;the boxes from at to end of a str: each name, where what is in it
	;starts, and where it ends
	(defq out (list))
	(while (<= (+ at 8) end)
		(defq size (code-be s 4 at) name (slice s (+ at 4) (+ at 8)) head 8)
		(cond
			((= size 1) (setq size (code-be s 8 (+ at 8)) head 16))
			((= size 0) (setq size (- end at))))
		(cond
			((or (< size head) (> (+ at size) end)) (setq at end))
			(:t (push out (list name (+ at head) (+ at size)))
				(setq at (+ at size)))))
	out)

(defun mp4-in (s box path)
	; (mp4-in str box path) -> :nil | box
	;the first box down a path of names, in a box
	(each (lambda (name)
			(and box (setq box (some (# (if (eql (first %0) name) %0)) (mp4-boxes s (second box) (third box))))))
		path)
	box)

(defun mp4-moov (stream)
	; (mp4-moov stream) -> :nil | str
	;the moov box of a file, what is in it, its other boxes stepped over
	(defq end (stream-seek stream 0 +from_end) at 0 moov :nil)
	(while (and (not moov) (< (+ at 8) end))
		(stream-seek stream at +from_start)
		(defq head (read-blk stream 16))
		(when (and head (>= (length head) 8))
			(defq size (code-be head 4 0) skip 8)
			(cond
				((= size 1) (setq size (code-be head 8 8) skip 16))
				((= size 0) (setq size (- end at))))
			(cond
				((< size skip) (setq at end))
				((eql (slice head 4 8) "moov")
					(stream-seek stream (+ at skip) +from_start)
					(setq moov (read-blk stream (- size skip))))
				(:t (setq at (+ at size))))))
	moov)

(defun mp4-table (s box head width)
	; (mp4-table str box head width) -> ((n ...) ...)
	;the entries of a table box: after its version and flags, a count, and
	;the entries, each so many 4 byte numbers, head more bytes before them
	(when box
		(defq at (+ (second box) 8 head))
		(map! (lambda () (defq i (!)) (task-slice)
				(defq e (+ at (* i width 4)))
				(map! (# (code-be s 4 (+ e (* (!) 4)))) '() 0 width)) '() 0 (code-be s 4 (- at 4)))))

(defun mp4-config (s at end)
	; (mp4-config str at end) -> ((name str) ...)
	(map (lambda ((name body end)) (list name (slice s body end))) (mp4-boxes s at end)))

(defun mp4-edits (s trak track)
	; (mp4-edits str trak track) -> track
	;where the track begins, by its edit list, edts elst: :start the time,
	;of its own, that is shown first, and :delay how long, of its own time,
	;nothing of it is shown before that, an edit of no media first. What a
	;sample is shown at, of the film's time, is its shown less start, and
	;delay more. Each edit is its length, in the film's time, mvhd's, the
	;time of the track it starts at, -1 for none, and a rate. Only the
	;first edit with media is taken, as a player of a film from start to
	;end has it
	(scatter track :start 0 :delay 0)
	(when (defq elst (mp4-in s trak '("edts" "elst")))
		(defq at (second elst) wide (if (= (code s 1 at) 1) 8 4)
			count (code-be s 4 (+ at 4)) delay 0 found :nil)
		(setq at (+ at 8))
		(while (and (> count 0) (not found))
			(defq span (code-be s wide at) start (code-be s wide (+ at wide)))
			;signed, -1 an edit of no media; 8 bytes are a num as they are
			(if (= wide 4) (setq start (sign-extend start 32)))
			(if (< start 0)
				(setq delay (+ delay span))
				(setq found :t))
			(setq at (+ at wide wide 4) count (dec count)))
		(when found
			;the length of the empty edits, of the film's time to the track's
			(defq film (. track :find :film_scale))
			(scatter track :start start
				:delay (if (> film 0) (/ (* delay (. track :find :timescale)) film) 0))))
	track)

(defun mp4-tables-read (track s stbl)
	;the samples: their sizes
	(defq stsz (mp4-in s stbl '("stsz")) sizes (list))
	(when stsz
		(defq one (code-be s 4 (+ (second stsz) 4)) count (code-be s 4 (+ (second stsz) 8)))
		(setq sizes (if (= one 0)
				(map! (# (code-be s 4 (+ (second stsz) 12 (* (!) 4)))) '() 0 count)
				(map! (lambda () one) '() 0 count))))
	;where each chunk is, and how many samples each holds
	(defq chunks (cond
			((defq co (mp4-in s stbl '("stco"))) (map (const first) (mp4-table s co 0 1)))
			((defq co (mp4-in s stbl '("co64")))
				(map! (# (code-be s 8 (+ (second co) 8 (* (!) 8)))) '() 0 (code-be s 4 (+ (second co) 4))))
			((list)))
		runs (mp4-table s (mp4-in s stbl '("stsc")) 0 3) offsets (cap (length sizes) (list)) at 0 run 0 per 0)
	(each (lambda (chunk_at)
			;the run this chunk is in, the last that starts at or before it:
			;the runs are in order of the chunk they start at, and are stepped
			;through as the chunks are. A film may have a run a chunk
			(defq chunk (inc (!)))
			(while (and (< run (length runs)) (<= (first (elem-get runs run)) chunk))
				(setq per (second (elem-get runs run)) run (inc run)))
			(task-slice)
			(times per
				(when (< (length offsets) (length sizes))
					(push offsets chunk_at)
					(setq chunk_at (+ chunk_at (elem-get sizes (dec (length offsets))))))))
		chunks)
	;when each is, and which are keys, all of them if it does not say
	(defq when_at (cap (length sizes) (list)) clock 0)
	(each (lambda ((count delta)) (times count (push when_at clock) (setq clock (+ clock delta))))
		(ifn (mp4-table s (mp4-in s stbl '("stts")) 0 2) (list)))
	(defq keys (if (defq stss (mp4-in s stbl '("stss")))
			(map (# (dec (first %0))) (mp4-table s stss 0 1)) :all))
	;when each is shown: its time, and what ctts adds to it where frames
	;are decoded in another order than they are shown, B-frames. The
	;offsets are taken as signed, one may be before its time: version 1
	;says so, and QuickTime writes them so in version 0 as well
	(defq shown (cat when_at))
	(. track :insert :reordered (if (mp4-in s stbl '("ctts")) :t :nil))
	(when (defq ctts (mp4-in s stbl '("ctts")))
		(defq at 0)
		(each (lambda ((count offset))
				(setq offset (sign-extend offset 32))
				(times count
					(when (< at (length shown))
						(elem-set shown at (+ (elem-get shown at) offset))
						(setq at (inc at)))))
			(mp4-table s ctts 0 2)))
	(scatter track :sizes sizes :offsets offsets :times when_at :shown shown :keys keys :samples (length sizes)))

(defun mp4-tables (track)
	; (mp4-tables track) -> track
	;the tables of a track's samples, if they have not been read yet: where
	;each sample is in the file, how long, when it is decoded and shown,
	;and which are keys
	(unless (. track :find :sizes) (mp4-tables-read track (. track :find :moov) (. track :find :stbl)))
	track)

(defun mp4-track (s trak &optional film_scale)
	; (mp4-track str trak [film_scale]) -> track
	;what a track is, its kind, codec, size or sound and setup, how many
	;samples it has and where it begins
	(defq track (scatter (Emap) :film_scale (ifn film_scale 0)) mdhd (mp4-in s trak '("mdia" "mdhd")) hdlr (mp4-in s trak '("mdia" "hdlr"))
		stbl (mp4-in s trak '("mdia" "minf" "stbl")))
	;its time, the units of a second it counts in
	(defq v (code s 1 (second mdhd)))
	(scatter track :kind (slice s (+ (second hdlr) 8) (+ (second hdlr) 12))
		:timescale (code-be s 4 (+ (second mdhd) (if (= v 1) 20 12)))
		:duration (code-be s (if (= v 1) 8 4) (+ (second mdhd) (if (= v 1) 24 16))))
	;the first sample entry, its codec, size or sound, and its setup
	(when (defq stsd (mp4-in s stbl '("stsd")))
		(defq entry (+ (second stsd) 8))
		(. track :insert :codec (slice s (+ entry 4) (+ entry 8)))
		(defq entry_end (+ entry (code-be s 4 entry)))
		(cond
			((eql (. track :find :kind) "vide")
				(scatter track :width (code-be s 2 (+ entry 32)) :height (code-be s 2 (+ entry 34))
					:config (mp4-config s (+ entry 86) entry_end)))
			((eql (. track :find :kind) "soun")
				;a sound entry of QuickTime's has a version: 0 as ISO's is, 1 is
				;16 bytes longer, 2 has the rate as a float of 8 bytes and the
				;channels as 4, and is 72 long before its boxes
				(case (code-be s 2 (+ entry 16))
					(2 (scatter track :channels (code-be s 4 (+ entry 48)) :bits (code-be s 4 (+ entry 56))
							:sample_rate (reel-whole s (+ entry 40) 8)
							:config (mp4-config s (+ entry 72) entry_end)))
					(:t (scatter track :channels (code-be s 2 (+ entry 24)) :bits (code-be s 2 (+ entry 26))
							:sample_rate (code-be s 2 (+ entry 32))
							:config (mp4-config s (+ entry (if (= (code-be s 2 (+ entry 16)) 1) 52 36)) entry_end)))))))
	;how many samples, and the tables of them now if it is the video's,
	;else when they are asked for, (mp4-tables): those of the sound of a
	;film of two hours are half a second
	(defq stsz (mp4-in s stbl '("stsz")))
	(scatter track :samples (if stsz (code-be s 4 (+ (second stsz) 8)) 0) :moov s :stbl stbl)
	(if (eql (. track :find :kind) "vide") (mp4-tables track))
	(mp4-edits s trak track))

(defun mp4-reel (stream &optional few)
	; (mp4-reel stream [few]) -> :nil | reel
	;the reel of the first video track of a file, every track in :tracks
	(when (defq moov (mp4-moov stream))
		;the film's time, mvhd's, that the lengths of edits are in
		(defq mvhd (mp4-in moov (list "" 0 (length moov)) '("mvhd"))
			film_scale (if mvhd (code-be moov 4 (+ (second mvhd) (if (= (code moov 1 (second mvhd)) 1) 20 12))) 0)
			tracks (map (# (mp4-track moov %0 film_scale))
				(filter (# (eql (first %0) "trak")) (mp4-boxes moov 0 (length moov))))
			video (some (# (if (eql (. %0 :find :kind) "vide") %0)) tracks)
			reel (Emap))
		(scatter reel :tracks tracks :stream stream)
		(when video
			;the rate the times come to, over the whole of it
			(defq frames (. video :find :samples) when_at (. video :find :times)
				span (if (> frames 1) (- (last when_at) (first when_at)) 0))
			(scatter reel :frames frames :width (. video :find :width)
				:height (. video :find :height) :codec (. video :find :codec)
				;the seconds first: frames by the timescale is past what a fixed
				;number holds, for a film of two hours
				:rate (if (> span 0) (/ (n2q (dec frames)) (/ (n2q span) (n2q (. video :find :timescale)))) 0.0)
				:offsets (. video :find :offsets) :lengths (. video :find :sizes)
				:keys (. video :find :keys) :times when_at :shown (. video :find :shown) :video video
				:start (. video :find :start) :delay (. video :find :delay)))
		reel))

(defun mp4-packet (reel index)
	; (mp4-packet reel index) -> :nil | str
	;the bytes of a sample of the video track, or as the reel's :packet_fn
	;gives them, the frames of a reel of another kind re-framed for the host
	(cond
		((defq fn (. reel :find :packet_fn)) (fn reel index))
		((< -1 index (ifn (. reel :find :frames) 0))
			(defq stream (. reel :find :stream))
			(stream-seek stream (elem-get (. reel :find :offsets) index) +from_start)
			(read-blk stream (elem-get (. reel :find :lengths) index)))))

(defun mp4-order (reel)
	; (mp4-order reel) -> (packet ...)
	;the packet shown nth, worked out once and kept in the reel, a codec
	;made again at another scale has it: the sort of the frames of a film
	;of two hours is half a second. With no ctts they are shown as decoded
	(unless (defq order (. reel :find :order))
		;each its time shown and its packet in one num, sorted by the
		;native -, as a lambda that looks up the times is ten times slower
		(setq order (cond
				((not (. (. reel :find :video) :find :reordered)) (map! (const !) '() 0 (. reel :find :frames)))
				((< (. reel :find :frames) 0x100000)
					(map (# (logand %0 0xfffff))
						(sort (map (# (+ (<< %0 20) (!))) (. reel :find :shown)) (const -))))
				;a film of more than 12 hours at 24 a second
				((sort (map! (const !) '() 0 (. reel :find :frames))
						(lambda (a b) (- (elem-get (. reel :find :shown) a) (elem-get (. reel :find :shown) b)))))))
		(. reel :insert :order order))
	order)

(defun mp4-rescale (codec scale)
	; (mp4-rescale codec scale) -> codec
	;the scale is only the canvas's: the host's decoder is kept as it is,
	;and a canvas of the scale given the picture the old one had. A codec
	;made again would decode from the key before the frame, seconds of it
	(defq reel (. codec :find :reel)
		canvas (Canvas (/ (. reel :find :width) scale) (/ (. reel :find :height) scale) scale))
	(. canvas :resize (. codec :find :canvas))
	(scatter codec :canvas canvas :scale scale))

(defun mp4-codec (reel &optional scale)
	; (mp4-codec reel [scale]) -> :nil | codec
	;the host's decoder of the video track's codec, on a canvas of its own,
	;:nil if it has none. Its native is taken as the codec is made, not as
	;this is read, as flm-codec does
	(and (defq video (. reel :find :video) config (. video :find :config)
			setup (some (# (if (find (first %0) '("avcC" "hvcC" "setup")) (second %0))) config))
		(defq native (ffi "service/gui/lisp_video")
			handle (native +gui_video_open (code-be (. reel :find :codec) 4 0) setup 0))
		(/= handle 0)
		(defq scale (ifn scale 1))
		;shown smaller by a scale, the edge of a size it does not go into
		;left off, a picture is put in its pixmap as far as that goes
		(scatter (Emap) :native native :handle handle :setup setup :reel reel :fed 0 :at -1
			:canvas (Canvas (/ (. reel :find :width) scale) (/ (. reel :find :height) scale) scale) :scale scale
			:order (mp4-order reel) :rescale (const mp4-rescale))))

(defun mp4-feed (codec n)
	;the packets fed to the host till the picture shown nth is out on the
	;canvas. One before the last given, or after the next key, the host
	;starts again from the key before its packet; one after it, before the
	;next key, is fed on to, which is no more work
	(defq reel (. codec :find :reel) native (. codec :find :native) frames (. reel :find :frames)
		packet (elem-get (. codec :find :order) n) shown (elem-get (. reel :find :shown) packet)
		pixmap (getf (. codec :find :canvas) +canvas_pixmap 0) fed (. codec :find :fed)
		keys (. reel :find :keys) key 0)
	(if (eql keys :all) (setq key packet) (each (# (if (<= %0 packet) (setq key %0))) keys))
	(when (or (< n (. codec :find :at)) (> key fed))
		(native +gui_video_close (. codec :find :handle) "" 0)
		(. codec :insert :handle (native +gui_video_open (code-be (. reel :find :codec) 4 0) (. codec :find :setup) 0))
		(setq fed key))
	;a picture is out a few packets after its own at most, if it is not by
	;then it will not be, its packet would not decode
	(defq last (min frames (+ packet 32)))
	(defq got -1)
	(while (and (< (setq got (native +gui_video_frame (. codec :find :handle) pixmap shown)) 0) (< fed last))
		(native +gui_video_decode (. codec :find :handle) (mp4-packet reel fed) (elem-get (. reel :find :shown) fed))
		(setq fed (inc fed)))
	;past the last packet: the end said, a decoder in hardware holds the
	;last pictures back till it is
	(and (< got 0) (= fed frames)
		(progn (native +gui_video_decode (. codec :find :handle) "" 0) (native +gui_video_frame (. codec :find :handle) pixmap shown)))
	(scatter codec :fed fed :at n))

(defun mp4-frame (codec n)
	; (mp4-frame codec n) -> :nil | canvas
	;the picture shown nth on the canvas, as it is if it is there already
	(unless (= n (. codec :find :at)) (mp4-feed codec n))
	(. codec :find :canvas))

(defun mp4-close (codec)
	; (mp4-close codec) -> :nil
	((. codec :find :native) +gui_video_close (. codec :find :handle) "" 0)
	(. codec :insert :handle 0)
	:nil)

(each (# (reel-kind %0 mp4-reel mp4-packet mp4-codec mp4-frame mp4-close)) '(".mp4" ".m4v" ".mov"))

;a film of Matroska or WebM, its tracks as an mp4's, played by this codec
(import "./mkv.inc")

(defun mkv-codec (reel &optional scale)
	; (mkv-codec reel [scale]) -> :nil | codec
	;the host's decoder of the pictures of a reel read as it is played, on
	;a canvas of its own, as an mp4's is, lib/media/mp4.inc: :fed is the
	;place of the packet it is to be given next, (cluster index)
	(and (defq video (. reel :find :video) config (. video :find :config)
			setup (some (# (if (find (first %0) '("avcC" "hvcC" "setup")) (second %0))) config))
		(defq native (ffi "service/gui/lisp_video")
			handle (native +gui_video_open (code-be (. reel :find :codec) 4 0) setup 0))
		(/= handle 0)
		(defq scale (ifn scale 1))
		(scatter (Emap) :native native :handle handle :setup setup :reel reel :fed :nil :at -1 :lazy :t
			:which (some (# (if (eql %0 video) (!))) (. reel :find :tracks))
			:canvas (Canvas (/ (. reel :find :width) scale) (/ (. reel :find :height) scale) scale) :scale scale)))

(defun mkv-feed (codec n)
	;packets given the host till the picture shown nth is out: from the key
	;before it, or on from where it was given to if that is no further back
	;than the key and the film goes on. Each is had by its Cluster, read as
	;it is come to, (mkv-cluster-at)
	(defq reel (. codec :find :reel) which (. codec :find :which) native (. codec :find :native)
		pixmap (getf (. codec :find :canvas) +canvas_pixmap 0) stream (. reel :find :stream))
	(when (defq found (mkv-locate reel which n))
		(bind '(chain index place) found)
		(defq frames (elem-get (third (elem-get chain index)) which) target (list (first (elem-get chain index)) place)
			shown (elem-get (. frames :find :shown) place) key (list (first (first chain)) 0) fed (. codec :find :fed))
		;the key last before it as they are decoded, in the Clusters to its own
		(each (lambda ((at end tracks))
				(each (# (unless (mkv-before? target (list at %0)) (setq key (list at %0))))
					(. (elem-get tracks which) :find :keys)))
			chain)
		(when (or (not fed) (< n (. codec :find :at)) (mkv-before? fed key))
			(native +gui_video_close (. codec :find :handle) "" 0)
			(. codec :insert :handle (native +gui_video_open (code-be (. reel :find :codec) 4 0) (. codec :find :setup) 0))
			(setq fed key))
		;a picture is out a few packets after its own at most
		(defq got -1 past 0 more :t)
		(while (and (< (setq got (native +gui_video_frame (. codec :find :handle) pixmap shown)) 0) more (< past 32))
			(cond
				((not (defq cluster (mkv-cluster-at reel (first fed)))) (setq more :nil))
				((< (second fed) (length (defq offsets (. (defq own (elem-get (second cluster) which)) :find :offsets))))
					(stream-seek stream (elem-get offsets (second fed)) +from_start)
					(native +gui_video_decode (. codec :find :handle) (read-blk stream (elem-get (. own :find :sizes) (second fed)))
						(elem-get (. own :find :shown) (second fed)))
					(unless (mkv-before? fed target) (++ past))
					(setq fed (list (first fed) (inc (second fed)))))
				;on to the next Cluster, if the next of the top is one
				((setq fed (list (first cluster) 0)))))
		;the end of the film: the host holds the last pictures back till it is said
		(and (< got 0) (not more)
			(progn (native +gui_video_decode (. codec :find :handle) "" 0) (native +gui_video_frame (. codec :find :handle) pixmap shown)))
		(scatter codec :fed fed :at n)))

(defun mkv-frame (codec n)
	; (mkv-frame codec n) -> :nil | canvas
	;the picture shown nth on the canvas, as it is if it is there already
	(unless (= n (. codec :find :at)) (mkv-feed codec n))
	(. codec :find :canvas))

(defun mkv-any-codec (reel &optional scale)
	; (mkv-any-codec reel [scale]) -> :nil | codec
	;of a reel read as it is played, (mkv-reel), the codec that finds each
	;frame's Cluster as it is wanted, else this file's
	(if (. reel :find :lazy)
		(if (defq codec (mkv-codec reel scale)) (scatter codec :rescale (const mp4-rescale)))
		(mp4-codec reel scale)))

(defun mkv-any-frame (codec n)
	; (mkv-any-frame codec n) -> :nil | canvas
	(if (. codec :find :lazy) (mkv-frame codec n) (mp4-frame codec n)))

(each (# (reel-kind %0 mkv-reel mp4-packet mkv-any-codec mkv-any-frame mp4-close)) '(".mkv" ".webm"))

;a film of AVI, its tracks as an mp4's: its pictures by the host's codec,
;or of Motion JPEG by lib/image/jpg.inc's, lib/media/avi.inc
(import "./avi.inc")

(defun avi-codec (reel &optional scale)
	; (avi-codec reel [scale]) -> :nil | codec
	;Motion JPEG by the host's, the hardware's, if it has one, else ours
	(if (eql (. reel :find :codec) "jpeg") (or (mp4-codec reel scale) (avi-mjpeg-codec reel scale)) (mp4-codec reel scale)))

(defun avi-frame (codec n)
	; (avi-frame codec n) -> :nil | canvas
	(if (. codec :find :mjpeg) (avi-mjpeg-frame codec n) (mp4-frame codec n)))

(defun avi-close (codec)
	; (avi-close codec) -> :nil
	(unless (. codec :find :mjpeg) (mp4-close codec)))

(reel-kind ".avi" avi-reel avi-packet avi-codec avi-frame avi-close)

;module
(export-symbols '(mp4-reel mp4-packet mp4-codec mp4-frame mp4-close mp4-tables avi-codec avi-frame avi-close
		avi-reel avi-packet avi-track-stream avi-ts-fill avi-ts-seek avi-mjpeg-codec avi-mjpeg-frame))
(env-pop)
