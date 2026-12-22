;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Sound, who does what, docs/lisp/audio.md.
;
; An app says what it wants. A sound that is there, a recording, is loaded
; the once, (sfx-load), and played by the one message, (sfx-play), with all
; it is to be, or kept going, (sfx-hold); there is no answer, nothing to
; feed and nothing to look after. A sound that is made as it goes, a song, a
; film, a voice, what an app mixes itself, is a stream, (audio-stream-open-rpc).
; This service keeps the sounds that are loaded and hands what is asked on.
; The host plays: where in a sound it starts, how long it lasts, its
; envelope, how loud, which side, its pitch, all at once into the one mix,
; src/host/mixer.h, on a thread of its own, so no app or node that is late
; is heard.
;
;	(sfx-load file) -> :nil | sound
;	(sfx-free sound)
;	(sfx-play sound [:offset s :duration s :delay s :adsr (a d s r)
;		:volume v :pan p :pitch n]) -> :nil | voice
;	(sfx-hold voice sound [as play]) -> :nil | voice
;	(sfx-change voice [:volume v :pan p :pitch n])
;	(sfx-release voice [seconds])
;	(sfx-stop voice)
;	(sfx-side off right) -> (side far)
;	(sfx-heard off right half) -> (heard side)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")

; define the message types for the service
(enums +audio_type 0
	(enum add voice remove listen hush stream_open stream_write stream_close stream_left))

; common header for all messages
(structure +audio_rpc 0
	(netid reply_id)
	(uint type))

; audio_add - params and return
(structure +audio_add +audio_rpc_size)

; signed, so none, -1, is read as that
(structure +audio_ret 0
	(int retval))

; audio_voice - params, no reply. What is asked of a voice, the fields from
; op on the host's MixerAsk, src/host/mixer.h, handed on to it as they are:
; times in microseconds, levels and the pitch 65536 to 1, the pan -65536
; the left to 65536, any not said +audio_unsaid, the host's to settle
(structure +audio_voice +audio_rpc_size
	(align)
	(long op voice sound offset duration delay attack decay sustain release volume pan pitch))
(enums +audio_op 0
	(enum play hold change release stop))

; audio_remove - params
(structure +audio_remove +audio_rpc_size
	(uint handle))

;the microphone and streams. What is heard, and what a stream plays, is 16
;bit mono at +audio_rate, the rate of a voice. A listener is sent each
;piece as it is heard, +audio_heard, numbered one more each, so a piece lost or
;come out of order is known, mail is not kept in order. A listener says
;listen again before +audio_lease is out, or is let go, and a stream not
;written to for that long is closed: what is on another node can not be
;asked if it is still there, so it has to say so
(defq +audio_rate 16000 +audio_lease 5000000 +audio_unsaid 0x8000000000000000)

; audio_listen, audio_hush - params, who is to be sent what is heard
(structure +audio_listen +audio_rpc_size
	(netid who))

; what a listener is sent
(structure +audio_heard 0
	(uint seq)
	(offset data))

; audio_stream_write - params, no reply
(structure +audio_stream +audio_rpc_size
	(uint handle)
	(offset data))

; audio_stream_open - params and return, the rate and channels of a
; stream, a request without them is of 16000 mono
(structure +audio_stream_open +audio_rpc_size
	(uint rate channels))

(defun audio-service ()
	; (audio-service) -> :nil | net_id
	;the audio service to use. Each desktop has one of its own, on its
	;node, sound is played by the host of the node. An app with a window
	;is on its desktop's node and has that one, so a desktop that quits
	;takes its own sound with it and nobody else's. A task on a node with
	;no desktop has any one there is on the machine
	(mail-service "@Audio"))

(defun sfx-load (file)
	; (sfx-load file) -> :nil | sound
	;a recording, a .wav, loaded by the host to be played, the one of it
	;however many load it, let go of by (sfx-free); :nil if it can not be,
	;or there is no service
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (cat (str-alloc +audio_add_size) file)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_add)))
		(and (defq reply (mail-read-timeout mbox))
			(> (defq sound (getf reply +audio_ret_retval)) 0) sound)))

(defun sfx-free (sound)
	; (sfx-free sound)
	;a sound let go of, stopped if it is playing and was the last hold of
	;it, nothing if :nil
	(when (and sound (defq service (audio-service)))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_remove)
				(+audio_remove_handle sound)))
		(mail-read-timeout mbox)))

;a message with nothing of a voice said yet; the number of this task's last
;voice, and what they count from, its own; and the field each key says,
;and what its value is scaled by
(defq sfx_blank (setf-> (str-alloc +audio_voice_size) (+audio_rpc_type +audio_type_voice))
	sfx_count 0 sfx_first :nil
	+sfx_second (n2d 1000000) +sfx_whole (n2d 65536)
	sfx_fields (scatter (Fmap 11) :offset (list +audio_voice_offset +sfx_second)
		:duration (list +audio_voice_duration +sfx_second) :delay (list +audio_voice_delay +sfx_second)
		:volume (list +audio_voice_volume +sfx_whole) :pan (list +audio_voice_pan +sfx_whole)
		:pitch (list +audio_voice_pitch +sfx_whole)))
(each! (# (obj-set sfx_blank (+ (const (+ +str_data +audio_voice_op)) (* (!) +long_size)) +type_long +audio_unsaid)) '() 0
	(/ (- +audio_voice_size +audio_voice_op) +long_size))

(defun sfx-ask (op voice sound opts)
	; (sfx-ask op voice sound opts)
	;what is asked of a voice, with all that was said of it
	(when (defq service (audio-service))
		(defq msg (setf-> (cat sfx_blank) (+audio_voice_op op) (+audio_voice_voice voice)))
		(if sound (setf msg +audio_voice_sound sound))
		(each (lambda ((key value))
				(cond
					((eql key :adsr)
						(bind '(attack decay sustain release) value)
						(setf-> msg (+audio_voice_attack (n2i (* (n2d attack) +sfx_second)))
							(+audio_voice_decay (n2i (* (n2d decay) +sfx_second)))
							(+audio_voice_sustain (n2i (* (n2d sustain) +sfx_whole)))
							(+audio_voice_release (n2i (* (n2d release) +sfx_second)))))
					((defq field (. sfx_fields :find key))
						(obj-set msg (+ +str_data (first field)) +type_long (n2i (* (n2d value) (second field)))))
					((throw "Not said of a sound !" key))))
			(partition opts 2))
		(mail-send service msg)
		voice))

(defun sfx-voice ()
	; (sfx-voice) -> voice
	;a number for a voice, no other task's. Who plays it names it, so it is
	;known at once, with no answer to wait for
	(unless sfx_first
		(setq sfx_first (<< (inc (logand (hash (mail-mbox)) 0x3fffffff)) 32)))
	(+ sfx_first (++ sfx_count)))

(defun sfx-play (sound &rest opts)
	; (sfx-play sound [:offset s :duration s :delay s :adsr (a d s r) :volume v :pan p :pitch n]) -> :nil | voice
	;a sound played and forgotten: the whole of it, as it is, or from
	;offset, seconds into it, round from its end if past that; for duration
	;seconds, run round from its end to its start as often as that takes;
	;begun delay seconds from now; its envelope within its duration, attack,
	;decay, sustain, 0 to 1, and release, dying away as a sound does; as
	;loud as volume, 1 as it was made; from pan, -1 the left to 1 the right; at pitch, 1 as it was made,
	;2 an octave up. The voice, to change it as it plays; :nil, no sound or
	;no service
	(if sound (sfx-ask +audio_op_play (sfx-voice) sound opts)))

(defun sfx-hold (voice sound &rest opts)
	; (sfx-hold voice sound [as (sfx-play)]) -> :nil | voice
	;a sound kept going, round and round, till it is let go, (sfx-release):
	;voice :nil a new one, else the one this gave, started if it is not
	;playing and made as said if it is. Said again each frame, or now and
	;then, as it changes: what is not heard of for a second is let go, its
	;app has gone or stands still. One with a volume of 0 takes no place
	;among the voices
	(if sound (sfx-ask +audio_op_hold (ifn voice (sfx-voice)) sound opts)))

(defun sfx-change (voice &rest opts)
	; (sfx-change voice [:volume v :pan p :pitch n]) -> :nil | voice
	;a voice that is playing, over its envelope, or a stream by its handle,
	;its volume and pan: come to over a moment, not a step. Nothing if it
	;has ended
	(if voice (sfx-ask +audio_op_change voice :nil opts)))

(defun sfx-release (voice &optional seconds)
	; (sfx-release voice [seconds]) -> :nil | voice
	;a voice let go to die away over its release, or so many seconds
	(when voice
		(sfx-ask +audio_op_release voice :nil (if seconds (list :adsr (list 0 0 1 seconds)) '()))))

(defun sfx-stop (voice)
	; (sfx-stop voice) -> :nil | voice
	;a voice stopped at once, eased over so little it does not click
	(if voice (sfx-ask +audio_op_stop voice :nil '())))

(defun sfx-side (off right)
	; (sfx-side off right) -> (side far)
	;which side a sound is on, -1 left to 1 right, its :pan, off the way
	;to it from who hears it and right the way to their right, a length of
	;1, both doubles; and how far off it is. One nearer than 1 is brought to
	;the middle the nearer it is, not flung from side to side as it passes
	(defq far (sqrt (nums-dot off off)))
	(list (/ (nums-dot off right) (max +double_1 far)) far))

(defun sfx-heard (off right half)
	; (sfx-heard off right half) -> (heard side)
	;how loud a sound is, half as loud so far off as half, its :volume, 1
	;where it is made, and which side it is on, (sfx-side)
	(bind '(side far) (sfx-side off right))
	(list (/ half (+ half far)) side))

(defun audio-listen-rpc (who)
	; (audio-listen-rpc who) -> :t | :nil
	;who is to be sent what the microphone hears, again before the lease is
	;out to go on being. :nil if there is no microphone
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_listen_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_listen)
				(+audio_listen_who who)))
		(and (defq reply (mail-read-timeout mbox)) (= (getf reply +audio_ret_retval) 0))))

(defun audio-hush-rpc (who)
	; (audio-hush-rpc who)
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_listen_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_hush)
				(+audio_listen_who who)))
		(mail-read-timeout mbox)))

(defun audio-stream-open-rpc (&optional rate channels)
	; (audio-stream-open-rpc [rate channels]) -> :nil | handle
	;a stream to play as it comes, :nil if there is no room or no sound. Of
	;16 bit samples, 1 or 2 channels, left first, at a rate of 8000 to
	;48000; 16000 mono, +sound_rate, if not said
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_stream_open_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_stream_open)
				(+audio_stream_open_rate (ifn rate 16000))
				(+audio_stream_open_channels (ifn channels 1))))
		(and (defq reply (mail-read-timeout mbox))
			(/= (defq handle (getf reply +audio_ret_retval)) 0) handle)))

(defun audio-stream-left-rpc (handle)
	; (audio-stream-left-rpc handle) -> :nil | frames
	;how many frames of a stream are still to be played, what was written
	;less what has been heard: a player keeps its pictures to its sound so
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_stream_left)
				(+audio_remove_handle handle)))
		;no such stream is -1
		(and (defq reply (mail-read-timeout mbox))
			(/= (defq left (getf reply +audio_ret_retval)) -1) left)))

(defun audio-stream-write-rpc (handle data)
	; (audio-stream-write-rpc handle data)
	;the next of a stream, 16 bit samples, a frame each of its channels,
	;no answer
	(when (defq service (audio-service))
		(mail-send service (cat (setf-> (str-alloc +audio_stream_size)
					(+audio_rpc_type +audio_type_stream_write)
					(+audio_stream_handle handle)) data))))

(defun audio-stream-close-rpc (handle)
	; (audio-stream-close-rpc handle)
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_stream_close)
				(+audio_remove_handle handle)))
		(mail-read-timeout mbox)))
