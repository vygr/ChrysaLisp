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
;	(Sounds ((name file ...) ...)) all an app has, (:play name [as play])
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

;the microphone and streams. What is heard is 16 bit mono at +audio_rate,
;the rate of a voice; a stream plays that, or the rate and channels asked. A listener is sent each
;piece as it is heard, +audio_heard, numbered one more each, so a piece lost or
;come out of order is known, mail is not kept in order. A listener says
;listen again before +audio_lease is out, or is let go, and a stream not
;written to for that long is closed: what is on another node can not be
;asked if it is still there, so it has to say so
(defq +audio_rate 16000 +audio_lease (* 5 +second) +audio_unsaid 0x8000000000000000)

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
; stream, a request without them is of +audio_rate mono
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

(defun audio-ask-of (type handle)
	; (audio-ask-of type handle) -> :nil | num
	;one thing asked of the service about a sound or a stream it has
	(if (defq reply (mail-ask (audio-service) (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_type type) (+audio_remove_handle handle))))
		(getf reply +audio_ret_retval)))

(defun sfx-load (file)
	; (sfx-load file) -> :nil | sound
	;a recording, a .wav, loaded by the host to be played, the one of it
	;however many load it, let go of by (sfx-free); :nil if it can not be,
	;or there is no service
	(and (defq reply (mail-ask (audio-service) (setf-> (cat (str-alloc +audio_add_size) file)
				(+audio_rpc_type +audio_type_add))))
		(> (defq sound (getf reply +audio_ret_retval)) 0) sound))

(defun sfx-free (sound)
	; (sfx-free sound)
	;a sound let go of, stopped if it is playing and was the last hold of
	;it, nothing if :nil
	(if sound (audio-ask-of +audio_type_remove sound)))

;a message with nothing of a voice said yet; the number of this task's last
;voice, and what they count from, its own; and the field each key says,
;and what its value is scaled by
(defq sfx_blank (setf-> (str-alloc +audio_voice_size) (+audio_rpc_type +audio_type_voice))
	sfx_count 0 sfx_first :nil
	+sfx_whole (n2d 65536)
	sfx_fields (scatter (Fmap 11) :offset (list +audio_voice_offset +double_second)
		:duration (list +audio_voice_duration +double_second) :delay (list +audio_voice_delay +double_second)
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
						(setf-> msg (+audio_voice_attack (n2i (* (n2d attack) +double_second)))
							(+audio_voice_decay (n2i (* (n2d decay) +double_second)))
							(+audio_voice_sustain (n2i (* (n2d sustain) +sfx_whole)))
							(+audio_voice_release (n2i (* (n2d release) +double_second)))))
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

(defun sfx-fade (off right near fade)
	; (sfx-fade off right near fade) -> (heard side)
	;how loud a sound is, 1 as near as near, and less as it is further, by as
	;much each step, till it is gone fade further off; and which side it is
	;on, (sfx-side)
	(bind '(side far) (sfx-side off right))
	(list (max +double_0 (min +double_1 (- +double_1 (/ (- far near) fade)))) side))

(defun audio-listen-rpc (who)
	; (audio-listen-rpc who) -> :t | :nil
	;who is to be sent what the microphone hears, again before the lease is
	;out to go on being. :nil if there is no microphone
	(and (defq reply (mail-ask (audio-service) (setf-> (str-alloc +audio_listen_size)
				(+audio_rpc_type +audio_type_listen) (+audio_listen_who who))))
		(= (getf reply +audio_ret_retval) 0)))

(defun audio-hush-rpc (who)
	; (audio-hush-rpc who)
	(mail-ask (audio-service) (setf-> (str-alloc +audio_listen_size)
			(+audio_rpc_type +audio_type_hush) (+audio_listen_who who))))

(defun audio-stream-open-rpc (&optional rate channels)
	; (audio-stream-open-rpc [rate channels]) -> :nil | handle
	;a stream to play as it comes, :nil if there is no room or no sound. Of
	;16 bit samples, 1 or 2 channels, left first, at a rate of 8000 to
	;48000; +audio_rate mono if not said
	(and (defq reply (mail-ask (audio-service) (setf-> (str-alloc +audio_stream_open_size)
				(+audio_rpc_type +audio_type_stream_open)
				(+audio_stream_open_rate (ifn rate +audio_rate))
				(+audio_stream_open_channels (ifn channels 1)))))
		(/= (defq handle (getf reply +audio_ret_retval)) 0) handle))

(defun audio-stream-left-rpc (handle)
	; (audio-stream-left-rpc handle) -> :nil | frames
	;how many frames of a stream are still to be played, what was written
	;less what has been heard: a player keeps its pictures to its sound so.
	;The service says -1 of no such stream
	(and (defq left (audio-ask-of +audio_type_stream_left handle)) (/= left -1) left))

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
	(audio-ask-of +audio_type_stream_close handle))

(defclass Sounds (rows &optional root) :nil
	; (Sounds rows [root]) -> sounds
	;the recordings of an app loaded by the one call and let go of by the
	;one, (:close), each by a name: rows ((name file ...) ...), a file as it
	;is named in root, media/sounds/ if not said, without its .wav. With no
	;audio service, or no such file, a name has none, and to play it is
	;nothing
	(def this :named (Fmap 31))
	(setd root "media/sounds/")
	(each (lambda ((name &rest files))
			(each (# (. this :add name (sfx-load (cat root %0 ".wav")))) files))
		rows)

	(defmethod :add (name sound)
		; (. sounds :add name sound) -> sounds
		;one more recording by a name, nothing if sound is :nil
		(when sound
			(. (get :named this) :update name (# (push (ifn %0 (list)) sound))))
		this)

	(defmethod :pick (name &optional which)
		; (. sounds :pick name [which]) -> :nil | sound
		;the which'th by that name, round from the first past the last, or
		;any one of them at random
		(when (defq all (. (get :named this) :find name))
			(defq many (length all))
			(elem-get all (cond (which (% which many)) ((= many 1) 0) ((random many))))))

	(defmethod :many (name)
		; (. sounds :many name) -> num
		;how many there are by that name
		(length (ifn (. (get :named this) :find name) '())))

	(defmethod :play (name &rest opts)
		; (. sounds :play name [as (sfx-play)]) -> :nil | voice
		;any one by that name played, (sfx-play)
		(if (defq sound (. this :pick name)) (sfx-ask +audio_op_play (sfx-voice) sound opts)))

	(defmethod :close ()
		; (. sounds :close) -> sounds
		;all of them let go of
		(. (get :named this) :each (lambda (& all) (each (const sfx-free) all)))
		(def this :named (Fmap 1))
		this)
	)
