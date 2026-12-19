;audio messages

; define the message types for the service
(enums +audio_type 0
	(enum add play change remove listen hush stream_open stream_write stream_close stream_left))

; common header for all messages
(structure +audio_rpc 0
	(netid reply_id)
	(uint type))

; audio_add - params and return
(structure +audio_add +audio_rpc_size)

; signed, so a voice that has ended, -2, and none, -1, are read as that
(structure +audio_ret 0
	(int retval))

; audio_play - params
; pan is -255 (full left) to 255 (full right), 0 is centre, volume 0 (none)
; to 255 (all of it), at the end, so a message of before, without it, is
; still read, played as loud as it is
(structure +audio_play +audio_rpc_size
	(uint handle)
	(int pan)
	(uint volume))

; audio_change - params, a voice as play's reply gave it, its state, 1
; paused, 0 playing, -1 stopped, and its pan and volume as play's, a volume
; of -1 leaving them as they are; the pan and volume at the end, so a
; message of before, without them, is still read
(structure +audio_change +audio_rpc_size
	(uint voice)
	(int state)
	(int pan)
	(int volume))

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
(defq +audio_rate 16000 +audio_lease 5000000
	;the loudest a sound is played, all of it
	+audio_loudest 255)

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

(defun audio-add-rpc (file_path)
	; (audio-add-rpc file_path) -> handle
	(defq handle :nil)
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (cat (str-alloc +audio_add_size) file_path)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_add)))
		(when (defq reply (mail-read-timeout mbox))
			(setq handle (getf reply +audio_ret_retval))))
	handle)

(defun audio-volume (volume)
	; (audio-volume volume) -> num
	;a volume of 0 none to 1 all of it, as a message has it, all if not said
	(if volume (max 0 (min +audio_loudest (n2i (* volume (const (n2d +audio_loudest)))))) +audio_loudest))

(defun audio-play-rpc (handle &optional pan volume)
	; (audio-play-rpc handle [pan volume]) -> :nil | voice
	;a sound played, from a side, pan -255 full left to 255 full right, 0
	;the middle if not said, and as loud as volume, 0 none to 1 all of it,
	;all if not said: the voice it plays on, for (audio-change-rpc), above
	;0, or 0 or less if none
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_play_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_play)
				(+audio_play_handle handle)
				(+audio_play_pan (ifn pan 0))
				(+audio_play_volume (audio-volume volume))))
		(if (defq reply (mail-read-timeout mbox)) (getf reply +audio_ret_retval))))

(defun audio-change-rpc (voice state &optional pan volume)
	; (audio-change-rpc voice state [pan volume]) -> :nil | 0 | -2
	;a voice that is playing, as (audio-play-rpc) gave it: state 1 pauses
	;it, 0 plays it on, -1 stops it; and given a volume, 0 none to 1 all of
	;it, its pan and volume made those as it plays, so a sound fades and
	;moves from side to side. -2 if it has ended
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_change_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_change)
				(+audio_change_voice voice)
				(+audio_change_state state)
				(+audio_change_pan (ifn pan 0))
				(+audio_change_volume (if volume (audio-volume volume) -1))))
		(if (defq reply (mail-read-timeout mbox)) (getf reply +audio_ret_retval))))

(defun audio-remove-rpc (handle)
	; (audio-remove-rpc handle)
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_remove)
				(+audio_remove_handle handle)))
		(mail-read-timeout mbox)))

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

;0 1 2 ..., as long as the longest ramp made yet, (audio-ramp)
(defq audio_ramp_base (doubles))

(defun audio-ramp (piece from to)
	; (audio-ramp piece from to) -> piece
	;a piece of a sound, doubles or floats, made as loud as a gain that
	;goes in a straight line from from, at its first sample, toward to,
	;which the next piece begins at: a stream fed a piece at a time, its
	;loudness set each piece, a loop of an engine, follows on from one
	;piece to the next. Each piece scaled by the one gain steps where the
	;gain changed, a click, a crackle as an engine comes up or dies away.
	;A gain that does not change is the one scale, (nums-scale). The gains
	;are doubles; a floats is scaled by floats, the nearest single of each
	(defq n (length piece) single (floats? piece) k (if single (n2f from) from))
	(cond
		((= n 0) piece)
		((= from to) (nums-scale piece k))
		(:t (if (< (length audio_ramp_base) n)
				(reduce! (# (push %0 (n2d (!)))) '() audio_ramp_base (length audio_ramp_base) n))
			(defq r (nums-scale (slice audio_ramp_base 0 n) (/ (- to from) (n2d n))))
			(if single (setq r (nums-convert r (floats))))
			(nums-add-scaled (nums-mul piece r) piece k))))

(defun audio-stream-close-rpc (handle)
	; (audio-stream-close-rpc handle)
	(when (defq service (audio-service))
		(defq mbox (mail-mbox))
		(mail-send service (setf-> (str-alloc +audio_remove_size)
				(+audio_rpc_reply_id mbox)
				(+audio_rpc_type +audio_type_stream_close)
				(+audio_remove_handle handle)))
		(mail-read-timeout mbox)))

(defun audio-stream-full (rate gap)
	; (audio-stream-full rate gap) -> frames
	;how far ahead of what is heard a stream fed once a frame is kept full,
	;gap microseconds since its last feed: twice the lead, the lead two of
	;the gaps between feeds, 75 ms at the least and half a second at the
	;most. Filled at every feed, a frame that comes late, three times or
	;more the last and the least, finds it still playing, not run dry, a
	;click. A gap of more than a second, the first feed, says nothing
	(defq least (/ (* rate 3) 40))
	(* 2 (if (> gap 1000000) least (max least (min (/ rate 2) (/ (* rate gap) 500000))))))

(defun audio-stream-need (handle rate gap)
	; (audio-stream-need handle rate gap) -> :nil | frames
	;how many frames a stream fed once a frame wants now to be full,
	;(audio-stream-full), gap microseconds since its last feed: 0 if it is,
	;:nil if it is gone, no answer or none of it, when it is closed, so it is
	;not kept for nothing
	(cond
		((not (defq left (audio-stream-left-rpc handle)))
			(audio-stream-close-rpc handle) :nil)
		((max 0 (- (audio-stream-full rate gap) left)))))

(defun audio-stream-put (handle piece)
	; (audio-stream-put handle piece)
	;a piece of a sound, doubles or floats, one channel or its channels'
	;samples in turn, written to a stream as its 16 bit samples
	(defq pcm (nums-convert piece (shorts)) bytes (* (length pcm) 2))
	(audio-stream-write-rpc handle (obj-set (str-alloc bytes) +str_data bytes pcm)))
