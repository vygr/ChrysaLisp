(report-header "Audio and clipboard: a task has the service of its own node")
(import "service/audio/app.inc")

;each desktop has an audio service, on its node. An app is given the one on
;the node it is on, so one desktop that quits does not take the sound of
;another. Stood in for here by a service of the name that plays nothing
(defq as_before (audio-service) as_key (mail-declare (task-mbox) "@Audio" "a test"))
(assert-eq "the service on this node is the one had" (task-mbox) (audio-service))
(assert-eq "it is on this node" (slice (task-mbox) +mailbox_id_size -1)
	(slice (audio-service) +mailbox_id_size -1))
(setq as_key :nil)
(assert-eq "and when it has gone, what there was before" as_before (audio-service))

;the clipboard is found the same way
(import "service/clipboard/app.inc")
(defq as_before (clip-service) as_key (mail-declare (task-mbox) "@Clipboard" "a test"))
(assert-eq "the clipboard service on this node is the one had" (task-mbox) (clip-service))
(setq as_key :nil)
(assert-eq "and when it has gone, what there was before" as_before (clip-service))

;a piece of a stream eased from one gain toward the next, (audio-ramp): a
;straight line from its first sample, the next piece beginning where it
;was going; one gain the one scale; floats as doubles; none as it was
(import "lib/consts/numbers.inc")
(defq as_four (doubles +double_1 +double_1 +double_1 +double_1))
(assert-true "eased from 0 toward 1 over four samples"
	(every (const =) (audio-ramp as_four +double_0 +double_1) (doubles +double_0 +double_1/4 +double_1/2 (const (n2d 0.75)))))
(assert-true "and down, each sample of the sound scaled by its own gain"
	(every (const =) (audio-ramp (doubles +double_2 +double_2) +double_1 +double_0) (doubles +double_2 +double_1)))
(assert-true "one gain, the one scale, the same bits as (nums-scale)"
	(eql (audio-ramp as_four +double_1/2 +double_1/2) (nums-scale as_four +double_1/2)))
(assert-true "a piece of floats, eased, floats"
	(and (floats? (defq as_f (audio-ramp (floats +float_1 +float_1) +double_0 +double_1)))
		(every (const =) as_f (floats +float_0 +float_1/2))))
(assert-true "a piece of floats as loud as one gain, its nearest single"
	(every (const =) (audio-ramp (floats +float_1 +float_1) +double_1/2 +double_1/2) (floats +float_1/2 +float_1/2)))
(assert-true "a piece of floats eased from a gain over 0, the gains singles"
	(every (const =) (audio-ramp (floats +float_1 +float_1) +double_1/2 +double_1) (floats +float_1/2 (const (n2f 0.75)))))
(assert-eq "an empty piece as it was" 0 (length (audio-ramp (doubles) +double_0 +double_1)))
;a longer piece after a shorter, the ramp grown for it
(defq as_long (audio-ramp (fill (doubles) 10 +double_1) +double_0 +double_10))
(assert-true "a longer piece after a shorter" (every (const =) as_long (map! (# (n2d (!))) '() 0 10)))
;a stream fed once a frame kept full, (audio-stream-full): 75 ms each way
;at the least, two gaps each way as the frames are slower, half a second
;each way at the most, the first feed the least
(assert-eq "a fast frame's stream full at 150 ms" 3306 (audio-stream-full 22050 16000))
(assert-eq "a slow frame's, two gaps each way" 8820 (audio-stream-full 22050 100000))
(assert-eq "a very slow frame's, a second at the most" 22050 (audio-stream-full 22050 900000))
(assert-eq "the first feed's, the least" 3306 (audio-stream-full 22050 5000000))
;a stream with no service to answer is gone, and nothing is written to it
(defq as_before (audio-service))
(when (not as_before)
	(assert-eq "no service, no stream" :nil (audio-stream-need 1 22050 16000)))
;what the service answers is signed: a voice that has ended, -2, is known
;for it, by one who started it and has it to start again
(each (# (assert-eq "an answer read as it was given" %0
		(getf (setf-> (str-alloc +audio_ret_size) (+audio_ret_retval %0)) +audio_ret_retval)))
	'(-2 -1 0 1 0x7fffffff))
(undef (env) 'as_before 'as_key 'as_four 'as_f 'as_long)
