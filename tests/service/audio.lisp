;assures service/clipboard
(report-header "Audio and clipboard: a task has the service of its own node, and what is asked of a sound is the one message, no answer waited for")
(import "lib/consts/numbers.inc")
(import "service/audio/app.inc")

;the one module that stands in for the audio service: it is the whole
;machine's, so two at once would have each other's messages

;which side a sound is on and how loud, 50 off, 30 of it to the right
(defq +as_half (n2d 50) as_right (doubles +double_1 +double_0 +double_0) as_off (doubles (const (n2d 30)) +double_0 (const (n2d 40))))
(assert-list-eq "a sound's side and how far off it is" (list (/ +double_3 +double_5) +as_half) (sfx-side as_off as_right))
(assert-list-eq "half as loud so far off" (list +double_1/2 (/ +double_3 +double_5)) (sfx-heard as_off as_right +as_half))
(assert-list-eq "one where it is heard is all of it, in the middle" (list +double_1 +double_0)
	(sfx-heard (doubles +double_0 +double_0 +double_0) as_right +as_half))
(assert-eq "one nearer than 1 is brought to the middle" +double_1/2 (first (sfx-side (doubles +double_1/2 +double_0 +double_0) as_right)))

;one that is all of it as near as 30 and gone 40 further off
(defq +as_near (n2d 30) +as_fade (n2d 40))
(assert-list-eq "faded by how far off it is" (list +double_1/2 (/ +double_3 +double_5)) (sfx-fade as_off as_right +as_near +as_fade))
(assert-list-eq "all of it as near as that, none past the end" (list +double_1 +double_0)
	(list (first (sfx-fade as_off as_right +as_half +as_fade)) (first (sfx-fade as_off as_right +double_1 +as_fade))))

;an app's recordings by name, of no service here: a table of files that are
;not there has none of them, and what is added is had
(defq as_sounds (Sounds '((:none "no/such_file"))))
(assert-list-eq "no such recording, or no such name, is none, and playing it nothing" '(:nil :nil :nil)
	(list (. as_sounds :pick :none) (. as_sounds :pick :who) (. as_sounds :play :none :volume +double_1)))
(.-> as_sounds (:add :one 5) (:add :many 7) (:add :many 8) (:add :many 9) (:add :many :nil))
(assert-list-eq "one by its name, the which'th, and round again" '(5 5 7 9 7)
	(list (. as_sounds :pick :one) (. as_sounds :pick :one 3) (. as_sounds :pick :many 0) (. as_sounds :pick :many 2) (. as_sounds :pick :many 3)))
(assert-list-eq "how many by a name" '(3 1 0) (list (. as_sounds :many :many) (. as_sounds :many :one) (. as_sounds :many :who)))
(defq as_seen (list))
(times 100 (merge as_seen (list (. as_sounds :pick :many))))
(assert-list-eq "any of them at random" '(7 8 9) (sort as_seen (const -)))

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
(defq as_key (mail-declare (task-mbox) "@Clipboard" "a test"))
(assert-eq "the clipboard service on this node is the one had" (task-mbox) (clip-service))
(setq as_key :nil)
;another node's test may have one of its own for a moment
(assert-true "and when it has gone, it is not" (nql (task-mbox) (clip-service)))

;what the service answers is signed: none, -1, is known for it
(each (# (assert-eq "an answer read as it was given" %0
		(getf (setf-> (str-alloc +audio_ret_size) (+audio_ret_retval %0)) +audio_ret_retval)))
	'(-2 -1 0 1 0x7fffffff))
(undef (env) 'as_before 'as_key)

;an engine, a Loop of lib/media, loaded before there is this stand in for
;the service, which answers nothing, and its sound then a number of ours
(import "lib/media/loop.inc")
(defq ax_loop (Loop "media/sounds/engines/thrust.wav") ax_sound (get :sound ax_loop))
(assert-true "half as long as its recording, 6 seconds" (< (const (n2d 2.99)) (get :half ax_loop) (const (n2d 3.01))))
(set ax_loop :sound 7)

;a service of the name stood in for here by this task, that plays nothing
;and answers nothing: what would be handed on to the host is read. No call
;of a voice may wait for an answer, there is none to come
(defq ax_key (mail-declare (task-mbox) "@Audio" "a test"))

(defun ax-asked ()
	; (ax-asked) -> :nil | (num ...)
	;the fields of the next message, in their order in +audio_voice
	(when (defq msg (mail-read-timeout (task-mbox) +second))
		(assert-eq "of a voice" +audio_type_voice (getf msg +audio_rpc_type))
		(map! (# (obj-get msg (+ +str_data +audio_voice_op (* (!) +long_size)) +type_long)) '() 0
			(/ (- +audio_voice_size +audio_voice_op) +long_size))))
(defq ax_no +audio_unsaid)

;a sound played: only what was said is said, the rest the host's to settle
(defq ax_voice (sfx-play 7))
(assert-list-eq "a sound by its number alone"
	(list +audio_op_play ax_voice 7 ax_no ax_no ax_no ax_no ax_no ax_no ax_no ax_no ax_no ax_no) (ax-asked))
(defq ax_next (sfx-play 7 :offset +double_1/2 :duration +double_2 :delay +double_1/4 :adsr (list 1 +double_1/2 +double_1/4 +double_2)
	:volume (const (n2d 1.5)) :pan +double_-1 :pitch +double_1/2))
(assert-true "each has a voice of its own, known at once" (< 0 ax_voice ax_next))
(assert-list-eq "all of it said, in microseconds and 65536 to 1"
	(list +audio_op_play ax_next 7 500000 2000000 250000 1000000 500000 16384 2000000 98304 -65536 32768) (ax-asked))
(sfx-play 7 :volume 0.5 :offset 2)
(assert-list-eq "numbers of any kind" (list 2000000 32768) (let ((asked (ax-asked))) (list (elem-get asked 3) (elem-get asked 10))))

;one held: the voice new, then the same one
(defq ax_held (sfx-hold :nil 9 :volume +double_1))
(assert-list-eq "held, a voice made" (list +audio_op_hold ax_held 9) (slice (ax-asked) 0 3))
(assert-eq "held on, the same voice" ax_held (sfx-hold ax_held 9 :pitch +double_2))
(assert-list-eq "and what is new of it" (list +audio_op_hold ax_held 9 131072)
	(let ((asked (ax-asked))) (push (slice asked 0 3) (last asked))))

;changed, let go, stopped
(sfx-change ax_held :pan +double_1)
(assert-list-eq "changed" (list +audio_op_change ax_held ax_no 65536 ax_no) (let ((asked (ax-asked))) (cat (slice asked 0 3) (slice asked 11 13))))
(sfx-release ax_held)
(assert-list-eq "let go, over its own release" (list +audio_op_release ax_held ax_no) (let ((asked (ax-asked))) (push (slice asked 0 2) (elem-get asked 9))))
(sfx-release ax_held +double_1/2)
(assert-eq "or over the one said" 500000 (elem-get (ax-asked) 9))
(sfx-stop ax_held)
(assert-list-eq "stopped" (list +audio_op_stop ax_held) (slice (ax-asked) 0 2))

;the engine: three voices held, two half the loop apart, sharing how loud
;it is, and its echo a little late; the same three each time; told once it
;is silent, and no more
(. ax_loop :feed +double_1 +double_1 +double_1/2 +double_0)
(defq ax_first (list (ax-asked) (ax-asked) (ax-asked)))
(assert-list-eq "three voices held" (list +audio_op_hold 7 +audio_op_hold 7 +audio_op_hold 7)
	(reduce (lambda (out asked) (push out (first asked) (third asked))) ax_first (list)))
(assert-list-eq "one half the loop on, one late" (list 0 3000000 0 0 0 59005)
	(cat (map (# (elem-get %0 3)) ax_first) (map (# (elem-get %0 5)) ax_first)))
(assert-list-eq "the two as loud together, the echo half" (list 46340 46340 32768) (map (# (elem-get %0 10)) ax_first))
(. ax_loop :feed +double_1 +double_2 +double_0 +double_1)
(defq ax_second (list (ax-asked) (ax-asked) (ax-asked)))
(assert-list-eq "the same voices" (map (const second) ax_first) (map (const second) ax_second))
(assert-true "all three at the one pitch, about twice, wobbling"
	(and (= (last (first ax_second)) (last (second ax_second)) (last (third ax_second))) (< 129000 (last (first ax_second)) 133000)))
(assert-true "an echo not wanted kept in step, not heard" (< 0 (elem-get (third ax_second) 10) 10))
(. ax_loop :feed +double_0 +double_1 +double_0 +double_0)
(assert-list-eq "silent, and told so" (list 0 0 0) (map (# (elem-get %0 10)) (list (ax-asked) (ax-asked) (ax-asked))))
(. ax_loop :feed +double_0 +double_1 +double_0 +double_0)
(assert-eq "the once" :nil (mail-poll (list (task-mbox))))

;no sound, no voice: nothing is sent
(assert-list-eq "a sound that was not loaded, and no voice, are nothing" (list :nil :nil :nil :nil :nil)
	(list (sfx-play :nil :volume +double_1) (sfx-hold :nil :nil) (sfx-change :nil) (sfx-release :nil) (sfx-stop :nil)))
(assert-eq "and nothing sent" :nil (mail-poll (list (task-mbox))))
(assert-eq "what can not be said of a sound is told" :t (catch (progn (sfx-play 7 :loud +double_1) :nil) :t))
;each kind of call one after another and no check between, as a check gives
;way to the rest of the node: one that waited would be a while at it
(defq ax_then (pii-time) ax_voice (sfx-play 7) ax_held (sfx-hold :nil 9))
(sfx-change ax_held :pitch +double_1)
(sfx-release ax_held)
(sfx-stop ax_voice)
(setq ax_then (- (pii-time) ax_then))
(assert-true "none of it waited for an answer" (< ax_then 500000))
(assert-list-eq "and each was sent" (list +audio_op_play +audio_op_hold +audio_op_change +audio_op_release +audio_op_stop)
	(map (lambda (&ignore) (first (ax-asked))) '(1 2 3 4 5)))
(setq ax_key :nil)
(sfx-free ax_sound)
(undef (env) 'ax_key 'ax_then 'ax_no 'ax_voice 'ax_next 'ax_held 'ax_loop 'ax_sound 'ax_first 'ax_second)
