(report-header "Jukebox: its player told of songs, and what it says of them, with nothing heard")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name, nor a report
(defq main :nil report :nil)
(import "service/audio/app.inc")
;the Audio service's streams, here one that keeps how many frames it was
;given, and says as many are left as the test says
(defq jp_open 0 jp_given 0 jp_left 0)
(redefun audio-stream-open-rpc (rate channels) (++ jp_open) "stream")
(redefun audio-stream-close-rpc (handle) (-- jp_open))
(redefun audio-stream-write-rpc (handle data) (setq jp_given (+ jp_given (/ (length data) +sound_frame))))
(redefun audio-stream-left-rpc (handle) jp_left)
(import "apps/media/jukebox/player.lisp")

;a MOD of one pattern with no notes: 64 rows of 6 ticks, 50 ticks a second,
;so a row is 0.12 of one and all of it 7.68
(defun jp-zeros (n) (pad "" n "\x00"))
(defq jp_mod (cat "test" (jp-zeros 16) (jp-zeros 22) "\x00\x10\x00\x40\x00\x00\x00\x01"
		(jp-zeros (* 30 30)) "\x01\x7f" (jp-zeros 128) "M.K." (jp-zeros 1024) (pad "" 32 "\x40"))
	jp_mbox (mail-mbox) jp_other (mail-mbox)
	+jp_tick (/ +rate 50) +jp_all (* 64 6 +jp_tick))
(defun jp-tell (mbox &rest words)
	; (jp-tell mbox word ...) -> :t | :nil
	;what the window sends, and whether the player stays
	(command (apply (const cat) (cat (list mbox) words))))
(defun jp-said (mbox)
	; (jp-said mbox) -> (msg ...)
	(defq out (list))
	(while (mail-waiting? mbox) (push out (mail-read mbox)))
	out)
(defun jp-place (msg)
	; (jp-place msg) -> (heard order row state)
	(slice (split msg " ") 0 4))

(assert-list-eq "what is not a module is said to be none, in one word, it stays, and it opens no stream for it" '(:t ("!") 0) (list (jp-tell jp_mbox "M p 0\n" "not a song") (jp-said jp_mbox) jp_open))
(jp-tell jp_mbox "M s 0\n" jp_mod)
(assert-list-eq "a song held at its start says where it is" '("T0" "0" "0" "s") (jp-place (first (defq jp_told (jp-said jp_mbox)))))
(assert-eq "with a bar for each band, all down" (join (map! (const (# "0")) '() 0 +bars) " ")
	(trim (second (split (first jp_told) "|"))))

;played: a little ahead of what is heard and no more
(jp-tell jp_mbox "P")
(assert-list-eq "played, a stream is open" '(("T0" "0" "0" "p") 1) (list (jp-place (first (jp-said jp_mbox))) jp_open))
(feed)
(assert-true "written till it is far enough ahead, not a tick more, in whole ticks" (and (<= +ahead jp_given (+ +ahead +jp_tick -1)) (= 0 (% jp_given +jp_tick))))
(setq jp_left +ahead)
(defq jp_was jp_given)
(feed)
(assert-eq "that far ahead, nothing is written" jp_was jp_given)

;another song's word is not this one's
(jp-tell jp_other "S")
(defq jp_states (list *state*))
(jp-tell jp_mbox "H")
(push jp_states *state*)
(jp-tell jp_mbox "H")
(assert-list-eq "told by another to stop, it plays on, held, and on again" '("p" "h" "p") (push jp_states *state*))
(jp-said jp_mbox)

;to a place in it, told of from then on by the mailbox of the seek
(each (# (jp-tell jp_mbox "G" jp_other (str %0))) '(5 1 3))
(seek-now)
(assert-list-eq "the last seek asked for is done, row 25 at 3 seconds" (list (str "T" (* 3 +rate)) "0" "25" "p") (jp-place (first (jp-said jp_other))))
(assert-list-eq "and the mailbox before it is told no more" '() (jp-said jp_mbox))
(seek 1)
(assert-list-eq "back too" (list +rate 8) (list *written* (. *player* :find :row)))

;all of it, to the end and no more
(jp-tell jp_mbox "S")
(assert-list-eq "stopped is at its start, its stream closed" '(0 "s" 0) (list *written* *state* jp_open))
(jp-tell jp_mbox "P")
(setq jp_left 0 jp_given 0)
(until *ended* (feed))
(assert-eq "its end is a row come to again, and all of it was written" +jp_all jp_given)

;a quiet song tells of nothing but its end
(jp-said jp_other)
(jp-tell jp_mbox "M s 0 q\n" jp_mod)
(assert-list-eq "quiet" '() (cat (jp-said jp_mbox) (jp-said jp_other)))
(assert-list-eq "the window there, it stays, and told to go it goes" '(:t :t :nil)
	(list (jp-tell jp_mbox "K") (jp-tell jp_mbox) (jp-tell jp_mbox "Q")))
(sound-stop)
