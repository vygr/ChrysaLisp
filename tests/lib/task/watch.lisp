;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; tests: lib/task/watch.inc, a run said and heard, its history kept short, and
; what it is asked
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(report-header "Lib/Task: runs watched")
(import "lib/task/watch.inc")

;a history of two that learn, forty steps, a measure each ten of those
(defq wt_all (list (list :start "a run" (list) (list))))
(times 40
	(defq wt_step (!))
	(each (# (push wt_all (list :step %0 wt_step 5 5 5 1 5))) '(0 1))
	(push wt_all (list :drop wt_step) (list :join (+ 100 wt_step) (list) (list) :nil))
	(if (= (% wt_step 10) 9) (push wt_all (list :measure wt_step (list (list 0 wt_step))))))
(defq wt_kept (watch-trim wt_all) wt_of (lambda (kind) (filter (# (eql (first %0) kind)) wt_kept)))
(assert-list-eq "of the steps the last are kept, of each that learns" (list (* 2 +watch_steps) (- 40 +watch_steps)) (list (length (wt_of :step)) (watch-step-of (first (wt_of :step)))))
(assert-list-eq "and the last measures, though they are more steps apart than that" '(9 19 29 39) (map (const watch-step-of) (wt_of :measure)))
(assert-eq "of joins and drops so many of both" +watch_moves (+ (length (wt_of :join)) (length (wt_of :drop))))
(assert-eq "what is no history is let be" 1 (length (wt_of :start)))
(assert-eq "trimmed again it is the same" (str wt_kept) (str (watch-trim wt_kept)))
(times 40 (push wt_kept (list :measure (+ 100 (!)) (list))))
(assert-eq "no more measures than there may be" +watch_steps (length (filter (# (eql (first %0) :measure)) (watch-trim wt_kept))))

;a run, one that comes late to it, and what that asks
(defq wt_run (watch-open "tests watch run") wt_mbox (mail-mbox) wt_reader (watch-reader))
(watch-say wt_run (list :step 0 0 1 1 1 1 1))
(watch-say wt_run (list :nets (list 1)))
(watch-say wt_run (list :nets (list 2)))
(watch-join (elem-get wt_run +watch_state_mbox) wt_mbox)
(watch-poll wt_run)
(bind '(wt_bundle wt_things) (watch-read wt_reader (mail-read wt_mbox)))
(assert-list-eq "all of it so far in one, of the networks the last" (list :t '(:step :nets) 2) (list wt_bundle (map (const first) wt_things) (first (second (last wt_things)))))
(watch-say wt_run '(:done))
(assert-list-eq "then each as it comes" '((:done)) (second (watch-read wt_reader (mail-read wt_mbox))))
(watch-ask (elem-get wt_run +watch_state_mbox) '(:clear))
(assert-list-eq "and what is asked is heard, once" (list '((:clear)) 0) (list (watch-asked wt_run) (length (watch-asked wt_run))))
(watch-forget wt_run +watch_history)
(watch-leave (elem-get wt_run +watch_state_mbox) wt_mbox)
(watch-join (elem-get wt_run +watch_state_mbox) (defq wt_mbox (mail-mbox)))
(watch-poll wt_run)
(assert-list-eq "its history forgotten, one that comes now is not told it" '(:nets :done) (map (const first) (second (watch-read (watch-reader) (mail-read wt_mbox)))))
(watch-close wt_run)
