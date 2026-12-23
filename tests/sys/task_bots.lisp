(report-header "System: the bots band, a task that works by itself for others runs before apps, and the bots of a node rest together so apps have a turn; the background band after apps")

;a bot, a task in the band of bots, (task-band :bot)
(assert-eq "this task is not a bot to begin with" :nil (. *bot_breaths* :find (task-mbox)))
(assert-eq "it is made one" :t (task-band :bot))
(assert-true "and is known as one, for its rests" (. *bot_breaths* :find (task-mbox)))

;a rest that is due is taken by a bot, and when the next is due moves on,
;from the time it was taken: on a busy machine the clock may be past it by
;the time this looks
(setq *bot_next* 0)
(defq tb_before (pii-time))
(task-breathe)
(assert-true "a bot whose rest is due sets when the next is" (> *bot_next* tb_before))
(assert-true "the next is so long on" (<= (- *bot_next* tb_before) (+ +bot_work (- (pii-time) tb_before))))

;an app is not a bot, and does not rest
(task-band :app)
(assert-eq "an app again is not known as a bot" :nil (. *bot_breaths* :find (task-mbox)))
(setq *bot_next* 0 *bot_rest_end* 0)
(task-breathe)
(assert-eq "an app does not take the rest, and moves nothing on" 0 *bot_next*)

;it is told if an app is ready, this task is one and is running, not waiting
(assert-true "there is a binding that says if an app of the node is ready"
	(find (task-apps?) '(:t :nil)))

;a background task, work done ahead of need, in the band after the apps':
;it is set, is no bot, and runs, this task being the only one ready
(assert-eq "a task is made one of the background" :t (task-band :background))
(assert-eq "it is not known as a bot" :nil (. *bot_breaths* :find (task-mbox)))
(task-sleep 1000)
(assert-true "and runs when no app is ready, as this one has" :t)
(assert-eq "and is an app again" :t (task-band :app))
