;what the bot of Worlds learns of the black ball with,
;apps/demos/worlds/nerve.inc: what its network sees and does, and its drills
(report-header "Worlds: the network that has a hand in the bot's tilt, and its drills")

(import "./worlds.inc")
(import "apps/demos/worlds/nerve.inc")

(defq wn_boards (map (const first) (board-stack "alpha" 3)) wn_model (nerve-model '(8)) wn_params (nerve-start wn_model))

(defun wn-begun (drill)
	; (wn-begun drill) -> bot
	;the bot of a drill as that begins, the black ball met
	(bind '(board way feel home grade super) drill)
	(defq try (Roll board (elem-get *feels* feel)))
	(set try :foe (Foe try (last board) home grade super))
	(Bot board try way +double_0))

(defq wn_drills (list) wn_seed 7)
(times 4
	(bind '(drill next) (drill-made wn_boards 3 wn_seed))
	(push wn_drills drill)
	(setq wn_seed next))

(assert-true "a drill is the same of the same seed"
	(eql (str (first (drill-made wn_boards 3 7))) (str (first wn_drills))))
(assert-true "a drill is begun where there is a way on, longer than the drill"
	(every (# (> (length (second %0)) 10)) wn_drills))
(assert-true "the black ball is some cells off as it begins"
	(every (# (nql (elem-get %0 3) (board-start (first %0)))) wn_drills))

(defq wn_seen (map (lambda (drill) (defq bot (wn-begun drill)) (nerve-sight bot (nerve-frame bot) (list +double_0 +double_0))) wn_drills))
(assert-true "it sees as many numbers as its network takes" (every (# (= (length %0) (second (first (nn-description wn_model))))) wn_seen))
(assert-true "each of them small, and a number" (every (lambda (saw) (every (# (<= +double_-4 %0 +double_4)) saw)) wn_seen))

;as it starts it is as the bot is, or nearly
(defq wn_agent (nerve-agent wn_model wn_params))
(assert-true "it leaves the bot be before it has learnt"
	(every (lambda (saw) (= (first (rl-best wn_agent saw)) +nerve_act_own)) wn_seen))

(assert-true "there is one that has learnt, and it sees what this one does"
	(and (defq wn_nerve (nerve-load)) (< -1 (first (rl-best (get :agent wn_nerve) (first wn_seen))) +nerve_act_size)))
(assert-true "and none of a file that is not there" (not (nerve-load "apps/demos/worlds/no_nerve.tre")))

(defq wn_kinds '(:done :lost :slow))
(bind '(wn_how wn_secs) (drill-play (first wn_drills) :nil))
(assert-true "a drill is won, lost or too slow, in its time" (and (find wn_how wn_kinds) (<= 0 wn_secs 25)))
(bind '(wn_how wn_secs) (drill-play (second wn_drills) (Nerve wn_agent)))
(assert-true "and so with the network" (and (find wn_how wn_kinds) (<= 0 wn_secs 25)))
(defq wn_was (str wn_params) wn_learner (nerve-agent wn_model wn_params 3 :nil +rl_rate) wn_nerve (Nerve wn_learner :t))
(each (# (drill-play %0 wn_nerve)) wn_drills)
(bind '(wn_loss wn_acts) (rl-learn wn_learner))
(assert-true "what it tries it learns of" (and (> wn_acts 0) (nql (str (elem-get wn_learner +rl_params)) wn_was)))
