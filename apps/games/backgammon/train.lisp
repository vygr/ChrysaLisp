;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon's network, ./mind.inc, taught by playing itself. The game has
; what is in ./data/mind.tre. Run by hand, for so many seconds, by so many children, so
; many units wide, learning so fast to begin with, and kept in a file, and then that put against another, points a hundred
; games, to be copied there if it is better:
;
;	lisp -r (import {apps/games/backgammon/train.lisp}) (mind-train 3600 12 160 0.02f {tests/scratch/mind.tre})
;	(mind-against 12 {tests/scratch/mind.tre} +mind_file)
;
; A round, each child, ./train_child.lisp, plays games with what there is and learns
; from each, and what they have made of it is put together, the mean of them. Every so
; many rounds it is measured, in games none learns from: by the plain player, and by the
; best there was, and is kept if it wins more than it loses of that.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/collections/tree.inc")
(import "./train.inc")

(defq +mind_file "apps/games/backgammon/data/mind.tre"
	;how many games a child plays a round, how often it is measured and by how many pairs of games each, and how long a child has
	+round_games 150 +round_every 50 +measure_games 200 +round_patience (* 120 +second)
	;how much of what came later it goes by, and how much slower it learns at the end. A wide one that learns too fast
	;is soon sure of everything, and learns no more: 160 units at 0.06 were
	+round_later 0.7f +rate_slower 15d
	;the games it is measured in begin from here, far from those it learns from
	+measure_seed 1000000000)

(defun mind-tell (&rest words)
	; (mind-tell word ...)
	(print (apply (const cat) (map (const str) words)))
	(stream-flush (io-stream 'stdout)))

(defun mind-farm (children jobs)
	; (mind-farm children ((key ...) ...)) -> ((...) ...)
	;each job's answer, in order
	(defq answers (map (lambda (&ignore) :nil) jobs) left (length jobs))
	(jobs-farm "apps/games/backgammon/train_child.lisp"
		(map (lambda (job) (defq out (string-stream (cat ""))) (tree-save out job) (cat (str-alloc +job_size) (str out))) jobs)
		(list children) +round_patience
		(lambda (msg farm)
			(when (> (length msg) +job_reply_size)
				(bind '(key &rest answer) (tree-load (string-stream (slice msg +job_reply_size -1))))
				(unless (elem-get answers key)
					(elem-set answers key answer)
					(-- left)))
			(. farm :answered msg)
			left))
	answers)

(defun mind-measure (children mind other)
	; (mind-measure children mind other) -> points
	;a hundred games' points against other
	(defq got (mind-farm children (map! (# (list (!) :measure mind other (+ +measure_seed (* (!) +measure_games)) +measure_games)) '() 0 children)))
	(/ (* (reduce (# (+ %0 (first %1))) got 0) 100) (* 2 +measure_games children)))

(defun mind-against (children file other)
	; (mind-against children file file)
	(mind-tell "points a hundred games " (mind-measure children (tree-load (file-stream file)) (tree-load (file-stream other)))))

(defun mind-train (secs children wide rate_first file &optional from)
	; (mind-train secs children units rate file [file])
	;begun from nothing, or from what is in another file
	(defq began (pii-time) seed (logand began 0xffffff) round 0 games 0 params (if from (second (tree-load (file-stream from))) (nn-init (game-model wide))) best params part 0d)
	(while (< (setq part (/ (n2d (- (pii-time) began)) (n2d (* secs +second)))) 1d)
		(defq rate (* rate_first (n2f (exp (* part (const (log (/ 1d +rate_slower))))))) at (+ (* seed 1000) games)
			got (filter (const identity) (mind-farm children (map! (# (list (!) :learn (list wide params) rate +round_later (+ at (* (!) +round_games)) +round_games)) '() 0 children))))
		(setq params (nums-scale (reduce (const nums-add) (map (const first) got)) (/ 1f (n2f (length got)))) games (+ games (* +round_games children)))
		(++ round)
		(when (= (% round +round_every) 0)
			(defq plain (mind-measure children (list wide params) :nil) better (mind-measure children (list wide params) (list wide best)))
			(mind-tell "T " (/ (- (pii-time) began) +second) " s round " round " games " games " throws a game " (/ (reduce (# (+ %0 (third %1))) got 0) (* +round_games (length got)))
				" loss " (/ (reduce (# (+ %0 (second %1))) got 0f) (n2f (length got))) " rate " rate " | a hundred games: plain " plain " best " better)
			(when (> better 0)
				(setq best params)
				(tree-save (file-stream file +file_open_write) (list wide params)))))
	(mind-tell "T done " wide " units " rate_first " games " games " | a hundred games: plain " (mind-measure children (list wide params) :nil) " best " (mind-measure children (list wide params) (list wide best))))
