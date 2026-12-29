(report-header "a network that chooses, lib/nn/chooser.inc: what it learns by is the slope of what it is to make less, what it may choose, and that it comes to choose what pays")

(import "lib/nn/chooser.inc")
(import "lib/math/random.inc")

;rows of ten numbers, two choices of them; four rows, of a seed, and a net's numbers of one, all big enough to show
(defq +ch_ins 10 ch_models (chooser-models +ch_ins 2 16) ch_params (nums-scale (rnd-normals 11 (length (chooser-params ch_models))) (const (n2d 0.3)))
	ch-rows (lambda (seed many) (map (# (apply (const doubles) %0)) (partition (rnd-picks seed (* many +ch_ins)) +ch_ins))) ch_rows (ch-rows 7 4) ch_net (chooser-net ch_models ch_params)
	ch_eps (const (n2d 0.0001)) +ch_near (recip (n2d 1000000)))

(defun ch-slopes (error_of)
	; (ch-slopes error_of) -> num
	;the furthest any of the slopes (error_of net) leaves is from that measured, one in 23
	(defq net (chooser-net ch_models (cat ch_params)) worst +double_0)
	(error_of net)
	(defq slopes (apply (const cat) (map (const nn-flat) (elem-get net +chooser_grads))))
	(times (/ (length ch_params) 23)
		(defq i (* (!) 23) was (elem-get ch_params i) errors (map (lambda (by)
			(defq moved (cat ch_params))
			(elem-set moved i (+ was by))
			(error_of (chooser-net ch_models moved))) (list ch_eps (neg ch_eps))))
		(setq worst (max worst (abs (- (/ (- (first errors) (second errors)) (* +double_2 ch_eps)) (elem-get slopes i))))))
	worst)

(assert-true "to do as another did" (< (ch-slopes (# (chooser-copy-error %0 ch_rows '(2 -1)))) +ch_near))
(defq ch_choice (first (chooser-choose ch_net ch_rows '(:t :t) (const (lambda () +double_1/2)))))
;the chance it had then a little off what it is, so that is part of it
(elem-set ch_choice +choice_logp (- (elem-get ch_choice +choice_logp) +double_1/20))
(assert-true "and to choose better" (< (ch-slopes (# (chooser-choice-error %0 ch_choice (const (n2d 0.7)) (const (n2d 0.4))))) +ch_near))

;what it may choose
(defq ch_all (map (lambda (chance) (elem-get (first (chooser-choose ch_net ch_rows '(:t :nil) (lambda () chance))) +choice_picks)) (list +double_0 +double_1/4 +double_1/2 (const (n2d 0.75)) (const (n2d 0.999)))))
(assert-true "one that is not to be chosen is not, nor is it none" (every (# (eql (second %0) :nil)) ch_all))
(assert-true "the other is a row, or none, -1" (every (# (<= -1 (first %0) 3)) ch_all))
(assert-eq "the least chance is none" -1 (first (first ch_all)))
(defq ch_said (first (chooser-outs ch_net ch_rows)))
(assert-list-eq "a number of each row for each choice" '(2 2 2 2) (map (const length) ch_said))
(assert-true "it does not go by the order they are in" (every (lambda (a b) (every (# (< (abs (- %0 %1)) +ch_near)) a b))
	ch_said (reverse (first (chooser-outs ch_net (reverse ch_rows))))))

;what two choose and earn, as they are at it
(defq ch_two (Choices 2) ch-made (# (list :nil '(0) +double_0 +double_0 +double_0 '(:t))) ch-earned (lambda (run) (map (# (if %0 (elem-get %0 +choice_earned))) run)))
(. ch_two :pay 0 +double_5)
(. (. (. ch_two :add 0 (ch-made)) :pay 0 +double_1) :pay 0 +double_2)
(. (. ch_two :add 0 (ch-made)) :pay 0 +double_-1)
(. (. (. ch_two :end 0) :pay 0 +double_4) :end 0)
(. (. ch_two :add 0 (ch-made)) :pay 0 +double_1/2)
(defq ch_told (. ch_two :told))
(assert-eq "one that chose nothing has no run" 1 (length ch_told))
(assert-list-eq "each choice has what came after it, and nothing goes past an end" (list +double_3 +double_-1 :nil +double_1/2) (ch-earned (first ch_told)))

;of some of them only
(defq ch_some (map (lambda (chance) (first (elem-get (first (chooser-choose ch_net ch_rows '((:nil :t :nil :t) :nil) (lambda () chance))) +choice_picks))) (list +double_0 +double_1/4 +double_1/2 (const (n2d 0.75)) (const (n2d 0.999)))))
(assert-true "one that may not be is not chosen, by any chance" (and (every (# (find %0 '(-1 1 3))) ch_some) (find 3 ch_some)))
(defq ch_choice (first (chooser-choose ch_net ch_rows '((:nil :t :nil :t) :t) (const (lambda () +double_1/2)))))
(elem-set ch_choice +choice_logp (- (elem-get ch_choice +choice_logp) +double_1/20))
(assert-true "and that is learnt by its slope too" (< (ch-slopes (# (chooser-choice-error %0 ch_choice (const (n2d 0.7)) (const (n2d 0.4))))) +ch_near))

;learning to do as is shown
(defq ch_adam (adam-make (first ch_net)) ch-error (# (chooser-copy-error ch_net ch_rows '(2 -1))) ch_was (ch-error))
(times 40
	(setq ch_net (chooser-step ch_net ch_adam (const (n2d 0.01)) 1))
	(ch-error))
(assert-true "what it is shown it comes to do" (< (ch-error) (* +double_1/4 ch_was)))

;a game of one choice: of three, one is marked, and only that one pays
(defq ch_seed (rnd-picks 5 20000) ch_at 0 ch-rnd (# (elem-get ch_seed (setq ch_at (% (inc ch_at) (length ch_seed))))))
(defun ch-played (net many)
	; (ch-played net many) -> (runs right)
	;so many games, each a run of one choice and its end, and how many were right
	(defq right 0)
	(list (map! (lambda ()
		(defq who (% (!) 3) rows (ch-rows (n2i (* (ch-rnd) (const (n2d 100000)))) 3))
		(each (# (elem-set %0 0 (if (= (!) who) +double_1 +double_0))) rows)
		(defq choice (first (chooser-choose net rows '(:t :nil) (const ch-rnd))))
		(when (eql (first (elem-get choice +choice_picks)) who)
			(++ right)
			(elem-set choice +choice_earned +double_1))
		(list choice :nil)) '() 0 many) right))
(defq ch_net (chooser-net ch_models (nums-scale ch_params +double_1/4)) ch_first (second (ch-played ch_net 200)) ch_many 0)
(times 12
	(bind '(net & many) (chooser-learn ch_net (first (ch-played ch_net 200)) (const (n2d 0.004)) 3))
	(setq ch_net net ch_many many))
(defq ch_last (second (ch-played ch_net 200)))
(assert-eq "each choice is learnt from, and no end is" 200 ch_many)
(assert-true (cat "at first it is by chance, " (str ch_first) " of 200") (< ch_first 100))
(assert-true (cat "and then it is what pays, " (str ch_last) " of 200") (> ch_last 170))
