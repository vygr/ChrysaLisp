;the trail a missile's motor leaves, as long as it is, lib/gpu/trails.inc

(report-header "lib/gpu/trails.inc")

(import "lib/gpu/trails.inc")

(defq tr_way (doubles 0d 0d 1d) tr_at (lambda (z) (doubles 0d 0d z))
	tr_many (lambda (long steps)
		(defq trails (Trails 1) last :nil dt (/ 0.2d (n2d steps)))
		(times (inc steps) (setq last (. trails :lay (tr_at (* long 10d (/ (n2d (!)) (n2d steps)))) tr_way long last (* dt (n2d (!))) dt)))
		(list (. trails :count) last)))
(assert-eq "one new has left nothing yet" 0 (. (progn (defq tr_new (Trails 1)) (. tr_new :lay (tr_at 1d) tr_way 1d :nil 0d 0.1d) tr_new) :count))
(assert-list-eq "a disc each ninth of its length, as many for a small one, by its own lengths, and at another rate, from behind its tail" (list :t (first (tr_many 4d 10)) :t :t) (list
	(<= 86 (first (tr_many 4d 10)) 90)
	(first (tr_many 0.25d 10))
	(<= -1 (- (first (tr_many 4d 10)) (first (tr_many 4d 20))) 1)
	(< (third (first (second (tr_many 4d 10)))) 36d)))
(assert-eq "and none once they are cleared" 0 (. (. (progn (. tr_new :lay (tr_at 9d) tr_way 1d (list (tr_at 0d) 0d) 0.1d 0.1d) tr_new) :clear) :count))
