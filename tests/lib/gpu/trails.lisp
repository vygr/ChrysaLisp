;the trail a missile's motor leaves, as long as it is, lib/gpu/trails.inc

(report-header "lib/gpu/trails.inc")

(import "lib/gpu/trails.inc")

(defq tr_way (doubles +double_0 +double_0 +double_1) tr_at (lambda (z) (doubles +double_0 +double_0 z))
	tr_many (lambda (long steps)
		(defq trails (Trails 1) last :nil dt (/ +double_1/5 (n2d steps)))
		(times (inc steps) (setq last (. trails :lay (tr_at (* long +double_10 (/ (n2d (!)) (n2d steps)))) tr_way long last (* dt (n2d (!))) dt)))
		(list (. trails :count) last)))
(assert-eq "one new has left nothing yet" 0 (. (progn (defq tr_new (Trails 1)) (. tr_new :lay (tr_at +double_1) tr_way +double_1 :nil +double_0 +double_1/10) tr_new) :count))
(assert-true "a disc each ninth of its length" (<= 86 (first (tr_many +double_4 10)) 90))
(assert-eq "as many for a small one, by its own lengths" (first (tr_many +double_4 10)) (first (tr_many +double_1/4 10)))
(assert-true "and at another rate" (<= -1 (- (first (tr_many +double_4 10)) (first (tr_many +double_4 20))) 1))
(assert-true "from behind its tail" (< (third (first (second (tr_many +double_4 10)))) (const (n2d 36))))
(assert-eq "and none once they are cleared" 0 (. (. (progn (. tr_new :lay (tr_at +double_9) tr_way +double_1 (list (tr_at +double_0) +double_0) +double_1/10 +double_1/10) tr_new) :clear) :count))
