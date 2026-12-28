(report-header "Classes: what a method is found by, a class over a class, and what is given on")
(import "lib/class/class.inc")

(defclass Kc-base (n) :nil
	(def this :n n :log (list))
	(defgetmethod :n)
	(defsetmethod :n)
	(defabstractmethod :area (scale))
	(defmethod :said (&optional who) (list :base who (. this :area 2)))
	(defmethod :note (x) (push (get :log this) x) this)
	(defmethod :total (&rest xs) (reduce (const +) xs (get :n this))))
(defclass Kc-square (n) (Kc-base n)
	(def this :side n)
	(defmethod :area (scale) (raise :side) (* side side scale))
	(defmethod :said (&optional who) (push (.super this :said who) :square)))
(defclass Kc-mark (n) (Kc-square n)
	(defmethod :said (&optional who) (push (.super this :said who) :mark)))
(defclass Kc-front () :nil
	(def this :held (Kc-square 5))
	(defproxymethod :note (x) :held)
	(defproxymethod :total (a &optional b) :held :t))

(defq kc_base (Kc-base 3) kc_square (Kc-square 4) kc_mark (Kc-mark 6))
(assert-list-eq "a field is got and set, the thing itself given back" '(3 9) (list (. kc_base :get_n) (get :n (. kc_base :set_n 9))))
(assert-error "a method left to those over it" (. kc_base :area 1) "Is abstract method !")
(assert-eq "is theirs" 32 (. kc_square :area 2))
(assert-list-eq "what is under it calls the one over it, and it the one under" '(:base "me" 32 :square) (. kc_square :said "me"))
(assert-list-eq "each class once, three deep" '(:base :nil 72 :square :mark) (. kc_mark :said))
(assert-eq "as many as are given" 14 (. kc_square :total 1 2 3 4))

(assert-list-eq "all that it is, the last its own" '(:Kc-base :Kc-square :Kc-mark) (slice (. kc_mark :type_of) -4 -1))
(assert-list-eq "one over is one of those under it, and not the other way" '((:t :nil :nil) (:t :t :nil) (:t :t :t))
	(map (lambda (that) (map (# (if (%0 that) :t)) (list Kc-base? Kc-square? Kc-mark?))) (list kc_base kc_square kc_mark)))
(assert-list-eq "nor is a number, a list or an env of no class" '(:nil :nil :nil) (map (# (if (Kc-base? %0) :t)) (list 1 (list) (env 1))))

(assert-list-eq "has it such a method, one of its own or from under it" '(:t :t :nil)
	(list (if (.? kc_square :area) :t) (if (.? kc_square :get_n) :t) (if (.? kc_square :volume) :t)))
(assert-list-eq "a class has not what one over it has" '(:nil :t) (list (if (.? kc_base :side) :t) (nql (.? kc_base :said) (.? kc_square :said))))

;one that gives what it is told on to what it holds
(defq kc_front (Kc-front) kc_held (get :held kc_front))
(assert-true "told, it is itself that is given back" (eql kc_front (. kc_front :note :a)))
(assert-list-eq "and what it holds was told" '(:a) (get :log kc_held))
(assert-list-eq "asked, the answer is given" '(6 8) (list (- (. kc_held :total 6) 5) (. kc_held :total 1 2)))

(assert-list-eq "one after another on what the last gave" '(:b :c 7) (push (get :log (.-> (Kc-base 1) (:note :b) (:note :c))) (.-> (Kc-base 7) (:note :b) :get_n)))
(defun kc-moved (this)
	; (kc-moved this) -> list
	(raise :n (kc_had (get :log this)))
	(setq n (inc n))
	(lower :n (:last_n (dec n)))
	(list n (get :n this) (get :last_n this) (length kc_had)))
(assert-list-eq "fields as names, and put back" '(2 2 1 0) (kc-moved (Kc-base 1)))
(assert-list-eq "no two share a field" '(1 6) (list (get :n (Kc-base 1)) (get :n kc_mark)))
