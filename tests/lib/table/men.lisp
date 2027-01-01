(import "lib/table/men.inc")

(report-header "The men of a table")

;black's are white's in black's own stuffs, and no other shape
(defq tm_disc (table-disc) tm_design (list (list (list tm_disc 2))))
(bind '(tm_white tm_black) (map (# (first (first %0))) (table-men-sides tm_design)))
(assert-list-eq "a side's man is as far up as he is drawn, by the board's size, and is not of the other's stuffs" (list (* 2 +table_scale) :nil)
	(list (n2i (second tm_white)) (eql (str (first tm_white)) (str (first tm_black)))))

;the way from one place to another
(defq tm_from (doubles 0d 0d 0d) tm_to (doubles 8d 2d 4d))
(assert-list-eq "an arc is over its ends at the height they are, and half way so high over that" '((0 0 0) (4 11 2) (8 2 4))
	(map (# (map (const n2i) (table-arc tm_from tm_to %0 10d))) '(0d 0.5d 1d)))
(assert-true "a flat one is nearer to all of it a quarter of the way" (> (second (table-arc tm_from tm_to 0.25d 10d :t)) (second (table-arc tm_from tm_to 0.25d 10d))))
(assert-list-eq "how much of its time has gone, before it, in it, after it, and of none" '(0 50 100 100)
	(map (lambda ((now takes)) (n2i (* (table-part now 1000 takes) 100d))) '((900 100) (1050 100) (2000 100) (1000 0))))
