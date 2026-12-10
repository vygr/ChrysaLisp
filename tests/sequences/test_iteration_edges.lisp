(report-header "Iteration Edges: empty, ranges, reversed ranges, multiple sequences")
(import "lib/consts/numbers.inc")

; --- map, filter, reduce over nothing and over strings ---
(test-cases
	(map (# (* %0 2)) (list)) '()
	(map (# (* %0 2)) "") '()
	(map (# %0) "abc") '("a" "b" "c")
	(filter (# (> %0 1)) (list)) '()
	(filter (# (> %0 1)) (list 1 2 3)) '(2 3)
	(filter (lambda (x) :nil) (list 1 2 3)) '()
	(filter (# (eql %0 "a")) "banana") '("a" "a" "a")
	(reduce (const +) (list) 0) 0
	(reduce (const +) (list 5) 0) 5
	;with no initial value the first element is used
	(reduce (const +) (list 1 2 3)) 6
	(reduce (const cat) "abc" "") "abc"
	(reduce max (list 3 9 2) 0) 9
	(reduce (lambda (acc x) (if (> x acc) x acc)) (nums 3 9 2) 0) 9
	(reduce (const push) "abc" (list)) '("a" "b" "c")
	(rreduce (# (cat %0 (str %1))) (list 1 2 3) "") "321"
	(rmap (# %0) (list)) '()
	(rfilter (const even?) (list 1 2 3 4)) '(4 2)
	(map (const str) (list 1 :a "b")) '("1" ":a" "b"))

; --- some, every and friends, and what they give on an empty sequence ---
(test-cases
	(some (# (if (> %0 1) %0)) (list 1 2 3)) 2
	(some (# (if (> %0 5) %0)) (list 1 2 3)) :nil
	(some (# %0) (list)) :nil
	(some (# %0) (list :nil :nil)) :nil
	(rsome (# (if (> %0 1) %0)) (list 1 2 3)) 3
	(every (# (> %0 0)) (list)) :t
	(every (# (> %0 0)) (list 1 2 3)) :t
	(every (# (> %0 1)) (list 1 2 3)) :nil
	(notany (# (> %0 5)) (list)) :t
	(notevery (# (> %0 5)) (list)) :nil)

; --- several sequences, stops at the shortest ---
(test-cases
	(map (lambda (a b) (+ a b)) (list 1 2 3) (list 10 20)) '(11 22)
	(map (lambda (a b) (+ a b)) (list) (list 10 20)) '()
	(map list (list 1 2) "ab") '((1 "a") (2 "b"))
	(some (lambda (x y) (if (= x y) x)) (list 1 2 3) (list 3 2 1)) 2
	(every (lambda (x y) (< x y)) (list 1 2) (list 2 3 4)) :t)

; --- the loop index (!), in forward and reverse iteration ---
(test-cases
	(map (lambda (x) (!)) (list 7 8 9)) '(0 1 2)
	(rmap (lambda (x) (!)) (list 7 8 9)) '(2 1 0)
	;in rfilter (!) is the index in the whole sequence
	(rfilter (lambda (&ignore) (odd? (!))) (list 10 20 30 40 50)) '(40 20))

(defq it_out (list))
(each (# (push it_out (!) %0)) "ab")
(assert-list-eq "each index" '(0 "a" 1 "b") it_out)
(clear it_out)
(reach (# (push it_out (!) %0)) "ab")
(assert-list-eq "reach index" '(1 "b" 0 "a") it_out)
(clear it_out)
(each (# (push it_out %0)) (list))
(assert-list-eq "each empty" '() it_out)

;each-mergeable walks the list as each does
(defq it_acc 0)
(each-mergeable (lambda (x) (setq it_acc (+ it_acc x))) '(1 2 3))
(assert-eq "each-mergeable" 6 it_acc)

; --- each! ranges, an end before the start runs backwards ---
(defun it-range (&rest range)
	(defq out (list))
	(apply each! (cat (list (# (push out %0)) (list (list 1 2 3 4 5))) range))
	out)

(test-cases
	(it-range 1 3) '(2 3)
	(it-range 3 1) '(3 2)
	(it-range 2) '(3 4 5)
	(it-range 0 -2) '(1 2 3 4)
	(it-range -1 0) '(5 4 3 2 1)
	(it-range 2 2) '())

(clear it_out)
(each! (lambda (x) (push it_out (!))) (list (list 1 2 3 4 5)) 3 1)
(assert-list-eq "each! reverse index" '(2 1) it_out)

; --- map!, some!, reduce!, filter! with ranges ---
(test-cases
	(map! (# (* %0 2)) (list (list 1 2 3 4)) 1 3) '(4 6)
	(map! (# (* %0 2)) (list (list 1 2 3 4)) 3 1) '(6 4)
	(map! (# (* %0 2)) (list (list 1 2 3 4)) 2 2) '()
	;the output list can be given, and is appended to
	(map! (# (* %0 2)) (list (list 1 2 3 4)) 0 -1 (list 0)) '(0 2 4 6 8)
	(map! (lambda (a b) (+ a b)) (list (list 1 2 3) (nums 10 20 30)) 1) '(22 33)
	(some! (# (if (> %0 2) %0)) (list (list 1 2 3 4))) 3
	(some! (# (if (> %0 2) %0)) (list (list 1 2 3 4)) :nil 0 2) :nil
	(some! (# (if (> %0 2) %0)) (list (list 1 2 3 4)) :nil 4 0) 4
	(some! (# (if (> %0 9) %0)) (list (list 1 2 3 4))) :nil
	(reduce! (const +) (list (list 1 2 3 4)) 0 1 3) 5
	(reduce! (const +) (list (list 1 2 3 4)) 0 3 1) 5
	(reduce! (const +) (list (list 1 2 3 4)) 0 2 2) 0
	;reduce! over two sequences, the lambda takes the accumulator and one of each
	(reduce! (lambda (acc x y) (push acc (list x y))) (list '(a b) (nums 10 20)) (list)) '((a 10) (b 20))
	(filter! (# (> %0 2)) (list 1 2 3 4)) '(3 4))

; --- with no seqs, a span of the numbers as given: (!) is each, no list
; is made. It counts from the start to the end, the end not done, and a
; start past the end counts down, as a seq's do ---
(test-cases
	(map! (const !) '() 0 5) '(0 1 2 3 4)
	;! is a function of no args, the index: the numbers themselves
	(map! (const !) '() 3 7) '(3 4 5 6)
	;and it takes any args it is given, the elements of seqs
	(map! (const !) '((a b c) (d e f))) '(0 1 2)
	(map! (const !) '((a b c d)) 1 3) '(1 2)
	(map! (const !) '() 5 0) '(4 3 2 1 0)
	(map! ! '() 10 0) '(9 8 7 6 5 4 3 2 1 0)
	(map! (const !) '() -10 -5) '(-10 -9 -8 -7 -6)
	(map! (const !) '() -3 -1) '(-3 -2)
	(map! (const !) '() -1 0) '(-1)
	(map! (const !) '() -1 3) '(-1 0 1 2)
	(map! (const !) '() 0 -1) '(-1)
	(map! (const !) '() 2 -3) '(1 0 -1 -2 -3)
	(map! (const !) '() 3 3) '()
	(map! (const !) '() -3 2) '(-3 -2 -1 0 1)
	;with no seqs the bounds not given are 0 and 0
	(map! (const !) '()) '()
	(map! (const !) '() 5) '(4 3 2 1 0)
	(map! (const !) '() -3) '(-3 -2 -1)
	(reduce! (# (+ %0 (!))) '() 0 -10 10) -10
	(some! (# (if (= (!) -4) (!))) '() :nil -9 9) -4
	(some! (# (< (!) 9)) '() :t -9 9) :t
	;one inside another, each with its own (!)
	(map! (# (map! (const !) '() (!) 3)) '() 0 3) '((0 1 2) (1 2) (2))
	;a step is a count of them
	(map! (# (* (!) 4)) '() 0 3) '(0 4 8))
(clear it_out)
(each! (# (push it_out (!))) '() -2 2)
(assert-list-eq "each! over a span" '(-2 -1 0 1) it_out)

; --- an error thrown inside an iteration must not upset the loop around it ---
;thrown errors are caught by the iterators
(defun it-nested (thrower)
	; run thrower inside a catch, inside an each, and give the items and indices seen
	(defq out (list))
	(each (lambda (x) (catch (thrower) :t) (push out x (!))) (list 1 2 3))
	out)

(test-cases
	(it-nested (lambda () (each (lambda (y) (throw "e" 1)) (list 7 8)))) '(1 0 2 1 3 2)
	(it-nested (lambda () (map (lambda (y) (throw "e" 1)) (list 7 8)))) '(1 0 2 1 3 2)
	(it-nested (lambda () (filter (lambda (y) (throw "e" 1)) (list 7 8)))) '(1 0 2 1 3 2)
	(it-nested (lambda () (some (lambda (y) (throw "e" 1)) (list 7 8)))) '(1 0 2 1 3 2)
	(it-nested (lambda () (reduce (lambda (a y) (throw "e" 1)) (list 7 8) 0))) '(1 0 2 1 3 2)
	;a bad argument list to the function, as a macro expansion can give
	(it-nested (lambda () (map (lambda ((a b)) a) (list (list 1))))) '(1 0 2 1 3 2)
	(it-nested (lambda () (sort (list 3 1 2) (lambda (a b) (throw "e" 1))))) '(1 0 2 1 3 2))

; --- times, while, until ---
(defq it_count 0)
(times 0 (++ it_count))
(assert-eq "times 0" 0 it_count)
(times 3 (++ it_count))
(assert-eq "times 3" 3 it_count)
(assert-eq "while never" :nil (while (< it_count 3) (++ it_count)))
(setq it_count 0)
(assert-eq "while result" :nil (while (< it_count 3) (++ it_count)))
(assert-eq "while count" 3 it_count)
(setq it_count 0)
(assert-eq "until result" :t (until (>= it_count 3) (++ it_count)))

; --- sort, the default compare is cmp, for strings ---
(test-cases
	(sort (list)) '()
	(sort (list 1)) '(1)
	(sort (list "b" "a" "c")) '("a" "b" "c")
	(sort (list "b" "a" "b" "a")) '("a" "a" "b" "b")
	(sort (list 3 1 2) (const -)) '(1 2 3)
	(sort (list 3 1 2) (# (- %1 %0))) '(3 2 1)
	(sort (list 2 1 2 1 2) (const -)) '(1 1 2 2 2)
	(sort (list 1 1 1) (const -)) '(1 1 1)
	(sort (list 5 1 4 1 5 9 2 6 5 3 5) (const -)) '(1 1 2 3 4 5 5 5 5 6 9)
	;just a range of the list
	(sort (list 5 4 3 2 1) (const -) 1 4) '(5 2 3 4 1)
	;an argument of :nil as one not said
	(sort (list "b" "a") :nil :nil :nil) '("a" "b")
	(sort (list 5 4 3 2 1) (const -) :nil 3) '(3 4 5 2 1)
	(sort (list 5 4 3 2 1) (const -) 2 :nil) '(5 4 1 2 3)
	;cmp of syms and strs together, - of fixeds and of doubles
	(sort (list :b "c" :a)) '(:a :b "c")
	(map (const n2i) (sort (list 2.5 -1.0 0.5) (const -))) '(-1 0 2)
	(map (const n2i) (sort (list (const (n2d 2.5)) +double_-1 +double_1/2) (const -))) '(-1 0 2)
	;- of floats as numbers, the sign of their difference
	(map (const n2i) (sort (list (const (n2f 2.5)) (const (n2f -1.5)) +float_0 +float_-3) (const -))) '(-3 -1 0 2)
	(usort (list 3 1 3 2 1) (const -)) '(1 2 3)
	(usort (list)) '()
	(pivot (const -) (list 1) 0 1) 0
	(shuffle (list)) '()
	(shuffle (list 1)) '(1))

;shuffle keeps the length and the elements
(defq it_shuf (shuffle (list 1 2 3 4 5)))
(assert-eq "shuffle length" 5 (length it_shuf))
(assert-true "shuffle elements" (every (# (find %0 it_shuf)) (list 1 2 3 4 5)))

;a compare function that throws stops the sort, and the default compare
;is for strings, so throws when given numbers
(assert-error "sort compare throws" (sort (list 3 1 2) (lambda (a b) (throw "sort cmp threw" 1))) {sort cmp threw})
(assert-error "usort numbers with the string compare" (usort (list 3 1 2)) {(cmp str str) wrong_types})
(assert-error "sort numbers and doubles by -" (sort (list 3 +double_1 2) (const -)) {(- num num ...) wrong_types})
(assert-error "sort past its end" (sort (list 1 2) (const -) 1 3) {(sort list [fcmp start end]) not_valid_index})
(assert-error "sort of a start not a number" (sort (list 1 2) (const -) "x") {(sort list [fcmp start end]) wrong_types})

;the list of args is the one list for every time round, while only the
;iterator holds it. What is called may keep it: (list) gives it back as
;its value. Then it is the caller's, and the next time round has another
(assert-eq "map! of (list): each value is a list of its own" "((1 4) (2 5) (3 6))"
	(str (map! (const list) (list '(1 2 3) '(4 5 6)))))
(defq ie_kept (list))
(each! (lambda (&rest args) (push ie_kept args)) (list '(1 2 3) '(4 5 6)))
(assert-eq "each!, args kept by what is called: each is as it was given" "((1 4) (2 5) (3 6))" (str ie_kept))
(setq ie_kept (list))
(each! (# (push ie_kept (list %0))) (list '(1 2 3)))
(assert-eq "each!, args not kept: the values are right too" "((1) (2) (3))" (str ie_kept))
(assert-eq "reduce! of (list): the value of each time round is in the next" "(((0 1) 2) 3)"
	(str (reduce! (const list) (list '(1 2 3)) 0)))
(assert-eq "filter! of (list): what is kept is the element, not the args" "(1 2 3)"
	(str (filter! (const list) '(1 2 3))))
(setq ie_kept (list))
(assert-eq "some! of what keeps its args, to the end" ":nil"
	(str (some! (lambda (&rest args) (push ie_kept args) :nil) (list '(1 2 3)))))
(assert-eq "some!: each is as it was given" "((1) (2) (3))" (str ie_kept))
(setq ie_kept (list))
(map! (lambda (&rest args) (if (= (first args) 2) (push ie_kept args)) (first args)) (list '(1 2 3)))
(assert-eq "kept the once, in the middle: it is not written over by the next" "((2))" (str ie_kept))
;an each! in what an each! calls has args of its own
(setq ie_kept (list))
(each! (lambda (a) (each! (lambda (b) (push ie_kept (list a b))) (list '(7 8)))) (list '(1 2)))
(assert-eq "one inside another" "((1 7) (1 8) (2 7) (2 8))" (str ie_kept))
