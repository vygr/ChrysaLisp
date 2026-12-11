(report-header "Lisp: the traps of docs/ai_digest/lisp_traps.md are as it says")
(defq +tr_1_5 (n2d 1.5))

;each of these is in the doc as a thing that catches people out. If one
;fails the system has changed, and the doc is to be changed with it
;check off, the trap itself
(defq +tr_list (list 1 2 3) +tr_quoted ''(1 2 3))
(assert-error "a + constant that is a list is run as a form"
	(progn (defun tr-f1 () (first +tr_list)) (tr-f1)) {(lambda ([arg ...]) body) not_a_function !})
(assert-eq "quoted twice it is a list" 1 (progn (defun tr-f2 () (first +tr_quoted)) (tr-f2)))
(assert-eq "and so is a static-q" 1 (progn (defun tr-f3 () (first (static-q (1 2 3)))) (tr-f3)))

(defun tr-case (op) (case op (+ :plus) (- :minus) (:t :other)))
(assert-eq "a case key of + is not the symbol" :other (tr-case '+))
(assert-eq "one of - is" :minus (tr-case '-))

(assert-error "a parameter with the name of a macro"
	(eval (read (string-stream "(progn (defun tr-f4 (bits) bits) (tr-f4 5))"))) {(eval form [env]) symbol_not_bound})

(defun tr-and-fn (&optional num) (and num (> num 0))) ;check off, the trap itself
(defun tr-and-ok (&optional cnt) (and cnt (> cnt 0)))
(assert-error "a local with the name of a function, alone in an and, is called" (tr-and-fn) {(> num num ...) wrong_types})
(assert-eq "with another name it is looked at" :nil (tr-and-ok))

;check off, it is the trap, here to be fallen into
(assert-error "a # with no %0 in it takes no arguments" (map (# (!)) (list 1 2 3)) {(bind (param ...) seq) wrong_num_of_args !})
(assert-list-eq "a lambda that ignores what it is given does" '(0 1 2) (map (lambda (&) (!)) (list 1 2 3)))
(assert-list-eq "and one that ignores all it is given, however many" '(0 1 2)
	(map (lambda (&ignore) (!)) (list 1 2 3) (list 4 5 6)))
(assert-list-eq "an & takes a thing and binds nothing, the second of two here" '(4 5 6)
	(map (lambda (& b) b) (list 1 2 3) (list 4 5 6)))
;a last &ignore: the names before it bound, the values after left, by the
;quick bind of a call and by the general one alike
(defun tt-first (a &ignore) a)
(assert-list-eq "the names before a last &ignore, of a callback given more" '(1 2 3)
	(map (lambda (a &ignore) a) (list 1 2 3) (list 4 5 6) (list 7 8 9)))
(assert-eq "of a call given as many" 1 (tt-first 1))
(assert-eq "and given more, the rest let go of" 1 (tt-first 1 2 3))
(assert-eq "of none" 7 ((lambda (&ignore) 7)))
(assert-error "too few for the names before it an error" (tt-first) {(bind (param ...) seq) wrong_num_of_args !})
(assert-error "and so of a map's lambda" (map (lambda (a b &ignore) a) (list 1)) {(bind (param ...) seq) wrong_num_of_args !})
(assert-list-eq "and nothing bound by it" '(:nil :nil)
	(map (lambda (&ignore) (def? '&ignore (env))) (list 1 2)))
(undef (env) 'tt-first)
(assert-true "where a _ is a name, and is bound in the function" (first (map (lambda (_) (def? '_ (env))) (list 7))))
(assert-eq "and an & is not" :nil (first (map (lambda (&) (def? '& (env))) (list 7))))

(defun tr-setd (&optional listen) (setd listen :t) listen)
(assert-eq "an optional that defaults to :t can not be passed :nil" :t (tr-setd :nil))

(defun tr-helper () (setq tr_total 99))
(defun tr-caller () (defq tr_total 1) (tr-helper) tr_total)
(assert-eq "a function can setq a local of its caller" 99 (tr-caller))

(env-push)
(defun tr-mod-self (n) (if (> n 0) (tr-mod-self (dec n)) :bottom)) ;check off
(defun tr-mod-first (n) (tr-mod-second n)) ;check off
(defun tr-mod-second (n) n)
(defun tr-mod-inner (n) (if (> n 0) (tr-mod-inner (dec n)) :bottom)) ;check off
(defun tr-mod-outer (n) (tr-mod-inner n))
(export-symbols '(tr-mod-self tr-mod-first tr-mod-outer))
(env-pop)
(assert-error "one that is not exported can not" (tr-mod-outer 3) {(eval form [env]) symbol_not_bound})
(assert-eq "though it can be called, if it does not" :bottom (tr-mod-outer 0))
(assert-eq "an exported function of a module can call itself" :bottom (tr-mod-self 3))
(assert-error "a function of a module can not call one below it" (tr-mod-first 3) {(eval form [env]) symbol_not_bound})

(assert-eq "an empty list is true" :yes (if (list) :yes :no))
(assert-eq "0 is true" :yes (if 0 :yes :no))
(assert-eq "an empty str is true" :yes (if "" :yes :no))

(assert-list-eq "an element of :nil is :nil, though a symbol is its chars" '(:nil :nil :nil :nil)
	(list (first :nil) (second :nil) (third :nil) (last :nil)))
(assert-list-eq "what is left of it is an empty list" '(() ()) (list (rest :nil) (most :nil)))
(defq tr_left (rest :nil))
(push tr_left 1)
(assert-eq "a new one each time, it may be changed" 0 (length (rest :nil)))
(setq tr_left (most :nil))
(push tr_left 1)
(assert-eq "and of most too" 0 (length (most :nil)))
(assert-eq "so the first of the first of nothing is not true" :no (if (first (first (list))) :yes :no))
(assert-eq "and the second of a list of one, and of what is not there" :nil (second (second (list 1))))
(assert-eq "of any other symbol it is its chars still" "a" (second :an))

(defun tr-quoted () (defq out '()) (push out 1))
(tr-quoted)
(assert-eq "a quoted list is the one list every time" 2 (length (tr-quoted)))
(defun tr-fresh () (defq out (list)) (push out 1))
(tr-fresh)
(assert-eq "a (list) is a new one" 1 (length (tr-fresh)))
(defq tr_a (list (list 1)) tr_b (cat tr_a))
(push (first tr_b) 2)
(assert-eq "a cat of a list has the same lists in it" 2 (length (first tr_a)))
(defq tr_n (nums 1 2) tr_deep (list 1 (list 2 (list 3)) tr_n) tr_c (copy tr_deep))
(push (second (second tr_c)) 4)
(assert-list-eq "a copy has lists of its own, all the way down" '(3) (second (second tr_deep)))
(assert-list-eq "and they are the copy's" '(3 4) (second (second tr_c)))
(assert-true "what is not a list is the same one in both, a nums here" (progn (elem-set (third tr_c) 0 9) (= (first tr_n) 9)))
(assert-true "copy of what is not a list gives it back" (progn (elem-set (copy tr_n) 1 8) (= (second tr_n) 8)))
(assert-eq "copy of a map is a plain list, not a map" :nil (find :hmap (type-of (copy (Fmap 1)))))
;which object a thing is, is what (weak-ref) gives. So every list of a
;copy can be shown to be a new one, and what is not a list the same one
(defun tr-refs (form)
	;the object of each list in a form, itself and all inside it, and of
	;each thing that is not a list
	(defq lists (list) others (list) stack (list form))
	(while (defq it (pop stack))
		(cond
			((list?? it) (push lists (weak-ref it)) (each (# (push stack %0)) it))
			((array? it) (push others (weak-ref it)))))
	(list lists others))
(defq tr_big (list (list 1 (list 2 (list 3 (nums 4)))) (list (list) (list (list (fixeds 5.0)))) (nums 6))
	tr_orig (tr-refs tr_big) tr_copy (tr-refs (copy tr_big)) tr_cat (tr-refs (cat tr_big)))
(assert-list-eq "a form of 8 lists and 3 vectors of numbers" '(8 3) (map (const length) tr_orig))
(assert-list-eq "its copy has as many" '(8 3) (map (const length) tr_copy))
(assert-true "and not one of the copy's lists is a list of the original"
	(notany (# (find %0 (first tr_orig))) (first tr_copy)))
(assert-list-eq "what is not a list is the same objects, every one" (sort (cat (second tr_orig)) (const -)) (sort (cat (second tr_copy)) (const -)))
(assert-eq "a cat has one new list, the top, and the other 7 are the original's" 7
	(length (filter (# (find %0 (first tr_orig))) (first tr_cat))))

(defq tr_mbox (mail-mbox) tr_sent (str-alloc 8))
(mail-send tr_mbox tr_sent)
(set-long (mail-read tr_mbox) 0 5)
(assert-eq "a str mailed on the one node is the str itself" 5 (get-long tr_sent 0))

(assert-error "an integer and a fixed do not add" (+ 1 1.5) {(+ num num ...) wrong_types})
(assert-error "a double and a fixed do not add" (+ +tr_1_5 1.5) {(+ num num ...) wrong_types})
(assert-true "an integer is not equal to a fixed of the same worth" (/= 1 1.0))
(assert-eq "changed to a fixed it adds" 2.5 (+ (n2q 1) 1.5)) ;check off
(assert-eq "a fixed is the step nearest what is read, not it" "0.00101" (str 0.001))
(assert-true "a double is a double, a fixed and a num"
	(and (double? +tr_1_5) (fixed? +tr_1_5) (num? +tr_1_5)))
(assert-true "a fixed is not a double" (not (double? 1.5)))
(assert-eq "num? of a num is 0, which is true" 0 (num? 3))
(assert-list-eq "a type is the chain of classes, its own last" '(:num :fixed :double) (type-of +tr_1_5))
(assert-true "a predicate with one ? is true of a class built on its own" (and (num? +tr_1_5) (fixed? +tr_1_5)))
(assert-true "so a map is a list" (list? (Fmap 1)))
(assert-eq "a predicate with two asks if it is that class itself" :t (list?? (list)))
(assert-eq "and a map is not" :nil (list?? (Fmap 1)))

(assert-eq "trim with characters not in order trims nothing" 6 (length (trim "  ab \n" " \t\r\n"))) ;check off, the trap itself
(assert-eq "with a class of them it does" "ab" (trim "  ab \n" (char-class " \t\r\n")))
(assert-error "find of a str of more than one character in a str is an error" (find "elx" "hello") {(find elem seq [idx]) wrong_types})
(assert-list-eq "substr is the one for a str in a str" '(2 4) (first (first (substr "hello" "ll"))))
(assert-error "sort of numbers with nothing said" (sort (list 3 1 2)) {(cmp str str) wrong_types})
(defq tr_sort (list 3 1 2))
(sort tr_sort (const -))
(assert-list-eq "sort told how, and it is the list given that is sorted" '(1 2 3) tr_sort)

(assert-error "a wrong number of args is an error" ((lambda (a) a) 1 2) {(bind (param ...) seq) wrong_num_of_args !})
(assert-eq "a handler that gives :nil passes the error on" :outer
	(catch (catch (throw "inner" 1) :nil) :outer))
(assert-eq "one that gives :t ends it" :t (catch (throw "inner" 1) :t))

;the handler has the error as %0, its text, and %1 to %7 its parts, in the
;order the error holds them; there is no _
(defq tr_parts (catch (+ 1 "a") (list %0 %1 %2 %3 %4 %5 %6 %7)))
(assert-true "%0 is the whole text" (starts-with "Error: (+ num num ...) wrong_types !" (first tr_parts)))
(assert-eq "%1 is the description, the call" "(+ num num ...)" (second tr_parts))
(assert-eq "%2 is the name, the ! left off" "wrong_types" (third tr_parts))
(assert-list-eq "%3 is the object itself" '(1 "a") (elem-get tr_parts 3))
(assert-true "%4 is the script, a string" (str? (elem-get tr_parts 4)))
(assert-true "%5 is the file, this one" (ends-with "test_traps.lisp" (elem-get tr_parts 5)))
(assert-true "%6 is the line, a number" (num? (elem-get tr_parts 6)))
(assert-true "%7 is the frame: :nil with none kept, a list with frames on, as tests -f has"
	(or (eql (elem-get tr_parts 7) :nil) (list?? (elem-get tr_parts 7))))
(defq tr_thrown (catch (throw "boom" 42) (list %1 %2 %3)))
(assert-list-eq "a throw: its text, no name, its object" '("boom" :nil 42) tr_thrown)
(assert-eq "an object a throw is given is had as itself" 2 (catch (throw "x" (list 1 2)) (length %3)))
(assert-eq "a handler matches a native's error by its name" :matched
	(catch (elem-get (list 1) 5) (if (eql %2 "not_valid_index") :matched)))
(assert-eq "a handler reading _ has nothing of the error: its own error goes on" :outer
	(catch (catch (+ 1 "a") _) :outer)) ;check off, _ read to show it is not bound
(assert-list-eq "a handler inside a handler has its own, the outer's after it as before"
	'("wrong_types" ("two" 2) "wrong_types")
	(catch (+ 1 "a") (list %2 (catch (throw "two" 2) (list %1 %3)) %2)))

;what a function of a module keeps is not found when it is called later, unless it is exported too
(env-push)
(defq tr_kept 7 tr_shown 9)
(defun tr-keeps () tr_kept)
(defun tr-shows () tr_shown)
(export-symbols '(tr-keeps tr-shows tr_shown))
(env-pop)
(assert-error "a thing a module keeps and does not export is not bound when its function is called" (tr-keeps) {(eval form [env]) symbol_not_bound})
(assert-eq "exported with the function, it is" 9 (tr-shows))

;a function of a module given as a value, not called, is looked for when it is given
(env-push)
(defun tr-picked (x) (* x 2))
(defun tr-gives () (list tr-picked))
(defun tr-gives-const () (list (const tr-picked)))
(export-symbols '(tr-gives tr-gives-const))
(env-pop)
(assert-error "a function of a module named as a value, not called, is not bound when the giver runs" (tr-gives) {(eval form [env]) symbol_not_bound})
(assert-eq "(const f) has it as it was made" 6 ((first (tr-gives-const)) 3))
(assert-error "a chain breaks at a method that does not give the object back"
	(.-> (Fmap 1) (:insert 1 2) (:find 1) (:insert 3 4)) {(. env sym [...]) wrong_types})

;an index from the end counts the place after the last as -1
(assert-eq "the last element is at -2" 3 (last (list 1 2 3)))
(assert-eq "and a slice to -1 is to the end" "(2 3)" (str (slice (list 1 2 3) 1 -1)))

;two vectors of numbers that hold the same are the same to find
(defq tr_nums_a (nums) tr_nums_b (nums) tr_all (list tr_nums_a tr_nums_b))
(assert-eq "find of the second of two empty nums gives the first" 0 (find tr_nums_b tr_all))
(push tr_nums_b 7)
(assert-eq "holding other numbers, its own place" 1 (find tr_nums_b tr_all))

;elem-set gives back the sequence
(defq tr_slots (list :nil :nil))
(assert-true "elem-set gives the sequence it set, not what it put there" (list? (elem-set tr_slots 0 (nums))))

(undef (env) 'tr_a 'tr_b 'tr_sort 'tr_mbox 'tr_sent 'tr_shown 'tr_nums_a 'tr_nums_b 'tr_all 'tr_slots)
