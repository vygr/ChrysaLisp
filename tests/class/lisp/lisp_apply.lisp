(report-header "Apply and the method call: what is called, with what, and what is refused")

;a nums longer than the block a list starts with
(defq ap_long (nums))
(times 1000 (push ap_long (!)))

;a list given to a native is the very list, not a copy, and is not changed
(defq ap_args (list 3 4))
(assert-eq "apply list is the list given" (weak-ref ap_args) (weak-ref (apply (const list) ap_args)))
(assert-eq "apply of a native with a list of none" 1 (length (apply (const list) (list (list)))))
(assert-list-eq "a seq of none is a list of none" '(() ()) (list (apply (const list) (nums)) (apply (const list) "")))
(assert-eq "and the sum of them" 499500 (apply (const +) ap_long))
(assert-error "a function that is not one" (apply 5 (list 1)) {(lambda ([arg ...]) body) not_a_function})
(assert-error "nor a list that is no lambda" (apply (list 'ap 'b 'c) (list 1)) {(lambda ([arg ...]) body) not_a_function})
(assert-error "no list of args" (apply (const +)) {(apply lambda seq) wrong_types})

;(callback f env arg ...), f sees the names of env, not of what calls it
(defq ap_name :caller)
(defun ap-lib (f caller) (defq ap_name :lib) (list (callback f caller 1 2) (f 1 2) ap_name))
(assert-list-eq "given names and args, and this env back after"
	'((1 2 :caller) (1 2 :lib) :lib) (ap-lib (lambda (&rest a) (push a ap_name)) (env)))
(assert-list-eq "a macro's value, not the macro" '(5 7) (callback (const list) (env) (inc 4) (ifn :nil 7)))
;a native that keeps its args has a list of its own, what is pushed to one is not in the next
(defq ap_kept (list))
(times 3 (push ap_kept (callback (const list) (env) 1 2)) (push (last ap_kept) 3))
(assert-list-eq "each list a native gives back" '((1 2 3) (1 2 3) (1 2 3)) ap_kept)
(defq ap_all (list (lambda (a b) (- b a)) (env 1) 3 4))
(assert-list-eq "a list held by another is as it was" '(1 4 3)
	(list (apply callback ap_all) (length ap_all) (third ap_all)))
(setq ap_all :nil)
;the error keeps the args, those of f and no more
(defq ap_error :nil)
(catch (callback (lambda (a) a) (env 1) 1 2) (setq ap_error %3))
(assert-list-eq "args that do not fit" '((a) (1 2)) ap_error)
(assert-error "an env that is not one" (callback (const list) 5 1) {(callback lambda env [arg ...]) wrong_types})
(assert-error "no env" (callback (const list)) {(callback lambda env [arg ...]) wrong_types})

;(. obj :method arg ...), the method is given the object first
(defclass ApBase (x) :nil
	(def this :x x)
	(defmethod :sum (&rest args) (apply (const +) (cat (list (get :x this) 0) args)))
	(defmethod :name () :base))
(defclass ApOver (x) (ApBase x)
	(defmethod :name () :over))
(defq ap_obj (ApOver 10))
(assert-eq "one of its class" :over (. ap_obj :name))
(assert-eq "one of the class it is built on" 16 (. ap_obj :sum 1 2 3))
(assert-eq "one that its class goes by before the other" :base (. (ApBase 1) :name))
(assert-error "a method it has not" (. ap_obj :no_such) {(. env sym [...]) symbol_not_bound})
(assert-error "an env of no class" (. (env 1) :name) {(. env sym [...]) symbol_not_bound})
(assert-error "what is no object" (. 5 :name) {(. env sym [...]) wrong_types})
(assert-error "a method said as a str" (. ap_obj "name") {(. env sym [...]) wrong_types})
(assert-error "no method" (. ap_obj) {(. env sym [...]) wrong_types})
