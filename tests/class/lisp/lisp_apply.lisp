(report-header "Apply and the method call: what is called, with what, and what is refused")

;a nums longer than the block a list starts with
(defq ap_long (nums))
(times 1000 (push ap_long (!)))

;a list given to a native is the very list, not a copy, and is not changed
(defq ap_args (list 3 4))
(assert-eq "apply list is the list given" (weak-ref ap_args) (weak-ref (apply (const list) ap_args)))
(assert-eq "apply of a native with a list of none" 1 (length (apply (const list) (list (list)))))
(assert-list-eq "a seq of none is a list of none" '(() ()) (list (apply (const list) (nums)) (apply (const list) "")))
(assert-eq "of a long nums, every one" 1000 (length (apply (const list) ap_long)))
(assert-eq "and the sum of them" 499500 (apply (const +) ap_long))
(assert-error "a function that is not one" (apply 5 (list 1)) {(lambda ([arg ...]) body) not_a_function})
(assert-error "nor a list that is no lambda" (apply (list 'ap 'b 'c) (list 1)) {(lambda ([arg ...]) body) not_a_function})
(assert-error "no list of args" (apply (const +)) {(apply lambda seq) wrong_types})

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
(assert-eq "with no more than the object" 10 (. ap_obj :sum))
(assert-eq "one that its class goes by before the other" :base (. (ApBase 1) :name))
(assert-error "a method it has not" (. ap_obj :no_such) {(. env sym [...]) symbol_not_bound})
(assert-error "an env of no class" (. (env 1) :name) {(. env sym [...]) symbol_not_bound})
(assert-error "what is no object" (. 5 :name) {(. env sym [...]) wrong_types})
(assert-error "a method said as a str" (. ap_obj "name") {(. env sym [...]) wrong_types})
(assert-error "no method" (. ap_obj) {(. env sym [...]) wrong_types})
