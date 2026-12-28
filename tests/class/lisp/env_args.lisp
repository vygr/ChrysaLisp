(report-header "Arguments of a native: how many, and of which class, one built on another or not")

;(get :SYM [:hmap]), 1 or 2, a sym exactly, an env or what is built on one
(defq ea_get {(get sym [env]) wrong_types} ea_env (env 1))
(def ea_env 'ea_a 5)
(assert-list-eq "as few as it takes, and as many" '(:nil 5) (list (get 'ea_a) (get 'ea_a ea_env)))
(assert-error "fewer" (get) ea_get)
(assert-error "more" (get 'ea_a ea_env ea_env) ea_get)
(assert-error "a str where it must be a sym" (get "ea_a") ea_get)
(assert-error "a list where it must be an env, which is built on one" (get 'ea_a (list)) ea_get)

;(merge :list :list), any built on one, (lmatch? :LIST :LIST), lists alone
(assert-eq "a map where any list will do" 1 (length (merge (list 1) (env 1))))
(assert-error "a nums where a list must be" (merge (list 1) (nums 1)) {(merge dlist slist) wrong_types})
(assert-error "a map where only a list will do" (lmatch? (list) (env 1)) {(lmatch? list list) wrong_types})
(assert-error "the last of them wrong, not the first" (lmatch? (list) "") {(lmatch? list list) wrong_types})

;(logior :num ...), any number of them, each a num or built on one
(assert-eq "none at all" 0 (logior))
(assert-error "the first is wrong" (logior "1" 1 1) {(logior [num] ...) wrong_types})
(assert-error "one in the middle" (logior 1 "1" 1) {(logior [num] ...) wrong_types})
(assert-error "the last" (logior 1 1 "1") {(logior [num] ...) wrong_types})

;(+ :num ...), all of the one class, whichever it is
(assert-eq "all fixeds" 6.0 (+ 1.0 2.0 3.0))
(assert-error "the last of another" (+ 1 2 3.0) {(+ num num ...) wrong_types})
(assert-error "the first of another" (+ 1.0 2 3) {(+ num num ...) wrong_types})
(assert-error "all of one, but no num" (+ "1" "2") {(+ num num ...) wrong_types})
