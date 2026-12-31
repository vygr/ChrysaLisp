(report-header "Error Checks: bad arguments must throw")

; --- index out of range ---
(assert-error "elem-get past end str" (elem-get "abc" 3) {(elem-get seq idx) not_valid_index})
(assert-error "elem-get before start str" (elem-get "abc" -5) {(elem-get seq idx) not_valid_index})
(assert-error "slice past end str" (slice "hello" 0 6) {(slice seq start end) not_valid_index})
(assert-error "slice before start str" (slice "hello" -7 0) {(slice seq start end) not_valid_index})
(assert-error "slice past end nums" (slice (nums 1 2) 3 0) {(slice seq start end) not_valid_index})

; --- wrong types to sequence functions ---
(assert-error "slice num" (slice 5 0 1) {(slice seq start end) wrong_types})
(assert-error "length num" (length 5) {(length seq) wrong_types})
(assert-error "first num" (first 5) {(first seq) not_a_sequence})
(assert-error "cat str list" (cat "a" (list 1)) {(cat seq ...) wrong_types})
(assert-error "cat list nums" (cat (list 1) (nums 2)) {(cat seq ...) wrong_types})
(assert-error "cat no args" (cat) {(cat seq ...) wrong_types})
(assert-error "find in num" (find 1 5) {(find elem seq [idx]) wrong_types})
(assert-error "partition zero" (partition (list 1 2) 0) {(partition seq [cnt]) wrong_types})
(assert-error "partition by less than nought" (partition (list 1 2) -1) {(partition seq [cnt]) wrong_types})

; --- arithmetic ---
(assert-error "add str" (+ 1 "a") {(+ num num ...) wrong_types})
(assert-error "add fixed and num" (* 1.5 2) {(* num num ...) wrong_types})
(assert-error "compare str" (< 1 "a") {(< num num ...) wrong_types})
(assert-error "logand str" (logand 1 "a") {(logand [num] ...) wrong_types})
(assert-error "neg str" (neg "a") {(neg num) wrong_types})
(assert-error "abs nil" (abs :nil) {(abs num) wrong_types})
(assert-error "add one arg" (+ 5) {(+ num num ...) wrong_types})
(assert-error "sub one arg" (- 5) {(- num num ...) wrong_types})
(assert-error "compare one arg" (= 1) {(= num num ...) wrong_types})
(assert-error "min one arg" (min 3) {(min num num ...) wrong_types})
(assert-error "shl one arg" (<< 1) {(<< num cnt) wrong_types})
(assert-error "shr one arg" (>> 1) {(>> num cnt) wrong_types})
(assert-error "asr one arg" (>>> 1) {(>>> num cnt) wrong_types})
(assert-error "shl str" (<< "a" 1) {(<< num cnt) wrong_types})

; --- strings ---
(assert-error "char str" (char "a") {(char num [width]) wrong_types})
(assert-error "code num" (code 5) {(code str [width idx]) wrong_types})
(assert-error "code empty" (code "") {(code str [width idx]) wrong_types})
(assert-error "str-to-num num" (str-to-num 5) {(str-to-num str) wrong_types})

; --- binding and calling ---
(assert-error "bind too few" (bind '(a b) (list 1)) {(bind (param ...) seq) wrong_num_of_args !})
(assert-error "bind too many" (bind '(a) (list 1 2)) {(bind (param ...) seq) wrong_num_of_args !})
(assert-error "bind num" (bind '(a b) 5) {(bind (param ...) seq) not_a_sequence !})
(assert-error "apply num" (apply + 5) {(apply lambda seq) wrong_types})
(assert-error "eval no args" (eval) {(eval form [env]) wrong_types})
;check off, a call of nothing is the very thing
(assert-error "unbound function" (test_no_such_function 1) {(eval form [env]) symbol_not_bound})

; --- environments ---
(assert-error "def odd args" (def (env)) {(def env sym val [sym val] ...) wrong_num_of_args})
(assert-error "env-push num" (env-push 5) {(env-push [env]) wrong_types})

; --- an error from inside a function that has a frame on the stack ---
;obj-set made its frame before its checks, and its error went with the
;frame still on, returning through the wrong word: it is said now, and the
;task goes on
(assert-error "obj-set before its object" (obj-set (str-alloc 16) -8 +type_long 0) {(obj-set obj offset type) not_valid_index})
(assert-error "obj-set past its object" (obj-set (str-alloc 16) 4096 +type_long 0) {(obj-set obj offset type) not_valid_index})
;a field not at its natural alignment, docs/vm/vp_vm.md
(assert-error "obj-set of a long not on a word" (set-long (str-alloc 32) 7 0) {(obj-set obj offset type) not_valid_index})
(assert-error "of a short not on 2" (set-short (str-alloc 32) 1 0) {(obj-set obj offset type) not_valid_index})
;a size less than nought, it wrote before the str it made
(assert-error "str-alloc of -1" (str-alloc -1) {(str-alloc size) not_valid_index})
(assert-eq "str-alloc of nought" 0 (length (str-alloc 0)))

;a struct written is that many bytes of what has raw data, a str, an array
;of numbers or a raw array, whole: fewer than that, or a list, is refused
(defq raw_s (str-alloc 16))
(test-cases
	(map (# (get-uint (obj-set raw_s +str_data 16 (ints 1 2 3 4)) (* %0 4))) '(0 1 2 3)) '(1 2 3 4)
	(get-uint (obj-set raw_s +str_data 4 (bytes 1 2 3 4)) 0) 67305985)
(assert-error "obj-set of too few bytes" (obj-set raw_s +str_data 16 (ints 1 2)) {(obj-set obj offset type val) wrong_types})
(assert-error "of a list" (obj-set raw_s +str_data 8 (list 1)) {(obj-set obj offset type val) wrong_types})
(assert-error "of a number for a struct" (obj-set raw_s +str_data 8 77) {(obj-set obj offset type val) wrong_types})
(assert-error "and obj-get of a long not on a word" (get-long (str-alloc 32) 4) {(obj-get obj offset type) not_valid_index})

; --- a macro that throws as it is expanded, in a body ---
;its error took the place of the form it was expanded from, and in a body
;that is not run as it is read it sat there till that body was called: a
;file loaded, and a block of the docs passed, with it in them
(assert-error "a macro's error at the top"
	(repl (string-stream "(const (+ 1 :a))") "error_checks") {(+ num num ...) wrong_types})
(assert-error "and in the body of a function not called"
	(repl (string-stream "(defun error_checks_f () (const (+ 1 :a)))") "error_checks") {(+ num num ...) wrong_types})
(assert-error "and of a macro not used"
	(repl (string-stream "(defmacro error_checks_m () (static-qq (list (const (+ 1 :a)))))") "error_checks") {(+ num num ...) wrong_types})

;an assert-error passes only on the error it expects: another is not caught,
;and goes on up as it would anywhere, here to this catch
(assert-eq "an assert-error given another error lets it go on" :t
	(catch (progn (assert-error "inner" (elem-get (list) 0) {not this one}) :nil) ;check off, elem-get's own error
		(found? (str %0) {(elem-get seq idx) not_valid_index})))

;a splice's error of an index went with the args lost, what asked the
;lengths had taken their register, and the node with it
(assert-error "splice of an index past its sequence" (splice (nums 1 2 3 4) (nums 9 8 7) (nums 0 2 0 2 3 1 4 2)) {(splice seq1 seq2 idxs) not_valid_index})
(assert-error "and before it" (splice "abcd" "xyz" (nums 0 2 -6 3)) {(splice seq1 seq2 idxs) not_valid_index})
