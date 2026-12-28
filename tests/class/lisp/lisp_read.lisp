(report-header "Lisp read: a form and the character after it, from the one before")

(defq lr_stream (string-stream "12(a)b 'c"))
(assert-list-eq "a form, and the character that ended it" (list 12 (ascii-code "(")) (read lr_stream))
;that character is read, so it is given back for the next
(assert-list-eq "the next, given that character" (list '(a) (ascii-code "b")) (read lr_stream (ascii-code "(")))
(assert-list-eq "a symbol so" (list 'b (ascii-code " ")) (read lr_stream (ascii-code "b")))
(assert-list-eq "the last" (list ''c -1) (read lr_stream (ascii-code " ")))
(assert-list-eq "and after it" '(:nil -1) (read lr_stream -1))

(assert-true "the form's own list is a new one each time" (list?? (first (read (string-stream "()")))))
(assert-true "of a file's stream as of a string's"
	(eql 'report-header (first (first (read (file-stream "tests/class/lisp/lisp_read.lisp"))))))

(assert-error "of no stream" (read) {(read stream [last_char]) wrong_types})
(assert-error "of a str" (read "(a)") {(read stream [last_char]) wrong_types})
(assert-error "a character that is not a num" (read (string-stream "a") "b") {(read stream [last_char]) wrong_types})
(assert-error "one thing too many" (read (string-stream "a") 32 32) {(read stream [last_char]) wrong_types})
