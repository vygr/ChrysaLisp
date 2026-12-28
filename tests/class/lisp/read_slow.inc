(defun rs-stream (text)
	; (rs-stream text) -> stream
	;the text a character a buffer, so whatever is read runs off the end of
	;one at every step
	(lisp-stream `(lambda () (read-blk ,(string-stream text) 1))))

(defun rs-forms (stream)
	; (rs-forms stream) -> (form ...)
	;every form of a stream, each read from the character the last ended at
	(defq forms (list) form :nil next_char (ascii-code " "))
	(until (progn
			(bind '(form next_char) (read stream next_char))
			(and (eql form :nil) (= next_char -1)))
		(push forms form))
	forms)
