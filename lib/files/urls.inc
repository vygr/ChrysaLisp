;;;;;;;;;;;
; url utils
;;;;;;;;;;;

;module
(env-push)

(defun url-list (url)
	(map! (lambda (f m) (cat f (if (eql m "d") "/" " ")))
		(dir-list url)))

(defun url-split (url ctx)
	;the folder and the start of a name, a path from / of the host's as it is
	(if (defq i (rfind "/" url))
		(list (if (starts-with "/" url) (slice url 0 i) (cat "./" (slice url 0 i))) (slice url i -1))
		(list (if (= ctx 0) "./cmd/" "./") url)))

(defun url-ctx (url cx)
	(defq ctx 0 i -1 s 'w)
	(until (= cx (++ i))
		(if (= (const (ascii-code "|")) (defq c (code (elem-get url i))))
			(setq ctx 0 s 'w)
			(case s
				(w (when (<= 33 c 126) (setq s 'b)))
				(b (unless (<= 33 c 126) (setq s 'w ctx (inc ctx))))))) ctx)

(defun url-ext-index (urls)
	; (url-ext-index urls) -> num
	;how many characters they all begin with alike, of one or more
	(defq i 0)
	(while (every (lambda (url)
				(and (< i (length url))
					(eql (elem-get url i) (elem-get (first urls) i)))) urls)
		(++ i)) i)

(defun url-exts (url cx &optional ctx)
	; (url-exts url cx [ctx]) -> (str ...)
	;what each path that begins as the one before cx does goes on with
	(setd ctx (url-ctx url cx))
	(defq url (slice url (if (defq i (rfind " " (slice url 0 cx))) i 0) cx))
	;a word with a / in it is a path, of any file, not the name of a command
	(if (found? url "/") (setq ctx (max ctx 1)))
	(bind '(url file) (url-split url ctx))
	(map (# (if (= ctx 0) (cat (slice %0 (length file) -7) " ") (slice %0 (length file) -1)))
		(filter (# (and (starts-with file %0) (if (= ctx 0) (ends-with ".lisp " %0) :t)))
			(url-list url))))

(defun url-ext (url cx &optional ctx)
	; (url-ext url cx [ctx]) -> str
	;what all of them go on with, as far as they are alike
	(if (empty? (defq urls (url-exts url cx ctx))) "" (slice (first urls) 0 (url-ext-index urls))))

;module
(export-symbols '(url-ext url-exts url-ext-index))
(env-pop)
