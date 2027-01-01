;single system instance only
(if (= 0 (length (mail-enquire "@Solitaire,")))
	(import "./app_impl.lisp"))
