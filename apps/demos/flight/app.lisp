;single system instance only
(if (= 0 (length (mail-enquire "@Flight,")))
	(import "./app_impl.lisp"))
