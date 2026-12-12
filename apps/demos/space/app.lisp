;single system instance only
(if (= 0 (length (mail-enquire "@Space,")))
	(import "./app_impl.lisp"))
