;single system instance only
(if (= 0 (length (mail-enquire "@Worlds,")))
	(import "./app_impl.lisp"))
