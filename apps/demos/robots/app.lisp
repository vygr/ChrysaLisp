;single system instance only
(if (= 0 (length (mail-enquire "@Robots,")))
	(import "./app_impl.lisp"))
