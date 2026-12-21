;single system instance only
(if (= 0 (length (mail-enquire "@Fleet,")))
	(import "./app_impl.lisp"))
