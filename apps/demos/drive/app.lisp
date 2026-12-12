;single system instance only
(if (= 0 (length (mail-enquire "@Drive,")))
	(import "./app_impl.lisp"))
