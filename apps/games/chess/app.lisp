;single system instance only
(if (= 0 (length (mail-enquire "@Chess,")))
	(import "./app_impl.lisp"))
