;single system instance only
(if (= 0 (length (mail-enquire "@Spectrum,")))
	(import "./app_impl.lisp"))
