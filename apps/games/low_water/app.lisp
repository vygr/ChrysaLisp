;single system instance only
(if (= 0 (length (mail-enquire "@LowWater,")))
	(import "./app_impl.lisp"))
