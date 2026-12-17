;single system instance only
(if (= 0 (length (mail-enquire "@Armour,")))
	(import "./app_impl.lisp"))
