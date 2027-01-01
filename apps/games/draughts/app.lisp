;single system instance only
(if (= 0 (length (mail-enquire "@Draughts,")))
	(import "./app_impl.lisp"))
