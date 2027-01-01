;single system instance only
(if (= 0 (length (mail-enquire "@Backgammon,")))
	(import "./app_impl.lisp"))
