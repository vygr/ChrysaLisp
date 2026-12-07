;single system instance only, it alone writing its record, telemetry.tre
(if (= 0 (length (mail-enquire "@Telemetry,")))
	(import "./app_impl.lisp"))
