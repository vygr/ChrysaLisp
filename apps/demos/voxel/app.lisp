;single system instance only
(if (= 0 (length (mail-enquire "@Voxel,")))
	(import "./app_impl.lisp"))
