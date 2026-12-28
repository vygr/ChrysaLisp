(include "././mail/class.inc")
(include "./struct.inc")

(def-class :sys_kernel :nil
	(dec-method :id sys/kernel/id :static :nil (:r0 :r1))
	(dec-method :system_id sys/kernel/system_id :static :nil (:r0 :r1))
	(dec-method :kernel sys/kernel/kernel :static (:r0))
	(dec-method :ping sys/kernel/ping)
	(dec-method :lisp_stats sys/kernel/lisp_stats :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_sysid sys/kernel/lisp_sysid :static (:r0 :r1) (:r0 :r1)))

(defcvar 'ping_period (* 5 +second))
;how many of the host's posts the kernel takes at a time, src/host/events.h
(defcvar 'kn_events 16)
;the kernel's own tasks that are not counted as load, the ping and postman
(defcvar 'kn_tasks 2)
