;;;;;;;;;;
; Per Task
;;;;;;;;;;

;A boot image of 8.0 and after does not read this file: a task's own
;*stack_frame* is put in its environment as it starts, :lisp :init. It is
;kept only so that an older boot image, which reads it as each task starts,
;can start the sessions that build the new one. It goes after 8.0.
(defq *stack_frame* :nil)
