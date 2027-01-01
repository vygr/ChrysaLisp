;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, who thinks of a move, lib/table/think.inc, by its engine, ./mind.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/think.inc")
(import "./mind.inc")

(defq +think_child (cat (path-to-file) "thinker.lisp")
	;2 to this many positions the table has room for, 16 MB
	+think_power 20)

(defclass Think (task_mbox reply_mbox &optional most) (Table-think +think_child (mind-table +think_power) +think_power +worth_mate task_mbox reply_mbox most)
	; (Think task_mbox reply_mbox [most]) -> think

	(defmethod :state_of (mind)
		; (. think :state_of mind) -> str
		(setf mind +mind_age (get :age this))
		(mind-state mind)))
