;clipboard RPC calls

(enums +clip_type 0
	(enum put get))

(structure +clip_rpc 0
	(netid reply_id)
	(uint type))

(structure +clip_get +clip_rpc_size)
(structure +clip_put +clip_rpc_size)

(defun clip-service ()
	; (clip-service) -> :nil | net_id
	;the clipboard service to use. Each desktop has one of its own, on its
	;node, it talks to the clipboard of the host through the GUI driver of
	;the node. An app with a window is on its desktop's node and has that
	;one, so a desktop that quits does not take the clipboard of another.
	;On a host with a clipboard of its own they are all that one clipboard.
	;A task on a node with no desktop has any one there is on the machine
	(mail-service "@Clipboard"))

(defun clip-put-rpc (string)
	; (clip-put-rpc string)
	(mail-ask (clip-service) (setf-> (cat (str-alloc +clip_put_size) string)
			(+clip_rpc_type +clip_type_put))))

(defun clip-get-rpc ()
	; (clip-get-rpc) -> string
	(ifn (mail-ask (clip-service) (setf-> (str-alloc +clip_get_size)
				(+clip_rpc_type +clip_type_get))) ""))
