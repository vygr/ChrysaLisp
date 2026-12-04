(import "lib/mesh/mesh.inc")
(import "./app.inc")

(defun create-mesh (key mbox name command)
	(defq mesh (exec (first (read (string-stream command))))
		verts (. mesh :get_verts) norms (. mesh :get_norms) tris (. mesh :get_tris)
		vn (* (length verts) +int_size) nn (* (length norms) +int_size) tn (* (length tris) +long_size)
		reply_msg (setf-> (str-alloc (+ +mesh_reply_size vn nn tn))
			(+job_reply_key key)
			(+mesh_reply_num_verts (/ (length verts) +vec4_size))
			(+mesh_reply_num_norms (/ (length norms) +vec3_size))
			(+mesh_reply_num_tris (/ (length tris) +tri_size))
			(+mesh_reply_name name))
		data (const (+ +str_data +mesh_reply_data)))
	;the bytes of each, singles and longs as they are, none of an empty one,
	;an (obj-set) of 0 bytes is of an object
	(each (lambda (v n) (when (> n 0) (obj-set reply_msg data n v) (++ data n)))
		(list verts norms tris) (list vn nn tn))
	(mail-send mbox reply_msg))

(defun main ()
	(job-child 1000000 (lambda (msg mbox)
			(create-mesh (getf msg +job_key) (getf msg +job_reply)
				(getf msg +mesh_name) (slice msg +mesh_command -1)))))
