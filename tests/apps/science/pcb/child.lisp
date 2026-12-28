(report-header "Pcb: the child that routes, its answer and its end")

(import "apps/science/pcb/app.inc")
(import "apps/science/pcb/reader.inc")

(defq pk_reply (mail-mbox) pk_prog (mail-mbox) pk_data (load "apps/science/pcb/data/test4.pcb"))
(defun pk-job ()
	;the job as the app sends it, its settings the app's own to begin with
	(setf-> (cat (str-alloc +pcb_job_size) pk_data)
		(+pcb_job_grid_res 1) (+pcb_job_vias_cost 0)
		(+pcb_job_flood_range 2) (+pcb_job_even_range 1) (+pcb_job_odd_range 1)
		(+pcb_job_reply pk_reply) (+pcb_job_prog pk_prog)))

;the board as it is routed so far comes, and how far it is
;on this node, as only here is it seen to have gone
(defq pk_kid (open-remote "apps/science/pcb/child.lisp" (task-nodeid) +kn_call_pin))
(mail-send pk_kid (pk-job))
(defq pk_told (mail-read pk_prog))
(assert-true "it says how many nets there are, and that it routes"
	(and (> (getf pk_told +pcb_progress_total) 0) (<= (getf pk_told +pcb_progress_current) (getf pk_told +pcb_progress_total))))
(assert-eq "and the board comes back, its size and every net"
	(inc (getf pk_told +pcb_progress_total)) (length (pcb-read (mail-read pk_reply))))
;told to go as it routes, it stops there and goes
(mail-send pk_kid "")
(while (mail-validate pk_kid)
	(task-sleep 20000))
(assert-true "told to go as it routes, it goes" (not (mail-validate pk_kid)))
