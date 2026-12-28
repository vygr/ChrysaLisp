(import "lib/gpu/vp.inc")
(import "./buildings.inc")
(import "./ways.inc")

;a child of Armour's farm of ways: it keeps the ways of the city it was
;last asked of, ways.inc, and answers each job with the places to turn at

(defun main ()
	;in the band after the apps', as child.lisp: a way asked for is some
	;frames off being walked, the app's frames on its node are not
	(task-band :background)
	(defq seed :nil plan :nil ways :nil broken '())
	;with nothing asked for 10 s it goes, and is started again as more is
	(job-child (const (* 10 +second)) (lambda (msg mbox)
		(when (nql seed (defq its (getf msg +way_job_seed)))
			(setq seed its plan (city-plan seed) ways (Ways plan (lambda (b) (city-masses plan (% b +blocks) (/ b +blocks))) (# (find %0 broken)))))
		(bind '(x0 z0 x1 z1 &ignore) (defq data (push (doubles) (slice msg +way_job_data -1))))
		(setq broken (map! (const n2i) (list data) 4 -1))
		(mail-send (getf msg +job_reply)
			(cat (setf-> (str-alloc +way_reply_size)
					(+job_reply_key (getf msg +job_key))
					(+way_reply_num (getf msg +way_job_num)))
				(doubles-str (apply (const doubles) (apply (const cat) (cat '(()) (. ways :route x0 z0 x1 z1))))))))))
