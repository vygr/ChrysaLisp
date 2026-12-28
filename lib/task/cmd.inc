;;;;;;;;;;;;;;;;;;
; pipe farm object
;;;;;;;;;;;;;;;;;;

(import "./jobs.inc")

;module
(env-push)

(defun pipe-farm (cmds &optional retry_timeout told)
	; (pipe-farm jobs [retry_timeout told]) -> ((job result) ...)
	;run pipe farm and collect output. A job that is not answered within
	;retry_timeout, in microseconds, a minute if not given, is given to a
	;new worker, and so is one whose node has gone; given again, it is given
	;twice as long. A job that has been
	;given out three times with no answer stops the farm, and it and any
	;that are still out have no result. With told the farm says how it
	;goes as it goes, (told :start job) and (told :done job result), see
	;(Monitored), and (told :tick) each second, so it can say what is late:
	;what that gives back, a list of the jobs heard from since, has its
	;time start again, so a job is given again when its worker has said
	;nothing for retry_timeout, not when it is slow
	(task-count -1) ;we will be only collating results !
	(setd retry_timeout (const (* 60 +second)))
	(defq results (cap (length cmds) (list)))
	(if (nempty? cmds)
		(jobs-farm "lib/task/cmd.lisp" (map (# (cat (const (str-alloc +job_size)) %0)) cmds)
			(list (length cmds) 10) retry_timeout
			(lambda (msg jobs)
				(when (defq job (. jobs :job msg))
					(push results (list (slice job +job_size -1) (slice msg +job_reply_size -1)))
					(. jobs :answered msg)))
			:nil told))
	(task-count 1)	;we where only collating results !
	results)

;how long a batch of files may take: a minute, and this for each file of
;it, one of the largest on one emulated node with much else to do. A batch
;given up on is lost, so it is long; a node that has gone is seen at once
(defq +farm_patience (* 60 +second) +farm_patience_file (* 5 +second)
	;what opening a file costs, as so many more bytes of it
	+farm_file_bytes 1024)

(defun farm-parts (files size &optional least)
	; (farm-parts files size [least]) -> (files ...)
	;the files in the batches they are farmed out in, by the -j of a
	;command: of that many, or with 0 a batch for each node of this machine,
	;of least files or more, fewer are not worth a task. What a command does
	;with a file goes by its size, and the sizes are far apart, so those are
	;dealt out, the biggest first, each to the batch with the least so far:
	;one of 37 MB has a batch to itself, near enough. How big each is is
	;asked the once, before the sort
	(defq parts (min (length (lisp-nodes :t)) (/ (length files) (ifn least 1))))
	(cond
		((> size 0) (partition files size))
		((<= parts 1) (list files))
		(:t (defq out (lists parts) sums (map (lambda (&ignore) 0) out))
			(each (lambda ((size file))
					(defq at (find (reduce (const min) sums) sums))
					(push (elem-get out at) file)
					(elem-set sums at (+ (elem-get sums at) size)))
				(sort (map (# (list (+ +farm_file_bytes (if (defq info (pii-fstat %0)) (elem-get info +fstat_fsize) 0)) %0)) files)
					(# (- (first %1) (first %0)))))
			out)))

(defun farm-files (farm_cmd farm_all farm_j farm_here &optional farm_took farm_least farm_patience)
	; (farm-files cmd files size here [took least patience]) -> num
	;the files of a command done, here if they are no more than a batch,
	;(here files), and nothing else is asked first: a child of the farm is
	;told how many it has, and gets to work. Else by a farm of the command
	;itself, cmd its name and options but for the -j, (farm-parts). What
	;each batch said is given to (took said), prin if not given, in the
	;order of the batches. A file of a batch that had no answer is said on
	;stderr, a command that says nothing when all is well would else say
	;that of a file it never saw, and how many is the result. patience is
	;how long a batch is given, in microseconds, if not by how many files it
	;has. The names here are long, the functions given are called with them
	;about
	(defq farm_lost 0 farm_batches (if (> (length farm_all) (if (> farm_j 0) farm_j (ifn farm_least 1)))
		(farm-parts farm_all farm_j farm_least) '()))
	(cond
		((<= (length farm_batches) 1) (farm_here farm_all))
		(:t (setd farm_took prin)
			(defq farm_counts (map (const length) farm_batches) farm_said (Fmap 31)
				farm_cmds (map (# (str farm_cmd " -j " %1 " " (slice (str %0) 1 -2))) farm_batches farm_counts))
			(each (lambda ((job result)) (. farm_said :insert job result))
				(pipe-farm (cat farm_cmds) (ifn farm_patience (+ +farm_patience (* (reduce (const max) farm_counts) +farm_patience_file)))))
			(each (lambda (farm_job farm_part)
					(if (defq farm_result (. farm_said :find farm_job))
						(farm_took farm_result)
						(each (lambda (file)
								(++ farm_lost)
								(write-line (io-stream 'stderr) (cat file " (0) no answer: " farm_cmd " was not done")))
							farm_part)))
				farm_cmds farm_batches)
			(if (> farm_lost 0) (stream-flush (io-stream 'stderr)))))
	farm_lost)

(defun files-search (pattern whole_words regexp ignore_case files &optional opts)
	; (files-search pattern whole_words regexp ignore_case files [opts]) -> (file ...)
	;those of files that have a line that matches, sorted: a farm of the grep
	;command, a batch each, (farm-parts), with any more options of it, "-m " say
	(defq cmd (cat "grep -c -f " (ifn opts "") (if whole_words "-w " "") (if regexp "-x " "") (if ignore_case "-i " "")
			"-e " (hex-encode pattern) " -j "))
	(sort (split (apply (const cat) (cat (list "") (map (const second)
			(pipe-farm (map (# (str cmd (length %0) " " (slice (str %0) 1 -2))) (farm-parts files 0)))))) "\n") (const cmp)))

;module
(export-symbols '(pipe-farm farm-parts farm-files files-search))
(env-pop)
