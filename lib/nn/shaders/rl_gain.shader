;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much more each act earned than its value expected, GAE, Schulman and
; others 2016, and what was earned from it on, ../rl_gpu.inc. An index for
; each actor, its run gone back over from the end. A run that ended for good
; earns no more; one cut short would have earned on as its value says
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;of each act what it earned and how the run went on: 0 it did, 1 it ended
;there for good, 2 it was cut short there
(defbuffer earned :float :read)
(defbuffer told :float :write)
;for the CPU to sum: all the gains, then all the values, then what was earned
(defbuffer sums :float :write)
(definput :int acts 1)
(definput :int run 1)
(definput :int actors 1)
(definput :float keep 0.99)
(definput :float lambda 0.95)
(defconst most_run 4096)

(defun main :void (:int i)
	(defq wide (+ acts 4) next (elem-get told (+ (* (+ (* run actors) i) wide) acts 1)) gain 0.0)
	(for (k 0 most_run)
		(when (>= k run) (break))
		(defq at (+ (* (- run k 1) actors) i) row (* at wide) worth (elem-get told (+ row acts 1)) how (elem-get earned (+ (* at 2) 1)))
		(when (> how 0.5) (setq next (if (> how 1.5) worth 0.0) gain 0.0))
		(setq gain (+ (- (+ (elem-get earned (* at 2)) (* keep next)) worth) (* keep lambda gain)) next worth)
		(elem-set told (+ row acts 2) gain)
		(elem-set told (+ row acts 3) (+ gain worth))
		(elem-set sums at gain)
		(elem-set sums (+ (* run actors) at) worth)
		(elem-set sums (+ (* run actors 2) at) (elem-get earned (* at 2)))))
