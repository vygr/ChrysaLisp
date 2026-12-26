;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; reinforcement learning on the GPU: many actors at once, all of them the
; one network, learnt from what each act earned, PPO, as ./rl.inc is and by
; the same sums, for a network of dense layers whose acts are numbers, a
; (:gauss n) head and the value.
;
; What acts is the app's own kernels, on the GPU too: thousands of robots,
; each index one of them. A run is so many steps of all of them. For each
; step the app has its kernel write what each sees, a row an actor, at
; (rl-gpu-seen) of the :obs buffer; (rl-gpu-act) has the network say what
; each does, put in :told, a row an actor, the act first; the app's kernels
; do that, and write what it earned and if it ended, two numbers an actor,
; at (rl-gpu-paid) of :earned. After the last step they write once more what
; each sees, and (rl-gpu-learn) learns from the whole run. Nothing comes
; back to the CPU but a few numbers to go by, so all of it is as quick as
; the GPU is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././gpu/kernel.inc")
(import "./gpu.inc")
(import "./rl.inc")

;a learner: its model; how many actors, steps a run and acts a batch; how
;many numbers an act is; its programs and kernels, a +rl_kernel each; its
;buffers, a +rl_buf each; its layers', a +rl_layer list each; the spreads'
;own; what the powers of Adam's betas are at; and how many acts it has done
(enums +rlg 0
	(enum model actors run batch acts programs kernels bufs layers spreads beta1 beta2 count))
(enums +rl_kernel 0
	(enum act gain pick loss forward back adam))
;the buffers: what is seen, what was done and earned, and those as they are
;summed; what is seen and was done by a batch; the errors of the spreads and
;what the loss says
(enums +rl_buf 0
	(enum obs told earned sums batch_obs batch_told ds says))
;of a layer: its weights, biases, its two means of Adam's, what it gives,
;and the errors of that
(enums +rl_layer 0
	(enum w b means squares a d))

;module
(env-push)

;an act's row is itself, the log of its chance, its value, its gain and what
;it earned from there on; and the most of each a kernel sums
(defq +rl_row_more 4 +rl_acts_most 64 +rl_run_most 4096 +rl_batch_most 65536 +rl_ins_most 8192 +rl_many_most 131072
	;primes, one of which has no factor of how many acts a run is
	+rl_primes ''(7919 8461 9973 10007 11003 12289 13007 14401)
	+rl_gpu_files ''("lib/nn/shaders/rl_act.shader" "lib/nn/shaders/rl_gain.shader" "lib/nn/shaders/rl_pick.shader"
		"lib/nn/shaders/rl_loss.shader" "lib/nn/shaders/forward.shader" "lib/nn/shaders/back.shader" "lib/nn/shaders/adam.shader"))

(defun go (rlg kernel vals to bufs)
	; (go rlg kernel vals to bufs)
	;a kernel given to the GPU, after what it was given before
	(defq program (elem-get (elem-get rlg +rlg_programs) kernel))
	(push tickets (shader-gpu-dispatch program (elem-get (elem-get rlg +rlg_kernels) kernel) (shader-pack program vals) 0 to bufs)))

(defun floats-buffer (n &optional val)
	; (floats-buffer n [val]) -> buffer
	;of so many floats, each val if said, else each 0
	(defq b (gpu-buffer (* n +int_size)))
	(gpu-write b 0 (fill (cap n (floats)) n (ifn val +float_0)))
	b)

(defun adam-go (rlg vals to bufs rate least most)
	; (adam-go rlg vals to bufs rate least most)
	(defq beta1 (elem-get rlg +rlg_beta1) beta2 (elem-get rlg +rlg_beta2))
	(go rlg +rl_kernel_adam (cat vals (list (list 'rate (/ rate (- +double_1 beta1))) (list 'unsquash (recip (- +double_1 beta2)))
		(list 'least least) (list 'most most))) to bufs))

(defun forward-go (rlg n in from)
	; (forward-go rlg n in from) -> buffer
	;so many rows of in, from that number on, taken through the network
	(each (lambda ((& ins outs act &ignore) layer)
			(enum-bind +rl_layer layer w b a)
			(go rlg +rl_kernel_forward (list (list 'ins ins) (list 'outs outs) (list 'act (nn-gpu-act act)) (list 'x_from from)) (* n outs) (list in w b a))
			(setq in a from 0))
		(nn-layers (elem-get rlg +rlg_model)) (elem-get rlg +rlg_layers))
	in)
;module

(defun rl-gpu-params (rlg params &optional spreads)
	; (rl-gpu-params rlg params [spreads]) -> rlg
	;its network, and the logs of its spreads, put there, of any kind
	(defq fs (nums-convert params (floats)))
	(each (lambda ((& ins outs & & w_at b_at &ignore) (w b &ignore))
			(gpu-write w 0 (slice fs w_at (+ w_at (* ins outs))))
			(gpu-write b 0 (slice fs b_at (+ b_at outs))))
		(nn-layers (elem-get rlg +rlg_model)) (elem-get rlg +rlg_layers))
	(if spreads (gpu-write (elem-get (elem-get rlg +rlg_spreads) +rl_layer_b) 0 (nums-convert spreads (floats))))
	rlg)

(defun rl-gpu (model params actors run batch &optional spreads)
	; (rl-gpu model params actors run batch [spreads]) -> :nil | rlg
	;a learner of a model of dense layers and its params, so many actors, run
	;steps of them learnt from at a time, batch acts at once; the logs of its
	;spreads, each +rl_spread if not said. :nil with no GPU
	(defq acts (dec (nn-outs model)))
	(if (some (# (nql (first %0) :dense)) (nn-layers model)) (throw "Dense layers only, to learn by acts on the GPU !" (nn-description model)))
	(if (or (> batch (* actors run)) (> batch +rl_batch_most) (> run +rl_run_most) (> (* actors run) +rl_many_most) (> acts +rl_acts_most) (> (nn-ins model) +rl_ins_most))
		(throw "More than the kernels do, or a batch bigger than a run !" (list actors run batch acts)))
	(when (> (gpu-format) 0)
		(defq programs (map (const shader-load) +rl_gpu_files) kernels (map (const shader-gpu-kernel) programs) many (* actors run) row (+ acts +rl_row_more))
		(when (every (const identity) kernels)
			(defq rlg (list model actors run batch acts programs kernels
				(map (const floats-buffer) (list (* (+ many actors) (nn-ins model)) (* (+ many actors) row) (* many 2) (* many 3)
					(* batch (nn-ins model)) (* batch row) (* batch acts) (* batch 2)))
				;a layer's outputs are of all the actors, or of a batch
				(map (lambda ((& ins outs &ignore))
						(defq n (+ (* ins outs) outs))
						(map (const floats-buffer) (list (* ins outs) outs n n (* (max batch actors) outs) (* batch outs)))) (nn-layers model))
				(list (floats-buffer 1) (floats-buffer acts (const (n2f +rl_spread))) (floats-buffer acts) (floats-buffer acts))
				+double_1 +double_1 0))
			(rl-gpu-params rlg params spreads))))

(defun rl-gpu-read (rlg)
	; (rl-gpu-read rlg) -> (params spreads)
	;its network and spreads as they are, the params of the model's kind,
	;the spreads doubles
	(defq back (# (gpu-read %0 0 (fill (cap %1 (floats)) %1 +float_0))))
	(list (nums-convert (reduce (lambda (out ((& ins outs &ignore) (w b &ignore))) (cat out (back w (* ins outs)) (back b outs)))
			(map (const list) (nn-layers (elem-get rlg +rlg_model)) (elem-get rlg +rlg_layers)) (floats)) (nn-vector (elem-get rlg +rlg_model)))
		(nums-convert (back (elem-get (elem-get rlg +rlg_spreads) +rl_layer_b) (elem-get rlg +rlg_acts)) (doubles))))

(defun rl-gpu-buf (rlg which)
	; (rl-gpu-buf rlg which) -> buffer
	;a +rl_buf of it, for the app's own kernels
	(elem-get (elem-get rlg +rlg_bufs) which))

(defun rl-gpu-seen (rlg step)
	; (rl-gpu-seen rlg step) -> index
	;which number of :obs what the first actor sees at a step starts at, a
	;row an actor from there
	(* step (elem-get rlg +rlg_actors) (nn-ins (elem-get rlg +rlg_model))))

(defun rl-gpu-row (rlg)
	; (rl-gpu-row rlg) -> count
	(+ (elem-get rlg +rlg_acts) +rl_row_more))

(defun rl-gpu-done (rlg step)
	; (rl-gpu-done rlg step) -> index
	;which number of :told the first actor's act of a step starts at, a row
	;of (rl-gpu-row) an actor from there
	(* step (elem-get rlg +rlg_actors) (rl-gpu-row rlg)))

(defun rl-gpu-paid (rlg step)
	; (rl-gpu-paid rlg step) -> index
	;which number of :earned what the first actor earned at a step is, two an
	;actor from there: that, and 0 if it goes on, 1 if it ended there for
	;good, 2 if it was cut short, and then what is seen next is a new start
	(* step (elem-get rlg +rlg_actors) 2))

(defun rl-gpu-act (rlg step seed &optional best)
	; (rl-gpu-act rlg step seed [best]) -> (ticket ...)
	;what each actor does seeing what it does at a step of the run, into
	;:told: drawn by its chances, of a seed no other step has, or its
	;likeliest if best. Not waited for: (rl-gpu-wait) of its tickets
	(enum-bind +rlg rlg actors acts bufs spreads)
	(defq tickets (list) out (forward-go rlg actors (elem-get bufs +rl_buf_obs) (rl-gpu-seen rlg step)))
	(go rlg +rl_kernel_act (list (list 'acts acts) (list 'step step) (list 'actors actors) (list 'seed seed) (list 'best (if best 1 0)))
		actors (list out (elem-get spreads +rl_layer_b) (elem-get bufs +rl_buf_told)))
	tickets)

(defun rl-gpu-wait (tickets)
	; (rl-gpu-wait tickets)
	;what was given to the GPU waited for, and let go of
	(each (# (if %0 (gpu-take (gpu-wait %0)))) tickets))

(defun rl-gpu-learn (rlg seed rate &optional passes gamma lambda_ entropy)
	; (rl-gpu-learn rlg seed rate [passes gamma lambda entropy]) -> (loss moved earned value)
	;a run learnt from, all of what each actor saw, did and earned: so many
	;passes over it, each act in one batch of each, a step of Adam a batch;
	;what an act a step later counts for, GAE's lambda, and how much it is to
	;go on trying things, ./rl.inc's if not said. Its mean loss; how far its
	;acts' chances moved, by which its rate may be set; and what an act
	;earned and was thought worth, of the run
	(setd passes +rl_passes gamma +rl_gamma lambda_ +rl_lambda entropy +rl_entropy)
	(enum-bind +rlg rlg model actors run batch acts bufs layers spreads)
	(enum-bind +rl_buf bufs obs told earned sums batch_obs batch_told ds says)
	(defq tickets (list) many (* actors run) row (rl-gpu-row rlg) descr (nn-layers model) ins (nn-ins model) outs (nn-outs model)
		back (# (gpu-read %0 0 (fill (cap %1 (floats)) %1 +float_0))) of (# (nums-convert (slice %0 (* %1 %2) (* (inc %1) %2)) (doubles))))
	;what they see after the last step is only for its value
	(rl-gpu-wait (rl-gpu-act rlg run seed :t))
	(go rlg +rl_kernel_gain (list (list 'acts acts) (list 'run run) (list 'actors actors) (list 'keep gamma) (list 'lambda lambda_)) actors (list earned told sums))
	;how the gains are spread, all of the run's
	(defq all (back sums (* many 3)) gains (of all 0 many) share (recip (n2d many)) mean (* (nums-sum gains) share)
		scale (recip (sqrt (+ (- (* (nums-dot gains gains) share) (* mean mean)) +rl_least)))
		batches (/ many batch) each_share (recip (n2d batch)) said :nil)
	(times passes
		(defq pass (!) by (some! (# (defq p (elem-get +rl_primes (% (+ (!) seed pass) (length +rl_primes)))) (if (/= (% many p) 0) p)) '() :nil 0 (length +rl_primes))
			start (% (* (+ seed pass) 7) (max 1 (- many (* batches batch) -1))))
		(times batches
			(defq from (+ start (* (!) batch)) pick (list (list 'from from) (list 'many many) (list 'by by)))
			(go rlg +rl_kernel_pick (cat pick (list (list 'wide ins))) (* batch ins) (list obs batch_obs))
			(go rlg +rl_kernel_pick (cat pick (list (list 'wide row))) (* batch row) (list told batch_told))
			(defq out (forward-go rlg batch batch_obs 0))
			(go rlg +rl_kernel_loss (list (list 'acts acts) (list 'batch batch) (list 'clip +rl_clip) (list 'value_part +rl_value) (list 'entropy_part entropy)
				(list 'gain_mean mean) (list 'gain_scale scale)) batch (list out batch_told (elem-get spreads +rl_layer_b) (elem-get (last layers) +rl_layer_d) ds says))
			;the error back, the last layer's to the first's
			(each! (lambda ((& ins outs &ignore) layer (& & & act &ignore) before)
					(go rlg +rl_kernel_back (list (list 'ins ins) (list 'outs outs) (list 'act (nn-gpu-act act))) (* batch ins)
						(list (elem-get layer +rl_layer_d) (elem-get layer +rl_layer_w) (elem-get before +rl_layer_a) (elem-get before +rl_layer_d))))
				(list (rest descr) (rest layers) (most descr) (most layers)) -1 0)
			;each number moved
			(elem-set rlg +rlg_beta1 (* (elem-get rlg +rlg_beta1) +adam_beta1))
			(elem-set rlg +rlg_beta2 (* (elem-get rlg +rlg_beta2) +adam_beta2))
			(defq in batch_obs)
			(each (lambda ((& ins outs &ignore) (w b means squares a d))
					(adam-go rlg (list (list 'ins ins) (list 'outs outs) (list 'batch batch) (list 'share each_share)) (+ (* ins outs) outs)
						(list d in w b means squares) rate (const (n2d -30000)) (const (n2d 30000)))
					(setq in a)) descr layers)
			(bind '(w b means squares) spreads)
			(adam-go rlg (list (list 'ins 0) (list 'outs acts) (list 'batch batch) (list 'share each_share)) acts
				(list ds batch_obs w b means squares) rate +rl_spread_least +rl_spread_most))
		;the last batch of each pass is as good a sign as any
		(setq said (back says (* batch 2)))
		(rl-gpu-wait tickets)
		(setq tickets (list)))
	(elem-set rlg +rlg_count (+ (elem-get rlg +rlg_count) many))
	(list (* (nums-sum (of said 0 batch)) each_share) (* (nums-sum (of said 1 batch)) each_share)
		(* (nums-sum (of all 2 many)) share) (* (nums-sum (of all 1 many)) share)))

(defun rl-gpu-free (rlg)
	; (rl-gpu-free rlg) -> :nil
	(enum-bind +rlg rlg kernels bufs layers spreads)
	(each (const gpu-kernel-free) kernels)
	(each (const gpu-buffer-free) (cat bufs spreads))
	(each (# (each (const gpu-buffer-free) %0)) layers))

;module
(export-symbols '(rl-gpu rl-gpu-params rl-gpu-read rl-gpu-buf rl-gpu-seen rl-gpu-done rl-gpu-row rl-gpu-paid rl-gpu-act rl-gpu-wait rl-gpu-learn rl-gpu-free))
(env-pop)
