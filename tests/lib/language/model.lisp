;assures lib/language/sizes lib/language/shaders/add lib/language/shaders/agree lib/language/shaders/conv
;assures lib/language/shaders/delta lib/language/shaders/down lib/language/shaders/experts lib/language/shaders/found
;assures lib/language/shaders/gated lib/language/shaders/gather lib/language/shaders/heads
;assures lib/language/shaders/index_ask lib/language/shaders/index_keys lib/language/shaders/index_picks lib/language/shaders/index_more
;assures lib/language/shaders/index_scores lib/language/shaders/keep lib/language/shaders/linear
;assures lib/language/shaders/middle lib/language/shaders/mix lib/language/shaders/norm lib/language/shaders/parts
;assures lib/language/shaders/pick lib/language/shaders/piece lib/language/shaders/piece_add lib/language/shaders/rows
;assures lib/language/shaders/product lib/language/shaders/crowd lib/language/shaders/crowd_count
;assures lib/language/shaders/crowd_start lib/language/shaders/crowd_file lib/language/shaders/experts_many
;assures lib/language/shaders/down_many lib/language/shaders/values_many lib/language/shaders/roots
;assures lib/language/shaders/scores lib/language/shaders/seen lib/language/shaders/squares lib/language/shaders/tops lib/language/shaders/unit
;assures lib/language/shaders/values
;stands on the files of lib/language/shaders .shader
(report-header "The kernels of a language model, run by the CPU on a little of what they are for")

(import "lib/gpu/vp.inc")
(import "lib/language/model.inc")

(defun ml-run (name from to work state weights &rest vals)
	; (ml-run name from to floats floats str (param val) ...)
	(defq prog (shader-load (cat "lib/language/shaders/" name ".shader")) native (shader-vp-kernel prog))
	(shader-vp-run prog native (shader-vp-frame prog native vals) from to (list weights work state)))
(defq ml_seed 7)
(defun ml-some (n) (apply (const floats) (map! (lambda () (setq ml_seed (% (+ (* ml_seed 1103515245) 12345) 0x7fffffff)) (/ (n2f (- (% ml_seed 2001) 1000)) 1000f)) '() 0 n)))
(defun ml-none (n) (fill (floats) n 0f))
(defun ml-near? (a b) (every (# (< (abs (- %0 %1)) 0.0005f)) a b))

;rows of bytes, each as the scale and the bias of its group have it, a float's top half: two rows of two parts, by 1, 4 and
;11 tokens, which are the ways it has of doing them
(defq ml_wide 1024 ml_scales '(1f 2f 3f 0.5f) ml_biases '(0.5f -1f 0f 1f)
	ml_halves (lambda (tops) (apply (const cat) (map! (# (char (elem-get tops (% (!) 4)) 2)) '() 0 32)))
	ml_bytes (cat (apply (const cat) (map! (# (char (% (* (!) 37) 256))) '() 0 (* 2 ml_wide))) (ml_halves '(0x3f80 0x4000 0x4040 0x3f00)) (ml_halves '(0x3f00 0xbf80 0 0x3f80))))
(assert-list-eq "a matrix of bytes by some vectors" '(:t :t :t) (map (lambda (tokens)
		(defq x (ml-some (* tokens ml_wide)) to (length x) ml_work (cat x (ml-none (* tokens 4))))
		(ml-run "linear" 0 (* 4 (/ (+ tokens 7) 8)) ml_work (floats 0f) ml_bytes (list 'bytes 0) (list 'scales 512) (list 'biases 528)
			(list 'groups 16) (list 'rows 2) (list 'tokens tokens) (list 'from 0) (list 'stride ml_wide) (list 'to to))
		(every (lambda (got want) (< (abs (- got want)) 0.01f))
			(map! (lambda () (+ (elem-get ml_work (+ to (* (!) 2))) (elem-get ml_work (+ to (* (!) 2) 1)))) '() 0 (* tokens 2))
			(map! (lambda ()
				(defq row (% (!) 2) from (* (/ (!) 2) ml_wide))
				(reduce! (lambda (sum much) (defq c (- (!) from) g (% (/ c 64) 4)) (+ sum (* much (+ (* (elem-get ml_scales g) (n2f (code ml_bytes 1 (+ (* row ml_wide) c)))) (elem-get ml_biases g)))))
					(list x) 0f from (+ from ml_wide))) '() 0 (* tokens 2)))) '(1 4 11)))

;what goes through the tokens one after another is the same however many it is given at once, and so is what it keeps
(defun ml-same (name kept width size &rest vals)
	; (ml-same name kept width size (param val) ...) -> :t | :nil
	;of four tokens, each of so many numbers, for the first few indices
	(defq in (ml-some (* 4 size)) once (cat in (ml-none (* 4 width))) each_one (cat in (ml-none (* 4 width))) taps (apply (const cat) (map! (lambda () (char (+ 0x3e003d80 (!)) 4)) '() 0 64))
		kept_1 (ml-none kept) kept_2 (ml-none kept) to (length in))
	(apply (const ml-run) (cat (list name 0 8 once kept_1 taps (list 'tokens 4) (list 'to to)) vals))
	(each (lambda (t) (apply (const ml-run) (cat (list name 0 8 each_one kept_2 taps (list 'tokens 1) (list 'from (* t size)) (list 'to (+ to (* t width)))) vals))) '(0 1 2 3))
	(and (some (# (/= %0 0f)) kept_1) (ml-near? kept_1 kept_2) (ml-near? (slice once to -1) (slice each_one to -1))))
(assert-true "a convolution of the last tokens" (ml-same "conv" 64 +streams_wide (* +delta_rows 8) (list 'parts 8)))

;what is written for a key is what a query like it finds, and one unlike it nothing. It lets go of none of it, and writes all
(defq ml_rows (* +delta_rows 8) ml_work (ml-none (+ ml_rows +streams_wide +heads_wide +heads_wide)) ml_state (ml-none (* 4 +head)) ml_rate (cat (char 0xc2c8c2c8 4) (char 0 4)))
(elem-set ml_work (* +delta_write 8) 50f)
(each (# (elem-set ml_work (+ ml_rows +heads_wide %0) (n2f (+ %0 1)))) '(0 1 2 3))
(elem-set ml_work (+ ml_rows +streams_wide +keys_wide 5) 1f)
(defq ml_go (lambda (at) (elem-set ml_work (+ ml_rows +streams_wide at) 1f)
	(ml-run "delta" 0 4 ml_work ml_state ml_rate (list 'parts 8) (list 'values ml_rows) (list 'units (+ ml_rows +streams_wide)) (list 'rate 0) (list 'lean 1) (list 'to (+ ml_rows +streams_wide +heads_wide)))
	(elem-set ml_work (+ ml_rows +streams_wide at) 0f)
	(map! (const n2i) (list ml_work) (+ ml_rows +streams_wide +heads_wide) (+ ml_rows +streams_wide +heads_wide 4))))
(assert-list-eq "a linear attention finds what it was told" '((1 2 3 4) (0 0 0 0) (1 2 3 4)) (map ml_go '(5 6 5)))

;who is picked: the most first, and of two alike the one before
(defq ml_work (ml-none (+ +choose_rows +pick_size)))
(each (# (elem-set ml_work %0 %1)) '(200 3 90 91 7 0 255 128 60) '(9f 8f 7f 7f 6f 5f 4f 3f 2f))
(ml-run "pick" 0 +experts ml_work (floats 0f) "1234" (list 'to +choose_rows))
(assert-list-eq "the experts that are most wanted" '(200 3 90 91 7 0 255 128 9 8 7 7 6 5 4 3) (map! (const n2i) (list ml_work) +choose_rows))
;three hundred, so the others are in two parts
(defq ml_work (cat (ml-none 300) (fill (floats) 600 0f) (ml-none 4)))
(each (# (elem-set ml_work %0 %1)) '(299 2 260 270) '(-1f 2f 5f 5f))
(ml-run "index_more" 0 600 ml_work (floats 0f) "1234" (list 'groups 300) (list 'parts 2) (list 'to 300))
(ml-run "index_picks" 0 300 ml_work (floats 0f) "1234" (list 'groups 300) (list 'parts 2) (list 'more 300) (list 'picks 4) (list 'to 900))
(assert-list-eq "and the groups of tokens" '(260 270 2 0) (map! (const n2i) (list ml_work) 900))
;ten tokens, two whole groups and two more: with one to be picked, and that the second, its own four are seen and the two
;after them, as far as the one that asks, and a place that is of none of these is none
(defq ml_see (lambda (past picks_most)
	(defq work (cat (ml-none +full_head) (floats 1f) (ml-none 12)) state (ml-none (* 12 +full_keys_wide)))
	;the key of each token says which it is
	(each (# (elem-set state (* %0 +full_keys_wide) (n2f (* (inc %0) 16)))) '(0 1 2 3 4 5 6 7 8 9 10 11))
	(elem-set work 0 1f)
	(ml-run "scores" 0 8 work state "1234" (list 'past past) (list 'kept 8) (list 'picks +full_head) (list 'picks_most picks_most) (list 'to (inc +full_head)))
	(map! (# (if (< %0 0f) -1 (dec (n2i %0)))) (list work) (inc +full_head) (+ +full_head 9))))
(assert-list-eq "a token sees what was picked, and those of no group yet up to itself, or all of them while there are few" '((4 5 6 7 8 9 -1 -1) (0 1 2 3 4 5 -1 -1))
	(list (ml_see 9 1) (ml_see 5 0)))

;how much a query is for a key goes by how far apart their tokens are, wherever they are
(defq ml_in (ml-some (* 3 +full_rows)) ml_asks (* 3 +full_heads +full_head) ml_dots (map (lambda (past)
	(defq work (cat ml_in (ml-none ml_asks)) state (ml-none (* 24 +full_keys_wide)) every_token (* 3 (+ +full_heads +full_keys +full_keys)) one +full_head)
	(each (lambda (head) (ml-run "heads" (* head one) (* (inc head) one) work state (ml-none 256) (list 'past past) (list 'ask_much 0) (list 'key_much 0) (list 'values (* 12 +full_keys_wide)) (list 'to (* 3 +full_rows))))
		(list +full_heads (+ +full_heads +full_keys +full_keys) (* 2 (+ +full_heads +full_keys +full_keys))))
	(defq key (slice state (* past +full_keys_wide) (+ (* past +full_keys_wide) one)))
	(map (lambda (token) (defq at (+ (* 3 +full_rows) (* token +full_heads one))) (nums-dot key (slice work at (+ at one)))) '(1 2))) '(0 7)))
(assert-true "a query and a key are turned by where their tokens are" (and (ml-near? (first ml_dots) (second ml_dots)) (notany (# (= %0 0f)) (first ml_dots))))

;the kernels that do many tokens at once, each held to the one that does them by themselves
(defun ml-weights (groups)
	;so many groups of bytes, then a scale and a bias for each, and where the two are, in ints
	(list (cat (apply (const cat) (map! (# (char (* (% (* (+ (!) 3) 2654435761) 0x7fffffff) 8589934597) 8)) '() 0 (* groups 8)))
			(apply (const cat) (map! (# (char (+ 0x3c003c20 (% (!) 50)) 4)) '() 0 (/ groups 2))) (apply (const cat) (map! (# (char (+ 0xbe00be10 (% (* (!) 3) 50)) 4)) '() 0 (/ groups 2))))
		(* groups 16) (+ (* groups 16) (/ groups 2))))
(defun ml-close? (a b)
	;as near as the size of what was added up lets them be
	(defq size (reduce (# (max %0 (abs %1))) a 1f))
	(and (= (length a) (length b)) (every (# (< (abs (- %0 %1)) (* size 0.00002f))) a b)))
(defun ml-whole (room parts many at)
	;each of so many, its parts added up
	(map! (lambda () (defq from (+ at (* (!) parts))) (reduce! (const +) (list room) 0f from (+ from parts))) '() 0 many))

;three tokens by 40 rows of 4096, so two blocks across and a row in two parts
(bind '(ml_bytes ml_scales ml_biases) (ml-weights (* 40 64)))
(defq ml_x (ml-some (* 3 4096)) ml_to (length ml_x) ml_rest (list (list 'scales ml_scales) (list 'biases ml_biases) (list 'rows 40) (list 'stride 4096) (list 'to ml_to)))
(defq ml_work (cat ml_x (ml-none (* 3 40 8))))
(apply (const ml-run) (cat (list "linear" 0 (* 40 8) ml_work (floats 0f) ml_bytes (list 'groups 64) (list 'tokens 3)) ml_rest))
(defq ml_want (ml-whole ml_work 8 120 ml_to) ml_work (cat ml_x (ml-none (* 3 40 16))))
(apply (const ml-run) (cat (list "product" 0 (* 4 +product_size) ml_work (floats 0f) ml_bytes (list 'tokens 3) (list 'across 2) (list 'cuts 2)) ml_rest))
(assert-true "a matrix by many tokens is that of each by itself" (ml-close? ml_want (ml-whole ml_work 2 120 ml_to)))

;five tokens, with the experts each picks: of the first two experts, and others that are only filed. 40 want the first
(defq ml_tokens 5 ml_wants (* ml_tokens +picked) ml_picked '(0 1 7 9 20 30 200 255) ml_picks (* ml_tokens +wide)
	ml_crowd (+ ml_picks (* ml_tokens +pick_size)) ml_to (+ ml_crowd +crowd_size)
	ml_filed (list (list 'crowd ml_crowd) (list 'wants ml_wants) (list 'picks ml_picks))
	ml_work (cat (ml-some (* ml_tokens +wide)) (ml-none (- ml_to (* ml_tokens +wide)))))
(times ml_tokens (defq token (!)) (each (# (elem-set ml_work (+ ml_picks (* token +pick_size) (% (+ (!) token) +picked)) (n2f %0))) ml_picked))
(each (lambda (name many) (apply (const ml-run) (cat (list name 0 many ml_work (floats 0f) "1234") ml_filed)))
	'("crowd_count" "crowd_start" "crowd_file") (list +crowd_size +experts ml_wants))
(assert-list-eq "each that wants an expert is filed with the others that do, the once" (list ml_picked (map (# (find %0 ml_picked)) ml_picked) 40)
	(list (map! (# (dec (n2i %0))) (list ml_work) (+ ml_crowd +crowd_whose) (+ ml_crowd +crowd_whose 8))
		(map! (lambda () (defq want (dec (n2i (elem-get ml_work (+ ml_crowd +crowd_places (* (!) +crowd_lines))))) token (/ want +picked)) (% (+ (% want +picked) (- +picked token)) +picked)) '() 0 8)
		(length (unique (sort (filter (# (> %0 0)) (map! (const n2i) (list ml_work) (+ ml_crowd +crowd_places) ml_to)) (const -))))))
;the first 32 rows of the first expert, for the five that want it
(bind '(ml_bytes ml_scales ml_biases) (ml-weights (* +expert 32)))
(defq ml_gate (map (# (list (sym (cat (first %0) (second %0))) (third %0))) (list (list "gate_" "bytes" 0) (list "gate_" "scales" ml_scales) (list "gate_" "biases" ml_biases)
			(list "up_" "bytes" 0) (list "up_" "scales" ml_scales) (list "up_" "biases" ml_biases)))
	ml_rooms (ml-none (* ml_wants 2 +expert 8)) ml_work (cat ml_work ml_rooms) ml_alone (cat ml_work))
(each (lambda (from)
		;of its gate, and of what the gate is to let through
		(apply (const ml-run) (cat (list "experts_many" (* from +product_rows) (+ (* from +product_rows) +product_size) ml_work (floats 0f) ml_bytes (list 'to ml_to)) ml_gate ml_filed)))
	(list 0 +expert))
(assert-true "an expert by all that want it is that of each by itself" (every (lambda (token)
		(every (lambda (from)
				(defq at (+ (* (+ (* token +picked) (% token +picked)) 2 +expert) from))
				(apply (const ml-run) (cat (list "experts" (* at 8) (* (+ at 32) 8) ml_alone (floats 0f) ml_bytes (list 'picks ml_picks) (list 'to ml_to)) ml_gate))
				(ml-close? (ml-whole ml_alone 8 32 (+ ml_to (* at 8))) (slice ml_work (+ ml_to at) (+ ml_to at 32))))
			(list 0 +expert))) '(0 1 2 3 4)))
;and the second half of it, and of the one all have, each of which is one of the nine parts of a token's answer
(defq ml_back (map (# (list (sym (cat (first %0) (second %0))) (third %0))) (list (list "" "bytes" 0) (list "" "scales" ml_scales) (list "" "biases" ml_biases)
			(list "shared_" "bytes" 0) (list "shared_" "scales" ml_biases) (list "shared_" "biases" ml_scales)))
	ml_work (cat (slice ml_work 0 ml_to) (ml-some (* ml_tokens +taken +expert)) (ml-none (* ml_tokens +wide +taken_parts))) ml_alone (cat ml_work) ml_from ml_to
	ml_to (+ ml_to (* ml_tokens +taken +expert)) ml_both (list (list 'from ml_from) (list 'to ml_to)))
(each (lambda (block)
		(apply (const ml-run) (cat (list "down_many" block (+ block +product_size) ml_work (floats 0f) ml_bytes) ml_both ml_back ml_filed)))
	(list 0 (* +crowd_blocks 64 +product_size)))
(assert-true "what it gives back too, and the one all have" (every (lambda (token)
		(defq at (* token +wide))
		(every (lambda (k)
				;only the first expert and the one all have are there to be read
				(ml-close? (map! (lambda ()
							(defq one (+ (* (+ at (!)) +taken_parts) (* k 2)))
							(apply (const ml-run) (cat (list "down" one (+ one 2) ml_alone (floats 0f) ml_bytes (list 'picks ml_picks)) ml_both ml_back))
							(+ (elem-get ml_alone (+ ml_to one)) (elem-get ml_alone (+ ml_to one 1)))) '() 0 32)
					(map! (# (elem-get ml_work (+ ml_to (* (+ at (!)) +taken) k))) '() 0 32)))
			(list (% token +picked) +picked))) '(0 1 2 3 4)))

;what three tokens find in ten places, by each head, and how much they looked at in all
(defq ml_asks (* 3 +full_heads) ml_work (cat (ml-some (* ml_asks 10)) (ml-none (+ ml_asks (* ml_asks +full_out)))) ml_state (ml-some (* 12 +full_keys_wide)) ml_to (* ml_asks 11))
(ml-run "tops" 0 ml_asks ml_work ml_state "1234" (list 'from 0) (list 'kept 10) (list 'to (* ml_asks 10)))
(defq ml_alone (cat ml_work) ml_tops (list 'tops (* ml_asks 10)))
(ml-run "values" 0 (* ml_asks +full_out) ml_alone ml_state "1234" (list 'from 0) ml_tops (list 'kept 10) (list 'past 9) (list 'to ml_to))
(ml-run "values_many" 0 (* +full_heads 9 +product_size) ml_work ml_state "1234" (list 'from 0) ml_tops (list 'tokens 3) (list 'kept 10) (list 'to ml_to))
(assert-true "what many tokens find is what each does by itself" (ml-close? (slice ml_alone ml_to -1) (slice ml_work ml_to -1)))

(defq ml_shape (reduce (lambda (out (key val)) (pinsert out key val)) (partition +model_shape 2) (pmap))
	ml_config (lambda (shape bits) (json-from-tre (pmap :text_config shape :quantization (pmap :bits bits :group_size 64)))))
(assert-list-eq "a model of another make is not taken for one that can be run" '(:nil "its num_hidden_layers is 2 and not 40" "its weights are not of 8 bits in groups of 64")
	(list (model-wrong (ml_config ml_shape 8)) (model-wrong (ml_config (pinsert (cat ml_shape) :num_hidden_layers 2) 8)) (model-wrong (ml_config ml_shape 4))))
