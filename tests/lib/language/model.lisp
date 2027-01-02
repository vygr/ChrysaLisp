;assures lib/language/sizes lib/language/shaders/add lib/language/shaders/agree lib/language/shaders/conv
;assures lib/language/shaders/delta lib/language/shaders/found
;assures lib/language/shaders/gated lib/language/shaders/gather lib/language/shaders/heads
;assures lib/language/shaders/index_ask lib/language/shaders/index_keys lib/language/shaders/index_picks lib/language/shaders/index_more
;assures lib/language/shaders/index_scores lib/language/shaders/keep
;assures lib/language/shaders/middle lib/language/shaders/mix lib/language/shaders/norm lib/language/shaders/parts
;assures lib/language/shaders/pick lib/language/shaders/piece lib/language/shaders/piece_add lib/language/shaders/rows
;assures lib/language/shaders/product lib/language/shaders/crowd lib/language/shaders/crowd_count
;assures lib/language/shaders/crowd_start lib/language/shaders/crowd_file lib/language/shaders/experts_many
;assures lib/language/shaders/delta_block lib/language/shaders/delta_turn lib/language/shaders/delta_meet
;assures lib/language/shaders/delta_gates lib/language/shaders/delta_near lib/language/shaders/delta_solve
;assures lib/language/shaders/delta_ask lib/language/shaders/delta_add lib/language/shaders/delta_give
;assures lib/language/shaders/crowd_all lib/language/shaders/crowd_rows lib/language/shaders/crowd_block
;assures lib/language/shaders/down_many
;assures lib/language/shaders/matrix lib/language/shaders/product_mix_many lib/language/shaders/product_few lib/language/shaders/product_mix
;assures lib/language/shaders/sharing lib/language/shaders/experts_few lib/language/shaders/down_few
;assures lib/language/shaders/halves lib/language/shaders/best lib/language/shaders/blank lib/language/shaders/draft_heads
;assures lib/language/shaders/draft_scores lib/language/shaders/draft_values lib/language/shaders/draft_found
;assures lib/language/shaders/draft_conv lib/language/shaders/draft_gate lib/language/shaders/draft_chain
;assures lib/language/shaders/draft_pairs lib/language/shaders/pick_shares lib/language/shaders/product_block lib/language/shaders/product_all
;assures lib/language/shaders/scores lib/language/shaders/seen lib/language/shaders/tops lib/language/shaders/unit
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
;11 tokens
(defq ml_wide 1024 ml_scales '(1f 2f 3f 0.5f) ml_biases '(0.5f -1f 0f 1f)
	ml_halves (lambda (tops) (apply (const cat) (map! (# (char (elem-get tops (% (!) 4)) 2)) '() 0 32)))
	ml_bytes (cat (apply (const cat) (map! (# (char (% (* (!) 37) 256))) '() 0 (* 2 ml_wide))) (ml_halves '(0x3f80 0x4000 0x4040 0x3f00)) (ml_halves '(0x3f00 0xbf80 0 0x3f80))))
(assert-list-eq "a matrix of bytes by some vectors" '(:t :t :t) (map (lambda (tokens)
		(defq x (ml-some (* tokens ml_wide)) to (length x) ml_work (cat x (ml-none (* tokens 4))))
		(ml-run "product_few" 0 (* (/ (+ tokens 7) 8) 2 64) ml_work (floats 0f) ml_bytes (list 'scales 512) (list 'biases 528)
			(list 'rows 2) (list 'tokens tokens) (list 'cuts 2) (list 'stride ml_wide) (list 'to to))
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

;of many tokens, 64 at a time as products, each column of it has and keeps what it does one token after another: two more than
;that, so the second lot is mostly none, and of the first columns of the first head and of the fourth, whose keys are others.
;The keys are partly the same, or they would hardly meet
(defq ml_tokens 66 ml_turns 2 ml_twice (* 2 +delta_some) ml_few 512 ml_heads '(0 3)
	ml_same (nums-scale (ml-some ml_few) 0.12f)
	ml_each (lambda (wide at by) (apply (const cat) (map! (# (cat (ml-none at) (nums-add ml_same (nums-scale (ml-some ml_few) by)) (ml-none (- wide at ml_few)))) '() 0 ml_tokens)))
	ml_units (nums-add (ml_each +heads_wide 0 0.1f) (ml_each +heads_wide +keys_wide 0.1f)) ml_values (ml_each +streams_wide +heads_wide 1f)
	;how much is written and let go of are the last of the rows
	ml_rows (apply (const cat) (map! (# (cat (ml-none +delta_write) (ml-some (- +delta_rows +delta_write)))) '() 0 ml_tokens))
	ml_in (cat ml_units ml_values ml_rows) ml_from (+ (length ml_units) (length ml_values)) ml_to (length ml_in) ml_at (+ ml_to (* ml_tokens +heads_wide))
	ml_heads_all (* ml_turns (/ +heads_wide +head)) ml_keys_all (* ml_turns (/ +keys_wide +head))
	ml_rooms (map (lambda ((name size)) (defq was ml_at) (setq ml_at (+ ml_at size)) (list name was))
		(list (list 'meets (* ml_keys_all +delta_some ml_twice)) (list 'gates (* ml_heads_all +delta_some 4)) (list 'near (* ml_heads_all +delta_some ml_twice))
			(list 'solved (* ml_heads_all +delta_some +delta_some)) (list 'asked (* +heads_wide ml_twice)) (list 'change (* +heads_wide +delta_some)) (list 'heads (* 4 +head +head))))
	ml_had (ml-some (* 4 +head +head)) ml_kept (cat ml_had) ml_rate (cat (char 0x3e003e00 4) (char 0x3f003f00 4) (char 0xbe003e80 4) (char 0x3e803f00 4))
	ml_once (cat ml_in (ml-none (- ml_at ml_to))) ml_lots (cat ml_in (ml-none (- ml_at ml_to)))
	ml_told (list (list 'tokens ml_tokens) (list 'from ml_from) (list 'parts 1) (list 'units 0) (list 'values (length ml_units)) (list 'rate 0) (list 'lean 4) (list 'to ml_to))
	ml_block (* +product_few +product_rows))
(each (# (apply (const ml-run) (cat (list "delta" (* %0 +head) (+ (* %0 +head) +product_few) ml_once ml_kept ml_rate) ml_told))) ml_heads)
(each (lambda (one) (elem-set ml_lots (+ (second (last ml_rooms)) (!)) one)) ml_had)
(each (lambda ((name sizes))
		(each (lambda (turn) (each (lambda (head) (bind '(from many) (sizes turn head))
				(apply (const ml-run) (cat (list name from (+ from many) ml_lots ml_kept ml_rate) ml_told ml_rooms))) ml_heads)) '(0 1)))
	(list (list "delta_meet" (# (list (* (+ (* %0 16) (/ %1 2)) +delta_some ml_twice) (* +delta_some ml_twice))))
		(list "delta_gates" (# (list (+ (* %0 32) %1) 1)))
		(list "delta_near" (# (list (* (+ (* %0 32) %1) +delta_some) +delta_some)))
		(list "delta_solve" (# (list (* (+ (* %0 32) %1) +delta_some) +delta_some)))))
(each (lambda (turn) (each (lambda ((name across)) (each (lambda (head)
			(defq from (* head (/ +head +product_few) across ml_block))
			(apply (const ml-run) (cat (list name from (+ from (* across ml_block)) ml_lots ml_kept ml_rate (list 'turn turn)) ml_told ml_rooms))) ml_heads))
		(list (list "delta_ask" (/ ml_twice +product_rows)) (list "delta_add" (/ +delta_some +product_rows)) (list "delta_give" (/ (+ +delta_some +head) +product_rows))))) '(0 1))
(assert-list-eq "a linear attention of many tokens at a time is that of one after another, and keeps the same" '(:t :t) (list
	(every (lambda (head) (every (lambda (token) (defq at (+ ml_to (* token +heads_wide) (* head +head))) (ml-near? (slice ml_once at (+ at +product_few)) (slice ml_lots at (+ at +product_few)))) '(0 1 40 63 64 65))) ml_heads)
	(every (lambda (head) (defq at (* head +head +head) many (* +product_few +head) to (+ (second (last ml_rooms)) at)) (ml-near? (slice ml_kept at (+ at many)) (slice ml_lots to (+ to many)))) ml_heads)))

;who is picked: the most first, and of two alike the one before
(defq ml_work (ml-none (+ +choose_rows +pick_size)))
(each (# (elem-set ml_work %0 %1)) '(200 3 90 91 7 0 255 128 60) '(9f 8f 7f 7f 6f 5f 4f 3f 2f))
(ml-run "pick" 0 +experts ml_work (floats 0f) "1234" (list 'to +choose_rows))
(assert-list-eq "the experts that are most wanted" '(200 3 90 91 7 0 255 128 9 8 7 7 6 5 4 3) (map! (const n2i) (list ml_work) +choose_rows (+ +choose_rows +pick_shares)))
;and the share of each, of 1 for the lot of them
(ml-run "pick_shares" 0 +picked ml_work (floats 0f) "1234" (list 'picks +choose_rows))
(defq ml_much (map (const exp) '(9f 8f 7f 7f 6f 5f 4f 3f)) ml_all (reduce (const +) ml_much))
(assert-true "how much each of them is to count" (ml-near? (map (# (/ %0 ml_all)) ml_much) (slice ml_work (+ +choose_rows +pick_shares) -1)))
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

;the kernels that do many tokens at once, each held to what its rows are by themselves
(defun ml-weights (groups)
	;so many groups of bytes, then a scale and a bias for each, and where the two are, in ints
	(list (cat (apply (const cat) (map! (# (char (* (% (* (+ (!) 3) 2654435761) 0x7fffffff) 8589934597) 8)) '() 0 (* groups 8)))
			(apply (const cat) (map! (# (char (+ 0x3c003c20 (% (!) 50)) 4)) '() 0 (/ groups 2))) (apply (const cat) (map! (# (char (+ 0xbe00be10 (% (* (!) 3) 50)) 4)) '() 0 (/ groups 2))))
		(* groups 16) (+ (* groups 16) (/ groups 2))))
(defun ml-close? (a b)
	;as near as the size of what was added up lets them be
	(defq size (reduce (# (max %0 (abs %1))) a 1f))
	(and (= (length a) (length b)) (every (# (< (abs (- %0 %1)) (* size 0.00002f))) a b)))
(defun ml-rows (bytes scales biases wide)
	;the first 32 rows there are, as what their bytes stand for
	(defq groups (/ wide +group) half (# (get-float (cat "\x00\x00" (slice bytes %0 (+ %0 2))) 0)))
	(map! (lambda () (defq row (!)) (apply (const cat) (map! (lambda () (defq at (+ (* row groups) (!)) from (* at +group))
			(nums-add (nums-scale (apply (const floats) (map! (# (n2f (code bytes 1 (+ from (!))))) '() 0 +group)) (half (+ (* scales 4) (* at 2))))
				(fill (floats) +group (half (+ (* biases 4) (* at 2)))))) '() 0 groups))) '() 0 32))
(defun ml-whole (room parts many at)
	;each of so many, its parts added up
	(map! (lambda () (defq from (+ at (* (!) parts))) (reduce! (const +) (list room) 0f from (+ from parts))) '() 0 many))

;three tokens by 40 rows of 4096, so two blocks across and a row in two parts
(bind '(ml_bytes ml_scales ml_biases) (ml-weights (* 40 64)))
(defq ml_x (ml-some (* 3 4096)) ml_to (length ml_x) ml_rest (list (list 'scales ml_scales) (list 'biases ml_biases) (list 'rows 40) (list 'stride 4096) (list 'to ml_to)))
(defq ml_work (cat ml_x (ml-none (* 3 40 8))))
(apply (const ml-run) (cat (list "product_few" 0 (* 5 8 64) ml_work (floats 0f) ml_bytes (list 'tokens 3) (list 'across 5) (list 'cuts 8)) ml_rest))
(defq ml_want (ml-whole ml_work 8 120 ml_to) ml_work (cat ml_x (ml-none (* 3 40 16))))
(apply (const ml-run) (cat (list "product" 0 (* 4 +product_many +product_rows) ml_work (floats 0f) ml_bytes (list 'tokens 3) (list 'across 2) (list 'cuts 2)) ml_rest))
(assert-true "a matrix by many tokens is that of each by itself" (ml-close? ml_want (ml-whole ml_work 2 120 ml_to)))

;more tokens than a slice of them, each with the first expert and seven others: every want is in its place among all of them in
;the order of their experts, and the first expert has two blocks. What was there of some time before does not matter
(defun ml-file (tokens picks crowd room)
	; (ml-file num num num floats) -> ((param val) ...)
	(defq filed (list (list 'crowd crowd) (list 'wants (* tokens +picked)) (list 'picks picks)))
	(each (lambda (name many) (apply (const ml-run) (cat (list name 0 many room (floats 0f) "1234") filed)))
		'("crowd_count" "crowd_all" "crowd_start" "crowd_file")
		(list (* (/ (+ tokens (dec +crowd_slice)) +crowd_slice) +experts) (+ +experts +crowd_blocks) +experts (* tokens +picked)))
	filed)
(defq ml_tokens 70 ml_wants (* ml_tokens +picked) ml_crowd (* ml_tokens +pick_size) ml_work (fill (floats) (+ ml_crowd +crowd_size) 3f)
	ml_wanted (map! (# (if (= (% (!) +picked) 0) 0 (+ (% (* (!) 37) 31) (* (% (!) +picked) 32)))) '() 0 ml_wants)
	ml_part (lambda (at many) (map! (const n2i) (list ml_work) (+ ml_crowd at) (+ ml_crowd at many))))
(each (# (elem-set ml_work (+ (* (/ (!) +picked) +pick_size) (% (!) +picked)) (n2f %0))) ml_wanted)
(ml-file ml_tokens 0 ml_crowd ml_work)
(defq ml_order (sort (map! (const !) '() 0 ml_wants) (# (if (= (defq apart (- (elem-get ml_wanted %0) (elem-get ml_wanted %1))) 0) (- %0 %1) apart))))
(assert-list-eq "each want is filed with the others of its expert" ml_order (ml_part +crowd_order ml_wants))
(assert-true "and is found there" (every (# (= (elem-get ml_order %0) (!))) (ml_part +crowd_where ml_wants)))
(assert-list-eq "a block for each so many of an expert's" (list '(1 1 33) (list 0 +crowd_lines ml_tokens))
	(list (ml_part +crowd_whose 3) (ml_part +crowd_first 3)))

;five tokens, with the experts each picks: of the first two experts, and others that are only filed. 40 want the first
(defq ml_tokens 5 ml_wants (* ml_tokens +picked) ml_picked '(0 1 7 9 20 30 200 255) ml_picks (* ml_tokens +wide_apart)
	ml_crowd (+ ml_picks (* ml_tokens +pick_size)) ml_to (+ ml_crowd +crowd_size)
	ml_work (cat (ml-some ml_picks) (ml-none (- ml_to ml_picks))))
(times ml_tokens (defq token (!)) (each (# (elem-set ml_work (+ ml_picks (* token +pick_size) (% (+ (!) token) +picked)) (n2f %0))) ml_picked))
(defq ml_filed (ml-file ml_tokens ml_picks ml_crowd ml_work) ml_order (ml_part +crowd_order ml_wants))
;the first 32 rows of the first expert, for the five that want it
(bind '(ml_bytes ml_scales ml_biases) (ml-weights (* +expert 32)))
(defq ml_gate (map (# (list (sym (cat (first %0) (second %0))) (third %0))) (list (list "gate_" "bytes" 0) (list "gate_" "scales" ml_scales) (list "gate_" "biases" ml_biases)
			(list "up_" "bytes" 0) (list "up_" "scales" ml_biases) (list "up_" "biases" ml_scales)))
	ml_rooms (ml-none (* ml_wants 2 +expert 8)) ml_rows (+ ml_to (length ml_rooms)) ml_work (cat ml_work ml_rooms (ml-none (* ml_wants +wide)))
	;the gate's rows, and those of what it is to let through, by the numbers of a token
	ml_firsts (list (list 0 (ml-rows ml_bytes ml_scales ml_biases +wide)) (list +expert (ml-rows ml_bytes ml_biases ml_scales +wide)))
	ml_by (lambda (rows x) (apply (const floats) (map (# (nums-dot %0 x)) rows))))
(apply (const ml-run) (cat (list "crowd_rows" 0 (* ml_wants (/ +wide +run)) ml_work (floats 0f) "1234" (list 'to ml_rows)) ml_filed))
(each (lambda (from)
		;of its gate, and of what the gate is to let through
		(apply (const ml-run) (cat (list "experts_many" (* from +product_many) (* (+ from +product_rows) +product_many) ml_work (floats 0f) ml_bytes (list 'from ml_rows) (list 'to ml_to)) ml_gate ml_filed)))
	(list 0 +expert))
(assert-true "an expert by all that want it is that of each by itself" (every (lambda (token)
		(every (lambda ((from rows)) (defq at (+ ml_to (* (+ (* token +picked) (% token +picked)) 2 +expert) from))
			(ml-close? (ml_by rows (slice ml_work (defq x (* token +wide_apart)) (+ x +wide))) (slice ml_work at (+ at 32)))) ml_firsts)) '(0 1 2 3 4)))
;and by the first of a few that want it, for them all: for all five, for two of them, and for one
(defq ml_cuts (/ +wide +row_part) ml_teams (map (lambda (who)
	(defq team (cat ml_work) first_one (first who))
	(times ml_tokens (unless (find (!) who) (elem-set team (+ ml_picks (* (!) +pick_size) (% (!) +picked)) 77f)))
	(ml-run "pick_shares" 0 ml_wants team (floats 0f) "1234" (list 'picks ml_picks) (list 'tokens ml_tokens) (list 'few 1))
	(each (lambda ((from &ignore)) (defq at (* (+ (* (+ (* first_one +picked) (% first_one +picked)) 2 +expert) from) ml_cuts +product_few))
		(apply (const ml-run) (cat (list "experts_few" at (+ at (* 32 ml_cuts +product_few)) team (floats 0f) ml_bytes
			(list 'tokens ml_tokens) (list 'picks ml_picks) (list 'to ml_to)) ml_gate))) ml_firsts)
	(list who team)) '((0 1 2 3 4) (1 3) (2))))
;the GPU has a way of its own for no more than two, which looks no further than the first two lines
(assert-list-eq "who wants an expert, one or two of them the first there are" '((0 5 0 10 20 30 40 -1 -1 -1) (10 2 10 30 -1 -1 -1 -1 -1 -1) (20 1 20 -1 -1 -1 -1 -1 -1 -1))
	(map (lambda ((who team)) (defq token (first who) at (+ ml_picks (* token +pick_size) +pick_wants (* (% token +picked) +want_size)))
		(map! (const n2i) (list team) at (+ at +want_size))) ml_teams))
(assert-list-eq "an expert by the first of a few for all of them" '(:t :t :t) (map (lambda ((who team))
		(every (lambda (token) (every (lambda ((from rows)) (defq at (+ (* (+ (* token +picked) (% token +picked)) 2 +expert) from))
				(ml-close? (ml_by rows (slice team (defq x (* token +wide_apart)) (+ x +wide))) (ml-whole team ml_cuts 32 (+ ml_to (* at ml_cuts))))) ml_firsts)) who)) ml_teams))
;and the second half of it, and of the one all have, each of which is one of the nine parts of a token's answer
(defq ml_back (map (# (list (sym (cat (first %0) (second %0))) (third %0))) (list (list "" "bytes" 0) (list "" "scales" ml_scales) (list "" "biases" ml_biases)
			(list "shared_" "bytes" 0) (list "shared_" "scales" ml_biases) (list "shared_" "biases" ml_scales)))
	ml_from ml_to ml_gives (ml-some (* ml_tokens +taken +expert)) ml_to (+ ml_from (length ml_gives)) ml_both (list (list 'from ml_from) (list 'to ml_to))
	ml_rooms (ml-none (* ml_tokens +wide +taken))
	;those of the experts in the order they are filed, as ./middle.shader has them, and then that of the one all have of each token
	ml_gave (lambda (token k) (defq at (* (+ (* token +taken) k) +expert)) (slice ml_gives at (+ at +expert)))
	ml_work (cat (slice ml_work 0 ml_from) (apply (const cat) (cat (map (# (ml_gave (/ %0 +picked) (% %0 +picked))) ml_order)
		(map! (# (ml_gave (!) +picked)) '() 0 ml_tokens))) ml_rooms))
(each (lambda (block)
		(apply (const ml-run) (cat (list "down_many" block (+ block (* +product_many +product_rows)) ml_work (floats 0f) ml_bytes) ml_both ml_back ml_filed)))
	(list 0 (* +crowd_blocks +wide +product_many)))
(defq ml_backs (lambda (token k) (ml_by (if (= k +picked) ml_shared ml_second) (ml_gave token k))) ml_second (ml-rows ml_bytes ml_scales ml_biases +expert)
	ml_shared (ml-rows ml_bytes ml_biases ml_scales +expert) ml_part_of (lambda (room to token k) (map! (# (elem-get room (+ to (* (+ (* token +wide) (!)) +taken) k))) '() 0 32)))
;only the first expert and the one all have are there to be read
(assert-true "what it gives back too, and the one all have" (every (lambda (token)
		(every (# (ml-close? (ml_backs token %0) (ml_part_of ml_work ml_to token %0))) (list (% token +picked) +picked))) '(0 1 2 3 4)))

;the same by the first of a few, what they are given laid out by who that is, as ./middle.shader has it
(defq ml_room (* ml_tokens (+ (* +product_few +taken +expert) +gap)) ml_spread (lambda (token one) (+ (* (+ (* token +product_few +taken) one) +expert) (* token +gap))))
(assert-list-eq "what they give back by the first of a few" '(:t :t :t) (map (lambda ((who team))
		(defq first_one (first who) given (ml-none ml_room) lay (lambda (token one k) (defq at (ml_spread token one))
			(setq given (cat (slice given 0 at) (ml_gave token k) (slice given (+ at +expert) -1)))))
		(each (# (lay %0 (+ (* first_one +taken) (% first_one +picked)) (% %0 +picked))) who)
		(times ml_tokens (lay (!) +picked +picked))
		(setq team (cat (slice team 0 ml_from) given (ml-none (* ml_tokens +wide +taken))))
		(each (lambda (one) (defq at (* one +wide +product_few)) (apply (const ml-run) (cat (list "down_few" at (+ at (* 32 +product_few)) team (floats 0f) ml_bytes
			(list 'tokens ml_tokens) (list 'picks ml_picks) (list 'from ml_from) (list 'to (+ ml_from ml_room))) ml_back)))
			(list (+ (* first_one +taken) (% first_one +picked)) +picked))
		(and (every (# (ml-close? (ml_backs %0 (% %0 +picked)) (ml_part_of team (+ ml_from ml_room) %0 (% %0 +picked)))) who)
			(every (# (ml-close? (ml_backs %0 +picked) (ml_part_of team (+ ml_from ml_room) %0 +picked))) '(0 1 2 3 4)))) ml_teams))
(defq ml_work (cat (slice ml_work 0 ml_to) (ml-some (* 2 +choose_rows)) (ml-none ml_room) (ml-some (* 2 +picked 2 +expert))) ml_rows ml_to ml_to (+ ml_to (* 2 +choose_rows))
	ml_gates (- (length ml_work) (* 2 +picked 2 +expert)))
(times (* 2 +picked) (elem-set ml_work (+ ml_picks (* (/ (!) +picked) +pick_size) +picked (% (!) +picked)) (/ (n2f (!)) 4f)))
(ml-run "pick_shares" 0 (* 2 +picked) ml_work (floats 0f) "1234" (list 'picks ml_picks) (list 'tokens 2) (list 'few 1))
;what each lets through goes where the first to want the expert has it, or to its place in the order they are filed in
(defq ml_sorted (cat ml_work) ml_through (map! (lambda () (defq k (!) gates_at (+ ml_gates (* (+ +picked k) 2 +expert)) much 0f)
		(if (= k +picked) (setq gates_at (+ ml_rows +choose_rows +shared_gate) much (elem-get ml_work (+ ml_rows +choose_rows +shared_much)) much (/ 1f (+ 1f (exp (- 0f much)))))
			(setq much (elem-get ml_work (+ ml_picks +pick_size +pick_shares k))))
		(defq ups_at (+ gates_at (if (= k +picked) (const (- +shared_up +shared_gate)) +expert)))
		(map! (# (* (/ %0 (+ 1f (exp (- 0f %0)))) %1 much)) (list (slice ml_work gates_at (+ gates_at 32)) (slice ml_work ups_at (+ ups_at 32))))) '() 0 +taken))
(defq ml_lets (lambda (room place) (every (# (ml-close? (elem-get ml_through %0) (slice room (defq at (+ ml_to (place %0))) (+ at 32)))) (map! (const !) '() 0 +taken))))
(each (lambda ((room wants)) (ml-run "middle" 0 (* 2 +taken +expert) room (floats 0f) "1234" (list 'from ml_gates) (list 'picks ml_picks) (list 'tokens 2) (list 'rows ml_rows)
		(list 'wants wants) (list 'where (+ ml_crowd +crowd_where)) (list 'to ml_to))) (list (list ml_work 0) (list ml_sorted ml_wants)))
(assert-list-eq "what is let through, by how much the expert is to count, where the first to want it has it or as it is filed" '(:t :t) (list
	(ml_lets ml_work (# (ml_spread 1 (if (= %0 +picked) %0 (% (+ (- %0 1) +picked) +picked)))))
	(ml_lets ml_sorted (# (* (if (= %0 +picked) (inc ml_wants) (find (+ +picked %0) ml_order)) +expert)))))

;two rows in two parts of two tokens, which are then to be three further apart
(defq ml_work (cat (floats 1f 2f 3f 4f 5f 6f 7f 8f) (ml-none 7)))
(ml-run "gather" 0 4 ml_work (floats 0f) "1234" (list 'parts 2) (list 'rows 2) (list 'to 8) (list 'gap 3))
(assert-list-eq "a row's parts made one, and where each goes" '(3f 7f 0f 0f 0f 11f 15f) (slice ml_work 8 -1))

;the streams made one: the second counts whole, the third not at all, the others half
(defq ml_x (ml-some +streams_wide) ml_work (cat ml_x (ml-none +wide) (fill (floats) +wide 50f) (fill (floats) +wide -50f) (ml-none (* 2 +wide))))
(ml-run "mix" 0 +wide ml_work (floats 0f) "1234" (list 'gates +streams_wide) (list 'to (* 2 +streams_wide)))
(assert-true "the streams made one" (ml-close? (slice ml_work (* 2 +streams_wide) -1) (map! (# (/ (+ (* 0.5f %0) (elem-get ml_x (+ (!) +wide))
	(* 0.5f (elem-get ml_x (+ (!) (* 3 +wide))))) 4f)) (list ml_x) 0 +wide)))

;two streams of the second of two tokens brought to the one size, and weighed, by a half each for the one and the other
(defq ml_x (ml-some (* 2 +streams_wide)) ml_to (length ml_x) ml_work (cat ml_x (ml-none (* 2 +streams_apart)))
	ml_much (apply (const cat) (map! (# (char (elem-get '(0x3f00 0xbf00) (% (!) 2)) 2)) '() 0 +streams_wide)))
(ml-run "norm" 0 (* 2 +streams) ml_work (floats 0f) ml_much (list 'to ml_to))
(assert-true "streams brought to the one size" (every (lambda (stream)
	(defq at (+ +streams_wide (* stream +wide)) x (slice ml_x at (+ at +wide)) size (sqrt (/ (nums-dot x x) (n2f +wide))))
	(ml-close? (map! (# (* (/ %0 size) (if (= (% (!) 2) 0) 1.5f 0.5f))) (list x) 0 64) (slice ml_work (+ ml_to at +gap) (+ ml_to at +gap 64)))) '(1 3)))

;an answer in two parts added to the streams of two tokens, to each as much as its own mix says
(defq ml_x (ml-some (* 2 +streams_wide)) ml_says (ml-some (* 2 2 +wide)) ml_mix (ml-some (* 2 +mix_rows)) ml_work (cat ml_x ml_says ml_mix))
(ml-run "add" 0 (* 2 +wide) ml_work (floats 0f) "1234" (list 'from (length ml_x)) (list 'parts 2) (list 'middle (+ (length ml_x) (length ml_says))))
(assert-true "an answer added to the streams" (every (lambda (i)
	(defq token (/ i +streams_wide) c (% i +streams_wide) from (* 2 (+ (* token +wide) (% c +wide))))
	(< (abs (- (elem-get ml_work i) (elem-get ml_x i) (* (+ (elem-get ml_says from) (elem-get ml_says (inc from)))
		(elem-get ml_mix (+ (* token +mix_rows) +mix (/ c +wide)))))) 0.001f)) (list 0 17 2048 7000 8191 8192 12000 16383)))

;the drafter's kernels, each held to the sum it is, done here number by number
(defq ml_halves (apply (const cat) (map! (# (char (elem-get '(0x3f80 0xbf00 0x4000 0x3e80 0xbf80) (% (* (!) 7) 5)) 2)) '() 0 4096)) ml_real '(1f -0.5f 2f 0.25f -1f)
	ml_at (# (elem-get ml_real (% (* %0 7) 5))))
(assert-list-eq "a matrix of halves by one token, four and nine" '(:t :t :t) (map (lambda (tokens)
		(defq x (ml-some (* tokens 1024)) to (length x) ml_work (cat x (ml-none (* tokens 4))))
		(ml-run "halves" 0 (* 2 (/ (+ tokens 7) 8) +product_few +product_rows) ml_work (floats 0f) ml_halves (list 'rows 2) (list 'tokens tokens) (list 'cuts 2) (list 'stride 1024) (list 'to to))
		(ml-close? (map! (lambda () (defq row (% (!) 2) from (* (/ (!) 2) 1024)) (reduce! (lambda (sum much) (+ sum (* much (ml_at (+ (* row 1024) (- (!) from)))))) (list x) 0f from (+ from 1024))) '() 0 (* tokens 2))
			(ml-whole ml_work 2 (* tokens 2) to))) '(1 4 9)))

;the most likely of two rows of 600, some of them as much as others: in order, the first of those alike first
(defq ml_row (map! (# (n2f (% (* (!) 7919) 301))) '() 0 1200) ml_lists (+ 1200 (* 2 3 +best_two)) ml_work (cat (apply (const floats) ml_row) (ml-none (* 8 +best_two)))
	ml_order (lambda (row) (slice (sort (map! (# (list %0 (- (!) (* row 600)))) (list ml_row) (* row 600) (* (inc row) 600)) (lambda ((a i) (b j)) (if (= a b) (- i j) (if (> a b) -1 1)))) 0 +best)))
(ml-run "blank" 0 (* 8 +best_two) ml_work (floats 0f) "1234" (list 'to 1200))
(ml-run "best" 0 1200 ml_work (floats 0f) "1234" (list 'count 600) (list 'made 3) (list 'to 1200))
(ml-run "best" 0 (* 2 3 +best) ml_work (floats 0f) "1234" (list 'from 1200) (list 'count (* 3 +best)) (list 'lists 1) (list 'made 1) (list 'to ml_lists))
(assert-list-eq "the most likely of a row, in order" (list (ml_order 0) (ml_order 1)) (map (lambda (row) (defq at (+ ml_lists (* row +best_two)))
	(map! (lambda (much id) (list much (n2i id))) (list (slice ml_work at (+ at +best)) (slice ml_work (+ at +best) (+ at +best_two))) 0 +best)) '(0 1)))

;a token and the one before it in a guess: the first has none
(defq ml_x (ml-some (* 2 +wide_apart)) ml_says (ml-some (* 2 +draft_sides)) ml_base (apply (const cat) (map! (# (char (elem-get '(0x3f80 0xbf00 0x4000 0x3e80 0xbf80) (% (* (!) 7) 5)) 2)) '() 0 (* 4 +wide)))
	ml_to (+ (length ml_x) (length ml_says)) ml_work (cat ml_x ml_says (ml-none (* 2 +wide_apart))))
(ml-run "draft_conv" 0 (* 2 +wide) ml_work (floats 0f) ml_base (list 'says (length ml_x)) (list 'side 1) (list 'rest 0) (list 'to ml_to) (list 'apart +wide_apart))
(assert-true "a token of a guess with the one before" (every (lambda (i)
	(defq token (/ i +wide) c (% i +wide) says (+ (* token +draft_sides) +draft_side (/ c +draft_group)) base (+ (* 2 +wide) c) at (+ (* token +wide_apart) c)
		want (+ (elem-get ml_x at) (* (elem-get ml_x at) (+ (ml_at base) (elem-get ml_says says)))))
	(if (> token 0) (setq want (+ want (* (elem-get ml_x c) (+ (ml_at (+ base +wide)) (elem-get ml_says (+ says +draft_groups)))))))
	(< (abs (- want (elem-get ml_work (+ ml_to at)))) 0.001f)) (list 0 17 2047 2048 3000 4095)))

;a guess of two: each the one that goes best after the one before, which is not always the one most likely by itself
(defq ml_rows (lambda (fn) (apply (const cat) (map! (# (char (fn (/ (!) +draft_rank) (% (!) +draft_rank)) 2)) '() 0 (* 40 +draft_rank))))
	;a token goes after the one that is one less, by a number that is theirs alone
	ml_weights (cat (ml_rows (lambda (id c) (if (= c (% (inc id) 40)) 0x4120 0))) (ml_rows (lambda (id c) (if (= c id) 0x3f80 0))))
	ml_list (lambda (ids) (cat (apply (const floats) (map! (# (- 9f (n2f (!)))) '() 0 +best)) (apply (const floats) (map! (const n2f) (list (cat ids (map! (const !) '() 20 40))) 0 +best))))
	ml_work (cat (ml_list '(5 9 8)) (ml_list '(3 2 9)) (fill (floats) (* 2 +draft_rank) 1f) (floats 7f) (ml-none 4) (ml-none (* 2 +draft_choice +draft_choice)))
	ml_pairs (- (length ml_work) (* 2 +draft_choice +draft_choice)) ml_to (- ml_pairs 4))
(ml-run "draft_pairs" 0 (* 2 +draft_choice +draft_choice) ml_work (floats 0f) ml_weights (list 'places (* 2 +best_two)) (list 'ids (dec ml_to)) (list 'before 0) (list 'after (* 20 +draft_rank)) (list 'to ml_pairs))
(ml-run "draft_chain" 0 1 ml_work (floats 0f) "1234" (list 'pairs ml_pairs) (list 'guesses 2) (list 'to ml_to))
(assert-list-eq "guesses that go one after another" '(8 9) (map! (const n2i) (list ml_work) ml_to (+ ml_to 2)))
;each list is 9 and on down by ones, the one picked 10 more: it is all but e to the -7 or so of all there is
(assert-true "how sure each guess is" (some! (# (< 0.997f %0 0.9999f)) (list ml_work) :t (+ ml_to 2) (+ ml_to 4)))

;the most of each part of a row, a number of them that is no whole number of fours, and never any of the row after it
(defq ml_work (cat (floats 0f 7f 3f 10f 6f 2f) (fill (floats) 6 50f) (ml-none 2)))
(ml-run "tops" 0 2 ml_work (floats 0f) "1234" (list 'kept 6) (list 'to 12))
(assert-list-eq "the most of a row that is no whole number of fours" '(10f 50f) (slice ml_work 12 -1))

;what three tokens find by each head, and how much they looked at in all, is that of every place and number added up here:
;in all the places, the last two of which are each of the last tokens' alone, in those of the 3 groups picked of 5, and in more
;than one part of the places. On the GPU too, as a product goes on there past the last place to a whole step of its own
(defun ml-finds (run past kept picks_most)
	; (ml-finds lambda num num num) -> :t | :nil
	(defq tokens 3 asks (* tokens +full_heads) asked (* asks +full_head) scores_to (+ asked (* tokens (max picks_most 1))) tops_to (+ scores_to (* asks kept))
		cuts (/ (+ kept (dec +row_part)) +row_part) parts (/ (+ kept (dec +part)) +part) most_to (+ tops_to (* asks parts))
		to (+ most_to asks) tokens_all (+ past tokens 4) work (cat (ml-some asked) (ml-none (- (+ to (* asks +full_out cuts)) asked))) state (ml-some (* 2 tokens_all +full_keys_wide)) values (* tokens_all +full_keys_wide)
		looked (list (list 'past past) (list 'picks asked) (list 'picks_most picks_most)) across (/ (+ kept (dec +product_rows)) +product_rows)
		sees (lambda (token place)
			(defq which (cond ((= picks_most 0) place) ((< place (* picks_most +index_group)) (+ (* +index_group (elem-get '(0 2 3) (/ place +index_group))) (% place +index_group)))
					((+ (* (- (/ (+ past token 1) +index_group) picks_most) +index_group) place))))
			(if (<= which (+ past token)) which)))
	(times (* tokens picks_most) (elem-set work (+ asked (!)) (n2f (elem-get '(0 2 3) (% (!) 3)))))
	(each (lambda ((name count &rest vals)) (run name count work state (cat looked vals)))
		(list (list "scores" (* tokens +full_keys across +product_few +product_rows) (list 'across across) (list 'kept kept) (list 'to scores_to))
			(list "tops" (* asks parts) (list 'from scores_to) (list 'kept kept) (list 'parts parts) (list 'to tops_to))
			(list "tops" asks (list 'from tops_to) (list 'kept parts) (list 'to most_to))
			(list "values" (* tokens +full_keys 9 cuts +product_few +product_rows) (list 'from scores_to) (list 'tops most_to) (list 'kept kept) (list 'cuts cuts) (list 'values values) (list 'to to))))
	(every (lambda (one)
			(defq token (/ one +full_heads) key (* (/ (% one +full_heads) +full_shared) +full_head) seen (filter (const identity) (map! (# (sees token (!))) '() 0 kept))
				much (map (lambda (which) (defq at (+ (* which +full_keys_wide) key) from (* one +full_head))
						(/ (nums-dot (slice work from (+ from +full_head)) (slice state at (+ at +full_head))) 16f)) seen)
				most_much (reduce (const max) much) much (map (# (exp (- %0 most_much))) much))
			(ml-close? (push (map! (lambda () (defq c (!)) (reduce (const +) (map (# (* %0 (elem-get state (+ values (* %1 +full_keys_wide) key c)))) much seen))) '() 0 8) (reduce (const +) much))
				(map (lambda (c) (defq at (+ to (* (+ (* one +full_out) c) cuts))) (reduce! (const +) (list work) 0f at (+ at cuts))) '(0 1 2 3 4 5 6 7 256))))
		'(0 7 8 31 47)))
(defq ml_places '((7 12 0) (17 16 3) (530 536 0)) ml_on_gpu (lambda (name count work state vals)
	(defq prog (shader-load (cat "lib/language/shaders/" name ".shader")) kernel (shader-gpu-kernel prog))
	(shader-run prog :nil kernel vals 0 count (list "1234" work state)) (gpu-kernel-free kernel)))
(assert-list-eq "what some tokens find, in all the places or those picked" '(:t :t :t) (map (lambda ((past kept picks_most))
	(ml-finds (lambda (name count work state vals) (apply (const ml-run) (cat (list name 0 count work state "1234") vals))) past kept picks_most)) ml_places))
(if (/= (gpu-format) +gpu_code_none)
	(assert-list-eq "and on the GPU" '(:t :t :t) (map (lambda ((past kept picks_most)) (ml-finds ml_on_gpu past kept picks_most)) ml_places))
	(test-skip "and on the GPU" "this node has no GPU"))

(defq ml_shape (reduce (lambda (out (key val)) (pinsert out key val)) (partition +model_shape 2) (pmap))
	ml_config (lambda (shape bits) (json-from-tre (pmap :text_config shape :quantization (pmap :bits bits :group_size 64)))))
(assert-list-eq "a model of another make is not taken for one that can be run" '(:nil "its num_hidden_layers is 2 and not 40" "its weights are not of 8 bits in groups of 64")
	(list (model-wrong (ml_config ml_shape 8)) (model-wrong (ml_config (pinsert (cat ml_shape) :num_hidden_layers 2) 8)) (model-wrong (ml_config ml_shape 4))))
