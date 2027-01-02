;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a language model of four streams, its layers three of linear attention and
; then one of full, each with experts after it, run on this node's GPU by
; the kernels of ./shaders/. What goes in is tokens, and what comes out is
; how much each token there is would be the next.
;
; What is kept from token to token is on the GPU too, so a talk goes on from
; where it was. The tokens of a prompt are taken so many at once, and then
; one at a time as they are made.
;
; The pieces of text round each token, two and three long, have a table of
; their own, bigger than all the rest. Sixteen rows of it a token are read
; from the file as they are wanted
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././gpu/kernel.inc")
(import "./weights.inc")
(import "./sizes.inc")

;module
(env-push)

;the kernels, and the file of each in that order, named in full for the cache of the tests
(enums +kernel 0
	(enum rows linear squares norm gather mix add conv unit delta gated pick experts middle down
		heads scores tops values found agree piece piece_add index_ask index_keys index_scores index_more index_picks keep product
		crowd_count crowd_start crowd_file experts_many down_many values_many
		halves best blank draft_heads draft_scores draft_values draft_found draft_conv draft_gate draft_chain product_few product_mix experts_few down_few product_mix_many crowd_all crowd_rows
		scores_many tops_many delta_meet delta_gates delta_near delta_solve delta_ask delta_add delta_give draft_pairs pick_shares product_all))
(defq +kernel_files ''("lib/language/shaders/rows.shader" "lib/language/shaders/linear.shader"
	"lib/language/shaders/squares.shader" "lib/language/shaders/norm.shader" "lib/language/shaders/gather.shader"
	"lib/language/shaders/mix.shader" "lib/language/shaders/add.shader" "lib/language/shaders/conv.shader"
	"lib/language/shaders/unit.shader" "lib/language/shaders/delta.shader" "lib/language/shaders/gated.shader"
	"lib/language/shaders/pick.shader" "lib/language/shaders/experts.shader" "lib/language/shaders/middle.shader"
	"lib/language/shaders/down.shader" "lib/language/shaders/heads.shader" "lib/language/shaders/scores.shader"
	"lib/language/shaders/tops.shader" "lib/language/shaders/values.shader" "lib/language/shaders/found.shader"
	"lib/language/shaders/agree.shader" "lib/language/shaders/piece.shader" "lib/language/shaders/piece_add.shader"
	"lib/language/shaders/index_ask.shader" "lib/language/shaders/index_keys.shader"
	"lib/language/shaders/index_scores.shader" "lib/language/shaders/index_more.shader" "lib/language/shaders/index_picks.shader"
	"lib/language/shaders/keep.shader" "lib/language/shaders/product.shader"
	"lib/language/shaders/crowd_count.shader" "lib/language/shaders/crowd_start.shader" "lib/language/shaders/crowd_file.shader"
	"lib/language/shaders/experts_many.shader" "lib/language/shaders/down_many.shader"
	"lib/language/shaders/values_many.shader"
	"lib/language/shaders/halves.shader" "lib/language/shaders/best.shader" "lib/language/shaders/blank.shader"
	"lib/language/shaders/draft_heads.shader"
	"lib/language/shaders/draft_scores.shader" "lib/language/shaders/draft_values.shader" "lib/language/shaders/draft_found.shader"
	"lib/language/shaders/draft_conv.shader" "lib/language/shaders/draft_gate.shader" "lib/language/shaders/draft_chain.shader" "lib/language/shaders/product_few.shader"
	"lib/language/shaders/product_mix.shader" "lib/language/shaders/experts_few.shader"
	"lib/language/shaders/down_few.shader" "lib/language/shaders/product_mix_many.shader"
	"lib/language/shaders/crowd_all.shader" "lib/language/shaders/crowd_rows.shader" "lib/language/shaders/scores_many.shader"
	"lib/language/shaders/tops_many.shader"
	"lib/language/shaders/delta_meet.shader" "lib/language/shaders/delta_gates.shader" "lib/language/shaders/delta_near.shader"
	"lib/language/shaders/delta_solve.shader" "lib/language/shaders/delta_ask.shader" "lib/language/shaders/delta_add.shader"
	"lib/language/shaders/delta_give.shader" "lib/language/shaders/draft_pairs.shader"
	"lib/language/shaders/pick_shares.shader" "lib/language/shaders/product_all.shader"))

(defq
	;the layers, every so many of which has a full attention, and the one that is told of the pieces of text
	+layers 40 +full_every 4 +piece_layer 1
	;how many tokens there are, and the one that ends a text, which is what is before the first
	+tokens_all 248320 +parts_all (/ +wide +row_part) +token_end 248044
	;the table of pieces: the rows each of its tensors has, and the bytes of a row and those of its scales. A token
	;has so many, the first of them of two tokens
	+piece_shard 1250028 +piece_bytes 128 +piece_halves 4 +pieces 16 +pieces_two 8
	;what a file stream reads for one asked for less than its buffer: fstream_buf_size of class/fstream/class.inc, in the cell
	;the heap has for that, all of which it uses. With less told to the disk one read in nine waited for it. As much as that
	;or more goes to the host as it is, with no copy made
	+piece_read 6144
	;what is given to the GPU at once of a prompt, halves of layers, so that the GUI has its turns
	+halves_once 4
	;and of a few tokens, as many as there are before the first full attention, whose kernels go by where the talk is
	+halves_few 7
	;and first those before what asks for the pieces of text, the words and the layers before that one, and then those before the
	;first full attention, whose kernels are not always the same, so that it has those while others are made
	+halves_first 3 +halves_next 4 +guess_first 16
	;with fewer tokens than this at once a matrix is done a few tokens at a time, as a product is of 32 at the least
	+product_least 33
	;and with fewer than this so few want the same expert that it is no use to file them by it
	+crowd_least 56
	;and how many are enough for a linear attention to be of so many at a time
	+delta_least 96
	;where it is noted who has a model in memory, how many talks are put by, and what is so much less likely than the most is not thought of
	+language_note "/tmp/chrysalisp_language" +put_most 6 +likely_less 12f
	;the layers of the big model that the drafter is told of, each a full attention, their streams made one as the layer after
	;it has them, "next_layer_mix", and the token that stands for one to be guessed
	+told_after ''(19 23 27 31 35) +draft_mask 248077)

;what is being worked on, each so many numbers for a token, one after another
(enums +work 0
	(enum ids streams squares norm middle one rows conv unit delta gated picks taken asks index found with words piece plain told parts))
(defq +work_sizes ''(1 8192 64 8192 260 2048 10240 8192 4096 4096 4096 24 4608 4096 512 4096 8192 2048 8192 8192 10240 65536)
	;what is kept of a layer of linear attention, and of the pieces of text
	+kept_back 24576 +kept_delta 524288 +kept_piece 73728)

(defun full? (layer)
	(= (% layer +full_every) (dec +full_every)))

(defun layer-tensors (layer)
	; (layer-tensors num) -> ((key name ...) ...)
	;what a layer is made of, those that take the same numbers as the one matrix
	(defq head (cat "language_model.model.layers." (str layer) ".") out (list)
		want (lambda (key &rest names) (push out (cat (list key) (map (# (cat head %0)) names)))))
	(each (lambda (name much down up)
			(want much (cat name ".hc_norm.weight"))
			(want down (cat name ".input_mix_weight_down") (cat name ".block_inject_weight"))
			(want up (cat name ".input_mix_weight_up")))
		'("attn_hyper_connection" "mlp_hyper_connection") '(:much_1 :much_2) '(:down_1 :down_2) '(:up_1 :up_2))
	(cond
		((full? layer)
			(want :attend "self_attn.q_proj" "self_attn.k_proj" "self_attn.v_proj" "self_attn.indexer.index_qk_proj")
			(want :answer "self_attn.o_proj")
			(want :ask_much "self_attn.q_norm.weight")
			(want :key_much "self_attn.k_norm.weight")
			(want :index_ask "self_attn.indexer.q_layernorm.weight")
			(want :index_key "self_attn.indexer.k_layernorm.weight"))
		(:t (want :attend "linear_attn.in_proj_qkv" "linear_attn.in_proj_z" "linear_attn.in_proj_b" "linear_attn.in_proj_a")
			(want :answer "linear_attn.out_proj")
			(want :taps "linear_attn.conv1d.weight")
			(want :gated_much "linear_attn.norm.weight")
			(want :rate "linear_attn.A_log")
			(want :lean "linear_attn.dt_bias")))
	(want :choose "mlp.gate" "mlp.shared_expert.gate_proj" "mlp.shared_expert.up_proj" "mlp.shared_expert_gate")
	(want :gate "mlp.switch_mlp.gate_proj")
	(want :through "mlp.switch_mlp.up_proj")
	(want :back "mlp.switch_mlp.down_proj")
	(want :shared_back "mlp.shared_expert.down_proj")
	(when (= layer +piece_layer)
		(want :piece "ple.key_proj" "ple.value_proj")
		(want :piece_taps "ple.conv1d.weight")
		(want :piece_key "ple.norm_key.weight")
		(want :piece_ask "ple.norm_query.weight")
		(want :piece_said "ple.norm_conv.weight"))
	out)

(defq +end_tensors ''((:words "language_model.model.embed_tokens") (:all "language_model.lm_head")
	(:much_1 "language_model.model.hyper_connection_mixer.hc_norm.weight")
	(:down_1 "language_model.model.hyper_connection_mixer.input_mix_weight_down")
	(:up_1 "language_model.model.hyper_connection_mixer.input_mix_weight_up")))

;the kernels of a layer are put in a list, out, by who calls these, with its programs and kernels, the places of
;what is worked on, the buffers and where in them the layer's weights are

(defun put-kernel (which many vals)
	(defq program (elem-get programs which))
	(push out (shader-gpu-batched program (elem-get kernels which) (shader-pack program vals) 0 many buffers)))

(defmacro run-kernel (name many more &rest vals)
	; (run-kernel name num ((param val) ...) [param val] ...)
	;a kernel over so many, and what it is told
	(static-qq (put-kernel ,(sym (cat "+kernel_" name)) ,many (cat ,more (list
		~(map (lambda ((param val)) (list 'list (list 'quote param) val)) (partition vals 2)))))))

(defmacro work-at (name)
	; (work-at name) -> num
	(list 'elem-get 'places (sym (cat "+work_" name))))

(defun weight-at (key)
	; (weight-at key) -> num
	(first (. tensors_at :find key)))

(defun matrix-at (key &optional before)
	; (matrix-at key [str]) -> ((param num) ...)
	;where a matrix is, by the names a kernel has for it
	(map (lambda (name at) (list (sym (cat (ifn before "") name)) at)) '("bytes" "scales" "biases") (. tensors_at :find key)))

(defun by-few (tokens matrix rows wide from stride to)
	; (by-few tokens matrix rows wide from stride to) -> num
	;a matrix, of that many rows and so wide, by the numbers of each of less than +product_least tokens, and how many parts
	;each answer is in
	(defq parts (/ wide +row_part))
	(if (= tokens 1)
		(run-kernel linear (* rows parts) matrix parts parts from from to to)
		(defq across (/ (+ rows (dec +product_few)) +product_few))
		(run-kernel product_few (* (/ (+ tokens (dec +product_few)) +product_few) across parts +product_few +product_few) matrix
			rows rows tokens tokens across across cuts parts from from stride stride to to))
	parts)

(defun multiplied (tokens key rows wide from stride to)
	; (multiplied tokens key rows wide from stride to) -> num
	;a matrix by the numbers of each token, and how many parts each answer is in, that are to be added up by who wants it
	(defq cuts (/ wide +wide) across (/ (+ rows (dec +product_rows)) +product_rows))
	(cond
		((< tokens +product_least) (by-few tokens (matrix-at key) rows wide from stride to))
		(:t (run-kernel product (* (/ (+ tokens (dec +product_many)) +product_many) across cuts +product_many +product_rows) (matrix-at key)
				rows rows tokens tokens across across cuts cuts from from stride stride to to)
			cuts)))

(defun gathered (tokens rows parts from to)
	;the parts of each answer added up
	(run-kernel gather (* tokens rows) '() from from parts parts rows rows to to))

(defun whole (tokens key rows from stride to)
	;a matrix of +wide by the numbers of each token, each answer whole
	(gathered tokens rows (multiplied tokens key rows +wide from stride (work-at parts)) (work-at parts) to))

(defun likely-all (tokens words from to)
	;how likely each of so many words is, the first there are, after each of a few tokens
	(if (> tokens 1)
		(run-kernel product_all (* (/ (+ tokens (dec +product_few)) +product_few) words +product_few) (matrix-at :all)
			rows words tokens tokens across (/ words +product_few) from from stride +wide to to)
		(gathered tokens words (by-few tokens (matrix-at :all) words +wide from +wide scores_at) scores_at to)))

(defun sized (tokens from stride much to)
	;the streams of each token brought to the one size
	(run-kernel squares (* tokens +streams +size_parts) '() from from stride stride to (work-at squares))
	(run-kernel norm (/ (* tokens +streams_wide) +run) '() from from stride stride squares (work-at squares) much (weight-at much) to to))

(defun mixed (tokens much down up rows &optional to apart)
	;the streams of each token made one, put at to, a token's so far apart
	(sized tokens (work-at streams) +streams_wide much (work-at norm))
	(defq parts (multiplied tokens down rows +streams_wide (work-at norm) +streams_wide (work-at parts)))
	(run-kernel gather (* tokens rows) '() from (work-at parts) parts parts rows rows mixes 1 to (work-at middle))
	(if (< tokens +product_least)
		(run-kernel product_mix (* (/ (+ tokens (dec +product_few)) +product_few) +streams_wide +product_few) (matrix-at up)
			rows +streams_wide tokens tokens across (/ +streams_wide +product_few) from (work-at middle) stride rows to (work-at parts))
		(run-kernel product_mix_many (* (/ (+ tokens (dec +product_many)) +product_many) +streams_wide +product_many) (matrix-at up)
			rows +streams_wide tokens tokens across (/ +streams_wide +product_rows) from (work-at middle) stride rows to (work-at parts)))
	(run-kernel mix (* tokens +wide) '() gates (work-at parts) from (work-at norm) to (ifn to (work-at one)) apart (ifn apart +wide)))

(defun added (tokens parts)
	(run-kernel add (* tokens +wide) '() from (work-at parts) parts parts middle (work-at middle) to (work-at streams)))

(defun told-many (tokens parts given kept)
	;the same of many tokens, so many at a time: what their keys and queries are to each other, for all of them at once, and
	;then by turns three products each, on what is kept. There is room for it after what it is given
	(defq turns (/ (+ tokens (dec +delta_some)) +delta_some) value_heads (/ +heads_wide +head) twice (* 2 +delta_some)
		keys_all (* turns (/ +keys_wide +head)) heads_all (* turns value_heads) at (+ given (* tokens +delta_rows parts))
		blocks (# (* (/ %0 +product_few) (/ %1 +product_rows) +product_few +product_rows))
		rooms (map (lambda ((name size)) (defq was at) (setq at (+ at size)) (list name was))
			(list (list 'meets (* keys_all +delta_some twice)) (list 'gates (* heads_all +delta_some 4)) (list 'near (* heads_all +delta_some twice))
				(list 'solved (* heads_all +delta_some +delta_some)) (list 'asked (* +heads_wide twice)) (list 'change (* +heads_wide +delta_some))
				(list 'heads +kept_delta)))
		shared (cat (list (list 'tokens tokens) (list 'units (work-at unit))) rooms) heads (second (last rooms)))
	(run-kernel keep +kept_delta '() back 0 from kept to heads)
	(run-kernel delta_meet (blocks (* keys_all +delta_some) twice) shared)
	(run-kernel delta_gates heads_all shared from given parts parts rate (weight-at :rate) lean (weight-at :lean))
	(run-kernel delta_near (* heads_all +delta_some) shared)
	(run-kernel delta_solve (* heads_all +delta_some) shared)
	(each! (lambda ()
			(defq turn (!))
			(run-kernel delta_ask (blocks +heads_wide twice) shared turn turn)
			(run-kernel delta_add (blocks +heads_wide +delta_some) shared turn turn values (work-at conv))
			(run-kernel delta_give (blocks +heads_wide (+ +delta_some +head)) shared turn turn to (work-at delta))) '() 0 turns)
	(run-kernel keep +kept_delta '() back 1 from heads to kept))

(defun told-linear (tokens parts given kept)
	;what a linear attention takes of some tokens, and what it keeps of them. What it is given is at given
	(run-kernel conv +streams_wide '() tokens tokens from given parts parts taps (weight-at :taps) kept kept to (work-at conv))
	(run-kernel unit (* tokens +heads_wide) '() from (work-at conv) to (work-at unit))
	(if (< tokens +delta_least)
		(run-kernel delta +heads_wide '() tokens tokens from given parts parts values (work-at conv) units (work-at unit)
			rate (weight-at :rate) lean (weight-at :lean) kept (+ kept +kept_back) to (work-at delta))
		(told-many tokens parts given (+ kept +kept_back))))

(defun half-linear (tokens kept given told)
	;a linear attention
	(mixed tokens :much_1 :down_1 :up_1 +mix_rows)
	;what it has of the layer before is what the drafter is told of that one
	(if told (run-kernel mix (* tokens +wide) '() gates (work-at parts) from (work-at norm) to (+ (work-at told) (* told +wide)) apart +draft_wide))
	(defq parts (multiplied tokens :attend +delta_rows +wide (work-at one) +wide given))
	(told-linear tokens parts given kept)
	(run-kernel gated (* tokens +heads_wide) '() from (work-at delta) much (weight-at :gated_much) rows given parts parts to (work-at gated))
	(added tokens (multiplied tokens :answer +wide +heads_wide (work-at gated) +heads_wide (work-at parts))))

(defun half-full (tokens past kept)
	;a full attention, of all that is kept and these
	(defq all (align (+ past tokens) 4) asks (* tokens +full_heads) parts (/ (+ all (dec +part)) +part) values (+ kept (* most +full_keys_wide))
		singles (+ values (* most +full_keys_wide)) keys (+ singles (* most +index_head)) whole (/ past +index_group) groups (/ (+ past tokens) +index_group)
		;with no more than the index would pick there is nothing to ask it
		picking (> groups index_picks))
	;the places that are looked at, each of a token: those of the groups picked, and of the one that is not whole yet
	(if picking (setq all (* (inc index_picks) +index_group) parts (/ (+ all (dec +part)) +part)))
	(mixed tokens :much_1 :down_1 :up_1 +mix_rows)
	(whole tokens :attend +full_rows (work-at one) +wide (work-at rows))
	(run-kernel heads (* tokens (+ +full_heads +full_keys +full_keys) +full_head) '() from (work-at rows) ask_much (weight-at :ask_much)
		key_much (weight-at :key_much) past past keys kept values values to (work-at asks))
	(run-kernel index_ask (* tokens +index_wide) '() from (work-at rows) ask_much (weight-at :index_ask) past past kept singles to (work-at index))
	(if (> groups whole)
		(run-kernel index_keys (* (- groups whole) +index_head) '() key_much (weight-at :index_key) first whole kept singles keys keys))
	(when picking
		(run-kernel index_scores (* tokens groups) '() from (work-at index) past past groups groups keys keys to groups_at)
		(defq cuts (/ (+ groups (dec +part)) +part))
		(run-kernel index_more (* tokens groups cuts) '() from groups_at groups groups parts cuts to more_at)
		(run-kernel index_picks (* tokens groups) '() from groups_at more more_at parts cuts groups groups picks index_picks to picks_at))
	(defq looked (list (list 'past past) (list 'picks picks_at) (list 'picks_most (if picking index_picks 0))))
	(cond
		;of a few tokens each query by itself, in so many parts that none is waited for
		((< tokens +product_least)
			(run-kernel scores (* asks all) looked from (work-at asks) kept all keys kept to scores_at)
			(run-kernel tops (* asks parts) '() from scores_at kept all parts parts to tops_at)
			(run-kernel values (* asks +full_out parts) looked from scores_at tops tops_at kept all parts parts values values to values_at))
		;and of many the queries of a token that share a key as the one product, as they look at the same places
		(:t (defq keys_at (* tokens +full_keys) across (/ (+ all (dec +product_rows)) +product_rows) most_at (+ tops_at (* asks parts)))
			(run-kernel scores_many (* keys_at across +product_few +product_rows) looked across across from (work-at asks) kept all keys kept to scores_at)
			(run-kernel tops_many (* asks parts) looked from scores_at kept all parts parts to tops_at)
			(run-kernel tops asks '() from tops_at kept parts to most_at)
			(run-kernel values_many (* keys_at (/ (+ +full_out (dec +product_rows)) +product_rows) +product_few +product_rows) looked
				from scores_at tops most_at kept all values values to values_at)
			(setq parts 1)))
	(run-kernel found (* tokens +heads_wide) '() from values_at parts parts rows (work-at rows) to (work-at found))
	(added tokens (multiplied tokens :answer +wide +heads_wide (work-at found) +heads_wide (work-at parts))))

(defun half-experts (tokens)
	(mixed tokens :much_2 :down_2 :up_2 +mix_rows)
	(whole tokens :choose +choose_rows (work-at one) +wide (work-at rows))
	(run-kernel pick (* tokens +experts) '() from (work-at rows) to (work-at picks))
	(run-kernel pick_shares (* tokens +picked) '() picks (work-at picks))
	(cond
		;of fewer tokens too few of the experts they want are the same
		((<= +experts_few_least tokens (dec +product_least))
			(run-kernel experts_few (* tokens +picked 2 +expert (/ +wide +row_part) +product_few) (cat (matrix-at :gate "gate_") (matrix-at :through "up_"))
				from (work-at one) tokens tokens picks (work-at picks) to (work-at parts))
			(run-kernel middle (* tokens +taken +expert) '() from (work-at parts) parts (/ +wide +row_part) tokens tokens picks (work-at picks)
				rows (work-at rows) few 1 to (work-at taken))
			(run-kernel down_few (* tokens +taken +wide +product_few) (cat (matrix-at :back) (matrix-at :shared_back "shared_"))
				from (work-at taken) tokens tokens picks (work-at picks) to (work-at parts))
			(added tokens +taken))
		((< tokens +crowd_least)
			(run-kernel experts (* tokens +picked 2 +expert +gate_parts) (cat (matrix-at :gate "gate_") (matrix-at :through "up_"))
				from (work-at one) picks (work-at picks) to (work-at parts))
			(run-kernel middle (* tokens +taken +expert) '() from (work-at parts) parts +gate_parts picks (work-at picks) rows (work-at rows) to (work-at taken))
			(run-kernel down (* tokens +wide +taken_parts) (cat (matrix-at :back) (matrix-at :shared_back "shared_"))
				from (work-at taken) picks (work-at picks) to (work-at parts))
			(added tokens +taken_parts))
		(:t (defq wants (* tokens +picked) filed (list (list 'crowd crowd_at) (list 'wants wants) (list 'picks (work-at picks))))
			(run-kernel crowd_count (* (/ (+ tokens (dec +crowd_slice)) +crowd_slice) +experts) filed)
			(run-kernel crowd_all (+ +experts +crowd_blocks) filed)
			(run-kernel crowd_start +experts filed)
			(run-kernel crowd_file wants filed)
			(run-kernel crowd_rows (* wants (/ +wide +run)) filed from (work-at one) to (+ (work-at parts) (* wants 2 +expert)))
			(run-kernel experts_many (* +crowd_blocks 2 +expert +product_many) (cat filed (matrix-at :gate "gate_") (matrix-at :through "up_"))
				from (+ (work-at parts) (* wants 2 +expert)) to (work-at parts))
			(run-kernel middle (* tokens +taken +expert) '() from (work-at parts) parts 1 picks (work-at picks) rows (work-at rows)
				wants wants where (+ crowd_at +crowd_where) to (work-at taken))
			(run-kernel down_many (* (+ +crowd_blocks (/ (+ tokens (dec +product_many)) +product_many)) +wide +product_many)
				(cat filed (matrix-at :back) (matrix-at :shared_back "shared_")) from (work-at taken) to (work-at parts))
			(added tokens +taken))))

(defun pieces-added (tokens kept)
	(run-kernel piece_add +streams_wide '() tokens tokens from (work-at piece) plain (work-at plain) taps (weight-at :piece_taps)
		kept kept to (work-at streams)))

(defun pieces-told (tokens kept)
	;the pieces of text round each token, which are in the words' place already
	(whole tokens :piece +piece_rows (work-at words) +wide (work-at rows))
	(sized tokens (work-at rows) +piece_rows :piece_key (work-at with))
	(sized tokens (work-at streams) +streams_wide :piece_ask (work-at norm))
	(run-kernel agree (* tokens +parts_most) '() from (work-at with) with (work-at norm) to (work-at squares))
	(run-kernel piece (* tokens +streams_wide) '() from (work-at squares) rows (work-at rows) to (work-at plain))
	(sized tokens (work-at plain) +streams_wide :piece_said (work-at piece))
	(pieces-added tokens kept))

(defun best-sizes (count once)
	; (best-sizes num num) -> (num ...)
	;how many lists are made of so many numbers, the first time of so many each, and then of those lists, till it is the one
	(defq out (list (setq count (/ (+ count (dec once)) once))))
	(while (> count 1) (push out (setq count (/ (+ count (dec +best_lists)) +best_lists))))
	out)

(defun best-by (rows from count to least apart)
	;the most of each row in order, in lists one after another, and where the last of those is, one a row
	(defq lists 0)
	(each (lambda (made)
			(run-kernel blank (* rows made +best_two) '() to to)
			(run-kernel best (* rows count) '() from from count count lists lists made made to to least least apart apart)
			(setq from to to (+ to (* rows made +best_two)) count (* made +best) lists 1 least -1)) (best-sizes count +part))
	from)

(defun best-of (rows all from to)
	;the most likely of so many tokens, the first there are, for so many rows of how much each is, and where they are. The most of each part is
	;looked at first: a number less than the last of the best of those is not one of the best of all, which is nearly all
	(defq parts (/ all +part) heads_at to)
	(run-kernel tops (* rows parts) '() from from kept all parts parts to heads_at)
	(setq to (+ to (* rows parts)))
	(defq least (best-by rows heads_at parts to -1 0))
	(best-by rows from all (+ least (* rows +best_two)) least +best_two))

(defq +best_first (best-sizes (/ +tokens_all +part) +part) +best_then (best-sizes +tokens_all +part)
	;how many numbers of a row all that is, and how far into it, for each row, the last list is
	+best_all (+ (/ +tokens_all +part) (* +best_two (+ (reduce (const +) +best_first) (reduce (const +) +best_then)))))

(defun guess-key (count many among)
	;what the list of the kernels of a guess is kept by
	(+ (* (+ (* count +draft_most) many) +tokens_all) (dec among)))

(defun halves-by (tokens key first_row rows wide from stride to)
	; (halves-by tokens key first_row rows wide from stride to)
	;some of the rows of a matrix of halves by the numbers of each token, each answer whole
	(defq parts (/ wide +row_part))
	(run-kernel halves (* (/ (+ tokens (dec +product_few)) +product_few) rows parts +product_few) '() matrix (+ (weight-at key) (/ (* first_row wide) 2))
		across (/ rows +product_rows) cuts parts rows rows tokens tokens from from stride stride to (work-at parts))
	(run-kernel gather (* tokens rows) '() from (work-at parts) parts parts to to))

(defun draft-sized (tokens key from to)
	;each token's numbers brought to the one size
	(run-kernel squares (* tokens +size_parts) '() from from to (work-at squares))
	(run-kernel norm (/ (* tokens +wide) +run) '() from from stride +wide wide +wide plus 0f squares (work-at squares) much (weight-at key) to to))

(defun draft-key (layer what)
	(sym (str ":" what "_" layer)))

(defun draft-told (tokens past)
	;what the big model was at after some of its layers, as the drafter keeps it of each token
	(halves-by tokens :joined 0 +wide +draft_wide (work-at told) +draft_wide (work-at one))
	(draft-sized tokens :joined_much (work-at one) (work-at norm))
	(each! (lambda ()
			(defq keys (* (!) most 2 +draft_keys_wide))
			(halves-by tokens (draft-key (!) "attend") +draft_key (- +draft_rows +draft_key) +wide (work-at norm) +wide (work-at rows))
			(run-kernel draft_heads (* tokens 2 +draft_keys_wide) '() from (work-at rows) key_much (weight-at (draft-key (!) "key_much"))
				past past keys keys values (+ keys (* most +draft_keys_wide)) to (work-at asks)))
		'() 0 +draft_layers))

(defun draft-layer (tokens past layer)
	;a layer of the drafter: a full attention and then a gate, each between two convolutions
	(defq key (# (draft-key layer %0)) keys (* layer most 2 +draft_keys_wide) values (+ keys (* most +draft_keys_wide))
		first_one (max 0 (- past +draft_back)) all (- (+ past tokens) first_one) parts (/ (+ all (dec +part)) +part) asks (* tokens +draft_heads)
		round_it (lambda (much conv base inside)
			(draft-sized tokens (key much) (work-at streams) (work-at norm))
			(halves-by tokens (key conv) 0 +draft_sides +wide (work-at norm) +wide (work-at unit))
			(run-kernel draft_conv (* tokens +wide) '() from (work-at norm) says (work-at unit) base (weight-at (key base)) to (work-at one))
			(inside)
			(run-kernel draft_conv (* tokens +wide) '() from (work-at one) says (work-at unit) base (weight-at (key base)) side 1
				rest (work-at streams) to (work-at streams))))
	(round_it "much" "conv" "base" (lambda ()
		(halves-by tokens (key "attend") 0 +draft_rows +wide (work-at one) +wide (work-at rows))
		(run-kernel draft_heads (* tokens +draft_rows) '() from (work-at rows) asks +draft_heads ask_much (weight-at (key "ask_much"))
			key_much (weight-at (key "key_much")) past past keys keys values values to (work-at asks))
		(run-kernel draft_scores (* asks all) '() from (work-at asks) kept all first first_one past past keys keys to scores_at)
		(run-kernel tops (* asks parts) '() from scores_at kept all parts parts to tops_at)
		(run-kernel draft_values (* asks +draft_out parts) '() from scores_at tops tops_at kept all first first_one parts parts values values to values_at)
		(run-kernel draft_found (* tokens +wide) '() from values_at parts parts to (work-at found))
		(halves-by tokens (key "answer") 0 +wide +wide (work-at found) +wide (work-at one))))
	(round_it "gate_much" "gate_conv" "gate_base" (lambda ()
		(defq parts (/ +wide +row_part))
		(run-kernel halves (* (/ (+ tokens (dec +product_few)) +product_few) 2 +draft_gate parts +product_few) '() matrix (weight-at (key "gate")) rows (* 2 +draft_gate)
			across (/ (* 2 +draft_gate) +product_rows) cuts parts tokens tokens from (work-at one) to (work-at parts))
		(run-kernel draft_gate (* tokens +draft_gate) '() from (work-at parts) parts parts to (work-at conv))
		(halves-by tokens (key "back") 0 +wide +draft_gate (work-at conv) +draft_gate (work-at one)))))

(defun draft-tensors ()
	; (draft-tensors) -> ((key name ...) ...)
	(reduce! (lambda (out &ignore)
			(defq head (cat "layers." (str (!)) ".") layer (!))
			(each (lambda ((key &rest names)) (push out (cat (list (draft-key layer key)) (map (# (cat head %0 ".weight")) names))))
				'(("much" "input_layernorm") ("conv" "attention_conv.kernel_projection") ("attend" "self_attn.q_proj" "self_attn.k_proj" "self_attn.v_proj")
					("ask_much" "self_attn.q_norm") ("key_much" "self_attn.k_norm") ("answer" "self_attn.o_proj")
					("gate_much" "post_attention_layernorm") ("gate_conv" "mlp_conv.kernel_projection") ("gate" "mlp.gate_proj" "mlp.up_proj") ("back" "mlp.down_proj")))
			(push out (list (draft-key layer "base") (cat head "attention_conv.base_kernel")) (list (draft-key layer "gate_base") (cat head "mlp_conv.base_kernel"))))
		'() (list '(:joined "fc.weight") '(:joined_much "hidden_norm.weight") '(:end_much "norm.weight") '(:places "candidate_selector.hidden_projection.weight")
			'(:before "candidate_selector.predecessor_codebook") '(:after "candidate_selector.successor_codebook")) 0 +draft_layers))

;what a drafter is to be for these kernels, and its big model, as its config.json says it
(defq +draft_shape ''(:hidden_size 2048 :num_hidden_layers 5 :vocab_size 248320 :num_attention_heads 16 :num_key_value_heads 2 :head_dim 128
	:intermediate_size 6144 :block_size 8 :sliding_window 2048 :rope_theta 10000000)
	+draft_shape_own ''(:target_layer_ids (19 23 27 31 35) :mask_token_id 248077 :conv_kernel_size 2 :conv_group_size 16 :selector_rank 256 :selector_top_k 16))

(defun drafter-right (folder)
	; (drafter-right path) -> :nil | path
	;the folder of a drafter, if there is one there that these kernels can run
	(defq config (load (cat folder "/config.json")) all (if config (json-to-tre config))
		own (if all (pfind all :dflash_config)))
	(and own (every (lambda ((shape has)) (every (lambda ((key val)) (eql (str (pfind has key)) (str val))) (partition shape 2)))
			(list (list +draft_shape all) (list +draft_shape_own own))) folder))

;what a model is to be for these kernels, as its config.json says it
(defq +model_shape ''(:hidden_size 2048 :num_hidden_layers 40 :vocab_size 248320 :hc_count 4 :hc_lowrank 256
	:full_attention_interval 4 :num_attention_heads 16 :num_key_value_heads 2 :head_dim 256 :linear_num_key_heads 16
	:linear_num_value_heads 32 :linear_key_head_dim 128 :linear_value_head_dim 128 :linear_conv_kernel_dim 4 :num_experts 256
	:num_experts_per_tok 8 :moe_intermediate_size 512 :shared_expert_intermediate_size 512 :ngram_size 3 :heads_per_ngram 8
	:indexer_n_heads 4 :indexer_kv_heads 1 :indexer_head_dim 128 :indexer_budget 2048 :indexer_compress_ratio 4))

(defun model-wrong (config)
	; (model-wrong str) -> :nil | str
	;why a model can not be run by these, from the text of its config.json
	(defq all (ifn (json-to-tre config) (pmap)) has (ifn (pfind all :text_config) all) bytes (ifn (pfind all :quantization) (pmap)))
	(or (some (lambda ((key val)) (if (nql (pfind has key) val) (str "its " (rest key) " is " (pfind has key) " and not " val))) (partition +model_shape 2))
		(if (nql (str (list (pfind bytes :bits) (pfind bytes :group_size))) "(8 64)") "its weights are not of 8 bits in groups of 64")))

(defun language-taken ()
	; (language-taken) -> :nil | :t
	;has another process of this machine a model on the GPU: there is not the memory for two, and the whole machine would
	;stand still for want of it. Who has one is noted
	(defq who (if (pii-fstat +language_note) (str-to-num (trim (load +language_note)))))
	(and who (/= who (pii-pid)) (pii-alive who) :t))

(defclass Language (folder &optional most drafter) :nil
	; (Language path [num path]) -> language
	;a model, by the folder its weights are in, that keeps so many tokens of a talk at the most, and the folder of a small
	;one that guesses for it, else one in a folder draft/ of its own or beside it
	(if (defq wrong (model-wrong (ifn (load (cat folder "/config.json")) "{}"))) (throw "Not a model that can be run !" wrong))
	(unless (and (/= (gpu-format) +gpu_code_none) (host-new? +host_can_gpu_batch)) (throw "No GPU that can run a model !" folder))
	(def this :most (align (ifn most 8192) +part) :tensors (weights-open folder) :table :nil :table_halves :nil
		:programs (map (const shader-load) +kernel_files) :drafter (some (const drafter-right) (cat (if drafter (list drafter) '()) (list (cat folder "/draft") (cat folder "/../draft")))) :draft_weights :nil :draft_state :nil :best_had :nil :rows 1 :undoing :nil :guess_lists :nil :layers (list) :kept (fill (list) +layers 0) :lists (Fmap)
		:ends :nil :work :nil :state :nil :pieces :nil :by_it :nil :next_at :nil :next_halves :nil :guessed :nil :among :nil :undo_next :nil :undoing (list))
	(def this :kernels (map (const shader-gpu-kernel) (get :programs this)))
	;where each thing worked on is, for the most tokens at once, and after them what a full attention works on: how much
	;each place is for each query, the most of each part of those, what the index has of each group, how many are more, what
	;it picked, and what was found
	(defq at 0 many (* +tokens_most +full_heads) places (* (inc +index_picks) +index_group) parts (/ (+ places (dec +part)) +part) groups (/ (get :most this) +index_group))
	(def this :index_picks +index_picks
		:places (map (lambda (size) (defq was at) (setq at (+ at (* size +tokens_most))) was) +work_sizes))
	(each (lambda (key size)
			(def this key at)
			(setq at (+ at size)))
		'(:scores_at :tops_at :groups_at :more_at :picks_at :values_at :crowd_at :best_at :undo_at :work_size)
		;the parts of all the tokens there are, as they are added up, for each place of a guess, and the most of each part of
		;those, go in the first too
		(list (max (* many places) (* +draft_most +tokens_all +parts_all)) (* many (inc parts)) (* +tokens_most groups) (* +tokens_most groups (/ (+ groups (dec +part)) +part)) (* +tokens_most +index_picks) (* many +full_out parts) +crowd_size
			;the lists of the most likely, each of so many lists
			(* +draft_most +best_all)
			;and what each linear attention was given for a guess, to be given again as much of it as was right
			(if (get :drafter this) (* +layers +draft_most +delta_rows +parts_all) 0) 0))

	(defmethod :load (&optional said)
		; (. language :load [lambda]) -> language
		;the weights put on the GPU, a layer at a time, (said layer layers) told of each, and the room it works in
		(raise :tensors :most :layers :kept)
		(if (language-taken) (throw "Another ChrysaLisp of this machine has a model in memory !" +language_note))
		(save (str (pii-pid)) +language_note)
		(defq at 0)
		;what the linear attentions keep is first, all together, as that is what is put by, (:put_by)
		(each (lambda (full)
				(each! (lambda ()
						(when (eql (full? (!)) full)
							(elem-set kept (!) at)
							(setq at (+ at (if full (* most (+ +full_keys_wide +full_keys_wide +index_head (/ +index_head +index_group)))
								(+ +kept_back +kept_delta (if (= (!) +piece_layer) +kept_piece 0)))))))
					'() 0 +layers)
				(unless full (def this :put_size at))) '(:nil :t))
		(each! (lambda ()
				(push layers (weights-load (weights-laid tensors (layer-tensors (!)))))
				(if said (said (!) +layers)))
			'() 0 +layers)
		(def this :ends (weights-load (weights-laid tensors +end_tensors)) :state_size at :state (gpu-buffer (* +int_size at))
			:work (gpu-buffer (* +int_size (get :work_size this))) :by_it (gpu-buffer (* +int_size (inc +put_most) (get :put_size this)))
			:pieces (gpu-buffer (* +tokens_most +pieces (+ +piece_bytes (* 2 +piece_halves)))))
		(each (lambda (name key)
				(bind '(file at length) (. tensors :find (cat "language_model.model.layers.1.ple.ple_embedding." name)))
				(stream-seek (defq stream (file-stream file)) at +from_start)
				(defq said (read-blk stream length))
				(def this key (map! (# (get-long said (* (!) +long_size))) '() 0 (/ length +long_size))))
			'("layer_multipliers" "ngram_heads_vocab_sizes" "ngram_heads_offsets") '(:by :over :first_row))
		(. this :piece_places)
		(raise :drafter)
		(when drafter
			(def this :draft_weights (weights-load (weights-laid (weights-open drafter) (draft-tensors))) :draft_state (gpu-buffer (* +int_size +draft_layers most 2 +draft_keys_wide))))
		(. this :forget))

	(defmethod :close ()
		; (. language :close)
		;all of it on the GPU let go of, what there is of it if it was not all there
		(raise :layers :ends)
		(each (lambda ((weights &)) (gpu-buffer-free weights)) (cat layers (if ends (list ends) '()) (if (get :draft_weights this) (list (get :draft_weights this)) '())))
		(each (# (if (defq room (get %0 this)) (gpu-buffer-free room))) '(:work :state :pieces :by_it :draft_state))
		(each (const gpu-kernel-free) (get :kernels this))
		(unless (language-taken) (pii-remove +language_note))
		(def this :layers (list) :ends :nil :work :nil :state :nil :pieces :nil :by_it :nil :draft_weights :nil :draft_state :nil :kernels (list) :table :nil :table_halves :nil))

	(defmethod :forget ()
		; (. language :forget) -> language
		;as it is before the first token of a talk
		(. this :undo)
		(raise :state :state_size)
		(defq none (str-alloc (* 1024 1024)) at 0 size (* state_size +int_size))
		(while (< at size)
			(gpu-write state at (slice none 0 (min (length none) (- size at))))
			(setq at (+ at (length none))))
		(def this :count 0 :before (list +token_end +token_end))
		this)

	(defmethod :piece_rows (ids)
		; (. language :piece_rows (num ...)) -> (num ...)
		;the rows of the table of pieces that are of each token and those before it, a piece not going over an end
		(raise :by :over :first_row :before)
		(defq out (list))
		(each (lambda (id)
				(bind '(second_id third_id) before)
				(if (= second_id +token_end) (setq third_id +token_end))
				(defq two (logxor (* id (first by)) (* second_id (second by))) three (logxor two (* third_id (third by))))
				(each (lambda (size first_of)
						(defq row (% (if (< (!) +pieces_two) two three) size))
						(push out (+ first_of (if (< row 0) (+ row size) row)))) over first_row)
				(setq before (list id second_id))) ids)
		(def this :before before)
		out)

	(defmethod :piece_places ()
		; (. language :piece_places) -> language
		;where each part of the table of pieces is, (file at stream), and the scales and the biases of all its rows, which are
		;kept: they are 4 bytes each, in two places of their own, and were two of the three times the disk is gone to for a row
		(raise :tensors)
		(defq streams (Fmap))
		(bind '(table scales biases) (map (lambda (name)
			(defq parts (list))
			(while (defq where (. tensors :find (cat "language_model.model.layers.1.ple.ple_embedding.ngram_embedding.shards." (str (length parts)) name)))
				(bind '(file at size) where)
				(unless (defq stream (. streams :find file)) (. streams :insert file (setq stream (file-stream file))))
				(push parts (cond
					((eql name ".weight") (list file at stream))
					(:t (stream-seek stream at +from_start)
						(task-slice)
						(read-blk stream size)))))
			parts) '(".weight" ".scales" ".biases")))
		(def this :table table :table_halves (list scales biases))
		this)

	(defmethod :pieces_ahead (rows)
		; (. language :pieces_ahead (num ...)) -> language
		;the disk told of those rows of the table, which it then brings side by side
		(raise :table)
		(defq ahead (Lmap))
		(each (lambda (row)
			(bind '(file at &ignore) (elem-get table (/ row +piece_shard)))
			(push (ifn (. ahead :find file) (progn (. ahead :insert file (nums)) (. ahead :find file)))
				(+ at (* (% row +piece_shard) +piece_bytes)) +piece_read)) rows)
		(. ahead :each (const pii-ahead))
		this)

	(defmethod :read_pieces (rows)
		; (. language :read_pieces (num ...)) -> language
		;those rows of the table put where the kernels have them: all their bytes, then the scales and then the biases
		(raise :table :table_halves)
		(. this :pieces_ahead rows)
		(gpu-write (get :pieces this) 0 (apply (const cat) (cat
			(map (lambda (row)
				(bind '(& at stream) (elem-get table (/ row +piece_shard)))
				(stream-seek stream (+ at (* (% row +piece_shard) +piece_bytes)) +from_start)
				;a file is not waited for by the rest of the node
				(if (= (% (!) (* 8 +pieces)) 0) (task-slice))
				(read-blk stream +piece_bytes)) rows)
			(reduce (lambda (out halves)
				(each (lambda (row) (defq at (* (% row +piece_shard) +piece_halves)) (push out (slice (elem-get halves (/ row +piece_shard)) at (+ at +piece_halves)))) rows)
				out) table_halves (list)))))
		this)

	(defmethod :halves (tokens &optional each_half)
		; (. language :halves num [lambda]) -> (str ...)
		;the kernels of a go of so many tokens: what begins it, two halves for each layer, and what ends it. (each_half half)
		;is given each as it is made
		(raise :programs :kernels :places :most :scores_at :tops_at :groups_at :more_at :picks_at :values_at :crowd_at :best_at :undo_at :index_picks
			:count :layers :ends :kept :work :state :pieces :lists :drafter :draft_weights :draft_state)
		;all but the full attentions is the same wherever the talk is
		(bind '(weights tensors_at) ends)
		(defq same (. lists :find tokens) halves (list) out :nil buffers (list weights work state) end_weights weights end_tensors tensors_at
			;of a few it is asked what is next of each, as they may be a guess, and what is given to the linear attentions is kept
			guess (and drafter (<= tokens +draft_most)) rows (if guess tokens 1)
			keep (lambda (fixed part) (push halves (if (and same fixed) (elem-get same (length halves))
				(setq out (list)) (part) (apply (const cat) out))) (if each_half (each_half (last halves)))))
		(keep :t (lambda ()
			(run-kernel rows (* tokens +streams_wide) (matrix-at :words) ids (work-at ids) copies +streams to (work-at streams))))
		(each (lambda ((weights tensors_at) kept)
				(defq layer (!) buffers (list weights work state) told (if drafter (find (dec layer) +told_after)))
				(keep (not (full? layer)) (lambda ()
					(when (= layer +piece_layer)
						;nothing before this asks for the pieces, which may still be on their way till now, (:hear)
						(defq many (* tokens +pieces) halves_at (/ (* many +piece_bytes) +int_size))
						(setq buffers (list pieces work state))
						(run-kernel rows (* tokens +wide) '() groups 2 scales halves_at biases (+ halves_at many) to (work-at words))
						(setq buffers (list weights work state))
						(pieces-told tokens (+ kept +kept_back +kept_delta)))
					(if (full? layer) (half-full tokens count kept)
						(half-linear tokens kept (if guess (+ undo_at (* layer +draft_most +delta_rows +parts_all)) (work-at parts)) told))))
				(keep :t (lambda () (half-experts tokens)))) layers kept)
		(setq buffers (list weights work state))
		(keep :t (lambda ()
			(mixed tokens :much_1 :down_1 :up_1 +mix (work-at one) +wide)
			;only of the last is it asked what is next, or of each of a guess
			(likely-all rows +tokens_all (+ (work-at one) (* (- tokens rows) +wide)) (work-at parts))
			(best-of rows +tokens_all (work-at parts) best_at)))
		(when drafter
			(bind '(weights tensors_at) draft_weights)
			(setq buffers (list weights work draft_state))
			(keep :nil (lambda () (draft-told tokens count))))
		(unless same (. lists :insert tokens halves))
		halves)

	(defmethod :next_made (tokens)
		; (. language :next_made num) -> language
		;the kernels of the next go, if it is of so many tokens, made before they are wanted, while the GPU is busy
		(def this :next_halves (. this :halves tokens) :next_at (list (get :count this) tokens))
		this)

	(defmethod :next_list (tokens)
		; (. language :next_list num) -> (str ...)
		;the kernels of this go, which may be made already
		(if (eql (str (get :next_at this)) (str (list (get :count this) tokens))) (get :next_halves this) (. this :halves tokens)))

	(defmethod :hear (ids &optional stop? look)
		; (. language :hear (num ...) [lambda lambda]) -> num
		;tokens taken, how many of them, all but if (stop?) is given and says so. (:likely) is then what would be next.
		;(look half) is called after each half of a layer if it is given
		(raise :work)
		(defq from 0 before (list) places (get :places this) going :t best_ticket :nil
			over (# (when (nempty? %0) (unless best_ticket (gpu-wait (last %0))) (each (const gpu-take) %0))))
		(. this :undo)
		(while (and going (< from (length ids)))
			(defq some_ids (slice ids from (min (length ids) (+ from +tokens_most))) tokens (length some_ids))
			(gpu-write work (* +int_size (work-at ids)) (apply (const floats) (map (const n2f) some_ids)))
			;the pieces are read from the file while the GPU is at the tokens before these, or at the least at the layers before the
			;one that asks for them, what it is given first
			(defq tickets (list) piece_rows (. this :piece_rows some_ids) give (# (push tickets (gpu-batch (apply (const cat) %0)))
				(if (= (length tickets) 1) (. this :read_pieces piece_rows))))
			(cond
				((and (get :guessed this) (<= tokens +draft_most) (not look))
					;how many it is of was not known till now: the GPU has the first layers, whose kernels are always the same, at
					;once, and those after are made while it is at the ones before them
					(defq lump (list))
					(. this :halves tokens (# (when (= (length (push lump %0)) (case (length tickets) (0 +halves_first) (1 +halves_next) (:t +halves_few))) (give lump) (clear lump))))
					(if (nempty? lump) (give lump)))
				(:t (defq halves (. this :next_list tokens))
					(cond
						(look (. this :read_pieces piece_rows)
							(each (lambda (half) (gpu-take (gpu-wait (gpu-batch half))) (look (!))) halves))
						(:t (give (slice halves 0 +halves_first)) (give (slice halves +halves_first (+ +halves_first +halves_next)))
							(each give (partition (slice halves (+ +halves_first +halves_next) -1) (if (<= tokens +draft_most) (* 4 +halves_few) +halves_once)))))))
			(def this :count (+ (get :count this) tokens) :rows (if (and (get :drafter this) (<= tokens +draft_most)) tokens 1) :best_had :nil)
			;what the one token after a one is worked out by is the same whatever it is, so it is made while the GPU is at this
			(cond
				((and (get :guessed this) (<= tokens +draft_most))
					;and a guess after this one, for each number of these that may be right
					(defq many (get :guessed this) among (get :among this))
					(def this :guess_lists (reduce! (lambda (made &ignore)
							(defq heard (- (get :count this) (!)))
							(. made :insert (guess-key heard many among) (. this :guess_list many heard among))
							made) '() (Lmap) 0 tokens)))
				((= tokens 1) (. this :next_made 1)))
			(setq from (+ from tokens))
			;what is most likely next is asked for behind the last of it, so that there is the one wait for both
			(if (>= from (length ids)) (setq best_ticket (. this :best_ask)))
			(if (nempty? before) (gpu-wait (last before)))
			(over before)
			(setq before tickets)
			(and stop? (< from (length ids)) (stop?) (setq going :nil)))
		(if best_ticket (def this :best_had (gpu-read-had best_ticket (fill (floats) (* (get :rows this) +best_two) 0f))))
		(over before)
		(. this :undone)
		from)

	(defmethod :best_ask ()
		; (. language :best_ask) -> :nil | ticket
		;the lists of what is most likely next. They are made one after another, and the last of them is the one
		(raise :rows :best_at)
		(gpu-read-ask (get :work this) (* +int_size (+ best_at (* rows (- +best_all +best_two)))) (* +int_size rows +best_two)))

	(defmethod :likely (&optional place)
		; (. language :likely [num]) -> ((much id) ...)
		;the tokens that are the most likely next, the first of them first, no more than so many: after the last it heard, or
		;after that one of a few that it heard at once
		(raise :rows :best_had)
		(unless best_had
			(def this :best_had (setq best_had (gpu-read-had (. this :best_ask) (fill (floats) (* rows +best_two) 0f)))))
		(defq at (* (ifn place (dec rows)) +best_two) least (- (elem-get best_had at) +likely_less) out (list))
		(each! (lambda (much id) (if (>= much least) (push out (list much (n2i id))))) (list (slice best_had at (+ at +best)) (slice best_had (+ at +best) (+ at +best_two))))
		out)

	(defmethod :guess_list (many count among)
		; (. language :guess_list num num num) -> (str str)
		;the kernels of a guess of so many tokens after the next one, when it has heard so many, each one of so many words. The
		;first few of them are by themselves, so that the GPU is at those while it is given the rest
		(raise :programs :kernels :places :most :scores_at :tops_at :values_at :best_at :ends :work :state :draft_weights :draft_state)
		(bind '(weights tensors_at) ends)
		(defq out (list) tokens (inc many) buffers (list weights work draft_state))
		(run-kernel rows (* tokens +wide) (matrix-at :words) ids (work-at ids) to (work-at streams))
		(bind '(weights tensors_at) draft_weights)
		(setq buffers (list weights work draft_state))
		(each! (lambda () (draft-layer tokens count (!))) '() 0 +draft_layers)
		(draft-sized tokens :end_much (work-at streams) (work-at norm))
		(halves-by many :places 0 +draft_rank +wide (+ (work-at norm) +wide) +wide (work-at taken))
		(bind '(weights tensors_at) ends)
		(setq buffers (list weights work draft_state))
		(likely-all many among (+ (work-at norm) +wide) (work-at parts))
		(defq lists_at (best-of many among (work-at parts) best_at))
		(bind '(weights tensors_at) draft_weights)
		(setq buffers (list weights work draft_state))
		(defq pairs_at (+ (work-at picks) +draft_most +draft_most))
		(run-kernel draft_pairs (* many +draft_choice +draft_choice) '() from lists_at places (work-at taken) ids (work-at ids) before (weight-at :before) after (weight-at :after) to pairs_at)
		(run-kernel draft_chain 1 '() from lists_at pairs pairs_at guesses many to (work-at picks))
		(map (# (apply (const cat) %0)) (list (slice out 0 +guess_first) (slice out +guess_first -1))))

	(defmethod :guess (id many &optional least among)
		; (. language :guess num num [float | :nil num]) -> (num ...)
		;what a small model thinks comes after that token, which is the next but is not heard yet, so many of them. They are
		;then heard with it, (:hear), and it is asked what it finds likely after each, (:likely place). Those before the
		;first that is not what it was to be are right, and the rest are taken back, (:only). With a least it is only those that
		;are as likely as that to be right, with all before them, as the small model sees it. With among each is one of so many
		;words, the first there are, a whole number of +part, which takes it less time
		(raise :places :count :before :work)
		(setd among +tokens_all)
		(def this :back_count count :back_before before :guessed many :among among)
		(gpu-write work (* +int_size (work-at ids)) (cat (floats (n2f id)) (fill (floats) many (const (n2f +draft_mask)))))
		(defq tickets (map (const gpu-batch) (ifn (if (defq made (get :guess_lists this)) (. made :find (guess-key count many among))) (. this :guess_list many count among))))
		(defq asked (gpu-read-ask work (* +int_size (work-at picks)) (* +int_size 2 many)) all 1f sure 0)
		;the drafter has nothing to do with the linear attentions, so what is taken back of them, and put by, is while what it
		;guesses is looked at here, and the pieces of it read
		(. this :undo :t)
		;the pieces of the one that will be heard whatever is guessed are asked for meanwhile
		(. this :pieces_ahead (. this :piece_rows (list id)))
		(def this :before before)
		(defq out (gpu-read-had asked (fill (floats) (* 2 many) 0f)))
		(each (const gpu-take) tickets)
		(if least (while (and (< sure many) (>= (setq all (* all (elem-get out (+ many sure)))) least)) (++ sure)) (setq sure many))
		(map! (const n2i) (list out) 0 sure))

	(defmethod :undo (&optional put)
		; (. language :undo [:t | :nil]) -> language
		;the last (:only) given to the GPU, if it is not yet, and with put what the linear attentions keep put by after that, for
		;the next
		(raise :undo_next :undoing)
		(when undo_next
			(push undoing (gpu-batch undo_next))
			(def this :undo_next :nil))
		(when put
			(raise :programs :kernels :by_it :put_size :state :lists)
			(unless (defq all (. lists :find "put by"))
				(defq out (list) buffers (list by_it by_it state))
				(run-kernel keep put_size '() back 0 from 0 to (* +put_most put_size))
				(. lists :insert "put by" (setq all (apply (const cat) out))))
			(push undoing (gpu-batch all)))
		this)

	(defmethod :undone ()
		; (. language :undone) -> language
		;all that over, and let go of
		(. this :undo)
		(raise :undoing)
		(when (nempty? undoing) (gpu-wait (last undoing)) (each (const gpu-take) undoing) (clear undoing))
		this)

	(defmethod :only (ids)
		; (. language :only (num ...)) -> language
		;of those it has heard since (:guess) only these, the first of them, are so: the linear attentions are as they were and
		;are told of these again. All else that is kept is by where each token is, and is written over
		(raise :programs :kernels :places :layers :kept :work :state :by_it :put_size :undo_at :back_count :back_before :lists)
		(defq many (length ids) out (list) buffers (list by_it by_it state) name (str "only " many) all (. lists :find name))
		(unless all
			(run-kernel keep put_size '() back 1 from (* +put_most put_size) to 0)
			(each (lambda ((weights tensors_at) kept)
				(setq buffers (list weights work state))
				(unless (full? (!))
					(if (= (!) +piece_layer) (pieces-added many (+ kept +kept_back +kept_delta)))
					(told-linear many +parts_all (+ undo_at (* (!) +draft_most +delta_rows +parts_all)) kept))) layers kept)
			(. lists :insert name (setq all (apply (const cat) out))))
		;it waits for the next guess, (:undo), or whatever else is next to ask for what they keep
		(. this :undo)
		(def this :undo_next all :best_had :nil :count (+ back_count many) :before (slice (cat (reverse ids) back_before) 0 2))
		this)

	(defmethod :put_by (slot back)
		; (. language :put_by num :nil | :t) -> language
		;what there is of a talk beside the keys and the values of its tokens put by in one of +put_most places, or had
		;back from there. What is fed to it after, (:go_on) has to be told of
		(. this :undo)
		(defq size (get :put_size this) at (* slot size) program (elem-get (get :programs this) +kernel_keep) all (list (get :by_it this) (get :by_it this) (get :state this)))
		(gpu-take (gpu-wait (shader-gpu-dispatch program (elem-get (get :kernels this) +kernel_keep)
			(shader-pack program (list (list 'back (if back 1 0)) (list 'from (if back at 0)) (list 'to (if back 0 at)))) 0 size all)))
		this)

	(defmethod :kept_runs ()
		; (. language :kept_runs) -> ((buffer at length) ...)
		;where all there is of a talk is, in bytes: what the linear attentions have, and of each full one what it has of so
		;many tokens, and the drafter's
		(. this :undo)
		(raise :most :count :state :draft_state)
		(defq out (list (list state 0 (* (get :put_size this) +int_size))))
		(each (lambda (at)
				(when (full? (!))
					(each (lambda (wide many)
							(push out (list state (* at +int_size) (* many wide +int_size)))
							(setq at (+ at (* (if (= many count) most (/ most +index_group)) wide))))
						(list +full_keys_wide +full_keys_wide +index_head +index_head) (list count count count (/ count +index_group))))) (get :kept this))
		(if draft_state
			(each! (lambda () (push out (list draft_state (* (!) most +draft_keys_wide +int_size) (* count +draft_keys_wide +int_size)))) '() 0 (* +draft_layers 2)))
		(filter (# (> (third %0) 0)) out))

	(defmethod :kept_bytes ()
		; (. language :kept_bytes) -> str
		;all that is kept of a talk, so it can be had back another day
		(apply (const cat) (map (lambda ((buffer at length)) (gpu-read buffer at length)) (. this :kept_runs))))

	(defmethod :had_back (ids bytes)
		; (. language :had_back nums str) -> language
		;it is as it was when it had heard just these, and (:kept_bytes) was had of it
		(. this :go_on ids)
		(defq from 0)
		(each (lambda ((buffer at length))
				(gpu-write buffer at (slice bytes from (+ from length)))
				(setq from (+ from length))) (. this :kept_runs))
		this)

	(defmethod :go_on (ids)
		; (. language :go_on nums) -> language
		;it is as it was when it had heard just these
		(def this :count (length ids) :before (slice (cat (nums +token_end +token_end) ids) -1 -3))
		this))

;module
(export-symbols '(layer-tensors language-taken model-wrong +model_shape +end_tensors +kernel_files +put_most))
(export-classes '(Language))
(env-pop)
