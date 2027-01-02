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
		crowd_count crowd_start crowd_file experts_many down_many roots values_many))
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
	"lib/language/shaders/roots.shader" "lib/language/shaders/values_many.shader"))

(defq
	;the layers, every so many of which has a full attention, and the one that is told of the pieces of text
	+layers 40 +full_every 4 +piece_layer 1
	;how many tokens there are, and the one that ends a text, which is what is before the first
	+tokens_all 248320 +likely_parts (/ +tokens_all +part) +parts_all (/ +wide +row_part) +token_end 248044
	;the table of pieces: the rows each of its tensors has, and the bytes of a row and those of its scales. A token
	;has so many, the first of them of two tokens
	+piece_shard 1250028 +piece_bytes 128 +piece_halves 4 +pieces 16 +pieces_two 8
	;what a file stream reads for one asked for less than its buffer, fstream_buf_size of class/fstream/class.inc. As much as
	;that or more goes to the host as it is, with no copy made
	+piece_read 4096
	;what is given to the GPU at once of a prompt, halves of layers, so that the GUI has its turns
	+halves_once 4
	;with fewer tokens than this at once a matrix is done a few tokens at a time, as a product is of 32 at the least
	+product_least 33
	;and with fewer than this so few want the same expert that it is no use to file them by it
	+crowd_least 96
	;where it is noted who has a model in memory, how many talks are put by, and what is so much less likely than the most is not thought of
	+language_note "/tmp/chrysalisp_language" +put_most 6 +likely_less 12f +likely_most 20)

;what is being worked on, each so many numbers for a token, one after another
(enums +work 0
	(enum ids streams squares norm middle one rows conv unit delta gated picks taken asks index found with words piece plain roots parts))
(defq +work_sizes ''(1 8192 32 8192 260 2048 10240 8192 4096 4096 4096 16 4608 4096 512 4096 8192 2048 8192 8192 4 65536)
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

(defun multiplied (tokens key rows wide from stride to)
	; (multiplied tokens key rows wide from stride to) -> num
	;a matrix, of that many rows and so wide, by the numbers of each token, and how many parts each answer is in, that are
	;to be added up by who wants it
	(defq cuts (/ wide +wide) parts (/ wide +row_part) across (/ (+ rows (dec +product_rows)) +product_rows))
	(cond
		((< tokens +product_least)
			(run-kernel linear (* (/ (+ tokens (dec +row_tokens)) +row_tokens) rows parts) (matrix-at key) groups (/ wide +group)
				rows rows tokens tokens from from stride stride to to)
			parts)
		(:t (run-kernel product (* (/ (+ tokens (dec +product_lines)) +product_lines) across cuts +product_size) (matrix-at key)
				rows rows tokens tokens across across cuts cuts from from stride stride to to)
			cuts)))

(defun sized (tokens from stride much to)
	;the streams of each token brought to the one size
	(run-kernel squares (* tokens +parts_most) '() from from stride stride to (work-at squares))
	(run-kernel roots (* tokens +streams) '() from (work-at squares) to (work-at roots))
	(run-kernel norm (/ (* tokens +streams_wide) +run) '() from from stride stride roots (work-at roots) much (weight-at much) to to))

(defun mixed (tokens much down up rows)
	;the streams of each token made one
	(sized tokens (work-at streams) +streams_wide much (work-at norm))
	(defq parts (multiplied tokens down rows +streams_wide (work-at norm) +streams_wide (work-at parts)))
	(run-kernel gather (* tokens rows) '() from (work-at parts) parts parts rows rows mixes 1 to (work-at middle))
	(run-kernel mix (* tokens +wide) (matrix-at up) middle (work-at middle) stride rows from (work-at norm) to (work-at one)))

(defun added (tokens parts)
	(run-kernel add (* tokens +streams_wide) '() from (work-at parts) parts parts middle (work-at middle) to (work-at streams)))

(defun half-linear (tokens kept)
	;a linear attention
	(mixed tokens :much_1 :down_1 :up_1 +mix_rows)
	(defq parts (multiplied tokens :attend +delta_rows +wide (work-at one) +wide (work-at parts)))
	(run-kernel conv +streams_wide '() tokens tokens from (work-at parts) parts parts taps (weight-at :taps) kept kept to (work-at conv))
	(run-kernel unit (* tokens +heads_wide) '() from (work-at conv) to (work-at unit))
	(run-kernel delta +heads_wide '() tokens tokens from (work-at parts) parts parts values (work-at conv) units (work-at unit)
		rate (weight-at :rate) lean (weight-at :lean) kept (+ kept +kept_back) to (work-at delta))
	(run-kernel gated (* tokens +heads_wide) '() from (work-at delta) much (weight-at :gated_much) rows (work-at parts) parts parts to (work-at gated))
	(added tokens (multiplied tokens :answer +wide +heads_wide (work-at gated) +heads_wide (work-at parts))))

(defun half-full (tokens past kept)
	;a full attention, of all that is kept and these
	(defq all (+ past tokens) asks (* tokens +full_heads) parts (/ (+ all (dec +part)) +part) values (+ kept (* most +full_keys_wide))
		singles (+ values (* most +full_keys_wide)) keys (+ singles (* most +index_head)) whole (/ past +index_group) groups (/ all +index_group)
		;with no more than the index would pick there is nothing to ask it
		picking (> groups index_picks))
	;the places that are looked at, each of a token: those of the groups picked, and of the one that is not whole yet
	(if picking (setq all (* (inc index_picks) +index_group) parts (/ (+ all (dec +part)) +part)))
	(mixed tokens :much_1 :down_1 :up_1 +mix_rows)
	(run-kernel gather (* tokens +full_rows) '() from (work-at parts) parts (multiplied tokens :attend +full_rows +wide (work-at one) +wide (work-at parts)) rows +full_rows to (work-at rows))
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
	(run-kernel scores (* asks all) '() from (work-at asks) past past kept all keys kept to scores_at
		picks picks_at picks_most (if picking index_picks 0))
	(run-kernel tops (* asks parts) '() from scores_at kept all parts parts to tops_at)
	;tokens that all look at the same places have what they find as the one product, and its sums are whole
	(cond
		((or picking (< tokens +product_least))
			(run-kernel values (* asks +full_out parts) '() from scores_at tops tops_at kept all parts parts past past
				picks picks_at picks_most (if picking index_picks 0) values values to values_at))
		(:t (defq most_at (+ tops_at (* asks parts)))
			(run-kernel tops asks '() from tops_at kept parts parts 1 to most_at)
			(run-kernel values_many (* (/ (+ tokens (dec +product_lines)) +product_lines) +full_heads
					(/ (+ +full_out (dec +product_rows)) +product_rows) +product_size) '()
				from scores_at tops most_at tokens tokens kept all values values to values_at)
			(setq parts 1)))
	(run-kernel found (* tokens +heads_wide) '() from values_at parts parts rows (work-at rows) to (work-at found))
	(added tokens (multiplied tokens :answer +wide +heads_wide (work-at found) +heads_wide (work-at parts))))

(defun half-experts (tokens)
	(mixed tokens :much_2 :down_2 :up_2 +mix_rows)
	(run-kernel gather (* tokens +choose_rows) '() from (work-at parts) parts (multiplied tokens :choose +choose_rows +wide (work-at one) +wide (work-at parts)) rows +choose_rows to (work-at rows))
	(run-kernel pick (* tokens +experts) '() from (work-at rows) to (work-at picks))
	(cond
		((< tokens +crowd_least)
			(run-kernel experts (* tokens +picked 2 +expert +gate_parts) (cat (matrix-at :gate "gate_") (matrix-at :through "up_"))
				from (work-at one) picks (work-at picks) to (work-at parts))
			(run-kernel middle (* tokens +taken +expert) '() from (work-at parts) parts +gate_parts picks (work-at picks) rows (work-at rows) to (work-at taken))
			(run-kernel down (* tokens +wide +taken_parts) (cat (matrix-at :back) (matrix-at :shared_back "shared_"))
				from (work-at taken) picks (work-at picks) to (work-at parts))
			(added tokens +taken_parts))
		(:t (defq wants (* tokens +picked) filed (list (list 'crowd crowd_at) (list 'wants wants) (list 'picks (work-at picks))))
			(run-kernel crowd_count +crowd_size filed)
			(run-kernel crowd_start +experts filed)
			(run-kernel crowd_file wants filed)
			(run-kernel experts_many (* +crowd_blocks 2 +expert +product_lines) (cat filed (matrix-at :gate "gate_") (matrix-at :through "up_"))
				from (work-at one) to (work-at parts))
			(run-kernel middle (* tokens +taken +expert) '() from (work-at parts) parts 1 picks (work-at picks) rows (work-at rows) to (work-at taken))
			(run-kernel down_many (* (+ +crowd_blocks (/ (+ tokens (dec +crowd_lines)) +crowd_lines)) +wide +product_lines)
				(cat filed (matrix-at :back) (matrix-at :shared_back "shared_")) from (work-at taken) to (work-at parts))
			(added tokens +taken))))

(defun pieces-told (tokens kept)
	;the pieces of text round each token, which are in the words' place already
	(run-kernel gather (* tokens +piece_rows) '() from (work-at parts) parts (multiplied tokens :piece +piece_rows +wide (work-at words) +wide (work-at parts)) rows +piece_rows to (work-at rows))
	(sized tokens (work-at rows) +piece_rows :piece_key (work-at with))
	(sized tokens (work-at streams) +streams_wide :piece_ask (work-at norm))
	(run-kernel agree (* tokens +parts_most) '() from (work-at with) with (work-at norm) to (work-at squares))
	(run-kernel piece (* tokens +streams_wide) '() from (work-at squares) rows (work-at rows) to (work-at plain))
	(sized tokens (work-at plain) +streams_wide :piece_said (work-at piece))
	(run-kernel piece_add +streams_wide '() tokens tokens from (work-at piece) plain (work-at plain) taps (weight-at :piece_taps)
		kept kept to (work-at streams)))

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

(defclass Language (folder &optional most) :nil
	; (Language path [num]) -> language
	;a model, by the folder its weights are in, that keeps so many tokens of a talk at the most
	(if (defq wrong (model-wrong (ifn (load (cat folder "/config.json")) "{}"))) (throw "Not a model that can be run !" wrong))
	(unless (and (/= (gpu-format) +gpu_code_none) (host-new? +host_can_gpu_batch)) (throw "No GPU that can run a model !" folder))
	(def this :most (align (ifn most 8192) +part) :tensors (weights-open folder) :streams (Fmap)
		:programs (map (const shader-load) +kernel_files) :layers (list) :kept (fill (list) +layers 0) :lists (Fmap)
		:ends :nil :work :nil :state :nil :pieces :nil :by_it :nil)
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
		'(:scores_at :tops_at :groups_at :more_at :picks_at :values_at :crowd_at :work_size)
		;the parts of all the tokens there are, as they are added up, and the most of each part of those, go in the first too
		(list (max (* many places) (* +tokens_all +parts_all)) (* many (inc parts)) (* +tokens_most groups) (* +tokens_most groups (/ (+ groups (dec +part)) +part)) (* +tokens_most +index_picks) (* many +full_out parts) +crowd_size 0))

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
			:work (gpu-buffer (* +int_size (get :work_size this))) :by_it (gpu-buffer (* +int_size +put_most (get :put_size this)))
			:pieces (gpu-buffer (* +tokens_most +pieces (+ +piece_bytes (* 2 +piece_halves)))))
		(each (lambda (name key)
				(bind '(file at length) (. tensors :find (cat "language_model.model.layers.1.ple.ple_embedding." name)))
				(stream-seek (defq stream (file-stream file)) at +from_start)
				(defq said (read-blk stream length))
				(def this key (map! (# (get-long said (* (!) +long_size))) '() 0 (/ length +long_size))))
			'("layer_multipliers" "ngram_heads_vocab_sizes" "ngram_heads_offsets") '(:by :over :first_row))
		(. this :forget))

	(defmethod :close ()
		; (. language :close)
		;all of it on the GPU let go of, what there is of it if it was not all there
		(raise :layers :ends)
		(each (lambda ((weights &)) (gpu-buffer-free weights)) (cat layers (if ends (list ends) '())))
		(each (# (if (defq room (get %0 this)) (gpu-buffer-free room))) '(:work :state :pieces :by_it))
		(each (const gpu-kernel-free) (get :kernels this))
		(unless (language-taken) (pii-remove +language_note))
		(def this :layers (list) :ends :nil :work :nil :state :nil :pieces :nil :by_it :nil :kernels (list)))

	(defmethod :forget ()
		; (. language :forget) -> language
		;as it is before the first token of a talk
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

	(defmethod :read_pieces (rows)
		; (. language :read_pieces (num ...)) -> this
		;those rows of the table put where the kernels have them: all their bytes, then the scales and then the biases
		(raise :tensors :streams)
		(defq names '(".weight" ".scales" ".biases") sizes (list +piece_bytes +piece_halves +piece_halves) ahead (Lmap)
			;where each is: its file, and how far into that
			places (map (lambda (name size) (map (lambda (row)
					(bind '(file at &ignore) (. tensors :find (cat "language_model.model.layers.1.ple.ple_embedding.ngram_embedding.shards."
						(str (/ row +piece_shard)) name)))
					(push (ifn (. ahead :find file) (progn (. ahead :insert file (nums)) (. ahead :find file))) (setq at (+ at (* (% row +piece_shard) size))) +piece_read)
					(list file at)) rows)) names sizes))
		;they are all over 20 GB, and the disk brings them side by side if it is told of them all first
		(. ahead :each (const pii-ahead))
		(defq all (map (lambda (some_of size)
				(apply (const cat) (map (lambda ((file at))
					(unless (defq stream (. streams :find file)) (. streams :insert file (setq stream (file-stream file))))
					(stream-seek stream at +from_start)
					;a file is not waited for by the rest of the node
					(if (= (% (!) +pieces) 0) (task-slice))
					(read-blk stream size)) some_of))) places sizes))
		(gpu-write (get :pieces this) 0 (apply (const cat) all))
		this)

	(defmethod :halves (tokens)
		; (. language :halves num) -> (str ...)
		;the kernels of a go of so many tokens: what begins it, two halves for each layer, and what ends it
		(raise :programs :kernels :places :most :scores_at :tops_at :groups_at :more_at :picks_at :values_at :crowd_at :index_picks :count :layers :ends :kept :work :state :pieces :lists)
		;all but the full attentions is the same wherever the talk is
		(bind '(weights tensors_at) ends)
		(defq same (. lists :find tokens) halves (list) out :nil buffers (list weights work state)
			keep (lambda (fixed part) (push halves (if (and same fixed) (elem-get same (length halves))
				(setq out (list)) (part) (apply (const cat) out)))))
		(keep :t (lambda ()
			(run-kernel rows (* tokens +streams_wide) (matrix-at :words) ids (work-at ids) copies +streams to (work-at streams))
			(setq buffers (list pieces work state))
			(defq many (* tokens +pieces) halves_at (/ (* many +piece_bytes) +int_size))
			(run-kernel rows (* tokens +wide) '() groups 2 scales halves_at biases (+ halves_at many) to (work-at words))))
		(each (lambda ((weights tensors_at) kept)
				(defq layer (!) buffers (list weights work state))
				(keep (not (full? layer)) (lambda ()
					(if (= layer +piece_layer) (pieces-told tokens (+ kept +kept_back +kept_delta)))
					(if (full? layer) (half-full tokens count kept) (half-linear tokens kept))))
				(keep :t (lambda () (half-experts tokens)))) layers kept)
		(setq buffers (list weights work state))
		(keep :t (lambda ()
			(mixed tokens :much_1 :down_1 :up_1 +mix)
			;only of the last is it asked what is next
			(run-kernel linear (* +tokens_all +parts_all) (matrix-at :all) rows +tokens_all from (+ (work-at one) (* (dec tokens) +wide)) to scores_at)
			(run-kernel gather +tokens_all '() from scores_at parts +parts_all rows +tokens_all to (work-at parts))
			(run-kernel tops +likely_parts '() from (work-at parts) kept +tokens_all parts +likely_parts to scores_at)))
		(unless same (. lists :insert tokens halves))
		halves)

	(defmethod :hear (ids &optional stop? look)
		; (. language :hear (num ...) [lambda lambda]) -> num
		;tokens taken, how many of them, all but if (stop?) is given and says so. (:likely) is then what would be next.
		;(look half) is called after each half of a layer if it is given
		(raise :work)
		(defq from 0 before (list) places (get :places this) going :t
			over (# (when (nempty? %0) (gpu-wait (last %0)) (each (const gpu-take) %0))))
		(while (and going (< from (length ids)))
			;the pieces are read from the file while the GPU is at the tokens before these
			(defq some_ids (slice ids from (min (length ids) (+ from +tokens_most))) tokens (length some_ids))
			(gpu-write work (* +int_size (work-at ids)) (apply (const floats) (map (const n2f) some_ids)))
			(. this :read_pieces (. this :piece_rows some_ids))
			(defq halves (. this :halves tokens) tickets (list))
			(each (if look
					(lambda (half) (gpu-take (gpu-wait (gpu-batch half))) (look (!)))
					(# (push tickets (gpu-batch (apply (const cat) %0)))))
				(if look halves (partition halves (if (= tokens 1) (length halves) +halves_once))))
			(def this :count (+ (get :count this) tokens))
			(setq from (+ from tokens))
			(over before)
			(setq before tickets)
			(and stop? (< from (length ids)) (stop?) (setq going :nil)))
		(over before)
		from)

	(defmethod :likely ()
		; (. language :likely) -> ((much id) ...)
		;the tokens that are the most likely next, the first of them first, no more than so many
		(raise :work :places)
		(defq tops (gpu-read work (* +int_size (get :scores_at this)) (fill (floats) +likely_parts 0f))
			all (gpu-read work (* +int_size (work-at parts)) (fill (floats) +tokens_all 0f)) least (- (reduce (const max) tops) +likely_less) out (list)
			order (# (if (> %0 %1) -1 1)) near (sort (filter (# (> %0 least)) tops) order))
		;so many parts have one as likely as the last of them, so none that is less so is of any use
		(if (>= (length near) +likely_most) (setq least (elem-get near (dec +likely_most))))
		(each (lambda (top)
				(when (>= top least)
					(defq at (* (!) +part))
					(each! (lambda (much) (if (>= much least) (push out (list much (!))))) (list all) at (+ at +part)))) tops)
		(slice (sort out (lambda ((a &) (b &)) (order a b))) 0 (min +likely_most (length out))))

	(defmethod :put_by (slot back)
		; (. language :put_by num :nil | :t) -> language
		;what there is of a talk beside the keys and the values of its tokens put by in one of +put_most places, or had
		;back from there. What is fed to it after, (:go_on) has to be told of
		(defq size (get :put_size this) at (* slot size) program (elem-get (get :programs this) +kernel_keep) all (list (get :by_it this) (get :by_it this) (get :state this)))
		(gpu-take (gpu-wait (shader-gpu-dispatch program (elem-get (get :kernels this) +kernel_keep)
			(shader-pack program (list (list 'back (if back 1 0)) (list 'from (if back at 0)) (list 'to (if back 0 at)))) 0 size all)))
		this)

	(defmethod :kept_runs ()
		; (. language :kept_runs) -> ((at length) ...)
		;where in the state all there is of a talk is, in bytes: what the linear attentions have, and of each full one what
		;it has of so many tokens
		(raise :most :count)
		(defq out (list (list 0 (* (get :put_size this) +int_size))))
		(each (lambda (at)
				(when (full? (!))
					(each (lambda (wide many)
							(push out (list (* at +int_size) (* many wide +int_size)))
							(setq at (+ at (* (if (= many count) most (/ most +index_group)) wide))))
						(list +full_keys_wide +full_keys_wide +index_head +index_head) (list count count count (/ count +index_group))))) (get :kept this))
		(filter (# (> (second %0) 0)) out))

	(defmethod :kept_bytes ()
		; (. language :kept_bytes) -> str
		;all that is kept of a talk, so it can be had back another day
		(apply (const cat) (map (lambda ((at length)) (gpu-read (get :state this) at length)) (. this :kept_runs))))

	(defmethod :had_back (ids bytes)
		; (. language :had_back nums str) -> language
		;it is as it was when it had heard just these, and (:kept_bytes) was had of it
		(. this :go_on ids)
		(defq from 0)
		(each (lambda ((at length))
				(gpu-write (get :state this) at (slice bytes from (+ from length)))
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
