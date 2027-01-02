;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the kernels of a language model, ./shaders/, and the Lisp that gives
; them their work, ./layers.inc, both go by
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq
	;a row of a matrix is cut in parts of so many bytes, a thread each: a thread goes through a row a
	;byte after another, so what a long one costs is the wait for it, however many threads there are.
	;Who uses what a row gives adds its parts up
	+part 256
	;so many numbers that are next to each other are made by one thread, where each is little work
	+run 8
	;and where a few tokens are taken at once, so many of them by parts of a row of so many bytes
	+row_part 512 +row_groups 8
	;so many bytes have a scale and a bias of their own, a group
	+group 64 +group_ints 16
	;the most parts of a row, the most tokens taken at once, and the most parts of the places a full attention looks at
	+parts_most 32 +tokens_most 1024 +kept_most 16
	;the streams a token goes through the layers in, how wide each is, and both
	+streams 4 +wide 2048 +streams_wide 8192 +streams_apart 8208
	;tokens a product has as its lines are this much further apart than they are wide: a power of two apart they are in each
	;other's way in the GPU's cache, and a product of a few is a sixth slower
	+gap 16 +wide_apart 2064
	;what a mix of the streams is worked out from is so wide, and after it is how much of an answer each takes
	+mix 256 +mix_rows 260
	;a linear attention's heads, and of them those that have a key, each so wide
	+heads 32 +key_heads 16 +head 128 +heads_wide 4096 +heads_apart 4112 +keys_wide 2048
	;where the rows are of the one matrix its four are laid as: query, key and value, the gate, how much is
	;written and how much is let go of
	+delta_gate 8192 +delta_write 12288 +delta_forget 12320 +delta_rows 12352
	;and so many tokens at a time of many, whose work on what it keeps is products
	+delta_some 64
	;how many tokens back its convolution sees, and that of the pieces of text
	+back 3 +piece_back 9 +piece_step 3
	;a full attention's heads, and of them those that have a key, each so wide, and as much of it as is turned
	+full_heads 16 +full_keys 2 +full_shared 8 +full_head 256 +full_turned 32 +full_keys_wide 512
	+full_out 257
	;where the rows are of the one matrix its four are laid as
	+full_key 8192 +full_value 8704 +full_index 9216 +full_rows 9856
	;the most places a full attention looks at, as a product has them, which is a whole number of 64s. What an index is
	;asked of, and then what it is asked by, each so wide. What it picks is so many tokens in a
	;row, and it picks that many of those at the most
	+places_most 2112 +index_heads 4 +index_head 128 +index_wide 640 +index_group 4 +index_picks 512
	;the experts, how many of them a token has, which are said, how much each is wanted and then its share of 1, and the one
	;all have after those, each so wide
	+experts 256 +picked 8 +pick_size 104 +pick_shares 16 +pick_wants 24 +want_size 10 +taken 9 +expert 512
	;where the rows are of the one matrix its four are laid as
	+shared_gate 256 +shared_up 768 +shared_much 1280 +choose_rows 1281
	;the tokens that want each expert are filed in blocks of so many, as many as a product of many has lines, and counted so
	;many tokens at a time. The most blocks there can be. A crowd is how many of each slice want each expert, how many of all do, where the
	;first of an expert's is among all of them in order, its first block, whose each block is and where that one's first is,
	;which want is at each place in order, and where each want is
	+crowd_lines 64 +crowd_slice 64 +crowd_slices 16 +crowd_blocks 384 +crowd_all 4096 +crowd_at 4352 +crowd_block 4608 +crowd_whose 4864
	+crowd_first 5248 +crowd_order 5632 +crowd_where 13824 +crowd_size 22016
	;the pieces of text round a token: a key for each stream, then the value
	+piece_value 8192 +piece_rows 10240
	;what is the most likely next, so many of them, found from so many lists of as many at a time
	+best 20 +best_two 40 +best_lists 12
	;the drafter, a small model that guesses a few tokens: its layers, what it is told of the big one, as wide as so many of
	;its layers, and the most tokens of a guess with the one it goes on from
	+draft_layers 5 +draft_wide 10240 +draft_apart 10256 +draft_most 8
	;its heads, and of them those that have a key, each so wide, and as much of it as is turned
	+draft_heads 16 +draft_keys 2 +draft_shared 8 +draft_head 128 +draft_turned 64 +draft_keys_wide 256 +draft_out 129
	;where the rows are of the one matrix its three are laid as, and how many places it looks back at
	+draft_key 2048 +draft_rows 2560 +draft_back 2047
	;its convolution is of a token and the one before, by groups of so many numbers, once before and once after
	+draft_groups 128 +draft_group 16 +draft_side 256 +draft_sides 512
	+draft_gate 6144 +draft_gate_apart 6160
	;each guess is of so many that are likely, by how well one goes after another, each of them so many numbers
	+draft_choice 16 +draft_rank 256)
