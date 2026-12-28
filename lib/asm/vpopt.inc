;;;;;;;;;;;;;;
; VP optimizer
;;;;;;;;;;;;;;

;module
(env-push)

(defq
	+opt_nop
		''(vp-nop)
	+opt_call_ops
		''(call-p call-rc call call-r)
	+opt_jump_ops
		''(jmp-p jmp-rc jmp jmp-r)
	+opt_read_ops
		''(load-rcr load-rcr-ui load-rcr-i load-rcr-ub load-rcr-us load-rcr-b load-rcr-s)
	+opt_write_ops_signed
		''(store-rrc store-rrc-i store-rrc-b store-rrc-s)
	+opt_branch_ops
		''(beq-cr bne-cr bge-cr ble-cr blt-cr bgt-cr)
	;every op that loads, and every op that stores, a row for each width, a
	;byte first and each row twice the bytes of the one before
	+opt_load_widths
		''((load-rcr-b load-rcr-ub load-rrr-b load-rrr-ub)
			(load-rcr-s load-rcr-us load-rrr-s load-rrr-us)
			(load-rcr-i load-rcr-ui load-rcf load-rrr-i load-rrr-ui load-rrf)
			(load-rcr load-rcd load-rrr load-rrd))
	+opt_store_widths
		''((store-rrc-b store-rrr-b)
			(store-rrc-s store-rrr-s)
			(store-rrc-i store-frc store-rrr-i store-frr)
			(store-rrc store-drc store-rrr store-drr)))

(defq
	+opt_read_ops_map
		(reduce (# (pinsert %0 %1 (find %1 +opt_read_ops)))
			+vp_emit_ops (pmap))
	+opt_write_ops_signed_map
		(reduce (# (pinsert %0 %1 (find %1 +opt_write_ops_signed)))
			+vp_emit_ops (pmap))
	+opt_branch_ops_map
		(reduce (# (pinsert %0 %1 (find %1 +opt_branch_ops)))
			+vp_emit_ops (pmap))
	;a push or a pop moves :rsp, as an alloc or a free does, so what was at
	;an offset from it before is not what is there after. A sync is a full
	;barrier, no load or store is taken over it, and a stack-init moves the
	;register it is given and stores by it
	+opt_read_kill_ops
		(reduce (# (pinsert %0 %1
					(if (find %1 '(label call-p free alloc push pop sync stack-init save-state load-state entry-abi
								call-rc call-abi call call-r)) -1)))
			+vp_emit_ops (pmap))
	+opt_write_kill_ops
		(reduce (# (pinsert %0 %1
					(if (find %1 '(label call-p free alloc push pop sync stack-init save-state load-state entry-abi
								call-rc call-abi call call-r
								jmp beq-cr bne-cr bne-rr beq-rr bge-rr
								ble-rr jmp-p bge-cr ble-cr blt-cr blt-rr
								bgt-rr bgt-cr jmp-r jmp-rc beq-dd bne-dd
								blt-dd bgt-dd ble-dd bge-dd
								beq-ff bne-ff blt-ff bgt-ff ble-ff bge-ff)) -1)))
			+vp_emit_ops (pmap))
	+opt_out_idx_map
		(reduce (# (pinsert %0 %1
					(cond
						((find %1 '(pop swp-rr trash)) :multi)
						((find %1 '(cpy-cr add-cr sub-cr mul-cr and-cr or-cr xor-cr
									cpy-rr add-rr sub-rr mul-rr and-rr or-rr xor-rr
									div-rr div-rr-u rem-rr rem-rr-u
									shl-cr shr-cr asr-cr shl-rr shr-rr asr-rr
									min-cr max-cr min-rr max-rr abs-rr
									load-rcr load-rcr-b load-rcr-s load-rcr-i load-rcr-ub load-rcr-us load-rcr-ui lea-rcr
									load-rrr load-rrr-b load-rrr-s load-rrr-i load-rrr-ub load-rrr-us load-rrr-ui lea-rrr
									load-pr lea-pr
									add-dd sub-dd mul-dd div-dd min-dd max-dd
									sqrt-dd abs-dd neg-dd cpy-dd
									cvt-rd cvt-dr cpy-rd cpy-dr
									add-ff sub-ff mul-ff div-ff min-ff max-ff
									sqrt-ff abs-ff neg-ff cvt-fd cvt-df
									cvt-rf cvt-fr cpy-rf cpy-fr
									load-rcd load-rrd load-rcf load-rrf)) -2))))
			+vp_emit_ops (pmap)))

;one lookup an instruction. For the sweep, the pass an op is for, and its
;index in that pass's op lists. For a scan back, what an op does: the
;index of the register it writes, if it ends a scan for what is held or
;there already, if it ends one that takes a load or a store away from
;where it is, which a branch does too, and the bytes it loads, or stores,
;:nil if it does not.
;Each is made over +vp_emit_ops, in its order, as are all the maps of VP
;ops, so a symbol's cached slot is right for every one of them.
(enums +opt_info 0
	(enum out read_kill write_kill load store))

(defun opt-width (op rows)
	; (opt-width op rows) -> bytes | :nil
	(some (lambda (row) (if (find op row) (<< 1 (!)))) rows))

(defq
	+opt_op_map
		(reduce (# (pinsert %0 %1
					(cond
						((defq c (pfind +opt_read_ops_map %1)) (list :read c))
						((defq c (pfind +opt_write_ops_signed_map %1)) (list :write c))
						((defq c (pfind +opt_branch_ops_map %1)) (list :branch c))
						((eql %1 'cpy-rr) (list :cpy 0))
						((eql %1 'ret) (list :ret 0)))))
			+vp_emit_ops (pmap))
	+opt_info_map
		(reduce (# (pinsert %0 %1 (list (pfind +opt_out_idx_map %1)
						(pfind +opt_read_kill_ops %1) (pfind +opt_write_kill_ops %1)
						(opt-width %1 +opt_load_widths) (opt-width %1 +opt_store_widths))))
			+vp_emit_ops (pmap)))

(defmacro uses? (r inst)
	(static-qq (find ,r ,inst 1)))

(defmacro trashes-reg? (r inst)
	(static-qqp (cond
			((eql (defq idx (pfind +opt_out_idx_map (first ,inst))) :multi) (uses? ,r ,inst))
			(idx (eql ,r (elem-get ,inst idx))))))

(defmacro trashes? (r inst info)
	;as trashes-reg?, with the info of the op to hand
	(static-qqp (cond
			((eql (defq idx (elem-get ,info +opt_info_out)) :multi) (uses? ,r ,inst))
			(idx (eql ,r (elem-get ,inst idx))))))

(defmacro find-past (&rest body)
	(static-qq (and (defq _ (some! (,'lambda (inst)
					(defq info (pfind +opt_info_map (first inst)))
					(cond ~body))
				(list emit_list) :nil _ emit_start)) (> _ -1) _)))

(defun opt-meet? (b i n base off size)
	; (opt-meet? b i n base off size) -> :t | :nil
	;may any of the n bytes at i from b be of the size bytes at off from
	;base. By a register for an offset, always. Off the one register, by
	;their offsets. Two registers may point to the same place, but :rsp and
	;another are taken not to: a slot is reached by its name, (:rsp slot_x),
	;and a store by a pointer to it, (& :rsp slot_x), with no label or call
	;before the slot is used by name again, is not seen here
	(cond
		((not (num? off)))
		((eql b base) (and (< i (+ off size)) (< off (+ i n))))
		((and (nql b :rsp) (nql base :rsp)))))

(defmacro loads? (inst info b i n)
	;may it load any of the n bytes at i from b
	(static-qq (and (defq size (elem-get ,info +opt_info_load))
			(opt-meet? ,b ,i ,n (second ,inst) (third ,inst) size))))

(defmacro stores? (inst info b i n)
	;may it store to any of the n bytes at i from b
	(static-qq (and (defq size (elem-get ,info +opt_info_store))
			(opt-meet? ,b ,i ,n (third ,inst) (last ,inst) size))))

(defun find-past-rw (_ rop b i n)
	;a store of a whole word there is what a load of it gives; a store to
	;any other of its bytes, or of fewer, ends the search: the load extends
	;what is stored, and before the store there was something else
	(find-past
		((and (eql rop 'load-rcr) (eql (first inst) 'store-rrc) (eql b (third inst)) (eql i (last inst)))
			(setq c 1) (!))
		((stores? inst info b i n) -1)
		((and (eql rop (first inst)) (eql b (second inst)) (nql b (last inst)) (eql i (third inst)))
			(setq c 3) (!))
		((trashes? b inst info) -1)
		((elem-get info +opt_info_read_kill))))

(defun find-past-w (_ wop b i n)
	;a load first of any byte of it wants what is stored
	(find-past
		((and (eql wop (first inst)) (eql b (third inst)) (eql i (last inst))) (!))
		((loads? inst info b i n) -1)
		((trashes? b inst info) -1)
		((elem-get info +opt_info_write_kill))))

(defun find-past-rr (_ rs rd)
	(find-past
		((lmatch? inst `(cpy-rr ,rs ,rd)) (!))
		((trashes? rs inst info) -1)
		((trashes? rd inst info) -1)
		((elem-get info +opt_info_read_kill))))

(defun find-past-r (_ rd)
	;a load is taken back to the copy, and over no branch: the branch may be
	;the test of the pointer, and where it goes the copy is still wanted
	(find-past
		((lmatch? inst `(cpy-rr & ,rd)) (!))
		((uses? rd inst) -1)
		((elem-get info +opt_info_write_kill))))

(defun find-past-cr (_ rd)
	(find-past
		((lmatch? inst `(cpy-cr & ,rd)) (!))
		((trashes? rd inst info) -1)
		((elem-get info +opt_info_read_kill))))

(defun opt-read-after-read-write ()
	(when (and (num? (third inst))
			(defq i (find-past-rw (!)
					(elem-get +opt_read_ops c)
					(second inst) (third inst)
					(elem-get (pfind +opt_info_map (first inst)) +opt_info_load))))
		(defq rs (elem-get (elem-get emit_list i) c))
		(unless (some! (# (trashes-reg? rs %0)) (list emit_list) :nil (inc i) (!))
			(elem-set emit_list (!)
				(if (eql rs (last inst))
					(setq inst +opt_nop)
					(setq inst (list 'cpy-rr rs (last inst))))))))

(defun opt-read-after-cpy ()
	(when (and (eql (second inst) (last inst)) (num? (third inst))
			(defq i (find-past-r (!) (second inst))))
		(defq rs (second (elem-get emit_list i)) off (third inst)
			n (elem-get (pfind +opt_info_map (first inst)) +opt_info_load))
		;nor over a store that may be to what it loads
		(unless (some! (lambda (past)
					(defq info (pfind +opt_info_map (first past)))
					(or (trashes? rs past info) (stores? past info rs off n)))
				(list emit_list) :nil (inc i) (!))
			(elem-set inst 1 rs)
			(elem-set emit_list i inst)
			(elem-set emit_list (!) (setq inst +opt_nop)))))

(defun opt-write-after-write ()
	(and (num? (last inst))
		(defq i (find-past-w (!)
				(elem-get +opt_write_ops_signed c)
				(third inst) (last inst)
				(elem-get (pfind +opt_info_map (first inst)) +opt_info_store)))
		(elem-set emit_list i +opt_nop)))

(defun opt-redundant-cpy ()
	(if (or (eql (second inst) (third inst))
			(find-past-rr (!) (third inst) (second inst)))
		(elem-set emit_list (!) (setq inst +opt_nop))))

(defun opt-redundant-branch ()
	(when (defq i (find-past-cr (!) (third inst)))
		(defq j (second (elem-get emit_list i)) i (second inst))
		(if (eval (elem-get (static-q ((/= i j)(= i j)(> i j)(< i j)(<= i j)(>= i j))) c))
			(elem-set emit_list (!) (setq inst +opt_nop)))))

(defun opt-tail-call ()
	(when (defq i (find (first (defq prev_inst (elem-get emit_list (dec (!))))) +opt_call_ops))
		(elem-set prev_inst 0 (elem-get +opt_jump_ops i))
		(elem-set emit_list (!) (setq inst +opt_nop))))

(defun opt-emit-list (emit_list emit_start emit_end)
	;one sweep, each instruction is looked up once, to see which pass, if
	;any, it is for
	(each! (lambda (inst)
			(when (defq e (pfind +opt_op_map (first inst)))
				(defq c (second e))
				(case (first e)
					(:read
						(opt-read-after-read-write)
						(if (pfind +opt_read_ops_map (first inst))
							(opt-read-after-cpy)))
					(:write (opt-write-after-write))
					(:branch (opt-redundant-branch))
					(:cpy (opt-redundant-cpy))
					(:ret (opt-tail-call)))))
		(list emit_list) emit_start emit_end))

;module
(export-symbols '(opt-emit-list))
(env-pop)
