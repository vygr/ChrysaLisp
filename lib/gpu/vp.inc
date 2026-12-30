;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, VP back end.
; A program becomes VP source for a native function that shades a
; tile of pixels with no GPU, or runs a kernel over a range. The
; source is assembled once, for the CPU the node runs on, and kept
; under obj/.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./shader.inc")
(import "sys/math/trashes.inc")
(import "gui/pixmap/struct.inc")
(import "class/buf/lisp.inc")
(import "class/array/struct.inc")
(import "././collections/collections.inc")

;there is no recursion, so every variable of every function has a slot
;of its own in one frame, 8 bytes for each float or int. The frame is a
;str the caller gives, with the inputs written at the start of it, so
;none of this is on the task's stack. :r13 holds the frame, :r12 the
;constants. A value being worked on is in registers, a float in each
;of :f0 to :f15, an int or bool in :r2 to :r10, and any that are live
;over a call are saved on the stack around it.
;A float is worked on as a 32 bit float, a single, as a GPU has it: each
;op of the shader gives the nearest single. In the frame a float is the
;single, the first 4 bytes of its slot, and an input is written there as
;the nearest single to what it is given, (shader-vp-frame). What Lisp
;gives and is given, doubles reached by a register other than the frame's,
;is doubles, and a float of them is made the nearest single as it is
;loaded and the double of the single as it is stored A matrix is never in
;registers, it is 16 slots of the frame, a row at a time, and is known by
;where it is.

(defq +sv_fregs ''(:f0 :f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11 :f12 :f13 :f14 :f15)
	;each as a double, the one register, for a float in memory
	+sv_dregs ''(:d0 :d1 :d2 :d3 :d4 :d5 :d6 :d7 :d8 :d9 :d10 :d11 :d12 :d13 :d14 :d15)
	+sv_rregs ''(:r2 :r3 :r4 :r5 :r6 :r7 :r8 :r9 :r10)
	+sv_1 +double_1
	;a byte of a pixel as a number of 0 to 1 is it over this, the nearest
	;single to that, as a GPU has it, and the Lisp back end
	+sv_255 (n2d 255)
	;a picture read filtered: the place's pixel is half a pixel on from
	;its corner, and how far it is between two is of 256, (sv-texture-mip)
	+sv_half (n2d 0.5) +sv_256 (n2d 256)
	;this much work, a pixel is 1, and a native function gives the other
	;tasks of its node a turn
	+sv_work 16384
	;and this many pixels of a tile of a pixel shader, they are far more
	;work each
	+sv_tile_work 4096
	;and this many runs of a kernel's main
	+sv_kernel_work 256
	;the files this back end is written in, and the pixmap's layout, whose
	;offsets the code it makes has in it. A hash of them is part of the
	;name of every native function, so a change to any of them is a new
	;name, and the functions the old ones made are not found: kept from
	;before the pixmap lost three fields, eyes read its pixels at the old
	;place and the desktop went down. And the classes of the doubles it
	;makes, from :obj down, as it calls :set_cap through their vtable: a
	;virtual added to :array moved its slot, and kept code called another.
	;The classes of the numbers too, and sys/math, whose set of what its
	;functions trash the code keeps to around their calls
	+sv_made_by ''("lib/gpu/vp.inc" "lib/gpu/shader.inc" "gui/pixmap/struct.inc"
		"class/obj/class.inc" "class/seq/class.inc" "class/array/class.inc"
		"class/nums/class.inc" "class/fixeds/class.inc" "class/doubles/class.inc" "class/floats/class.inc"
		"class/num/class.inc" "class/fixed/class.inc" "class/double/class.inc"
		"sys/math/class.inc" "sys/math/trashes.inc"))

;a vertex function reads the attrs of a vertex where they are, by :r11,
;and writes where it is and its varyings where they are to go, by :r10.
;The slots the attrs, the varyings and what main returns were given in
;the frame are not used, and this says what is there in their place,
;each (first last register offset). It is empty for a pixel shader
(defq *sv_maps* (list)
	;for a function Lisp calls, the registers its doubles args and what it
	;gives are reached by, (entry (param register) ... (:ret register))
	*sv_entry* :nil
	;how many elements on from where it is worked out to be one may be
	+sv_far_most 1000
	;how many instructions of VP a native function is to be, no more: one
	;is six or seven bytes of x86_64, and a function 64KB at the most
	+sv_piece_most 7000
	;how many instructions a function of a shader may be to be written in place of
	;each call of it, and how many integer registers are to be free there
	+sv_inline_most 120 +sv_inline_ints 6)

;a function of the shader, in finfo: its label, where its args go, :nil for one that is
;not passed, and what it returns; and if it is one to be written in place of a call, the
;variables it sees and its statements, else :nil
(enums +sv_func 0
	(enum name label offsets result scope block))

;What each register is known to hold, in known, one for each of +sv_regs: the
;frame offset of a slot whose float or int it is, a constant's bits as a str,
;where an element of a buffer is, (sv-element), or :nil. A value wanted that a register has yet is taken from it and not
;loaded again, (sv-want). known is :nil itself where no code can come to,
;after a jump. A label is come to by the code above it and by jumps that
;are above it as well, each of which left what was known at it in jumps,
;and only what all of them agree on is known after it. One that is jumped
;back to, a loop's top, or called, a function, nothing is known at,
;(sv-forget)
(defq +sv_regs ''(:f0 :f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11 :f12 :f13 :f14 :f15
		:r2 :r3 :r4 :r5 :r6 :r7 :r8 :r9 :r10)
	+sv_unknown ''(:nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil :nil)
	;the place in a frame of a variable, in what is known of an element by it
	+sv_slot_bits 24 +sv_slot_mask (dec (<< 1 +sv_slot_bits)))

(defun sv-element (buf at)
	; (sv-element buf at) -> num
	;what a register that is where an element of a buffer is is known by, the slots of
	;the buffer and of the variable that says which it is; never that of a slot
	(+ (<< (inc buf) +sv_slot_bits) at))

(defun sv-stored (r at)
	; (sv-stored r at)
	;a slot is of this register now, and of no other, nor is any element where the
	;variable that was there said
	(setq known (map (# (if (nand (num? %0) (= (logand %0 +sv_slot_mask) at)) %0)) known))
	(elem-set known (find r +sv_regs) at))

(defun sv-forget ()
	(setq known (cat +sv_unknown)))

(defun sv-agree (a b)
	;what is known both ways, either :nil if there is no such way
	(cond
		((not a) (if b (cat b)))
		((not b) (cat a))
		((map (# (if (eql %0 %1) %0)) a b))))

(defun sv-const-name (val)
	(cat "c" (str val)))

(defun sv-learn (form)
	;what an instruction does to what is known of the registers. The
	;last arg of an instruction is what it writes
	(defq op (first form) to (last form) i (find to +sv_regs))
	(cond
		((eql op 'vp-label)
			(defq label (second to))
			(setq known (ifn (sv-agree known (. jumps :find label)) (cat +sv_unknown))))
		((find op '(vp-jmp vp-blt-ff vp-ble-ff vp-bgt-ff vp-bge-ff vp-beq-ff vp-bne-ff
				vp-blt-rr vp-ble-rr vp-bgt-rr vp-bge-rr vp-beq-rr vp-bne-rr
				vp-blt-cr vp-ble-cr vp-bgt-cr vp-bge-cr vp-beq-cr vp-bne-cr))
			(when known
				(defq label (second to))
				(. jumps :insert label (sv-agree known (. jumps :find label))))
			(if (eql op 'vp-jmp) (setq known :nil)))
		((eql op 'vp-ret) (setq known :nil))
		((eql op 'vp-call) (sv-forget))
		((eql op 'call)
			;of sys/math, what it may trash and no more
			(if known (setq known (map (# (unless (find %1 *sv_math_trash*) %0)) known +sv_regs))))
		((not known))
		((or (eql op 'vp-store-frc) (eql op 'vp-store-rrc))
			(bind '(& r base at) form)
			(if (eql base :r13) (sv-stored r at)))
		((and (eql op 'vp-load-rcr) (eql (second form) :r13))
			(if i (elem-set known i (third form))))
		((eql op 'vp-load-rcf)
			(bind '(& base at &ignore) form)
			(elem-set known i (cond
				((eql base :r13) at)
				((eql base :r12) (sv-const-name (second at))))))
		((find op '(vp-cpy-ff vp-cpy-rr))
			(if i (elem-set known i (if (defq from (find (second form) +sv_regs)) (elem-get known from)))))
		(i (elem-set known i :nil))
		((defq i (find to +sv_dregs)) (elem-set known i :nil))))

(defun sv-emit (&rest form)
	;a call of the system can lose the registers things are reached by
	(defq keep (if (eql (first form) 'call)
			(reduce (# (if (find (third %1) %0) %0 (push %0 (third %1)))) *sv_maps* (list)) (list)))
	(each (# (push code (list 'vp-push %0))) keep)
	(push code form)
	(sv-learn form)
	(each! (# (push code (list 'vp-pop %0))) (list keep) -1 0))

(defun sv-d (r)
	;the double of a float register, the one register
	(elem-get +sv_dregs (find r +sv_fregs)))

(defun sv-ldf (where r)
	;a float to a register, where it is, (sv-at): of the frame or a floats
	;the single it is, of a doubles the nearest single to its double
	(bind '(base at &optional single) where)
	(cond
		((or single (eql base :r13)) (sv-emit 'vp-load-rcf base at r))
		(:t (sv-emit 'vp-load-rcd base at (defq d (sv-d r)))
			(sv-emit 'vp-cvt-df d r))))

(defun sv-stf (r where)
	;a float register to the frame or a floats as the single, to a doubles
	;as the double of it. Then the register is the double, every store is
	;of a register that is given up after, or loaded again before it is
	;used
	(bind '(base at &optional single) where)
	(cond
		((or single (eql base :r13)) (sv-emit 'vp-store-frc r base at))
		(:t (sv-emit 'vp-cvt-fd r (defq d (sv-d r)))
			(sv-emit 'vp-store-drc d base at))))

(defun sv-at (offset)
	; -> (register offset [:t])
	;where a slot of the frame is, and :t if it is a single there, 4 bytes
	;a slot, the attrs of a vertex of a floats
	(cond
		((defq m (some (# (if (<= (first %0) offset (dec (second %0))) %0)) *sv_maps*))
			(bind '(first_at & reg base &optional single) m)
			(if single
				(list reg (+ (/ (- offset first_at) 2) base) :t)
				(list reg (+ (- offset first_at) base))))
		((list :r13 offset))))

(defun sv-ld (offset reg)
	;a float from a slot of the frame, or from where that slot really is
	(sv-ldf (sv-at offset) reg))

(defun sv-st (reg offset)
	(sv-stf reg (sv-at offset)))

(defun sv-sets? (tree name)
	;does any statement of a block set this variable. The block is walked
	;with a list as the stack of what is still to be looked at
	(defq stack (list tree) found :nil)
	(while (and (not found) (nempty? stack))
		(and (list? (defq node (pop stack))) (nempty? node)
			(if (and (find (first node) '(:setq :setsw)) (> (length node) 1) (eql (second node) name))
				(setq found :t)
				(each (# (push stack %0)) node))))
	found)

(defun sv-q (label)
	(list 'quote label))

(defun sv-new-label ()
	(sym (cat "sl_" (str (++ label_num)))))

(defun sv-slots (type)
	;room in the frame for a value of this type
	(defq offset frame_size)
	(setq frame_size (+ frame_size (* (shader-size type) 8)))
	offset)

(defun sv-put (r)
	(setq live (filter (# (nql %0 r)) live))
	(push (if (find r +sv_fregs) free_f free_r) r))

(defun sv-puts (regs)
	(each (const sv-put) regs))

(defun sv-evict ()
	;a float register given up by the value furthest from being wanted, the
	;first of those that wait for their op, (sv-run), which goes to a slot
	;of its own: where the value has its registers it has the slot's
	;offset, till it is wanted, (sv-back). -> :nil if none waits
	(defq from (some (lambda (regs)
			(some (# (cond
					((find %0 +sv_fregs) (list regs (!)))
					;an arg that waits, (regs type offset), (:user_arg)
					((and (list? %0) (defq i (some (# (if (find %0 +sv_fregs) (!))) (first %0))))
						(list (first %0) i)))) regs)) waiting))
	(when from
		(bind '(regs i) from)
		(sv-emit 'vp-store-frc (defq r (elem-get regs i)) :r13 (defq at (sv-slots :float)))
		(elem-set regs i at)
		(sv-put r)
		:t))

(defun sv-room (n)
	;n float registers free, or as many as there can be, before code that
	;may be jumped over, or a call: none may be given up in the one, as it
	;would be on the one way and not the other, nor between the other and
	;what is put by round it, (sv-spill), had back
	(while (and (< (length free_f) n) (sv-evict))))

(defun sv-take (r)
	;a register that is free, in use
	(setq free_f (filter (# (nql %0 r)) free_f))
	(push live r)
	r)

(defun sv-getf ()
	;a register to write. One that nothing is known of, as its value may
	;be wanted again, else the one free the longest
	(and (empty? free_f) (not (sv-evict)) (sh-err "expression needs too many registers" :float))
	(sv-take (ifn (if known (some! (# (unless (elem-get known (find %0 +sv_fregs)) %0)) (list free_f) :nil -1 0))
		(first free_f))))

(defun sv-want (what base at)
	;what is known by that name, (sv-learn), in a register that is the
	;caller's to write: a free one that has it yet, a copy of one in use,
	;or it is loaded from where it is
	(defq has (if known (filter (# (eql (elem-get known (find %0 +sv_fregs)) what)) +sv_fregs) '()))
	(cond
		((defq r (some (# (if (find %0 free_f) %0)) has)) (sv-take r))
		((nempty? has)
			(defq r (sv-getf))
			(unless (eql r (first has)) (sv-emit 'vp-cpy-ff (first has) r))
			r)
		(:t (sv-emit 'vp-load-rcf base at (defq r (sv-getf))) r)))

(defun sv-back (regs)
	;a value that waited, in registers again, any it gave up, (sv-evict)
	(each (# (if (num? %0) (elem-set regs (!) (sv-want %0 :r13 %0)))) regs)
	regs)

(defun sv-taker (r)
	;an integer register that is free, in use
	(setq free_r (filter (# (nql %0 r)) free_r))
	(push live r)
	r)

(defun sv-getr ()
	;as (sv-getf), and the last that was free if something is known of each
	(if (empty? free_r) (sh-err "expression needs too many registers" :int))
	(sv-taker (ifn (if known (some! (# (unless (elem-get known (find %0 +sv_regs)) %0)) (list free_r) :nil -1 0))
		(first free_r))))

(defun sv-knows (what)
	; (sv-knows what) -> :nil | r
	;an integer register that is known to hold this, a free one first
	(when known
		(defq has (filter (# (eql (elem-get known (find %0 +sv_regs)) what)) +sv_rregs))
		(or (some (# (if (find %0 free_r) %0)) has) (first has))))

(defun sv-ldi (offset)
	; (sv-ldi offset) -> r
	;an int from a slot, in a register that is the caller's to write
	(cond
		((not (defq has (sv-knows offset))) (sv-emit 'vp-load-rcr :r13 offset (defq r (sv-getr))) r)
		((find has free_r) (sv-taker has))
		(:t (defq r (sv-getr))
			(if (nql r has) (sv-emit 'vp-cpy-rr has r))
			r)))

(defun sv-place (buf at)
	; (sv-place buf at) -> r
	;where an element of a buffer is, by the slots of the two, in a register to be read
	;and not written: it is free, and what is known of it stays so till it is wanted
	(defq what (sv-element buf at))
	(or (sv-knows what)
		(progn
			(defq r (sv-ldi at) base (or (sv-knows buf) (progn (sv-emit 'vp-load-rcr :r13 buf (defq new (sv-getr))) (sv-put new) new)))
			(sv-emit 'vp-shl-cr 2 r)
			(sv-emit 'vp-add-rr base r)
			(if known (elem-set known (find r +sv_regs) what))
			(sv-put r)
			r)))

(defun sv-var (name)
	;the frame offset of a variable, the last one of that name declared
	(second (some! (# (if (eql (first %0) name) %0)) (list vars) :nil -1 0)))

(defun sv-ldn (offset)
	;a float from a slot, in a new register
	(defq where (sv-at offset))
	(cond
		((eql (first where) :r13) (sv-want offset :r13 offset))
		(:t (sv-ldf where (defq r (sv-getf))) r)))

(defun sv-load (type offset)
	(if (sh-float? type)
		(map! (# (sv-ldn (+ offset (* (!) 8)))) '() 0 (ifn (shader-dim type) 1))
		(list (sv-ldi offset))))

(defun sv-store-part (r type offset)
	;one register of a value to its slot
	(if (sh-float? type)
		(sv-stf r (sv-at offset))
		(sv-emit 'vp-store-rrc r :r13 offset)))

(defun sv-store (regs type offset)
	(each (# (sv-store-part %0 type (+ offset (* (!) 8)))) regs))

(defun sv-mat-copy (from to)
	;a matrix from one place in the frame to another
	(defq r (sv-getf))
	(each! (# (sv-ld (+ from (* (!) 8)) r)
			(sv-st r (+ to (* (!) 8)))) '() 0 16)
	(sv-put r))

(defun sv-mat (node &optional into)
	;code for an expression that is a matrix, where in the frame it is. A
	;variable is where it is kept. A product is worked out into new slots,
	;each number of it a row of the one by a column of the other. With
	;into, the last product of a chain is worked out there, a place that
	;is no part of what it is made from.
	;A product can be of products. It is laid out as steps first, a list
	;as the stack of what is still to be laid out, and the steps are then
	;done with a list of where each matrix so far is
	(defq steps (list) stack (list (list :mat node into)) vs (list))
	(while (defq item (pop stack))
		(cond
			((eql (first item) :mat)
				(bind '(type tag a &optional b) (second item))
				(cond
					((eql tag :var) (push steps (list :var a)))
					(:t (defq items (list (list :mat (first b) :nil)) to (third item))
						(each! (# (push items (list :mat %0 :nil)
									(list :mul (if (= (!) (dec (length b))) to)))) (list b) 1)
						(reach (# (push stack %0)) items))))
			((push steps item))))
	(each (lambda ((kind p0))
			(cond
				((eql kind :var) (push vs (sv-var p0)))
				(:t (defq with (pop vs) at (pop vs)
						out (ifn p0 (sv-slots :mat4))
						scale (sv-getf)
						sums (list (sv-getf) (sv-getf) (sv-getf) (sv-getf))
						terms (list (sv-getf) (sv-getf) (sv-getf) (sv-getf)))
					;a row of the answer at a time, its four numbers side by
					;side, so that none waits on another. Each is a number
					;of the row of the one times a row of the other, added
					;up in the same order as ever
					(each! (lambda () (defq row (!)) (each! (lambda () (defq k (!)) (sv-ld (+ at (* (+ (* row 4) k) 8)) scale)
									(defq into_regs (if (= k 0) sums terms))
									(each (# (sv-ld (+ with (* (+ (* k 4) (!)) 8)) %0)) into_regs)
									(each (# (sv-emit 'vp-mul-ff scale %0)) into_regs)
									(if (/= k 0) (each (# (sv-emit 'vp-add-ff %0 %1)) terms sums))) '() 0 4)
							(each (# (sv-st %0 (+ out (* (+ (* row 4) (!)) 8)))) sums)) '() 0 4)
					(sv-puts (cat (list scale) sums terms))
					(push vs out))))
		steps)
	(first vs))

(defun sv-mat-vec (at regs)
	;a matrix times a vector that is in registers, to new registers. A
	;vec3 is by the 3 by 3 of the matrix
	(defq n (length regs) x (sv-getf)
		out (map! (lambda () (defq row (!)) (defq acc (sv-getf))
				(each! (lambda (reg) (sv-ld (+ at (* (+ (* row 4) (!)) 8)) (if (= (!) 0) acc x))
						(sv-emit 'vp-mul-ff reg (if (= (!) 0) acc x))
						(if (/= (!) 0) (sv-emit 'vp-add-ff x acc))) (list regs) 0 n)
				acc) '() 0 n))
	(sv-put x)
	(sv-puts regs)
	out)

(defun sv-const (val)
	;a float constant, to a new register, the nearest single, kept as one
	(defq val (sh-double-to-float val))
	(sv-want (sv-const-name val) :r12 (list 'fn-const val)))

;what a function of sys/math may trash, sys/math/trashes.inc, its float
;registers as the singles they are here
(defq *sv_math_trash* (map (# (if (defq i (find %0 +sv_dregs)) (elem-get +sv_fregs i) %0)) +sys_math_trashes))

(defun sv-spill (regs)
	;save the live registers, all of them or those of a list
	(defq saved (if (eql regs :t) (cat live) (filter (# (find %0 regs)) live)))
	(when (nempty? saved)
		(sv-emit 'vp-alloc (* (length saved) 8))
		(each (# (sv-emit (if (find %0 +sv_fregs) 'vp-store-frc 'vp-store-rrc) %0 :rsp (* (!) 8))) saved))
	saved)

(defun sv-unspill (saved)
	(when (nempty? saved)
		(each (# (if (find %0 +sv_fregs)
					(sv-emit 'vp-load-rcf :rsp (* (!) 8) %0)
					(sv-emit 'vp-load-rcr :rsp (* (!) 8) %0))) saved)
		(sv-emit 'vp-free (* (length saved) 8))))

(defun sv-src (regs i)
	;a float goes with every component of a vector
	(elem-get regs (if (= (length regs) 1) 0 i)))

(defun sv-floor (r)
	;floor of a register, in place
	(sv-room 2)
	(defq ri (sv-getr) rf (sv-getf) skip (sv-new-label))
	(sv-emit 'vp-cvt-fr r ri)
	(sv-emit 'vp-cvt-rf ri rf)
	(sv-emit 'vp-ble-ff r rf (sv-q skip))
	(sv-emit 'vp-sub-ff (defq one (sv-const +sv_1)) rf)
	(sv-emit 'vp-label (sv-q skip))
	(sv-emit 'vp-cpy-ff rf r)
	(sv-puts (list ri rf one)))

(defun sv-math (r op)
	;sin, cos, exp, log, tanh, asin, acos or atan of a register, which is given up, to a new
	;register, each by the function of sys/math of the single as it is,
	;the float methods' own, so the two agree to the bit
	(sv-put r)
	(defq saved (sv-spill *sv_math_trash*))
	(unless (eql r :f0) (sv-emit 'vp-cpy-ff r :f0))
	(sv-emit 'call :sys_math (elem-get '(:f_sin :f_cos :f_exp :f_log :f_tanh :f_asin :f_acos :f_atan)
			(find op '(sin cos exp log tanh asin acos atan)))
		(sv-q '(:f0)) (sv-q '(:f0)))
	(defq r (sv-getf))
	(unless (eql r :f0) (sv-emit 'vp-cpy-ff :f0 r))
	(sv-unspill saved)
	r)

(defun sv-pow (x y)
	;x to the power y, both kept, to a new register. The power of the
	;system is of doubles, of the singles, its answer made the nearest single.
	;Each to its place from where it was put by if it was, it may be where
	;the other goes, else from its register, which the call leaves
	(sv-room 1)
	(defq saved (sv-spill *sv_math_trash*))
	(each (lambda (r to)
			(if (defq i (find r saved))
				(sv-emit 'vp-load-rcf :rsp (* i 8) to)
				(sv-emit 'vp-cpy-ff r to)))
		(list x y) '(:f0 :f1))
	(sv-emit 'vp-cvt-fd :f0 :d0)
	(sv-emit 'vp-cvt-fd :f1 :d1)
	(sv-emit 'call :sys_math :d_pow (sv-q '(:d0 :d1)) (sv-q '(:d0)))
	(sv-emit 'vp-cvt-df :d0 :f0)
	(defq r (sv-getf))
	(unless (eql r :f0) (sv-emit 'vp-cpy-ff :f0 r))
	(sv-unspill saved)
	r)

(defun sv-atan2 (y x)
	;the angle of the point x y, both kept, to a new register, by the
	;function of sys/math of the singles, the floats' own. Each to its place
	;from where it was put by if it was, as sv-pow
	(sv-room 1)
	(defq saved (sv-spill *sv_math_trash*))
	(each (lambda (r to)
			(if (defq i (find r saved))
				(sv-emit 'vp-load-rcf :rsp (* i 8) to)
				(sv-emit 'vp-cpy-ff r to)))
		(list y x) '(:f0 :f1))
	(sv-emit 'call :sys_math :f_atan2 (sv-q '(:f0 :f1)) (sv-q '(:f0)))
	(defq r (sv-getf))
	(unless (eql r :f0) (sv-emit 'vp-cpy-ff :f0 r))
	(sv-unspill saved)
	r)

(defun sv-arith (i a ta b tb)
	;one step of + - * /, by the types of the two sides
	(defq va (shader-dim ta) vb (shader-dim tb)
		op (elem-get '(vp-add-ff vp-sub-ff vp-mul-ff vp-div-ff) i))
	(cond
		((eql ta :int)
			(cond
				((= i 3)
					(sv-emit 'vp-div-rr (first b) (first a)))
				((sv-emit (elem-get '(vp-add-rr vp-sub-rr vp-mul-rr) i) (first b) (first a))))
			(sv-puts b) a)
		((or va (not vb))
			;the same shape, or a vector with a float
			(each (# (sv-emit op (sv-src b (!)) %0)) a)
			(sv-puts b) a)
		((or (= i 0) (= i 2))
			;float with a vector, either way round
			(each (# (sv-emit op (first a) %0)) b)
			(sv-puts a) b)
		((= i 1)
			(each (# (sv-emit 'vp-neg-ff %0 %0) (sv-emit 'vp-add-ff (first a) %0)) b)
			(sv-puts a) b)
		(:t (defq tmp (sv-getf))
			(each (# (sv-emit 'vp-cpy-ff (first a) tmp)
					(sv-emit 'vp-div-ff %0 tmp)
					(sv-emit 'vp-cpy-ff tmp %0)) b)
			(sv-put tmp)
			(sv-puts a) b)))

(defun sv-tex-slots (program)
	;room in the frame for the textures of a pixel shader, after its
	;inputs: for each where its pixels are, how wide and how high it is,
	;and how many bytes a row of it is, 8 bytes each. -> where each begins
	(map (lambda (&ignore) (defq at frame_size) (times 4 (sv-slots :int)) at) (shader-textures program)))

(defun sv-buf-slots (program)
	;room in the frame for the buffers of a program, for each where its
	;elements are, found there by its name
	(each (lambda ((name &ignore)) (push vars (list name (sv-slots :int)))) (shader-buffers program)))

(defun sv-tex-coord (r limit)
	;a place of 0 to 1 that goes round again, in a float register, as
	;which pixel of that many it is, to a new int register. limit is
	;where in the frame the many is. The float register is used up
	(defq tmp (sv-getf) rl (sv-getr) ri (sv-getr) ok (sv-new-label) low (sv-new-label))
	(sv-emit 'vp-cpy-ff r tmp)
	(sv-floor tmp)
	(sv-emit 'vp-sub-ff tmp r)
	(sv-emit 'vp-load-rcr :r13 limit rl)
	(sv-emit 'vp-cvt-rf rl tmp)
	(sv-emit 'vp-mul-ff tmp r)
	(sv-floor r)
	(sv-emit 'vp-cvt-fr r ri)
	(sv-emit 'vp-blt-rr rl ri (sv-q ok))
	(sv-emit 'vp-cpy-rr rl ri)
	(sv-emit 'vp-sub-cr 1 ri)
	(sv-emit 'vp-label (sv-q ok))
	(sv-emit 'vp-bge-cr 0 ri (sv-q low))
	(sv-emit 'vp-xor-rr ri ri)
	(sv-emit 'vp-label (sv-q low))
	(sv-put tmp) (sv-put rl)
	ri)

(defun sv-tex-wrap (r limit)
	;a place of 0 to 1 that goes round again, in a float register, used
	;up, as the two pixels of that many either side of it, round again,
	;and how far it is from the first to the second, of 256: three new int
	;registers. limit is where in the frame the many is
	(defq rl (sv-getr) fl (sv-getf) tmp (sv-getf) i0 (sv-getr) i1 (sv-getr)
		low (sv-new-label) ok (sv-new-label))
	(sv-emit 'vp-cpy-ff r tmp)
	(sv-floor tmp)
	(sv-emit 'vp-sub-ff tmp r)
	(sv-emit 'vp-load-rcr :r13 limit rl)
	(sv-emit 'vp-cvt-rf rl fl)
	(sv-emit 'vp-mul-ff fl r)
	(sv-emit 'vp-sub-ff (defq k (sv-const +sv_half)) r)
	(sv-put k)
	(sv-emit 'vp-cpy-ff r tmp)
	(sv-floor tmp)
	(sv-emit 'vp-sub-ff tmp r)
	(sv-emit 'vp-cvt-fr tmp i0)
	(sv-emit 'vp-bge-cr 0 i0 (sv-q low))
	(sv-emit 'vp-add-rr rl i0)
	(sv-emit 'vp-label (sv-q low))
	(sv-emit 'vp-cpy-rr i0 i1)
	(sv-emit 'vp-add-cr 1 i1)
	(sv-emit 'vp-blt-rr rl i1 (sv-q ok))
	(sv-emit 'vp-xor-rr i1 i1)
	(sv-emit 'vp-label (sv-q ok))
	(sv-emit 'vp-mul-ff (setq k (sv-const +sv_256)) r)
	(sv-emit 'vp-cvt-fr r rl)
	(sv-puts (list k fl tmp r))
	(list i0 i1 rl))

(defun sv-tex-spread (r t)
	;a pixel of 32 bits in r, each of its four bytes to 16 bits of its own,
	;blue, red, green and alpha from the bottom, so all four are weighed
	;and added at once with no carry from one to the next. t is used
	(sv-emit 'vp-cpy-rr r t)
	(sv-emit 'vp-shr-cr 8 t)
	(sv-emit 'vp-and-cr 0x00ff00ff t)
	(sv-emit 'vp-and-cr 0x00ff00ff r)
	(sv-emit 'vp-shl-cr 32 t)
	(sv-emit 'vp-or-rr t r))

(defun sv-tex-mix (a b w t)
	;two spread pixels, a and b, the second weighed w of 256, the first the
	;rest, to a, spread. b and t are used
	(sv-emit 'vp-cpy-cr 256 t)
	(sv-emit 'vp-sub-rr w t)
	(sv-emit 'vp-mul-rr t a)
	(sv-emit 'vp-mul-rr w b)
	(sv-emit 'vp-add-rr b a)
	(sv-emit 'vp-shr-cr 8 a)
	(sv-emit 'vp-cpy-cr 0x00ff00ff00ff00ff t)
	(sv-emit 'vp-and-rr t a))

(defun sv-tex-row (y x0 x1 w)
	;the two pixels of a row, where it starts in y, at x0 and x1, mixed by
	;w, to y, spread
	(defq b (sv-getr) t (sv-getr))
	(sv-emit 'vp-cpy-rr y b)
	(sv-emit 'vp-add-rr x1 b)
	(sv-emit 'vp-load-rcr-ui b 0 b)
	(sv-emit 'vp-add-rr x0 y)
	(sv-emit 'vp-load-rcr-ui y 0 y)
	(sv-tex-spread y t)
	(sv-tex-spread b t)
	(sv-tex-mix y b w t)
	(sv-puts (list b t)))

(defun sv-texture-mip (at uv)
	;the color of a picture at a place, read filtered, (deftexture name
	;:mip), four new float registers: the four pixels round it blended, as
	;much of each as it is near, round again at the edges, the bytes of
	;all four at once in one register. The copies each half the size a GPU
	;reads far off are not had, it is the picture as it is. A picture of
	;no width is none, and is nothing
	(sv-room 8)
	(defq out (map! (lambda () (sv-getf)) '() 0 4) k (sv-const +sv_255)
		l_none (sv-new-label) l_end (sv-new-label) rw (sv-getr))
	(sv-emit 'vp-load-rcr :r13 (+ at 8) rw)
	(sv-emit 'vp-beq-cr 0 rw (sv-q l_none))
	(sv-put rw)
	(bind '(x0 x1 wx) (sv-tex-wrap (first uv) (+ at 8)))
	(bind '(y0 y1 wy) (sv-tex-wrap (second uv) (+ at 16)))
	;where the two rows start
	(sv-emit 'vp-shl-cr 2 x0)
	(sv-emit 'vp-shl-cr 2 x1)
	(defq t (sv-getr))
	(sv-emit 'vp-load-rcr :r13 (+ at 24) t)
	(sv-emit 'vp-mul-rr t y0)
	(sv-emit 'vp-mul-rr t y1)
	(sv-emit 'vp-load-rcr :r13 at t)
	(sv-emit 'vp-add-rr t y0)
	(sv-emit 'vp-add-rr t y1)
	(sv-put t)
	(sv-tex-row y0 x0 x1 wx)
	(sv-tex-row y1 x0 x1 wx)
	(sv-puts (list x0 x1 wx))
	(setq t (sv-getr))
	(sv-tex-mix y0 y1 wy t)
	;the four bytes back to 32 bits
	(sv-emit 'vp-cpy-rr y0 y1)
	(sv-emit 'vp-shr-cr 24 y1)
	(sv-emit 'vp-and-cr 0x00ff00ff y0)
	(sv-emit 'vp-or-rr y1 y0)
	(each (lambda (r shift)
			(sv-emit 'vp-cpy-rr y0 t)
			(if (/= shift 0) (sv-emit 'vp-shr-cr shift t))
			(sv-emit 'vp-and-cr 0xff t)
			(sv-emit 'vp-cvt-rf t r)
			(sv-emit 'vp-div-ff k r)) out '(16 8 0 24))
	(sv-emit 'vp-jmp (sv-q l_end))
	(sv-emit 'vp-label (sv-q l_none))
	;nothing, a number less itself
	(each (# (sv-emit 'vp-cpy-ff k %0) (sv-emit 'vp-sub-ff k %0)) out)
	(sv-emit 'vp-label (sv-q l_end))
	(sv-puts (list y0 y1 wy t k))
	out)

(defun sv-texture (at uv)
	;the color of a picture at a place, four new float registers. at is
	;where in the frame the picture is said, uv the two registers of the
	;place, which are used up. The one pixel the place is in. A picture
	;of no width is none, and is nothing
	(sv-room 8)
	(defq out (map! (lambda () (sv-getf)) '() 0 4) k (sv-const +sv_255)
		l_none (sv-new-label) l_end (sv-new-label) rw (sv-getr))
	(sv-emit 'vp-load-rcr :r13 (+ at 8) rw)
	(sv-emit 'vp-beq-cr 0 rw (sv-q l_none))
	(sv-put rw)
	(defq rx (sv-tex-coord (first uv) (+ at 8)) ry (sv-tex-coord (second uv) (+ at 16)) rt (sv-getr))
	(sv-emit 'vp-load-rcr :r13 (+ at 24) rt)
	(sv-emit 'vp-mul-rr rt ry)
	(sv-emit 'vp-shl-cr 2 rx)
	(sv-emit 'vp-add-rr rx ry)
	(sv-emit 'vp-load-rcr :r13 at rt)
	(sv-emit 'vp-add-rr rt ry)
	(sv-emit 'vp-load-rcr-ui ry 0 rx)
	(each (lambda (r shift)
			(sv-emit 'vp-cpy-rr rx rt)
			(if (/= shift 0) (sv-emit 'vp-shr-cr shift rt))
			(sv-emit 'vp-and-cr 0xff rt)
			(sv-emit 'vp-cvt-rf rt r)
			(sv-emit 'vp-div-ff k r)) out '(16 8 0 24))
	(sv-emit 'vp-jmp (sv-q l_end))
	(sv-emit 'vp-label (sv-q l_none))
	;nothing, a number less itself
	(each (# (sv-emit 'vp-cpy-ff k %0) (sv-emit 'vp-sub-ff k %0)) out)
	(sv-emit 'vp-label (sv-q l_end))
	(sv-puts (list rx ry rt k))
	(sv-puts uv)
	out)

(defun sv-int (node)
	; (sv-int node) -> :nil | num
	;the number an int expression is, if it is one written there, or a
	;constant that is one: it goes in the instruction, and is not loaded
	(bind '(type tag a &rest more) node)
	(if (eql type :int)
		(case tag
			(:lit a)
			(:var (if (eql (last more) :const) (. ints :find a))))))

(defun sv-index (node)
	; (sv-index node) -> (node num)
	;where an element of a buffer is, as what is to be worked out and how
	;many on from there, that goes in the load or the store: the numbers
	;of a sum of ints
	(defq far 0)
	(when (lmatch? (slice node 1 3) '(:op +))
		(defq args (last node) left (filter (# (not (sv-int %0))) args)
			sum (reduce (# (+ %0 (ifn (sv-int %1) 0))) args 0))
		(and (nempty? left) (< (length left) (length args)) (<= 0 sum +sv_far_most)
			(setq far sum node (if (= (length left) 1) (first left) (list :int :op '+ left)))))
	(list node far))

(defun sv-simple? (node)
	; (sv-simple? node) -> :t | :nil
	;is an int a variable, in its slot, and no number
	(and (eql (second node) :var) (not (sv-int node))))

(defun sv-calls? (node)
	;does this expression call a function of the shader ? Walked with a
	;list as the stack of what is still to be looked at
	(defq stack (list node) found :nil)
	(while (and (not found) (nempty? stack))
		(bind '(type tag a &optional b) (pop stack))
		(case tag
			(:user (setq found :t))
			(:swz (push stack b))
			(:op (each (# (push stack %0)) b))))
	found)

;An expression is a tree, and code for it is made without a function that
;calls itself, there is no stack to spare for one. The tree is first laid
;out as a list of steps, in the order the code is to come, (sv-lin), with a
;list as the stack of what is still to be laid out, as (flatten) does it.
;A step is then one of these, and (sv-run) does them one after another,
;with a list of the values so far, the registers each is in. Statements are
;laid out so too, (sv-lin-stmt), and so a small function can be written in
;place of a call of it, (sv-lin-call), its statements more steps of the one
;list. What is in a register yet is then not loaded again.

(defun sv-leaf (node)
	;a value with nothing under it, the registers that hold it
	(bind '(type tag a &optional b) node)
	(case tag
		(:lit (cond
				((eql type :float) (list (sv-const (str-to-double a))))
				(:t (sv-emit 'vp-cpy-cr (cond ((eql type :int) a) (a 1) (0)) (defq r (sv-getr)))
					(list r))))
		(:var (cond
				((defq number (sv-int node)) (sv-emit 'vp-cpy-cr number (defq r (sv-getr))) (list r))
				((sv-load type (sv-var a)))))
		(:buf (sv-emit 'vp-load-rcr :r13 (sv-var a) (defq r (sv-getr))) (list r))
		(:t ;parts of a variable, only the parts asked for are loaded
			(defq offset (sv-var (third b)))
			(map (# (sv-ldn (+ offset (* %0 8)))) a))))

(defun sv-apply (node a b c)
	;a built in op whose args are all worked out before it, they are in a,
	;b and c, as many as it has
	(bind '(type & op args &optional far) node)
	(defq types (map (const first) args) ta (first types) va (shader-dim ta))
	(cond
		((eql op 'texture)
			;read filtered if it is said to be, (shader-texture-mips)
			(defq ti (elem-get (first args) 3))
			((if (bits? tex_mips (<< 1 ti)) sv-texture-mip sv-texture) (elem-get tex_at ti) a))
		((eql op 'elem-get)
			;an element of a buffer, 32 bits, a float a single as it is
			(sv-emit 'vp-shl-cr 2 (first b))
			(sv-emit 'vp-add-rr (first b) (first a))
			(sv-puts b)
			(cond
				((eql ta :fbuf)
					(sv-emit 'vp-load-rcf (first a) (* far 4) (defq r (sv-getf)))
					(sv-puts a) (list r))
				(:t (sv-emit 'vp-load-rcr-i (first a) (* far 4) (first a)) a)))
		((defq i (find op '(<< >>)))
			(sv-emit (if (= i 0) 'vp-shl-rr 'vp-asr-rr) (first b) (first a))
			(sv-puts b) a)
		((eql op 'float)
			(cond
				((eql ta :int)
					(sv-emit 'vp-cvt-rf (first a) (defq r (sv-getf)))
					(sv-puts a) (list r))
				(a)))
		((eql op 'int)
			(cond
				((eql ta :float)
					(sv-emit 'vp-cvt-fr (first a) (defq r (sv-getr)))
					(sv-puts a) (list r))
				(a)))
		((defq i (find op '(sin cos sqrt abs floor fract exp log tanh asin acos atan)))
			(case i
				((0 1 6 7 8 9 10 11) (defq n (length a))
					(times n (push a (sv-math (first a) op))
						(setq a (rest a)))
					a)
				(2 (each (# (sv-emit 'vp-sqrt-ff %0 %0)) a) a)
				(3 (each (# (sv-emit 'vp-abs-ff %0 %0)) a) a)
				(4 (each (const sv-floor) a) a)
				(:t (defq tmp (sv-getf))
					(each (# (sv-emit 'vp-cpy-ff %0 tmp)
							(sv-floor tmp)
							(sv-emit 'vp-sub-ff tmp %0)) a)
					(sv-put tmp) a)))
		((defq i (find op '(min max mod)))
			(cond
				((< i 2)
					(each (# (sv-emit (if (= i 0) 'vp-min-ff 'vp-max-ff) (sv-src b (!)) %0)) a))
				(:t (defq tmp (sv-getf))
					(each (# (sv-emit 'vp-cpy-ff %0 tmp)
							(sv-emit 'vp-div-ff (sv-src b (!)) tmp)
							(sv-floor tmp)
							(sv-emit 'vp-mul-ff (sv-src b (!)) tmp)
							(sv-emit 'vp-sub-ff tmp %0)) a)
					(sv-put tmp)))
			(sv-puts b) a)
		((eql op 'pow)
			(defq regs (map (const sv-pow) a b))
			(sv-puts a) (sv-puts b) regs)
		((eql op 'atan2)
			(defq regs (map (const sv-atan2) a b))
			(sv-puts a) (sv-puts b) regs)
		((eql op 'clamp)
			(each (# (sv-emit 'vp-max-ff (sv-src b (!)) %0)
					(sv-emit 'vp-min-ff (sv-src c (!)) %0)) a)
			(sv-puts b) (sv-puts c) a)
		((eql op 'mix)
			(each (# (sv-emit 'vp-sub-ff %0 %1)
					(sv-emit 'vp-mul-ff (sv-src c (!)) %1)
					(sv-emit 'vp-add-ff %1 %0)) a b)
			(sv-puts b) (sv-puts c) a)
		((eql op 'dot)
			(each (# (sv-emit 'vp-mul-ff %1 %0)) a b)
			(each! (# (sv-emit 'vp-add-ff %0 (first a))) (list a) 1)
			(sv-puts b) (each! (const sv-put) (list a) 1) (list (first a)))
		((eql op 'length)
			(cond
				(va (each (# (sv-emit 'vp-mul-ff %0 %0)) a)
					(each! (# (sv-emit 'vp-add-ff %0 (first a))) (list a) 1)
					(sv-emit 'vp-sqrt-ff (first a) (first a))
					(each! (const sv-put) (list a) 1) (list (first a)))
				(:t (sv-emit 'vp-abs-ff (first a) (first a)) a)))
		((eql op 'normalize)
			(defq acc (sv-getf) tmp (sv-getf))
			(sv-emit 'vp-cpy-ff (first a) acc)
			(sv-emit 'vp-mul-ff acc acc)
			(each! (# (sv-emit 'vp-cpy-ff %0 tmp)
					(sv-emit 'vp-mul-ff tmp tmp)
					(sv-emit 'vp-add-ff tmp acc)) (list a) 1)
			(sv-emit 'vp-sqrt-ff acc acc)
			(each (# (sv-emit 'vp-div-ff acc %0)) a)
			(sv-put acc) (sv-put tmp) a)
		((eql op 'cross)
			(defq tmp (sv-getf)
				regs (map (lambda (i j)
						(sv-emit 'vp-cpy-ff (elem-get a i) (defq r (sv-getf)))
						(sv-emit 'vp-mul-ff (elem-get b j) r)
						(sv-emit 'vp-cpy-ff (elem-get a j) tmp)
						(sv-emit 'vp-mul-ff (elem-get b i) tmp)
						(sv-emit 'vp-sub-ff tmp r)
						r) '(1 2 0) '(2 0 1)))
			(sv-put tmp) (sv-puts a) (sv-puts b) regs)
		((eql op 'reflect)
			;i - 2 * dot(n, i) * n
			(defq acc (sv-getf) tmp (sv-getf))
			(sv-emit 'vp-cpy-ff (first a) acc)
			(sv-emit 'vp-mul-ff (first b) acc)
			(each! (# (sv-emit 'vp-cpy-ff %0 tmp)
					(sv-emit 'vp-mul-ff %1 tmp)
					(sv-emit 'vp-add-ff tmp acc)) (list a b) 1)
			(sv-emit 'vp-add-ff acc acc)
			(each (# (sv-emit 'vp-mul-ff acc %1)
					(sv-emit 'vp-sub-ff %1 %0)) a b)
			(sv-put acc) (sv-put tmp) (sv-puts b) a)))

(defun sv-func (name)
	; (sv-func name) -> a +sv_func
	(some (# (if (eql (first %0) name) %0)) finfo))

(defun sv-lin-call (node)
	; (sv-lin-call node) -> items
	;a call of a function of the shader, each arg and what is done with it,
	;but one that is the same variable to every call, (sv-same). Then its
	;statements, if it is one that is written in place, or the call
	(bind '(type tag a &optional b) node)
	(bind '(& & offsets & scope block) (defq func (sv-func a)))
	(defq items (list (list :user_begin)))
	(each (# (if %1 (push items (list :expr %0) (list :user_arg node (!))))) b offsets)
	(cond
		(block (push items (list :enter func))
			(each (# (push items (list :stmt %0))) block)
			(push items (list :leave node)))
		((push items (list :user_call node))))
	items)

(defun sv-ways? (block)
	; (sv-ways? block) -> :t | :nil
	;is there more than one way through some statements
	(some (# (find (first %0) '(:if :for))) block))

(defun sv-lin-stmt (stmt)
	; (sv-lin-stmt stmt) -> items
	;the steps of a statement. A label is in a cell, a list of it, that is
	;made as the steps are done
	(bind '(tag &optional a b c d) stmt)
	(case tag
		(:defq (list (list :define a (first b) b)))
		(:setq (if (eql (first b) :mat4) (list (list :set_mat a b))
				(list (list :expr b) (list :set a (first b)))))
		(:setsw (list (list :expr c) (list :set_parts a b)))
		(:if (defq l_else (list :nil) l_end (list :nil) items (list (list :new_label l_else) (list :branch a l_else :nil)))
			(each (# (push items (list :stmt %0))) b)
			(when (nempty? c)
				(push items (list :new_label l_end) (list :jmp l_end)))
			(push items (list :label l_else))
			(when (nempty? c)
				(each (# (push items (list :stmt %0))) c)
				(push items (list :label l_end)))
			items)
		(:for ;a loop's end is a number, or a constant worked out
			(defq loop (list :nil :nil :nil) number (sv-int c) items (list (list :for_new loop) (list :expr b) (list :for_top a loop)))
			(unless number (push items (list :expr c)))
			(push items (list :for_end number loop))
			(each (# (push items (list :stmt %0))) d)
			(push items (list :for_next loop))
			items)
		(:break (list (list :break)))
		(:elemset ;an element of a buffer, the value then where it goes
			(bind '(where far) (sv-index b))
			(if (sv-simple? where) (list (list :expr c) (list :element_set a where far (first c)))
				(list (list :expr c) (list :expr where) (list :elem_set a (first c) far))))
		(:return (cond
				((not a) (list (list :return)))
				;a matrix is copied to where what is given goes
				((eql (first a) :mat4) (list (list :give_mat a) (list :return)))
				((list (list :expr a) (list :give (first a)) (list :return)))))
		(:t (list))))

(defun sv-lin-expr (node)
	;the steps of an expression, those under it still to be laid out
	(bind '(type tag a &optional b) node)
	(case tag
		((:lit :var :buf) (list (list :leaf node)))
		(:swz (if (eql (second b) :var) (list (list :leaf node))
				(list (list :expr b) (list :swz node))))
		(:user (sv-lin-call node))
		(:t (bind '(type & op args) node)
			(defq types (map (const first) args))
			(cond
				((find :mat4 types)
					;matrices times a vector, the vector is last
					(list (list :expr (last args)) (list :mat4 node)))
				((defq i (find op '(logand logior logxor)))
					(defq items (list (list :expr (first args))))
					(each! (# (if (defq number (sv-int %0)) (push items (list :bits_by i number))
						(push items (list :expr %0) (list :bits i)))) (list args) 1)
					items)
				((defq i (find op '(+ - * /)))
					(cond
						((and (> (length args) 1) (eql type :int) (/= i 3))
							;a number first of a sum or a product goes last
							(and (/= i 1) (sv-int (first args)) (setq args (cat (rest args) (list (first args)))))
							(defq items (list (list :expr (first args))))
							(each! (# (if (defq number (sv-int %0)) (push items (list :arith_by i number))
								(push items (list :expr %0) (list :arith i :int :int)))) (list args) 1)
							items)
						((> (length args) 1)
							(defq items (list (list :expr (first args))) ta (first types))
							(each! (# (push items (list :expr %0) (list :arith i ta %1))
									(setq ta (if (shader-dim ta) ta %1))) (list args types) 1)
							items)
						((list (list :expr (first args)) (list :neg (first types))))))
				((find op '(< <= > >= = /= and or not))
					;a bool as a value
					(defq cell (list :nil))
					(list (list :bool_begin cell) (list :branch node cell :t) (list :bool_end cell)))
				;a texture is known by where it is in the frame, only the
				;place is worked out
				((eql op 'texture)
					(list (list :expr (second args)) (list :apply node 1)))
				((eql op 'elem-get)
					(bind '(at far) (sv-index (second args)))
					(if (sv-simple? at) (list (list :element (first args) at far))
						(list (list :expr (first args)) (list :expr at) (list :apply (list type :op op args far) 2))))
				;the CPU draws no sub-frames, the frame is never moved
				((eql op 'jitter)
					(defq zero (list :float :lit (sh-decimal 0.0)))
					(list (list :vec_begin) (list :expr zero) (list :vec_part :float)
						(list :expr zero) (list :vec_part :float) (list :vec_end :vec2)))
				((find op '(vec2 vec3 vec4))
					(defq items (list (list :vec_begin)))
					(each (# (push items (list :expr %0) (list :vec_part (first %0)))) args)
					(push items (list :vec_end type)))
				(:t ;the args, as many as the op has, and then the op
					(defq n (cond
							((find op '(float int sin cos sqrt abs floor fract exp log tanh asin acos atan length normalize)) 1)
							((find op '(clamp mix)) 3)
							(2))
						items (map! (# (list :expr %0)) (list args) 0 n))
					(push items (list :apply node n)))))))

(defun sv-lin-branch (node cell sense)
	;the steps of a jump to a label if a bool is as sense says. The label
	;is in a cell, a list of it, it may not be made till the steps are done
	(bind '(type tag a &optional b) node)
	(cond
		((and (eql tag :op) (defq i (find a '(< <= > >= = /=))))
			(defq real (eql (first (first b)) :float) number (unless real (sv-int (second b))))
			(cond
				(number (list (list :expr (first b)) (list :br_by (if sense i (elem-get '(3 2 1 0 5 4) i)) number cell)))
				(sense (list (list :expr (first b)) (list :expr (second b)) (list :br_cmp i real cell)))
				((not real) (list (list :expr (first b)) (list :expr (second b))
					(list :br_cmp (elem-get '(3 2 1 0 5 4) i) real cell)))
				;of floats the opposite compare is not the test not taken, a
				;NaN takes neither, as a GPU has it: the test's own branch
				;goes past a jump to the label
				(:t (defq skip (list :nil))
					(list (list :expr (first b)) (list :expr (second b)) (list :new_label skip)
						(list :br_cmp i real skip) (list :jmp cell) (list :label skip)))))
		((and (eql tag :op) (eql a 'not))
			(list (list :branch (first b) cell (not sense))))
		((and (eql tag :op) (find a '(and or)))
			(cond
				((eql (eql a 'and) (not sense))
					;any one of them settles it
					(map (# (list :branch %0 cell sense)) b))
				(:t (defq skip (list :nil) items (list (list :new_label skip)))
					(each! (# (push items (list :branch %0 skip (not sense)))) (list b) 0 -2)
					(push items (list :branch (last b) cell sense) (list :label skip)))))
		((list (list :expr node) (list :br_val sense cell)))))

(defun sv-lin (items)
	; (sv-lin items) -> steps
	;lay out what is to be done, in order. What is still to be laid out is
	;on a stack, a list, and the next thing is the last of it
	(defq steps (list) stack (reverse items))
	(while (defq item (pop stack))
		(case (first item)
			(:expr (reach (# (push stack %0)) (sv-lin-expr (second item))))
			(:branch (reach (# (push stack %0)) (sv-lin-branch (second item) (third item) (elem-get item 3))))
			(:stmt (reach (# (push stack %0)) (sv-lin-stmt (second item))))
			(:define (if (eql (third item) :mat4) (push steps item)
				(push stack (list :defined (second item) (third item)) (list :expr (elem-get item 3)))))
			(:t (push steps item))))
	steps)

(defun sv-return ()
	;the end of a function, or of one in place of a call. A return that is the
	;last thing has no jump to make
	(and (eql (first (last code)) 'vp-jmp) (eql (second (second (last code))) ret_label)
		(pop code))
	(sv-emit 'vp-label (sv-q ret_label)))

(defun sv-run (steps)
	; (sv-run steps) -> values
	;do the steps, the code comes out as they are done. The values are a
	;stack, a list, each the registers a value is in. While it waits there
	;it may have to give some up, (sv-evict), so it is had back as it is
	;taken, (sv-back)
	(defq waiting (list) calls (list))
	(each (lambda ((kind &optional p0 p1 p2 p3))
			(case kind
				(:define ;a matrix. A product is in slots of its own already, and they are
					;the variable. Another variable is copied, it may be set later
					(defq at (sv-mat p2))
					(when (eql (second p2) :var)
						(sv-mat-copy at (defq to (sv-slots :mat4)))
						(setq at to))
					(push vars (list p0 at)))
				(:defined (defq regs (sv-back (pop waiting)) offset (sv-slots p1))
					(push vars (list p0 offset))
					;a function's own, (sv-unread)
					(and own (sh-float? p1) (times (length regs) (push own (+ offset (* (!) 8)))))
					(sv-store regs p1 offset)
					(sv-puts regs))
				(:set_mat (sv-mat-copy (sv-mat p1) (sv-var p0)))
				(:set (defq regs (sv-back (pop waiting)))
					(sv-store regs p1 (sv-var p0))
					(sv-puts regs))
				(:set_parts (defq regs (sv-back (pop waiting)) offset (sv-var p0))
					(each (# (sv-stf %0 (sv-at (+ offset (* %1 8))))) regs p1)
					(sv-puts regs))
				(:elem_set (defq at (sv-back (pop waiting)) regs (sv-back (pop waiting)))
					(sv-emit 'vp-shl-cr 2 (first at))
					(sv-emit 'vp-load-rcr :r13 (sv-var p0) (defq r (sv-getr)))
					(sv-emit 'vp-add-rr (first at) r)
					(cond
						((eql p1 :float)
							;the single as it is
							(sv-emit 'vp-store-frc (first regs) r (* p2 4)))
						((sv-emit 'vp-store-rrc-i (first regs) r (* p2 4))))
					(sv-puts regs) (sv-puts at) (sv-put r))
				(:element (defq r (sv-place (sv-var (third p0)) (sv-var (third p1))))
					(if (eql (first p0) :fbuf) (sv-emit 'vp-load-rcf r (* p2 4) (defq to (sv-getf)))
						(sv-emit 'vp-load-rcr-i r (* p2 4) (defq to (sv-getr))))
					(push waiting (list to)))
				(:element_set (defq regs (sv-back (pop waiting)) r (sv-place (sv-var p0) (sv-var (third p1))))
					(sv-emit (if (eql p3 :float) 'vp-store-frc 'vp-store-rrc-i) (first regs) r (* p2 4))
					(sv-puts regs))
				;a loop is (offset top exit), its counter's slot and its labels
				(:for_new (elem-set (elem-set (elem-set p0 0 (sv-slots :int)) 1 (sv-new-label)) 2 (sv-new-label)))
				(:for_top (defq regs (sv-back (pop waiting)))
					(bind '(offset l_top l_exit) p1)
					(push vars (list p0 offset))
					(sv-store regs :int offset)
					(sv-puts regs)
					(sv-emit 'vp-label (sv-q l_top))
					(sv-forget)
					(push waiting (sv-load :int offset)))
				(:for_end (bind '(& & l_exit) p1)
					(cond
						(p0 (sv-emit 'vp-bge-cr p0 (first (last waiting)) (sv-q l_exit)))
						(:t (defq end (sv-back (pop waiting)))
							(sv-emit 'vp-bge-rr (first end) (first (last waiting)) (sv-q l_exit))
							(sv-puts end)))
					(sv-puts (pop waiting))
					(push loops l_exit))
				(:for_next (bind '(offset l_top l_exit) p0)
					(pop loops)
					(defq regs (sv-load :int offset))
					(sv-emit 'vp-add-cr 1 (first regs))
					(sv-store regs :int offset)
					(sv-puts regs)
					(sv-emit 'vp-jmp (sv-q l_top))
					(sv-emit 'vp-label (sv-q l_exit)))
				(:break (sv-emit 'vp-jmp (sv-q (last loops))))
				(:give_mat (defq at (sv-mat p0 ret_offset))
					(if (/= at ret_offset) (sv-mat-copy at ret_offset)))
				(:give (defq regs (sv-back (pop waiting)))
					(sv-store regs p0 ret_offset)
					(sv-puts regs))
				(:return (sv-emit 'vp-jmp (sv-q ret_label)))
				(:enter ;a function in place of a call, its args in their slots. What waits
					;stays in its registers, or gives them up as any value may; but if there
					;are ways through it, that is before the first of them
					(bind '(& & & result scope block) p0)
					(pop waiting)
					(if (sv-ways? block) (sv-room (length +sv_fregs)))
					;integers that wait are put by if it may want for registers
					(defq kept (if (< (length free_r) +sv_inline_ints) (filter (# (find %0 +sv_rregs)) live) (list))
						slots (map (lambda (r) (sv-emit 'vp-store-rrc r :r13 (defq at (sv-slots :int))) (sv-put r) at) kept))
					(push calls (list vars loops ret_offset ret_label kept slots))
					(setq vars (cat scope) loops (list) ret_offset result ret_label (sv-new-label)))
				(:leave ;a return that is the last thing has no jump to make
					(sv-return)
					(defq given ret_offset)
					(bind '(were_vars were_loops were_offset were_label kept slots) (pop calls))
					(setq vars were_vars loops were_loops ret_offset were_offset ret_label were_label)
					(each (lambda (r at)
						(setq free_r (filter (# (nql %0 r)) free_r))
						(push live r)
						(sv-emit 'vp-load-rcr :r13 at r)) kept slots)
					(push waiting (sv-load (first p0) given)))
				(:leaf (push waiting (sv-leaf p0)))
				(:swz (bind '(type tag a &optional b) p0)
					(defq regs (sv-back (pop waiting)) used (list)
						out (map (# (defq r (elem-get regs %0))
								(cond
									((find r used)
										(sv-emit 'vp-cpy-ff r (defq r (sv-getf))) r)
									((push used r) r))) a))
					(sv-puts (filter (# (not (find %0 used))) regs))
					(push waiting out))
				(:apply (defq c (if (> p1 2) (sv-back (pop waiting))) b (if (> p1 1) (sv-back (pop waiting)))
						a (sv-back (pop waiting)))
					(push waiting (sv-apply p0 a b c)))
				(:arith (defq b (sv-back (pop waiting)) a (sv-back (pop waiting)))
					(push waiting (sv-arith p0 a p1 b p2)))
				(:arith_by (sv-emit (elem-get '(vp-add-cr vp-sub-cr vp-mul-cr) p0) p1 (first (last waiting))))
				(:bits_by (sv-emit (elem-get '(vp-and-cr vp-or-cr vp-xor-cr) p0) p1 (first (last waiting))))
				(:bits (defq b (pop waiting) a (last waiting))
					(sv-emit (elem-get '(vp-and-rr vp-or-rr vp-xor-rr) p0) (first b) (first a))
					(sv-puts b))
				(:neg (push waiting (defq a (sv-back (pop waiting))))
					(cond
						((eql p0 :int)
							(sv-emit 'vp-cpy-rr (first a) (defq tmp (sv-getr)))
							(sv-emit 'vp-xor-rr (first a) (first a))
							(sv-emit 'vp-sub-rr tmp (first a))
							(sv-put tmp))
						((each (# (sv-emit 'vp-neg-ff %0 %0)) a))))
				(:mat4 (bind '(type & op args) p0)
					(defq v (sv-back (pop waiting)))
					;each matrix is applied to the vector in turn, the nearest first
					(each! (# (setq v (sv-mat-vec (sv-mat %0) v))) (list args) -2 0)
					(push waiting v))
				(:bool_begin (defq r (sv-getr))
					;what waits gives up all it has before the jumps, none can
					;between them, (sv-room)
					(sv-room (length +sv_fregs))
					(elem-set p0 0 (sv-new-label))
					(sv-emit 'vp-cpy-cr 1 r)
					(push waiting (list r)))
				(:bool_end (sv-emit 'vp-cpy-cr 0 (first (last waiting)))
					(sv-emit 'vp-label (sv-q (first p0))))
				(:vec_begin (push waiting (list)))
				(:vec_part (defq a (sv-back (pop waiting)) regs (last waiting))
					(cond
						((eql p0 :int)
							(sv-emit 'vp-cvt-rf (first a) (defq r (sv-getf)))
							(sv-puts a) (push regs r))
						((each (# (push regs %0)) a))))
				(:vec_end (defq regs (sv-back (last waiting)))
					(while (< (length regs) (shader-dim p0))
						(sv-emit 'vp-cpy-ff (first regs) (defq r (sv-getf)))
						(push regs r)))
				(:user_begin (push waiting (list)))
				(:user_arg (bind '(type tag a &optional b) p0)
					(bind '(& label offsets &ignore) (sv-func a))
					;a value can go to its parameter slot at once if no later
					;arg can call a function, else all are held till the end
					(defq regs (pop waiting) held (last waiting) arg (elem-get b p1))
					(push held (list regs (first arg) (elem-get offsets p1)))
					(unless (some! sv-calls? (list b) :nil (inc p1))
						;those in registers first, so there is room for those
						;that gave theirs up
						(defq args (cat held))
						(clear held)
						(each (lambda ((regs type offset))
								(each (# (unless (num? %0)
										(sv-store-part %0 type (+ offset (* (!) 8)))
										(sv-put %0))) regs)) args)
						(each (lambda ((regs type offset))
								(each (# (when (num? %0)
										(defq r (sv-want %0 :r13 %0))
										(sv-store-part r type (+ offset (* (!) 8)))
										(sv-put r))) regs)) args)))
				(:user_call (bind '(type tag a &optional b) p0)
					(bind '(& label & result &ignore) (sv-func a))
					(pop waiting)
					(sv-room (ifn (shader-dim type) 1))
					(defq saved (sv-spill :t))
					(sv-emit 'vp-call (sv-q label))
					(defq regs (sv-load type result))
					(sv-unspill saved)
					(push waiting regs))
				(:br_cmp (defq y (sv-back (pop waiting)) x (sv-back (pop waiting)))
					(sv-emit (elem-get (if p1
								'(vp-blt-ff vp-ble-ff vp-bgt-ff vp-bge-ff vp-beq-ff vp-bne-ff)
								'(vp-blt-rr vp-ble-rr vp-bgt-rr vp-bge-rr vp-beq-rr vp-bne-rr)) p0)
						(first y) (first x) (sv-q (first p2)))
					(sv-puts x) (sv-puts y))
				(:br_by (defq x (pop waiting))
					(sv-emit (elem-get '(vp-blt-cr vp-ble-cr vp-bgt-cr vp-bge-cr vp-beq-cr vp-bne-cr) p0) p1 (first x) (sv-q (first p2)))
					(sv-puts x))
				(:br_val (defq r (pop waiting))
					(sv-emit (if p0 'vp-bne-cr 'vp-beq-cr) 0 (first r) (sv-q (first p1)))
					(sv-puts r))
				(:new_label (elem-set p0 0 (sv-new-label)))
				(:jmp (sv-emit 'vp-jmp (sv-q (first p0))))
				(:label (sv-emit 'vp-label (sv-q (first p0))))))
		steps)
	waiting)

(defun sv-define (name type e)
	;a new variable, set to the value of an expression
	(sv-run (sv-lin (list (list :define name type e)))))

(defun sv-block (block)
	;code for the statements of a function
	(each (# (sv-run (sv-lin (list (list :stmt %0))))) block))

(defun sv-called (parts keep)
	; (sv-called ((label code) ...) keep) -> code
	;the code of some functions, each called only by those after it, but for any that
	;is not called now, all its calls being written in place, nor of the labels to keep
	(defq labels (cat keep) out (list))
	(each! (lambda ((label part))
			(when (or (not label) (find label labels))
				(push out part)
				(each (# (if (eql (first %0) 'vp-call) (merge labels (list (second (second %0)))))) part))) (list parts) -1 0)
	(apply (const cat) (reverse out)))

(defun sv-param (func param)
	(sym (cat func " " param)))

(defun sv-reached (funcs entry)
	; (sv-reached funcs entry) -> funcs
	;the functions that main, or the entry, calls, and those they call, and no other
	;of the file: each has room in the one frame, that may be on the stack
	(defq names (list (ifn entry 'main)) out (list))
	(each! (lambda (func)
			(when (find (first func) names)
				(push out func)
				(defq stack (list (last func)))
				(while (nempty? stack)
					(defq node (pop stack))
					(when (and (list? node) (nempty? node))
						(and (= (length node) 4) (eql (second node) :user) (merge names (list (third node))))
						(each (# (push stack %0)) node))))) (list funcs) -1 0)
	(reverse out))

(defun sv-same (funcs entry)
	; (sv-same funcs entry) -> fmap
	;the params that need not be passed: each call there is gives the same
	;input, varying or constant, or a param that is itself one of these,
	;and nothing sets the one or the other, by (sv-param), which it is. A
	;light's function is given the sun, the sky and the eye by each that
	;calls it, and gives them on. A function calls only those before it, so
	;they are looked at from the last, those that call each known by then
	(defq same (Fmap 101) args (Fmap 101) blocks (map (const last) funcs))
	(each! (lambda ((name type params block))
			(unless (or (eql name 'main) (eql name entry))
				(each (lambda ((pname ptype))
						(defq key (sv-param name pname) given (. args :find key))
						(and given (first given) (not (find :nil given)) (every (# (eql %0 (first given))) given)
							(not (sv-sets? block pname)) (notany (# (sv-sets? %0 (first given))) blocks)
							(. same :insert key (first given)))) params))
			;what each call in it gives, :nil for what is not one
			(defq stack (list block))
			;what is :nil in it is no end of it
			(while (nempty? stack)
				(defq node (pop stack))
				(when (and (list? node) (nempty? node))
					(when (and (= (length node) 4) (eql (second node) :user))
						(bind '(& & callee vals) node)
						(each (lambda (val (pname ptype))
								(bind '(vtype tag &optional var kind) val)
								(defq from (cond
										((or (nql tag :var) (nql vtype ptype) (eql ptype :mat4)) :nil)
										((find kind '(:input :varying :const)) var)
										((eql kind :param) (. same :find (sv-param name var)))))
								(. args :update (sv-param callee pname) (# (push (ifn %0 (list)) from))))
							vals (third (some (# (if (eql (first %0) callee) %0)) funcs))))
					(each (# (push stack %0)) node))))
		(list funcs) -1 0)
	same)

(defun sv-unread ()
	;the stores of a function's own floats that nothing loads, as whatever
	;wanted them had them yet in a register, taken out of the code
	(defq loaded (Fset 101) unread (Fset 101))
	(each (# (and (> (length %0) 3) (eql (second %0) :r13) (starts-with "vp-load" (first %0))
			(. loaded :insert (third %0)))) code)
	(each (# (unless (. loaded :find %0) (. unread :insert %0))) own)
	(setq code (filter (# (nand (eql (first %0) 'vp-store-frc) (eql (third %0) :r13)
			(. unread :find (last %0)))) code)))

(defun sv-program (program prefix &optional entry)
	; -> (main_param_offsets main_ret_offset), or those of the entry named
	;the code of a program, after its inputs have been given their slots.
	;A label that sets its constants and globals, then each function at a
	;label of its own. The labels start with the prefix, so that the two
	;programs of a pair can be in the one native function.
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	(sv-emit 'vp-label (sv-q (sym (cat prefix "h_init"))))
	(sv-forget)
	(defq ints (Fmap 31))
	(each (lambda ((name type e))
			(sv-define name type e)
			(if (defq number (sv-int e)) (. ints :insert name number))) consts)
	(each (lambda ((name type e)) (sv-define name type e)) globals)
	(sv-emit 'vp-ret)
	;the code of each function apart, what is before them first
	(defq num_globals (length vars) funcs (sv-reached funcs entry) same (sv-same funcs entry) parts (list (list :nil code)) keep (list))
	(setq own (list))
	(each (lambda ((name type params block))
			(setq vars (slice vars 0 num_globals))
			;a param that is always the same variable is that variable, its
			;slot, and is not passed, its offset :nil to a call
			(defq label (sym (cat prefix "f_" name)) froms (map (# (. same :find (sv-param name (first %0)))) params)
				ats (map (# (if %0 (sv-var %0))) froms)
				offsets (map (lambda ((pname ptype) at)
						(push vars (list pname (ifn at (defq offset (sv-slots ptype))))) (unless at offset)) params ats))
			(setq ret_offset (if (eql type :void) 0 (sv-slots type)) ret_label (sv-new-label))
			(defq inner? (nor (eql name 'main) (eql name entry)) scope (cat vars))
			(setq code (list))
			;what an inner function is given and gives is read by its own shader alone
			(cond
				(inner? (each (lambda (at (& ptype)) (and at (sh-float? ptype) (times (ifn (shader-dim ptype) 1) (push own (+ at (* (!) 8)))))) offsets params)
					(if (sh-float? type) (times (ifn (shader-dim type) 1) (push own (+ ret_offset (* (!) 8))))))
				((push keep label)))
			(push finfo (list name label offsets ret_offset :nil :nil))
			;what the main of a vertex shader returns goes where the vertex
			;is to be written
			(and (nempty? *sv_maps*) (eql name 'main)
				(push *sv_maps* (list ret_offset (+ ret_offset 32) :r10 0)))
			;a function Lisp calls reads a doubles arg where it is, if it never
			;sets it, and what it gives goes where it is to go
			(and *sv_entry* (eql name (first *sv_entry*))
				(each! (lambda (entry)
						(bind '(which reg) entry)
						(cond
							((eql which :ret)
								(push *sv_maps* (list ret_offset (+ ret_offset (* (shader-size type) 8)) reg 0)))
							((sv-sets? block (first (elem-get params which)))
								(elem-set entry 1 :nil))
							(:t (defq at (elem-get offsets which))
								(push *sv_maps* (list at (+ at (* (shader-size (second (elem-get params which))) 8)) reg 0)))))
					(list *sv_entry*) 1))
			(sv-emit 'vp-label (sv-q label))
			(sv-forget)
			(sv-block block)
			(sv-return)
			(sv-emit 'vp-ret)
			(push parts (list label code))
			(and inner? (nql type :mat4) (<= (length code) +sv_inline_most)
				(elem-set (elem-set (last finfo) +sv_func_scope scope) +sv_func_block block))) funcs)
	(setq code (sv-called parts keep))
	(sv-unread)
	(bind '(& & offsets ret &ignore) (sv-func (ifn entry 'main)))
	(list offsets ret))

(defun sv-lines (code)
	; (sv-lines code) -> str
	;code as lines of VP source
	(join (map (# (if (eql (first %0) 'vp-label) (str %0) (cat "\t" (str %0)))) code) "\n"))

(defun sv-calls (code)
	; (sv-calls code) -> (label ...)
	;the functions code calls, each once
	(reduce (# (if (eql (first %1) 'vp-call) (merge %0 (list (second (second %1)))) %0)) code (list)))

(defun sv-with (label parts apart)
	; (sv-with label parts apart) -> (label ...)
	;a function and all it calls, and those call, but for those apart
	(defq out (list label) i -1)
	(while (< (++ i) (length out))
		(each (# (unless (find %0 apart) (merge out (list %0)))) (sv-calls (. parts :find (elem-get out i)))))
	out)

(defun sv-code-text ()
	; (sv-code-text) -> str
	;the code so far as lines of VP source, all of it if a native function
	;can hold it on any CPU, +sv_piece_most. If not its biggest functions
	;are each made a native function of its own, with a copy of the small
	;ones it calls, till what is left is no more than that: those are put
	;in pieces, (sv-pieces-text), and what calls one has its constants
	;had back after. All of a frame's slots are the one function's
	;whichever native it is in, as none calls itself
	(defq parts (Fmap 101) order (list) part :nil size (# (length (. parts :find %0)))
		called (sv-calls code) labels (cat called (map (const second) finfo)))
	;the walk of a fill's triangles is no function, and is never so long
	(when (and (> (length code) +sv_piece_most) (eql (first (first code)) 'vp-label))
		(each (lambda (inst)
				(when (and (eql (first inst) 'vp-label) (or (not part) (find (second (second inst)) labels)))
					(. parts :insert (second (second inst)) (setq part (list)))
					(push order (second (second inst))))
				(push part inst)) code)
		;what nothing in it calls is called from outside, and stays
		(defq apart (list) whole (lambda (label) (reduce (# (+ %0 (size %1))) (sv-with label parts apart) 0))
			mains (filter (# (not (find %0 called))) order)
			left (sort (filter (# (find %0 called)) order) (# (- (size %1) (size %0)))))
		(while (and (nempty? left) (> (reduce (# (+ %0 (whole %1))) mains 0) +sv_piece_most))
			(push apart (first left))
			(setq left (rest left)))
		(defq file_name name go (lambda (inst)
				(if (and (eql (first inst) 'vp-call) (defq i (find (second (second inst)) apart)))
					(list (list 'fn-call (sv-q (sym (cat file_name "_" (str i))))) '(vp-lea-pr 'fn_consts :r12))
					(list inst)))
			gone (lambda (labels) (reduce (# (reduce (lambda (out inst) (cat out (go inst))) (. parts :find %1) %0)) labels (list))))
		(setq pieces (map (lambda (label) (gone (sv-with label parts apart))) apart)
			code (gone (reduce (# (merge %0 (sv-with %1 parts apart))) mains (list)))))
	(sv-lines code))

(defun sv-pieces-text ()
	; (sv-pieces-text) -> str
	;the native functions of the pieces of a program, (sv-code-text), each
	;with its constants to hand
	(apply (const cat) (cat (list "") (map (# (cat "\n(def-func \q" name "_" (str (!)) "\q)\n\t(fn-const 0)\n\t(vp-lea-pr 'fn_consts :r12)\n"
		(sv-lines %0) "\n(def-func-end)\n")) pieces))))

(defun sv-vertex-source (program name)
	; -> (text frame_size attr_slots out_slots)
	;the VP source of the native function that places vertices
	(defq code (list) live (list) free_f (cat +sv_fregs) known (cat +sv_unknown) jumps (Fmap 101) waiting (list) own :nil pieces (list)
		free_r (filter (# (nql %0 :r10)) +sv_rregs)
		vars (list) finfo (list) loops (list) frame_size 0 label_num 0
		ret_offset 0 ret_label :nil)
	;the frame starts with the inputs, then slots for the attrs and the
	;varyings that are never used, they are read and written where they
	;are, then what the loop keeps
	(each (lambda ((name type &ignore)) (push vars (list name (sv-slots type)))) (elem-get program +program_inputs))
	(defq attr_at frame_size)
	(each (lambda ((name type)) (push vars (list name (sv-slots type)))) (shader-attrs program))
	(defq vary_at frame_size attr_slots (/ (- vary_at attr_at) 8))
	(each (lambda ((name type)) (push vars (list name (sv-slots type)))) (shader-varyings program))
	(defq vary_slots (/ (- frame_size vary_at) 8)
		*sv_maps* (list (list attr_at vary_at :r11 0 :t) (list vary_at frame_size :r10 32)))
	(bind '(s_n) (map! (lambda () (sv-slots :int)) '() 0 1))
	(bind '(& ret) (sv-program program "v"))
	(defq lf "\n" text (cat
			{(include "lib/asm/func.inc")
(include "sys/math/class.inc")
(include "class/num/class.inc")
(include "class/str/class.inc")
(include "class/array/class.inc")
(include "class/floats/class.inc")
(include "class/doubles/class.inc")
(include "class/lisp/class.inc")
(include "sys/task/class.inc")

(def-func "} name {")
	;inputs
	;:r0 = lisp object (ptr)
	;:r1 = args list object (ptr)
	;outputs
	;:r0 = lisp object (ptr)
	;:r1 = return value object (ptr)
	;trashes
	;:r1-:r14, :d0-:d15
	;info
	;(place frame verts out count) -> :nil

	(entry '(:r0 :r1))

	(gotoif-lisp-args-sig 'error :r1 4)

	(vp-push :r0)
	(list-bind-args :r1 '(:r13 :r6 :r7 :r8) '(:str :obj :obj :num))
	;a constant, so that there is a table of them, a shader may have none
	(fn-const 0)
	(vp-lea-pr 'fn_consts :r12)
	;the vertices are a floats
	(vp-load-rcr :r6 +array_begin :r6)
	(vp-load-rcr :r7 +array_begin :r7)
	;:r11 is the vertex being read, :r10 where it is being written
	(vp-cpy-rr :r6 :r11)
	(vp-cpy-rr :r7 :r10)
	(vp-store-rrc :r8 :r13 } (str s_n) {)
	(vp-call 'vh_init)
(vp-label 'sh_vloop)
	(vp-load-rcr :r13 } (str s_n) { :r2)
	(vp-ble-cr 0 :r2 'sh_vdone)
	(vp-sub-cr 1 :r2)
	(vp-store-rrc :r2 :r13 } (str s_n) {)
	;every so many vertices the clock is looked at, and the other tasks
	;of the node have a turn if this one's slice is up, (task-slice)
	(vp-and-cr 255 :r2)
	(vpif '(:r2 = 0))
		(vp-push :r13 :r10 :r11)
		(call :sys_task :slice)
		(vp-pop :r13 :r10 :r11)
		(vp-lea-pr 'fn_consts :r12)
	(endif)
	;its varyings start as 0, main reads its attrs and writes where it is
	;and its varyings, all where they are
	(vp-xor-rr :r3 :r3)
	(each! (lambda ()
		(vp-store-rrc :r3 :r10 (+ 32 (* (!) 8)))) '() 0 } (str vary_slots) {)
	(vp-call 'vf_main)
	} (if (shader-reversed program) {;its depth reversed, (shader-reversed), 1 near to 0 far, made
	;-1 near to 1 far as the triangles are clipped and drawn by: w - 2z
	(vp-load-rcd :r10 16 :d0)
	(vp-load-rcd :r10 24 :d1)
	(vp-add-dd :d0 :d0)
	(vp-sub-dd :d0 :d1)
	(vp-store-drc :d1 :r10 16)
	} "") {(vp-add-cr } (str (* attr_slots 4)) { :r11)
	(vp-add-cr } (str (+ 32 (* vary_slots 8))) { :r10)
	(vp-jmp 'sh_vloop)
(vp-label 'sh_vdone)
	(vp-pop :r0)
	(assign '((:r0 +lisp_sym_nil)) '(:r1))
	(class/obj/ref :r1 :r2)

	(exit '(:r0 :r1))
	(vp-ret)

} (sv-code-text) {

(vp-label 'error)
	(jump :lisp :repl_error '(:r1 "(place frame verts out count)" +error_msg_wrong_types))
	(signature '(:str :FLOATS :DOUBLES :num))

(def-func-end)
} (sv-pieces-text)))
	(list text frame_size attr_slots (+ 4 vary_slots)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; triangles, filled by a pixel shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the native function of a pixel shader that fills triangles. It is given
;vertices that have been placed, by any vertex shader, and for each
;triangle works out the pixels it covers. A pixel that is nearer than what
;is there already, by the depth buffer, has its varyings worked out from
;those of the three vertices, and the pixel shader is run for it.
;
;All that is kept from pixel to pixel is in the frame, the pixel shader has
;every register. The numbers the caller sets are slots of the frame too,
;it is told where they are.

(defun sv-fill-code ()
	;the code that walks the triangles, to the code list. The slots are
	;those of the bindings in (sv-fill-source)
	(defun E (&rest form) (push code form))
	(defun L (slot reg) (E 'vp-load-rcd :r13 slot reg))
	(defun S (reg slot) (E 'vp-store-drc reg :r13 slot))
	;a double to a slot the pixel shader reads, as the nearest single, and
	;a single it gave to a double
	(defun SF (reg slot) (E 'vp-cvt-df reg (defq f (elem-get +sv_fregs (find reg +sv_dregs))))
		(E 'vp-store-frc f :r13 slot))
	(defun LF (slot reg) (E 'vp-load-rcf :r13 slot (defq f (elem-get +sv_fregs (find reg +sv_dregs))))
		(E 'vp-cvt-fd f reg))
	(defun LI (slot reg) (E 'vp-load-rcr :r13 slot reg))
	(defun SI (reg slot) (E 'vp-store-rrc reg :r13 slot))
	(defun K (val reg) (E 'vp-load-rcd :r12 (list 'fn-const (logior (n2d val))) reg))
	(defun Q (label) (list 'quote label))
	(defun T (k j) (+ tv_at (* (+ (* k tv_n) j) 8)))
	(defun lerp (ka kb da db kd)
		;vertex kd is where the edge from vertex ka, in front of the near
		;plane, to vertex kb, behind it, crosses the plane. Few are cut,
		;so by a loop, sr_lerp, not each number in turn
		(E 'vp-cpy-dd da :d5) (E 'vp-cpy-dd da :d4) (E 'vp-sub-dd db :d4) (E 'vp-div-dd :d4 :d5)
		(E 'vp-lea-rcr :r13 (T ka 0) :r3) (E 'vp-lea-rcr :r13 (T kb 0) :r4) (E 'vp-lea-rcr :r13 (T kd 0) :r5)
		(E 'vp-call (Q 'sr_lerp)))
	(E 'vp-call (Q 'sh_init))
	(E 'vp-xor-rr :r2 :r2)
	(SI :r2 s_pend)
	(E 'vp-label (Q 'sr_tri))
	;a triangle that was cut by the near plane can be two, and the other
	;one is waiting, vertices 0, 2 and 3 of what was cut
	(LI s_pend :r2)
	(E 'vp-beq-cr 0 :r2 (Q 'sr_fetch))
	(E 'vp-xor-rr :r2 :r2)
	(SI :r2 s_pend)
	;the two are one after the other, and go down by one
	(E 'vp-lea-rcr :r13 (T 2 0) :r3) (E 'vp-lea-rcr :r13 (T 1 0) :r4)
	(E 'vp-cpy-cr (* 2 tv_n) :r2)
	(E 'vp-label (Q 'sr_down))
	(E 'vp-load-rcd :r3 0 :d6) (E 'vp-store-drc :d6 :r4 0)
	(E 'vp-add-cr 8 :r3) (E 'vp-add-cr 8 :r4)
	(E 'vp-sub-cr 1 :r2)
	(E 'vp-bne-cr 0 :r2 (Q 'sr_down))
	(E 'vp-jmp (Q 'sr_setup))
	(E 'vp-label (Q 'sr_fetch))
	;the next triangle, its three vertices. A triangle is some work done,
	;whether or not it is drawn
	(E 'vp-cpy-cr 32 :r2)
	(E 'vp-call (Q 'sr_work))
	(LI s_ntris :r2)
	(E 'vp-ble-cr 0 :r2 (Q 'sr_done))
	(E 'vp-sub-cr 1 :r2)
	(SI :r2 s_ntris)
	(LI s_tris :r2)
	(E 'vp-load-rcr :r2 0 :r3) (E 'vp-load-rcr :r2 8 :r4) (E 'vp-load-rcr :r2 16 :r5)
	(LI s_tstride :r6)
	(E 'vp-add-rr :r6 :r2)
	(SI :r2 s_tris)
	(LI s_stride :r6) (LI s_placed :r7)
	(each (lambda (r)
			(E 'vp-mul-rr :r6 r) (E 'vp-add-rr :r7 r))
		'(:r3 :r4 :r5))
	;the near plane. A vertex is in front of it if its z + w is not less
	;than 0. With none in front the triangle is left out
	(K 0 :d3)
	(E 'vp-xor-rr :r8 :r8)
	(each (lambda (r d bit label)
			(E 'vp-load-rcd r 16 d) (E 'vp-load-rcd r 24 :d6) (E 'vp-add-dd :d6 d)
			(E 'vp-blt-dd :d3 d (Q label))
			(E 'vp-add-cr bit :r8)
			(E 'vp-label (Q label)))
		'(:r3 :r4 :r5) '(:d0 :d1 :d2) '(1 2 4) '(sr_out0 sr_out1 sr_out2))
	(E 'vp-beq-cr 0 :r8 (Q 'sr_tri))
	;with one or two behind it, the vertices are taken round, the same
	;way round, till the one in front is the first, or the one behind
	;is the last
	(E 'vp-beq-cr 2 :r8 (Q 'sr_rot1))
	(E 'vp-beq-cr 6 :r8 (Q 'sr_rot1))
	(E 'vp-beq-cr 4 :r8 (Q 'sr_rot2))
	(E 'vp-beq-cr 5 :r8 (Q 'sr_rot2))
	(E 'vp-jmp (Q 'sr_rotted))
	(E 'vp-label (Q 'sr_rot1))
	(E 'vp-cpy-rr :r3 :r6) (E 'vp-cpy-rr :r4 :r3) (E 'vp-cpy-rr :r5 :r4) (E 'vp-cpy-rr :r6 :r5)
	(E 'vp-cpy-dd :d0 :d4) (E 'vp-cpy-dd :d1 :d0) (E 'vp-cpy-dd :d2 :d1) (E 'vp-cpy-dd :d4 :d2)
	(E 'vp-jmp (Q 'sr_rotted))
	(E 'vp-label (Q 'sr_rot2))
	(E 'vp-cpy-rr :r5 :r6) (E 'vp-cpy-rr :r4 :r5) (E 'vp-cpy-rr :r3 :r4) (E 'vp-cpy-rr :r6 :r3)
	(E 'vp-cpy-dd :d2 :d4) (E 'vp-cpy-dd :d1 :d2) (E 'vp-cpy-dd :d0 :d1) (E 'vp-cpy-dd :d4 :d0)
	(E 'vp-label (Q 'sr_rotted))
	;the three are copied to the frame, where each is and the varyings
	;the pixel shader reads, so a pixel has them without a sum to find
	;them, and a triangle that is cut has somewhere to be
	(each (lambda (r k)
			(each! (lambda () (E 'vp-load-rcd r (* (!) 8) :d6) (S :d6 (T k (!)))) '() 0 4)
			(each! (lambda () (LI (+ s_vary (* (!) 8)) :r6)
					(E 'vp-cpy-rr r :r7) (E 'vp-add-rr :r6 :r7) (E 'vp-load-rcd :r7 0 :d6)
					(S :d6 (T k (+ 4 (!))))) '() 0 vary_slots))
		'(:r3 :r4 :r5) '(0 1 2))
	(E 'vp-beq-cr 7 :r8 (Q 'sr_setup))
	(E 'vp-beq-cr 1 :r8 (Q 'sr_clip1))
	(E 'vp-beq-cr 2 :r8 (Q 'sr_clip1))
	(E 'vp-beq-cr 4 :r8 (Q 'sr_clip1))
	;the last is behind. What is left has four corners, the first two,
	;where the edge from the second crosses, and where the edge from the
	;first does. It is two triangles, and the second waits
	(lerp 0 2 :d0 :d2 3)
	(lerp 1 2 :d1 :d2 2)
	(E 'vp-cpy-cr 1 :r2)
	(SI :r2 s_pend)
	(E 'vp-jmp (Q 'sr_setup))
	;only the first is in front. What is left is it, and where its two
	;edges cross
	(E 'vp-label (Q 'sr_clip1))
	(lerp 0 1 :d0 :d1 1)
	(lerp 0 2 :d0 :d2 2)
	(E 'vp-label (Q 'sr_setup))
	;where each is on the screen, row 0 at the top, its depth, and 1 / w
	(LI s_vw :r8) (E 'vp-cvt-rd :r8 :d12)
	(LI s_vh :r8) (E 'vp-cvt-rd :r8 :d13)
	(K 1 :d14) (K 0.5 :d15)
	(E 'vp-load-rcd :r12 (list 'fn-const (logior (str-to-double "0.000001"))) :d11)
	(each (lambda (k sx sy iw z)
			(L (T k 3) :d6)
			(E 'vp-ble-dd :d11 :d6 (Q 'sr_tri))
			(E 'vp-cpy-dd :d14 :d7) (E 'vp-div-dd :d6 :d7) (S :d7 iw)
			(L (T k 0) sx) (E 'vp-mul-dd :d7 sx) (E 'vp-add-dd :d14 sx)
			(E 'vp-mul-dd :d15 sx) (E 'vp-mul-dd :d12 sx)
			(L (T k 1) :d8) (E 'vp-mul-dd :d7 :d8)
			(E 'vp-cpy-dd :d14 sy) (E 'vp-sub-dd :d8 sy)
			(E 'vp-mul-dd :d15 sy) (E 'vp-mul-dd :d13 sy)
			(L (T k 2) :d8) (E 'vp-mul-dd :d7 :d8) (S :d8 z))
		'(0 1 2) '(:d0 :d2 :d4) '(:d1 :d3 :d5)
		(list f_iw0 f_iw1 f_iw2) (list f_z0 f_z1 f_z2))
	;twice its area, with a sign that says which way it faces. One of no
	;area is left out, and one that faces away if they are to be
	(E 'vp-cpy-dd :d2 :d6) (E 'vp-sub-dd :d0 :d6)
	(E 'vp-cpy-dd :d5 :d7) (E 'vp-sub-dd :d1 :d7) (E 'vp-mul-dd :d7 :d6)
	(E 'vp-cpy-dd :d3 :d7) (E 'vp-sub-dd :d1 :d7)
	(E 'vp-cpy-dd :d4 :d8) (E 'vp-sub-dd :d0 :d8) (E 'vp-mul-dd :d8 :d7)
	(E 'vp-sub-dd :d7 :d6)
	(K 0 :d9)
	(E 'vp-beq-dd :d9 :d6 (Q 'sr_tri))
	(LI s_cull :r8)
	(E 'vp-beq-cr +cull_none :r8 (Q 'sr_faces))
	(E 'vp-beq-cr +cull_front :r8 (Q 'sr_front))
	(E 'vp-bgt-dd :d9 :d6 (Q 'sr_tri))
	(E 'vp-jmp (Q 'sr_faces))
	(E 'vp-label (Q 'sr_front))
	(E 'vp-blt-dd :d9 :d6 (Q 'sr_tri))
	(E 'vp-label (Q 'sr_faces))
	(E 'vp-cpy-dd :d14 :d10) (E 'vp-div-dd :d6 :d10)
	;the pixels it may cover, kept to the part of the screen asked for
	(E 'vp-cpy-dd :d0 :d6) (E 'vp-min-dd :d2 :d6) (E 'vp-min-dd :d4 :d6)
	(E 'vp-cpy-dd :d0 :d7) (E 'vp-max-dd :d2 :d7) (E 'vp-max-dd :d4 :d7)
	(E 'vp-cpy-dd :d1 :d8) (E 'vp-min-dd :d3 :d8) (E 'vp-min-dd :d5 :d8)
	(E 'vp-cpy-dd :d1 :d9) (E 'vp-max-dd :d3 :d9) (E 'vp-max-dd :d5 :d9)
	(each (lambda (lo hi c0 c1 smin smax)
			(LI c0 :r8) (E 'vp-cvt-rd :r8 :d11) (E 'vp-max-dd :d11 lo)
			(LI c1 :r10) (E 'vp-cvt-rd :r10 :d11) (E 'vp-min-dd :d11 hi)
			(E 'vp-blt-dd lo hi (Q 'sr_tri))
			(E 'vp-cvt-dr lo :r8) (SI :r8 smin)
			(E 'vp-cvt-dr hi :r9) (E 'vp-add-cr 1 :r9) (E 'vp-min-rr :r10 :r9) (SI :r9 smax))
		'(:d6 :d8) '(:d7 :d9) (list s_cx0 s_cy0) (list s_cx1 s_cy1)
		(list s_minx s_y) (list s_maxx s_maxy))
	;for each edge, the share of the triangle a point has from the vertex
	;across from it. It is a number for the corner of the screen, and what
	;it changes by for a pixel along and a pixel down. The three shares of
	;a point add up to 1, and one that is less than 0 says the point is
	;outside. The share at a pixel is worked out from where the pixel is,
	;not stepped to from the pixel before, so it is the same number
	;whichever part of the screen is being drawn, and a frame drawn in
	;strips is the frame drawn whole, to the bit
	(each (lambda (ax ay bx by at kx ky)
			(E 'vp-cpy-dd bx :d11) (E 'vp-sub-dd ax :d11)
			(E 'vp-cpy-dd by :d7) (E 'vp-sub-dd ay :d7)
			(E 'vp-cpy-dd :d7 :d12) (E 'vp-mul-dd ax :d12)
			(E 'vp-cpy-dd :d11 :d13) (E 'vp-mul-dd ay :d13)
			(E 'vp-sub-dd :d13 :d12) (E 'vp-mul-dd :d10 :d12) (S :d12 at)
			(E 'vp-mul-dd :d10 :d7) (E 'vp-neg-dd :d7 :d7) (S :d7 kx)
			(E 'vp-mul-dd :d10 :d11) (S :d11 ky))
		'(:d2 :d4 :d0) '(:d3 :d5 :d1) '(:d4 :d0 :d2) '(:d5 :d1 :d3)
		(list f_e0 f_e1 f_e2) (list f_kx0 f_kx1 f_kx2) (list f_ky0 f_ky1 f_ky2))
	;a row, the shares at the left edge of the screen in this row
	(E 'vp-label (Q 'sr_row))
	(LI s_y :r2) (LI s_maxy :r3)
	(E 'vp-bge-rr :r3 :r2 (Q 'sr_tri))
	;the pixels of the row are work to be done
	(LI s_maxx :r2) (LI s_minx :r3) (E 'vp-sub-rr :r3 :r2)
	(E 'vp-call (Q 'sr_work))
	(LI s_y :r2)
	(K 0.5 :d3) (E 'vp-cvt-rd :r2 :d2) (E 'vp-add-dd :d3 :d2)
	(each (lambda (at ky row) (L ky :d0) (E 'vp-mul-dd :d2 :d0) (L at :d1) (E 'vp-add-dd :d1 :d0) (S :d0 row))
		(list f_e0 f_e1 f_e2) (list f_ky0 f_ky1 f_ky2) (list f_row0 f_row1 f_row2))
	(LI s_minx :r2) (SI :r2 s_x)
	;a pixel
	(E 'vp-label (Q 'sr_px))
	(LI s_x :r2) (LI s_maxx :r3)
	(E 'vp-bge-rr :r3 :r2 (Q 'sr_rowend))
	(K 0.5 :d3) (E 'vp-cvt-rd :r2 :d4) (E 'vp-add-dd :d3 :d4)
	(each (lambda (row kx e) (L kx e) (E 'vp-mul-dd :d4 e) (L row :d3) (E 'vp-add-dd :d3 e))
		(list f_row0 f_row1 f_row2) (list f_kx0 f_kx1 f_kx2) '(:d0 :d1 :d2))
	(K 0 :d3)
	(E 'vp-blt-dd :d3 :d0 (Q 'sr_next))
	(E 'vp-blt-dd :d3 :d1 (Q 'sr_next))
	(E 'vp-blt-dd :d3 :d2 (Q 'sr_next))
	;its depth, -1 to 1 is in view, as a number of 32 bits. It is drawn
	;if that is less than what the depth buffer has
	(L f_z0 :d4) (E 'vp-mul-dd :d0 :d4)
	(L f_z1 :d5) (E 'vp-mul-dd :d1 :d5) (E 'vp-add-dd :d5 :d4)
	(L f_z2 :d5) (E 'vp-mul-dd :d2 :d5) (E 'vp-add-dd :d5 :d4)
	(K -1 :d5) (E 'vp-blt-dd :d5 :d4 (Q 'sr_next))
	(K 1 :d5) (E 'vp-bgt-dd :d5 :d4 (Q 'sr_next))
	(E 'vp-add-dd :d5 :d4)
	(K 2147483647 :d6) (E 'vp-mul-dd :d6 :d4)
	(E 'vp-cvt-dr :d4 :r4)
	(LI s_y :r5) (LI s_dy :r6) (E 'vp-sub-rr :r6 :r5) (LI s_vw :r6)
	(E 'vp-mul-rr :r6 :r5) (E 'vp-add-rr :r2 :r5) (E 'vp-shl-cr 2 :r5)
	(LI s_depth :r6) (E 'vp-add-rr :r6 :r5)
	(E 'vp-load-rcr-ui :r5 0 :r6)
	(E 'vp-bge-rr :r6 :r4 (Q 'sr_next))
	(SI :r4 s_zi) (SI :r5 s_dptr)
	;the shares, each over the w of its vertex, and made to add up to 1
	;again, are how much of each vertex a varying has here, with the
	;perspective right
	(L f_iw0 :d4) (E 'vp-mul-dd :d4 :d0)
	(L f_iw1 :d4) (E 'vp-mul-dd :d4 :d1)
	(L f_iw2 :d4) (E 'vp-mul-dd :d4 :d2)
	(E 'vp-cpy-dd :d0 :d4) (E 'vp-add-dd :d1 :d4) (E 'vp-add-dd :d2 :d4)
	(K 1 :d5) (E 'vp-div-dd :d4 :d5)
	(E 'vp-mul-dd :d5 :d0) (E 'vp-mul-dd :d5 :d1) (E 'vp-mul-dd :d5 :d2)
	(each! (lambda () (L (T 0 (+ 4 (!))) :d4) (E 'vp-mul-dd :d0 :d4)
			(L (T 1 (+ 4 (!))) :d5) (E 'vp-mul-dd :d1 :d5)
			(E 'vp-add-dd :d5 :d4)
			(L (T 2 (+ 4 (!))) :d5) (E 'vp-mul-dd :d2 :d5)
			(E 'vp-add-dd :d5 :d4)
			(SF :d4 (+ vary_at (* (!) 8)))) '() 0 vary_slots)
	;the frag coord, the centre of the pixel, y up
	(K 0.5 :d5)
	(E 'vp-cvt-rd :r2 :d4) (E 'vp-add-dd :d5 :d4) (SF :d4 frag)
	(LI s_y :r6) (LI s_vh :r7)
	(E 'vp-sub-rr :r6 :r7) (E 'vp-sub-cr 1 :r7)
	(E 'vp-cvt-rd :r7 :d4) (E 'vp-add-dd :d5 :d4) (SF :d4 (+ frag 8))
	(E 'vp-call (Q 'sf_main))
	;the alpha of the pixel, 0 to 255. One of 0 is not there at all, and
	;is the quick way out
	;a byte is the nearest to 255 of it, as a GPU writes one
	(K 0 :d1) (K 1 :d2) (K 255 :d3) (K 0.5 :d4)
	(LF (+ ret 24) :d0)
	(E 'vp-max-dd :d1 :d0) (E 'vp-min-dd :d2 :d0) (E 'vp-mul-dd :d3 :d0) (E 'vp-add-dd :d4 :d0)
	(E 'vp-cvt-dr :d0 :r4)
	(E 'vp-beq-cr 0 :r4 (Q 'sr_next))
	;the pixel, a 32 bit argb
	(E 'vp-cpy-rr :r4 :r7)
	(each (lambda (offset)
			(LF offset :d0)
			(E 'vp-max-dd :d1 :d0) (E 'vp-min-dd :d2 :d0) (E 'vp-mul-dd :d3 :d0) (E 'vp-add-dd :d4 :d0)
			(E 'vp-cvt-dr :d0 :r5)
			(E 'vp-shl-cr 8 :r7) (E 'vp-add-rr :r5 :r7)) (list ret (+ ret 8) (+ ret 16)))
	(LI s_y :r5) (LI s_pstride :r6) (E 'vp-mul-rr :r6 :r5)
	(LI s_x :r2) (E 'vp-cpy-rr :r2 :r6) (E 'vp-shl-cr 2 :r6) (E 'vp-add-rr :r6 :r5)
	(LI s_pix :r6) (E 'vp-add-rr :r6 :r5)
	;full on is the other quick way, it is just written
	(E 'vp-beq-cr 255 :r4 (Q 'sr_solid))
	;see through. It goes over what is there as a pixel a canvas plots
	;does, :canvas :plot, its alpha multiplied in, and what is there,
	;which has had its own multiplied in, left with the rest
	(E 'vp-cpy-rr :r7 :r1)
	(E 'call :pixmap :to_premul (Q '(:r1)) (Q '(:r1)))
	(E 'vp-cpy-rr :r1 :r7)
	(E 'vp-cpy-cr 0xff :r8) (E 'vp-sub-rr :r4 :r8)
	(E 'vp-cpy-cr 0x00ff00ff :r2) (E 'vp-cpy-cr 0xff00ff00 :r3)
	(E 'vp-load-rcr-ui :r5 0 :r6) (E 'vp-cpy-rr :r6 :r9)
	(E 'vp-and-rr :r2 :r6) (E 'vp-and-rr :r3 :r9)
	(E 'vp-mul-rr :r8 :r6) (E 'vp-mul-rr :r8 :r9)
	(E 'vp-shr-cr 8 :r6) (E 'vp-shr-cr 8 :r9)
	(E 'vp-and-rr :r2 :r6) (E 'vp-and-rr :r3 :r9)
	(E 'vp-add-rr :r9 :r6) (E 'vp-add-rr :r6 :r7)
	(E 'vp-label (Q 'sr_solid))
	(E 'vp-store-rrc-i :r7 :r5 0)
	(LI s_zi :r4) (LI s_dptr :r5)
	(E 'vp-store-rrc-i :r4 :r5 0)
	;the next pixel
	(E 'vp-label (Q 'sr_next))
	(LI s_x :r2) (E 'vp-add-cr 1 :r2) (SI :r2 s_x)
	(E 'vp-jmp (Q 'sr_px))
	;the next row
	(E 'vp-label (Q 'sr_rowend))
	(LI s_y :r2) (E 'vp-add-cr 1 :r2) (SI :r2 s_y)
	(E 'vp-jmp (Q 'sr_row))
	;:r2 of work has been done. When enough has, the clock is looked at,
	;and the other tasks of the node have a turn if this one's slice is
	;up, (task-slice). It is called where nothing is in a register,
	;all that is kept is in the frame, so there is only the frame itself
	;to keep hold of
	(E 'vp-label (Q 'sr_work))
	(LI s_work :r3)
	(E 'vp-add-rr :r2 :r3)
	(SI :r3 s_work)
	(E 'vp-blt-cr +sv_work :r3 (Q 'sr_worked))
	(E 'vp-xor-rr :r3 :r3)
	(SI :r3 s_work)
	(E 'vp-push :r13)
	(E 'call :sys_task :slice)
	(E 'vp-pop :r13)
	(E 'vp-lea-pr (Q 'fn_consts) :r12)
	(E 'vp-label (Q 'sr_worked))
	(E 'vp-ret)
	;each number of a vertex, :d5 of the way from that at :r3 to that at
	;:r4, to :r5
	(E 'vp-label (Q 'sr_lerp))
	(E 'vp-cpy-cr tv_n :r2)
	(E 'vp-label (Q 'sr_lerp_next))
	(E 'vp-load-rcd :r3 0 :d6) (E 'vp-load-rcd :r4 0 :d7)
	(E 'vp-sub-dd :d6 :d7) (E 'vp-mul-dd :d5 :d7) (E 'vp-add-dd :d6 :d7)
	(E 'vp-store-drc :d7 :r5 0)
	(E 'vp-add-cr 8 :r3) (E 'vp-add-cr 8 :r4) (E 'vp-add-cr 8 :r5)
	(E 'vp-sub-cr 1 :r2)
	(E 'vp-bne-cr 0 :r2 (Q 'sr_lerp_next))
	(E 'vp-ret)
	(E 'vp-label (Q 'sr_done)))

(defun sv-fill-source (program name)
	; -> (text frame_size params vary_slots)
	;the VP source of the native function that fills triangles with a
	;pixel shader. params is where in the frame the caller's numbers go,
	;(ntris stride tstride vw vh cx0 cy0 cx1 cy1 cull dy vary), vary is the
	;first of a slot for each number of the varyings, where in a placed
	;vertex that number is, in bytes
	(defq code (list) live (list) free_f (cat +sv_fregs) known (cat +sv_unknown) jumps (Fmap 101) waiting (list) own :nil pieces (list) free_r (cat +sv_rregs)
		vars (list) finfo (list) loops (list) frame_size 0 label_num 0
		ret_offset 0 ret_label :nil)
	;the frame starts with the inputs, then the varyings of the pixel
	;being shaded, then what the walk of the triangles keeps
	(each (lambda ((name type &ignore)) (push vars (list name (sv-slots type)))) (elem-get program +program_inputs))
	(defq tex_at (sv-tex-slots program) tex_mips (shader-texture-mips program))
	(sv-buf-slots program)
	(defq vary_at frame_size)
	(each (lambda ((name type)) (push vars (list name (sv-slots type)))) (shader-varyings program))
	(defq vary_slots (/ (- frame_size vary_at) 8))
	(bind '(s_ntris s_stride s_tstride s_vw s_vh s_cx0 s_cy0 s_cx1 s_cy1 s_cull s_dy
			s_placed s_tris s_pix s_pstride s_depth s_pend
			s_minx s_maxx s_y s_maxy s_x s_zi s_dptr s_work
			f_iw0 f_iw1 f_iw2 f_z0 f_z1 f_z2 f_row0 f_row1 f_row2 f_e0 f_e1 f_e2
			f_kx0 f_kx1 f_kx2 f_ky0 f_ky1 f_ky2)
		(map! (lambda () (sv-slots :int)) '() 0 43))
	(defq s_vary frame_size)
	(times vary_slots (sv-slots :int))
	;four vertices, where each is and its varyings, the three of the
	;triangle being drawn and one more for a triangle that is cut
	(defq tv_at frame_size tv_n (+ 4 vary_slots))
	(times (* 4 tv_n) (sv-slots :int))
	(bind '((frag) ret) (sv-program program "s"))
	(defq funcs_text (sv-code-text))
	(setq code (list))
	(sv-fill-code)
	(defq lf "\n" text (cat
			{(include "lib/asm/func.inc")
(include "sys/math/class.inc")
(include "class/num/class.inc")
(include "gui/pixmap/class.inc")
(include "class/str/class.inc")
(include "class/array/class.inc")
(include "class/lisp/class.inc")
(include "sys/task/class.inc")

(def-func "} name {")
	;inputs
	;:r0 = lisp object (ptr)
	;:r1 = args list object (ptr)
	;outputs
	;:r0 = lisp object (ptr)
	;:r1 = return value object (ptr)
	;trashes
	;:r1-:r14, :d0-:d15
	;info
	;(fill frame placed tris pixmap depth) -> :nil

	(entry '(:r0 :r1))

	(gotoif-lisp-args-sig 'error :r1 5)

	(vp-push :r0)
	(list-bind-args :r1 '(:r13 :r6 :r7 :r8 :r9) '(:str :obj :obj :obj :str))
	;a constant, so that there is a table of them, a shader may have none
	(fn-const 0)
	(vp-lea-pr 'fn_consts :r12)
	(vp-load-rcr :r6 +array_begin :r6)
	(vp-load-rcr :r7 +array_begin :r7)
	(vp-load-rcr-ui :r8 } (str +pixmap_stride) { :r10)
	(vp-load-rcr :r8 } (str +pixmap_data) { :r8)
	(vp-store-rrc :r6 :r13 } (str s_placed) {)
	(vp-store-rrc :r7 :r13 } (str s_tris) {)
	(vp-store-rrc :r8 :r13 } (str s_pix) {)
	(vp-store-rrc :r10 :r13 } (str s_pstride) {)
	(vp-store-rrc :r9 :r13 } (str s_depth) {)
} (sv-code-text) {
	(vp-pop :r0)
	(assign '((:r0 +lisp_sym_nil)) '(:r1))
	(class/obj/ref :r1 :r2)

	(exit '(:r0 :r1))
	(vp-ret)

} funcs_text {

(vp-label 'error)
	(jump :lisp :repl_error '(:r1 "(fill frame placed tris pixmap depth)" +error_msg_wrong_types))
	(signature '(:str :obj :obj :obj :str))

(def-func-end)
} (sv-pieces-text)))
	(list text frame_size
		(list s_ntris s_stride s_tstride s_vw s_vh s_cx0 s_cy0 s_cx1 s_cy1 s_cull s_dy s_vary)
		vary_slots))

(defun sv-source (program name)
	; -> (text frame_size)
	;the VP source of the native function for a program
	(sh-pixel-only program "VP")
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	(defq code (list) live (list) free_f (cat +sv_fregs) known (cat +sv_unknown) jumps (Fmap 101) waiting (list) own :nil pieces (list) free_r (cat +sv_rregs)
		vars (list) finfo (list) loops (list) frame_size 0 label_num 0
		ret_offset 0 ret_label :nil)
	;the frame starts with the inputs, then the textures, then what the
	;tile loop keeps
	(each (lambda ((name type &ignore)) (push vars (list name (sv-slots type)))) inputs)
	(defq tex_at (sv-tex-slots program) tex_mips (shader-texture-mips program))
	(sv-buf-slots program)
	(bind '(s_x0 s_x1 s_x s_y s_y1 s_mode s_height s_out s_skip s_work)
		(map! (lambda () (sv-slots :int)) '() 0 10))
	(bind '((frag) ret) (sv-program program "s"))
	(defq lf "\n" text (cat
			{(include "lib/asm/func.inc")
(include "sys/math/class.inc")
(include "class/num/class.inc")
(include "class/str/class.inc")
(include "class/lisp/class.inc")
(include "sys/task/class.inc")

(def-func "} name {")
	;inputs
	;:r0 = lisp object (ptr)
	;:r1 = args list object (ptr)
	;outputs
	;:r0 = lisp object (ptr)
	;:r1 = return value object (ptr)
	;trashes
	;:r1-:r14, :d0-:d15
	;info
	;(shade x y x1 y1 frame out mode height) -> :nil

	(entry '(:r0 :r1))

	(gotoif-lisp-args-sig 'error :r1 8)

	(vp-push :r0)
	(list-bind-args :r1 '(:r2 :r3 :r4 :r5 :r13 :r6 :r7 :r8)
		'(:num :num :num :num :str :obj :num :num))
	;a constant, so that there is a table of them, a shader may have none
	(fn-const 0)
	(vp-lea-pr 'fn_consts :r12)
	;where the pixels go, and what is skipped at the end of each row. A
	;string is filled row after row. In modes 2 and 3 out is a pixmap,
	;and the tile is drawn where it belongs on it
	(vp-xor-rr :r9 :r9)
	(vp-beq-cr 2 :r7 'sh_pixmap)
	(vp-beq-cr 3 :r7 'sh_pixmap)
	(vp-add-cr +str_data :r6)
	(vp-jmp 'sh_out)
(vp-label 'sh_pixmap)
	(vp-load-rcr-ui :r6 } (str +pixmap_stride) { :r9)
	(vp-load-rcr :r6 } (str +pixmap_data) { :r6)
	(vp-cpy-rr :r3 :r10)
	(vp-mul-rr :r9 :r10)
	(vp-add-rr :r10 :r6)
	(vp-cpy-rr :r2 :r10)
	(vp-shl-cr 2 :r10)
	(vp-add-rr :r10 :r6)
	(vp-cpy-rr :r4 :r10)
	(vp-sub-rr :r2 :r10)
	(vp-shl-cr 2 :r10)
	(vp-sub-rr :r10 :r9)
(vp-label 'sh_out)
	(vp-store-rrc :r9 :r13 } (str s_skip) {)
	(vp-store-rrc :r2 :r13 } (str s_x0) {)
	(vp-store-rrc :r3 :r13 } (str s_y) {)
	(vp-store-rrc :r4 :r13 } (str s_x1) {)
	(vp-store-rrc :r5 :r13 } (str s_y1) {)
	(vp-store-rrc :r6 :r13 } (str s_out) {)
	(vp-store-rrc :r7 :r13 } (str s_mode) {)
	(vp-store-rrc :r8 :r13 } (str s_height) {)
	(vp-call 'sh_init)
(vp-label 'sh_yloop)
	;after so many pixels, a row counts as its pixels, the clock is looked
	;at, and the other tasks of the node have a turn if this one's slice is
	;up, (task-slice). All that is kept is in the frame
	(vp-load-rcr :r13 } (str s_work) { :r2)
	(vp-load-rcr :r13 } (str s_x1) { :r3)
	(vp-load-rcr :r13 } (str s_x0) { :r4)
	(vp-add-rr :r3 :r2)
	(vp-sub-rr :r4 :r2)
	(vpif '(:r2 >= } (str +sv_tile_work) {))
		(vp-xor-rr :r2 :r2)
		(vp-store-rrc :r2 :r13 } (str s_work) {)
		(vp-push :r13)
		(call :sys_task :slice)
		(vp-pop :r13)
		(vp-lea-pr 'fn_consts :r12)
	(else)
		(vp-store-rrc :r2 :r13 } (str s_work) {)
	(endif)
	(vp-load-rcr :r13 } (str s_y) { :r2)
	(vp-load-rcr :r13 } (str s_y1) { :r3)
	(vp-bge-rr :r3 :r2 'sh_done)
	(vp-load-rcr :r13 } (str s_x0) { :r2)
	(vp-store-rrc :r2 :r13 } (str s_x) {)
(vp-label 'sh_xloop)
	(vp-load-rcr :r13 } (str s_x) { :r2)
	(vp-load-rcr :r13 } (str s_x1) { :r3)
	(vp-bge-rr :r3 :r2 'sh_xend)
	;the frag coord, the centre of the pixel, y up if a height is given, as
	;singles in the frame
	(vp-load-rcf :r12 (fn-const } (str (sh-double-to-float 0.5)) {) :f2)
	(vp-cvt-rf :r2 :f0)
	(vp-add-ff :f2 :f0)
	(vp-store-frc :f0 :r13 } (str frag) {)
	(vp-load-rcr :r13 } (str s_y) { :r3)
	(vp-load-rcr :r13 } (str s_height) { :r4)
	(vp-beq-cr 0 :r4 'sh_noflip)
	(vp-sub-rr :r3 :r4)
	(vp-sub-cr 1 :r4)
	(vp-cpy-rr :r4 :r3)
(vp-label 'sh_noflip)
	(vp-cvt-rf :r3 :f0)
	(vp-add-ff :f2 :f0)
	(vp-store-frc :f0 :r13 } (str (+ frag 8)) {)
	(vp-call 'sf_main)
	(vp-load-rcr :r13 } (str s_out) { :r2)
	(vp-load-rcr :r13 } (str s_mode) { :r3)
	(vp-bne-cr 0 :r3 'sh_argb)
	;mode 0, the 4 floats as they are, the doubles of the singles
	(vp-load-rcf :r13 } (str ret) { :f0)
	(vp-load-rcf :r13 } (str (+ ret 8)) { :f1)
	(vp-load-rcf :r13 } (str (+ ret 16)) { :f2)
	(vp-load-rcf :r13 } (str (+ ret 24)) { :f3)
	(vp-cvt-fd :f0 :d0)
	(vp-cvt-fd :f1 :d1)
	(vp-cvt-fd :f2 :d2)
	(vp-cvt-fd :f3 :d3)
	(vp-store-drc :d0 :r2 0)
	(vp-store-drc :d1 :r2 8)
	(vp-store-drc :d2 :r2 16)
	(vp-store-drc :d3 :r2 24)
	(vp-add-cr 32 :r2)
	(vp-jmp 'sh_next)
(vp-label 'sh_argb)
	;modes 1 and 2, a 32 bit argb pixel, alpha full on. In mode 3 the
	;alpha is the one main gave. A byte is the nearest to 255 of it, as a
	;GPU writes one, the double of the single times 255 is exact
	(vp-load-rcd :r12 (fn-const (n2d 0)) :d1)
	(vp-load-rcd :r12 (fn-const (n2d 1)) :d2)
	(vp-load-rcd :r12 (fn-const (n2d 255)) :d3)
	(vp-load-rcd :r12 (fn-const (n2d 0.5)) :d4)
	(vp-cpy-cr 0xff :r4)
	(vp-bne-cr 3 :r3 'sh_rgb)
	(vp-load-rcf :r13 } (str (+ ret 24)) { :f0)
	(vp-cvt-fd :f0 :d0)
	(vp-max-dd :d1 :d0)
	(vp-min-dd :d2 :d0)
	(vp-mul-dd :d3 :d0)
	(vp-add-dd :d4 :d0)
	(vp-cvt-dr :d0 :r4)
(vp-label 'sh_rgb)
	(each (lambda (offset)
		(vp-load-rcf :r13 offset :f0)
		(vp-cvt-fd :f0 :d0)
		(vp-max-dd :d1 :d0)
		(vp-min-dd :d2 :d0)
		(vp-mul-dd :d3 :d0)
		(vp-add-dd :d4 :d0)
		(vp-cvt-dr :d0 :r5)
		(vp-shl-cr 8 :r4)
		(vp-add-rr :r5 :r4)) '(} (str ret) " " (str (+ ret 8)) " " (str (+ ret 16)) {))
	(vp-store-rrc-i :r4 :r2 0)
	(vp-add-cr 4 :r2)
(vp-label 'sh_next)
	(vp-store-rrc :r2 :r13 } (str s_out) {)
	(vp-load-rcr :r13 } (str s_x) { :r2)
	(vp-add-cr 1 :r2)
	(vp-store-rrc :r2 :r13 } (str s_x) {)
	(vp-jmp 'sh_xloop)
(vp-label 'sh_xend)
	(vp-load-rcr :r13 } (str s_out) { :r2)
	(vp-load-rcr :r13 } (str s_skip) { :r3)
	(vp-add-rr :r3 :r2)
	(vp-store-rrc :r2 :r13 } (str s_out) {)
	(vp-load-rcr :r13 } (str s_y) { :r2)
	(vp-add-cr 1 :r2)
	(vp-store-rrc :r2 :r13 } (str s_y) {)
	(vp-jmp 'sh_yloop)
(vp-label 'sh_done)
	(vp-pop :r0)
	(assign '((:r0 +lisp_sym_nil)) '(:r1))
	(class/obj/ref :r1 :r2)

	(exit '(:r0 :r1))
	(vp-ret)

} (sv-code-text) {

(vp-label 'error)
	(jump :lisp :repl_error '(:r1 "(shade x y x1 y1 frame out mode height)" +error_msg_wrong_types))
	(signature '(:num :num :num :num :str :obj :num :num))

(def-func-end)
} (sv-pieces-text)))
	(list text frame_size))

(defun sv-native (name text)
	; -> :nil | func
	;the native function of this name, assembled from the text if this
	;CPU has not got it yet
	(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
	(defq obj (cat "obj/" *cpu* "/" *abi* "/" name))
	;the lock is held to bind as well, so that no task can load a
	;function that another is part way through writing. Its pieces are
	;saved before it, so if it is there they are
	(lock-claim-rpc obj)
	(when (= (age obj) 0)
		(save text (cat obj ".vp"))
		(within-compile-env (lambda ()
				(reach (# (vp-translate-save %0)) (vp-compile (cat obj ".vp"))))))
	(defq func (if (/= (age obj) 0) (ffi name)))
	(lock-release-rpc obj)
	(unless func (sh-err "could not assemble" name))
	func)

(defun sv-name (letter program)
	;the name of the native function of a program, from the hash of its
	;source, and which make of this back end it is, and of the translator
	;of this CPU and the ops it knows: a VP64 function of the ops as they
	;were numbered before is not the function now
	(defq by (cat +sv_made_by (list "lib/asm/ops.inc" "lib/asm/vpopt.inc" "lib/asm/assign.inc" "lib/trans/trans.inc"
				(cat "lib/trans/" (second (split (load-path) "/")) ".vp"))))
	(shader-sweep "fstvk" (list (shader-make by)))
	(cat "lib/gpu/jit/" letter (shader-make by) "_" (elem-get program +program_key)))

(enums +native 0
	(enum func frame))
(enums +native_vertex +native_size
	(enum attrs outs))
(enums +native_fill +native_size
	(enum params varys))
;a vertex shader and a pixel shader as native code, (shader-vp-pipeline)
(enums +pipeline 0
	(enum vertex pixel place fill offsets))

(defun sv-kept (name)
	; (sv-kept name) -> :nil | native
	;the native function of that name if it is there from before, and
	;the numbers that were kept with it, +native. Nothing of the program is read
	;to find out. The numbers are written last, after the function is
	;whole, so if they are there it is. Many nodes meet a program at once,
	;the children of a farm: one may find the function there and its
	;numbers not yet, or half written, by another node making it. It waits
	;a while for them whole, ending ")", before it makes it itself
	(defq obj (cat (load-path) name) got :nil tries 20)
	(while (and (not got) (/= (age obj) 0) (> tries 0))
		(if (and (defq info (load (cat obj ".info"))) (ends-with ")" info))
			(setq got (cat (list (ffi name)) (first (read (string-stream info)))))
			(setq tries (dec tries)) (task-sleep 100000)))
	got)

(defun sv-keep (name func info)
	; (sv-keep name func info) -> native
	;keep the numbers that go with a native function just made
	(save (str info) (cat (load-path) name ".info"))
	(cat (list func) info))

(defun shader-vp (program)
	; (shader-vp program) -> (shade frame_size)
	;the native function for a pixel shader. It is assembled if this is
	;the first time this CPU has been given this program.
	(defq name (sv-name "s" program))
	(or (sv-kept name) (progn
		(bind '(text frame_size) (sv-source (shader-full program) name))
		(sv-keep name (sv-native name text) (list frame_size)))))

(defun shader-vp-vertex (program)
	; (shader-vp-vertex program) -> (place frame_size attr_slots out_slots)
	;the native function for a vertex shader, it places vertices. A vertex
	;is attr_slots numbers, its attrs one after another, and what comes
	;out for it is out_slots numbers, where it is, 4, then its varyings.
	(unless (eql (shader-stage program) :vertex) (sh-err "not a vertex shader" 'main))
	(defq name (sv-name "v" program))
	(or (sv-kept name) (progn
		(bind '(text frame_size attr_slots out_slots) (sv-vertex-source (shader-full program) name))
		(sv-keep name (sv-native name text) (list frame_size attr_slots out_slots)))))

;the most of a task's stack that the frame of a function may take, bytes, a
;third of the tk_stack_size of sys/task/class.inc
(defq +sv_frame_stacked 2048)

(defun sv-func-source (program fname name)
	; -> text
	;the VP source of the native function for a function of a file of
	;functions. It is called from Lisp as any native function is. Its
	;frame is on the stack, or one of more than +sv_frame_stacked, that a
	;task's stack might have no room for, is off the heap. A number arg is copied to it. A doubles arg is
	;read where it is, by a register, the first three of them, if the
	;function never sets it, else it is copied too. What it gives is a
	;new double, num or doubles, and a doubles is made first and written
	;straight into.
	(bind '(& ret_type params) (shader-func program fname))
	(defq count (shader-size ret_type) bases (list :r8 :r9 :r11)
		*sv_maps* (list)
		*sv_entry* (cat (list fname)
			(reduce (lambda (out (pname ptype))
					(if (and (> (shader-size ptype) 1) (nempty? bases))
						(push out (list (!) (pop bases))) out)) params (list))
			(if (> count 1) (list (list :ret :r10)) (list)))
		code (list) live (list) free_f (cat +sv_fregs) known (cat +sv_unknown) jumps (Fmap 101) waiting (list) own :nil pieces (list)
		free_r (filter (# (not (find %0 '(:r8 :r9 :r10)))) +sv_rregs)
		vars (list) finfo (list) loops (list) frame_size 0 label_num 0
		ret_offset 0 ret_label :nil)
	(bind '(offsets ret) (sv-program program "u" fname))
	;above the frame, what it gives, and the args
	(defq frame (logand (+ frame_size 15) -16) heap (> frame +sv_frame_stacked) s_gives (if heap 0 frame) s_args (+ s_gives 8)
		;where the one off the heap is kept, and how much of the stack is used
		s_frame (+ s_args 8) stacked (if heap 32 (+ frame 16))
		lf "\n" tab "\t"
		;an arg that is a doubles has to be the right length
		checks (map (lambda ((pname ptype)) (if (> (shader-size ptype) 1)
					(cat tab "(vp-load-rcr :r1 +array_begin :r2)" lf
						tab "(vp-load-rcr :r2 " (str (* (!) 8)) " :r2)" lf
						tab "(assign '((:r2 +array_length)) '(:r3))" lf
						tab "(gotoif '(:r3 /= " (str (shader-size ptype)) ") 'error)" lf) "")) (cat params '((_ :float))))
		;each arg to its slots of the frame, an int as it is and a float as
		;the nearest single to its double, or the register it is reached by
		;set to where it is
		copies (map (lambda ((pname ptype) offset)
				(defq at (!) reg (some! (lambda ((which reg)) (and (eql which at) reg)) (list *sv_entry*) :nil 1))
				(cat tab "(vp-load-rcr :r1 " (str (* at 8)) " :r2)" lf
					(cond
						(reg (cat tab "(vp-load-rcr :r2 +array_begin " (str reg) ")" lf))
						((> (shader-size ptype) 1)
							(cat tab "(vp-load-rcr :r2 +array_begin :r2)" lf
								(join (map! (# (cat tab "(vp-load-rcd :r2 " (str (* (!) 8)) " :d0)" lf
												tab "(vp-cvt-df :d0 :f0)" lf
												tab "(vp-store-frc :f0 :r13 " (str (+ offset (* (!) 8))) ")" lf)) '() 0 (shader-size ptype)) "")))
						((eql ptype :float)
							(cat tab "(vp-load-rcd :r2 +num_value :d0)" lf
								tab "(vp-cvt-df :d0 :f0)" lf
								tab "(vp-store-frc :f0 :r13 " (str offset) ")" lf))
						(:t (cat tab "(vp-load-rcr :r2 +num_value :r3)" lf
								tab "(vp-store-rrc :r3 :r13 " (str offset) ")" lf))))) (cat params '((_ :float))) (cat offsets '(0)))
		makes (if (> count 1)
			(cat tab "(call :doubles :create :nil '(:r0))" lf
				tab "(call :doubles :set_cap '(:r0 " (str count) ") '(:r0) :r2)" lf
				tab "(call :doubles :set_length '(:r0 " (str count) ") '(:r0 &))" lf
				tab "(vp-store-rrc :r0 :rsp " (str s_gives) ")" lf) "")
		reach (if (> count 1)
			(cat tab "(vp-load-rcr :rsp " (str s_gives) " :r10)" lf
				tab "(vp-load-rcr :r10 +array_begin :r10)" lf) "")
		gives (if (> count 1)
			(cat tab "(vp-load-rcr :rsp " (str s_gives) " :r1)" lf)
			(cat (if (eql ret_type :float)
					(cat tab "(vp-load-rcf :r13 " (str ret) " :f0)" lf
						tab "(vp-cvt-fd :f0 :d0)" lf
						tab "(vp-cpy-dr :d0 :r0)" lf)
					(cat tab "(vp-load-rcr :r13 " (str ret) " :r0)" lf))
				tab "(call " (if (eql ret_type :float) ":double" ":num") " :create '(:r0) '(:r1))" lf))
		arg_names (apply (const cat) (cat (list "") (map (# (cat " " (str (first %0)))) params)))
		text (cat
			{(include "lib/asm/func.inc")
(include "sys/math/class.inc")
(include "sys/mem/class.inc")
(include "class/num/class.inc")
(include "class/double/class.inc")
(include "class/doubles/class.inc")
(include "class/str/class.inc")
(include "class/array/class.inc")
(include "class/lisp/class.inc")
(include "sys/task/class.inc")

(def-func "} name {")
	;inputs
	;:r0 = lisp object (ptr)
	;:r1 = args list object (ptr)
	;outputs
	;:r0 = lisp object (ptr)
	;:r1 = return value object (ptr)
	;trashes
	;:r1-:r14, :d0-:d15
	;info
	;(} (str fname) arg_names {) -> } (str ret_type) {

	(entry '(:r0 :r1))

	(gotoif-lisp-args-sig 'error :r1 } (str (length params)) {)
} (apply (const cat) (cat (list "") (slice checks 0 -2))) {

	(vp-push :r0)
	(vp-alloc } (str stacked) {)
	(vp-store-rrc :r1 :rsp } (str s_args) {)
} makes (if heap (cat tab "(call :sys_mem :alloc '(" (str frame) ") '(:r13 &))" lf
				tab "(vp-store-rrc :r13 :rsp " (str s_frame) ")" lf)
			(cat tab "(vp-lea-rcr :rsp 0 :r13)" lf)) {
	;a constant, so that there is a table of them, a function may have none
	(fn-const 0)
	(vp-lea-pr 'fn_consts :r12)
	(vp-load-rcr :rsp } (str s_args) { :r1)
	(vp-load-rcr :r1 +array_begin :r1)
} (apply (const cat) (cat (list "") (slice copies 0 -2))) reach {
	(vp-call 'uh_init)
	(vp-call '} (str (sym (cat "uf_" fname))) {)
} gives (if heap (cat tab "(vp-store-rrc :r1 :rsp " (str s_args) ")" lf
				tab "(call :sys_mem :free '((:rsp " (str s_frame) ")))" lf
				tab "(vp-load-rcr :rsp " (str s_args) " :r1)" lf) "") {
	(vp-free } (str stacked) {)
	(vp-pop :r0)

	(exit '(:r0 :r1))
	(vp-ret)

} (sv-code-text) {

(vp-label 'error)
	(jump :lisp :repl_error '(:r1 "(} (str fname) arg_names {)" +error_msg_wrong_types))
	(signature '(} (apply (const cat) (cat (list "") (map (lambda ((pname ptype)) (cond
					((> (shader-size ptype) 1) ":DOUBLES ") ((eql ptype :float) ":DOUBLE ") (":NUM "))) params))) {))

(def-func-end)
} (sv-pieces-text)))
	text)

(defun sv-kernel-source (program name)
	; -> (text frame_size)
	;the VP source of the native function for a kernel. Its frame starts
	;with the inputs, then where each buffer's elements are, then what
	;the loop keeps
	(bind '(inputs consts globals funcs &ignore) program)
	(defq code (list) live (list) free_f (cat +sv_fregs) known (cat +sv_unknown) jumps (Fmap 101) waiting (list) own :nil pieces (list) free_r (cat +sv_rregs)
		vars (list) finfo (list) loops (list) frame_size 0 label_num 0
		ret_offset 0 ret_label :nil)
	(each (lambda ((name type &ignore)) (push vars (list name (sv-slots type)))) inputs)
	(defq bufs_at frame_size)
	(sv-buf-slots program)
	(bind '(s_i s_to s_work) (map! (lambda () (sv-slots :int)) '() 0 3))
	(bind '((p_i) &ignore) (sv-program program "k"))
	(defq text (cat
			{(include "lib/asm/func.inc")
(include "sys/math/class.inc")
(include "class/num/class.inc")
(include "class/str/class.inc")
(include "class/list/class.inc")
(include "class/lisp/class.inc")
(include "sys/task/class.inc")

(def-func "} name {")
	;inputs
	;:r0 = lisp object (ptr)
	;:r1 = args list object (ptr)
	;outputs
	;:r0 = lisp object (ptr)
	;:r1 = return value object (ptr)
	;trashes
	;:r1-:r14, :d0-:d15
	;info
	;(kernel from to frame bufs) -> :nil

	(entry '(:r0 :r1))

	(gotoif-lisp-args-sig 'error :r1 4)

	(vp-push :r0)
	(list-bind-args :r1 '(:r2 :r3 :r13 :r4) '(:num :num :str :obj))
	;a constant, so that there is a table of them, a shader may have none
	(fn-const 0)
	(vp-lea-pr 'fn_consts :r12)
	(vp-store-rrc :r2 :r13 } (str s_i) {)
	(vp-store-rrc :r3 :r13 } (str s_to) {)
	(vp-xor-rr :r2 :r2)
	(vp-store-rrc :r2 :r13 } (str s_work) {)
	;where the elements of each buffer are, the bytes of a str or the
	;elements of a vector of numbers
	(vp-load-rcr :r4 +array_begin :r4)
	(f-bind :str :vtable :r5)
} (apply (const cat) (cat (list "") (map (lambda (&ignore) (cat
					"	(vp-load-rcr :r4 " (str (* (!) +ptr_size)) " :r2)\n"
					"	(vp-load-rcr :r2 +obj_vtable :r3)\n"
					"	(vpif '(:r3 = :r5))\n"
					"		(vp-add-cr +str_data :r2)\n"
					"	(else)\n"
					"		(vp-load-rcr :r2 +array_begin :r2)\n"
					"	(endif)\n"
					"	(vp-store-rrc :r2 :r13 " (str (+ bufs_at (* (!) 8))) ")\n")) (shader-buffers program)))) {
	(vp-call 'kh_init)
(vp-label 'sk_loop)
	(vp-load-rcr :r13 } (str s_i) { :r2)
	(vp-load-rcr :r13 } (str s_to) { :r3)
	(vp-bge-rr :r3 :r2 'sk_done)
	(vp-store-rrc :r2 :r13 } (str p_i) {)
	(vp-add-cr 1 :r2)
	(vp-store-rrc :r2 :r13 } (str s_i) {)
	(vp-call 'kf_main)
	;after so many, the other tasks of the node have a turn if this one's
	;slice is up, (task-slice). All that is kept is in the frame
	(vp-load-rcr :r13 } (str s_work) { :r2)
	(vp-add-cr 1 :r2)
	(vpif '(:r2 >= } (str +sv_kernel_work) {))
		(vp-xor-rr :r2 :r2)
		(vp-store-rrc :r2 :r13 } (str s_work) {)
		(vp-push :r13)
		(call :sys_task :slice)
		(vp-pop :r13)
		(vp-lea-pr 'fn_consts :r12)
	(else)
		(vp-store-rrc :r2 :r13 } (str s_work) {)
	(endif)
	(vp-jmp 'sk_loop)
(vp-label 'sk_done)
	(vp-pop :r0)
	(assign '((:r0 +lisp_sym_nil)) '(:r1))
	(class/obj/ref :r1 :r2)

	(exit '(:r0 :r1))
	(vp-ret)

} (sv-code-text) {

(vp-label 'error)
	(jump :lisp :repl_error '(:r1 "(kernel from to frame bufs)" +error_msg_wrong_types))
	(signature '(:num :num :str :obj))

(def-func-end)
} (sv-pieces-text)))
	(list text frame_size))

(defun shader-vp-kernel (program)
	; (shader-vp-kernel program) -> (kernel frame_size)
	;the native function for a kernel, (shader-vp-run) runs it. It is
	;assembled the first time this CPU meets it, and kept.
	(unless (eql (shader-stage program) :kernel) (sh-err "not a kernel" 'main))
	(defq name (sv-name "k" program))
	(or (sv-kept name) (progn
		(bind '(text frame_size) (sv-kernel-source (shader-full program) name))
		(sv-keep name (sv-native name text) (list frame_size)))))

(defun shader-vp-run (program native frame from to bufs)
	; (shader-vp-run program native frame from to (str | nums ...)) -> :nil
	;run a kernel for each index from to to, in a frame (shader-vp-frame)
	;made. The bufs are a str or a vector, a floats for a :float buffer,
	;for each buffer, in the order the program has them, 4 bytes to an
	;element, a 32 bit float or int. Nothing is bounds checked, as on a
	;GPU, so each must be long enough
	(unless (and (= (length bufs) (length (shader-buffers program)))
			(every (# (or (str? %0) (nums? %0))) bufs))
		(sh-err "a str or a vector for each buffer" 'main))
	((elem-get native +native_func) from to frame bufs))

(defun shader-vp-run-slices (program native frame from to bufs slice)
	; (shader-vp-run-slices program native frame from to bufs slice) -> :nil
	;as (shader-vp-run), the range run slice indexes at a time and the
	;other tasks of the node given a turn between, (task-slice): a kernel
	;over a grid, a plane of it at a time, the plane its natural piece. Its
	;native code looks at the clock only every so many indexes, and a
	;kernel whose index is heavy, the light at a place, would hold a node
	;that may be a desktop's for tens of ms. The same numbers to the bit,
	;each index run once
	(while (< from to)
		(defq end (min to (+ from slice)))
		(shader-vp-run program native frame from end bufs)
		(setq from end)
		(if (< from to) (task-slice))))

(defun shader-vp-func (program name)
	; (shader-vp-func program name) -> func
	;a function of a file of functions, as a native function Lisp calls,
	;(func arg ...) -> value. A :float is a double, an :int a num, a vector
	;a doubles of its size, a :mat4 a doubles of 16, a row at a time, and
	;what comes back is one of those, made new. It is assembled the first
	;time this CPU meets it, and kept.
	(shader-func program name)
	(defq native_name (cat (sv-name "f" program) "_" (str name)))
	(elem-get (ifn (sv-kept native_name)
			(sv-keep native_name (sv-native native_name (sv-func-source (shader-full program) name native_name)) (list)))
		+native_func))

(defun shader-vp-fill (program)
	; (shader-vp-fill program) -> (fill frame_size params vary_slots)
	;the native function for a pixel shader that fills triangles with it
	(unless (eql (shader-stage program) :pixel) (sh-err "not a pixel shader" 'main))
	(defq name (sv-name "t" program))
	(or (sv-kept name) (progn
		(bind '(text frame_size params vary_slots) (sv-fill-source (shader-full program) name))
		(sv-keep name (sv-native name text) (list frame_size params vary_slots)))))

(defun shader-vp-pipeline (vertex pixel)
	; (shader-vp-pipeline vertex pixel) -> pipeline
	;a vertex shader and a pixel shader as native code, to draw triangles
	;with. Each is a function of its own, so a vertex shader is assembled
	;once however many pixel shaders it is used with, and a pixel shader
	;once however many vertex shaders. What ties the two is where in a
	;placed vertex each varying of the pixel shader is.
	(shader-pair vertex pixel)
	(defq place (shader-vp-vertex vertex) fill (shader-vp-fill pixel)
		at 32 where (reduce (lambda (where (name type))
				(defq o at) (setq at (+ at (* (shader-size type) 8))) (pinsert where name o))
			(shader-varyings vertex) (pmap)))
	(list vertex pixel place fill
		(apply (const cat) (cat (list (list)) (map (lambda ((name type))
						(defq o (pfind where name))
						(map! (# (+ o (* (!) 8))) '() 0 (shader-size type)))
					(shader-varyings pixel))))))

(defun shader-vp-depth (width height)
	; (shader-vp-depth width height) -> depth
	;a depth buffer for a pixmap of this size, with nothing in it, all of
	;it as far away as can be. A new one is made for each frame, and it is
	;a copy of one that is kept, the one copy of the bytes. What is kept is
	;all but the last 4 bytes, so that joining them on is always a new
	;str, the one that is kept is never the one that is handed out
	(defq n (* width height 4))
	(cat (memoize n (progn
				(defq far (const (char -1 8)))
				(while (< (length far) n) (setq far (cat far far)))
				(slice far 0 (max 0 (- n 4)))) 31) (char -1 4)))

(defun sv-doubles (n)
	;a doubles of n numbers, all 0
	(defq out (doubles +double_0 +double_0 +double_0 +double_0))
	(while (< (length out) n) (setq out (cat out out)))
	(slice out 0 n))

(defun shader-verts (verts)
	; (shader-verts verts) -> floats
	;the vertices of a mesh as the shaders take them, singles: a floats as
	;it is, the bytes of one as a message has them pushed into one
	(cond
		((floats?? verts) verts)
		((str? verts) (push (floats) verts))
		((throw "the vertices of a mesh are a floats" verts))))

(defun sv-verts-count (verts attr_slots)
	;how many vertices of a floats
	(/ (length verts) (max attr_slots 1)))

(defun shader-vp-place (native frame verts)
	; (shader-vp-place native frame verts) -> doubles
	;place the vertices of a floats, the attrs of one after another, vertex
	;after vertex. The result is a doubles, for each vertex where it is, 4
	;numbers, then its varyings. Vertices as the bytes of a message are
	;pushed into a floats first, (shader-verts).
	(bind '(place & attr_slots out_slots) native)
	(defq verts (shader-verts verts) count (sv-verts-count verts attr_slots)
		out (sv-doubles (* count out_slots)))
	(if (> count 0) (place frame verts out count))
	out)

;the doubles draws have placed vertices in and are done with, by how long
;they are
(defq sv_spares (Fmap 31))

(defun sv-place-again (native frame verts)
	;as (shader-vp-place), for a result that is used at once and let go
	;of, (sv-place-done), as a draw does. One let go of is used again,
	;every number of it is written, so there is no new one to make and
	;clear for each object of each frame. None is had by two draws: a task
	;gives way as it fills, and another may draw meanwhile
	(bind '(place & attr_slots out_slots) native)
	(defq verts (shader-verts verts) count (sv-verts-count verts attr_slots)
		n (* count out_slots) out (ifn (pop (. sv_spares :memoize n (const list))) (sv-doubles n)))
	(if (> count 0) (place frame verts out count))
	out)

(defun sv-place-done (placed)
	;what (sv-place-again) gave, let go of
	(push (. sv_spares :find (length placed)) placed))

(defun shader-verts-str (verts)
	; (shader-verts-str floats) -> str
	;the bytes of a floats of vertices, to send in a message; none, an
	;empty str, an (obj-set) of 0 bytes is of an object, not of bytes
	(defq verts (shader-verts verts) n (* (length verts) +int_size) out (str-alloc n))
	(if (> n 0) (obj-set out +str_data n verts))
	out)

(defun doubles-str (v)
	; (doubles-str doubles) -> str
	;the bytes of a doubles, to send in a message, every bit kept, for
	;places in the world that stay doubles, not a mesh's singles,
	;(shader-verts-str); (push (doubles) str) is the doubles again
	(defq n (* (length v) +long_size) out (str-alloc n))
	(if (> n 0) (obj-set out +str_data n v))
	out)

(defun sv-buf-data (name data)
	; (sv-buf-data name data) -> address
	;where the elements of a buffer of a pixel shader are, 4 bytes each: a
	;:buf's block, a floats' singles or a str's bytes. There is nothing a
	;buffer not there could be read as, so it is an error
	(cond
		((buf? data) (getf data +buf_data 0))
		((floats? data) (getf data +array_begin 0))
		;a symbol is a str too, and one not given is :nil
		((str?? data) (+ (weak-ref data) +str_data))
		((throw "A buffer of a pixel shader is a :buf, a floats or a str !" name))))

(defun shader-vp-frame (program native &optional vals)
	; (shader-vp-frame program native [((name val) ...)]) -> frame
	;the frame the native function works in, with the inputs set
	(defq frame (str-alloc (elem-get native +native_frame)) offset 0)
	(each (lambda ((name type val &ignore))
			(if (defq v (some (# (if (eql (first %0) name) %0)) vals))
				(setq val (second v)))
			(cond
				((eql type :int) (set-long frame offset (n2i val)))
				;a float is the nearest single, the first 4 bytes of its slot
				((eql type :float) (set-float frame offset (sh-float val)))
				((seq? val) (each (# (set-float frame (+ offset (* (!) 8)) (sh-float %0))) val))
				;a vector not given is 0, as the GPU's block has it, the frame not
				;being made clear
				(:t (times (shader-size type) (set-long frame (+ offset (* (!) 8)) 0))))
			(setq offset (+ offset (* (shader-size type) 8)))) (elem-get program +program_inputs))
	;then the textures of a pixel shader, each the pixmap given under its
	;name: where its pixels are, its width, its height, and the bytes of
	;a row. The frame does not hold the pixmap, whoever gave it must, for
	;as long as the frame is drawn with. One not given is left as no
	;picture, all 0. Then its buffers, (sv-buf-data), held as a pixmap is
	(when (eql (shader-stage program) :pixel)
		(each (lambda ((name))
				;a frame is not made clear, so no picture is written as that
				(defq pixmap (and (defq v (some (# (if (eql (first %0) name) %0)) vals)) (second v)))
				(each (# (set-long frame (+ offset (* (!) 8)) %0))
					(if pixmap
						(list (getf pixmap +pixmap_data 0) (getf pixmap +pixmap_width 0)
							(getf pixmap +pixmap_height 0) (getf pixmap +pixmap_stride 0))
						'(0 0 0 0)))
				(setq offset (+ offset 32))) (shader-textures program))
		(each (lambda ((name &ignore))
				(set-long frame offset (sv-buf-data name (if (defq v (some (# (if (eql (first %0) name) %0)) vals)) (second v))))
				(setq offset (+ offset 8))) (shader-buffers program)))
	frame)

(defun shader-vp-buffers? (program vals)
	; (shader-vp-buffers? program ((name val) ...)) -> :nil | :t
	;are all the buffers it reads there, each named with something. A frame
	;can not be made without one, (shader-vp-frame)
	(every (lambda ((name &ignore)) (some (lambda ((of val)) (and (eql of name) val)) vals)) (shader-buffers program)))

;the longest run of vertices in order made yet, 0 on up
(defq sv_order_all (nums))

(defun shader-vp-order (count)
	; (shader-vp-order count) -> nums
	;the triangles of a mesh that is its vertices three at a time, as
	;(shader-vp-draw-tris) takes them: 0 to count less 1, in order. Kept
	;by how many, for every mesh of as many, each a piece of the longest
	;made yet, so only what is longer than any before is counted out. Not
	;to be changed
	(memoize count (progn
		(if (< (length sv_order_all) count)
			(reduce! (# (push %0 (!))) '() sv_order_all (length sv_order_all) count))
		(slice sv_order_all 0 count)) 31))

(defun shader-vp-draw-tris (pipeline verts tris pixmap depth &optional vvals pvals cull tri_size x y x1 y1 depth_y)
	; (shader-vp-draw-tris pipeline verts tris pixmap depth [vvals pvals cull tri_size x y x1 y1 depth_y]) -> pixmap
	;draw triangles on a 32 bit pixmap. verts is a floats, the attrs of a
	;vertex one after another, vertex after vertex. tris is a nums, three
	;numbers of vertices for each triangle, the first three of every
	;tri_size, 3 if not given. vvals and pvals are the inputs of the two
	;shaders. Where a vertex shader puts a vertex, x and y of -1 to 1 are
	;the edges of the pixmap, y up, and z of -1 to 1 is in view, nearest
	;first. With cull a triangle whose vertices go round clockwise as seen
	;is left out, it faces away. A cull of :front leaves out those that go
	;round the other way, for a mesh made the other way round, or a view
	;that is turned over, and one of :flat none. Only the pixels of x y x1 y1 are drawn,
	;all of the pixmap if they are not given, so that a frame can be drawn
	;a part at a time, or by several tasks. A task that draws rows y to y1
	;only can have a depth buffer of just those rows, and says so with a
	;depth_y of y, the row its depth buffer starts at. A pixel whose alpha
	;is 0 is not drawn, and leaves the depth buffer alone. One that is
	;full on is written. One between goes over what is there, which is
	;taken to have had its alpha multiplied in, and its depth is kept as
	;any other, so what is see through is to be drawn after what is not,
	;the furthest first.
	;A triangle that the near plane goes through, where z is -w, is cut by
	;it, and what is in front is drawn.
	(bind '(vertex pixel place fill offsets) pipeline)
	(defq width (getf pixmap +pixmap_width 0) height (getf pixmap +pixmap_height 0))
	(setd tri_size 3 x 0 y 0 x1 width y1 height depth_y 0)
	(defq placed (sv-place-again place (shader-vp-frame vertex place vvals) verts)
		frame (shader-vp-frame pixel fill pvals))
	(bind '(s_ntris s_stride s_tstride s_vw s_vh s_cx0 s_cy0 s_cx1 s_cy1 s_cull s_dy s_vary) (elem-get fill +native_fill_params))
	(each (# (set-long frame %0 %1))
		(list s_ntris s_stride s_tstride s_vw s_vh s_cx0 s_cy0 s_cx1 s_cy1 s_cull s_dy)
		(list (/ (length tris) tri_size) (* (elem-get place +native_vertex_outs) 8) (* tri_size 8) width height
			(max x 0) (max y depth_y 0) (min x1 width) (min y1 height)
			(cond ((or (not cull) (eql cull :flat)) +cull_none) ((eql cull :front) +cull_front) (+cull_back)) depth_y))
	(each (# (set-long frame (+ s_vary (* (!) 8)) %0)) offsets)
	(and (nempty? tris) (nempty? placed)
		((elem-get fill +native_func) frame placed tris pixmap depth))
	(sv-place-done placed)
	pixmap)

(defun shader-vp-argb (native frame x y x1 y1 &optional height)
	; (shader-vp-argb native frame x y x1 y1 [height]) -> str
	;the pixels of a tile, row by row, each a 32 bit argb. If the height
	;of the frame is given then row 0 is the top row, as a canvas has it.
	(defq out (str-alloc (* (- x1 x) (- y1 y) 4)))
	((elem-get native +native_func) x y x1 y1 frame out 1 (ifn height 0))
	out)

(defun shader-vp-draw (native frame pixmap x y x1 y1 &optional height alpha)
	; (shader-vp-draw native frame pixmap x y x1 y1 [height alpha]) -> :nil | pixmap
	;a tile drawn straight onto a 32 bit pixmap, where it belongs on it,
	;with no copy of the pixels in between. :nil if the tile is not all
	;inside the pixmap. The pixels are full on, so they are right for a
	;pixmap that is premultiplied as well as one that is not. With alpha
	;the alpha of a pixel is the one main gave, for a shader that is to be
	;seen through. A pixmap is premultiplied, so such a shader gives its
	;color times its alpha.
	(when (and (<= 0 x) (< x x1) (<= x1 (getf pixmap +pixmap_width 0))
			(<= 0 y) (< y y1) (<= y1 (getf pixmap +pixmap_height 0)))
		((elem-get native +native_func) x y x1 y1 frame pixmap (if alpha 3 2) (ifn height 0))
		pixmap))

(defun shader-vp-draw-rows (native frame pixmap x y x1 y1 &optional height alpha)
	; (shader-vp-draw-rows native frame pixmap x y x1 y1 [height alpha]) -> :nil | pixmap
	;as (shader-vp-draw), a row at a time, and the other tasks of the node
	;let in between. Native code can not be left part way, and a tile of a
	;heavy shader is long on a slow machine: 100ms on the emulator for 8
	;rows of the Surface shader. Shaded by a task on the node the GUI is
	;on, an app's own, or a child on a machine of the one node, that is
	;the mouse held as long
	(when (and (<= 0 x) (< x x1) (<= x1 (getf pixmap +pixmap_width 0))
			(<= 0 y) (< y y1) (<= y1 (getf pixmap +pixmap_height 0)))
		(defq row y)
		(while (< row y1)
			((elem-get native +native_func) x row x1 (inc row) frame pixmap (if alpha 3 2) (ifn height 0))
			(setq row (inc row))
			(task-slice))
		pixmap))

(defun shader-vp-pixels (native frame x y x1 y1)
	; (shader-vp-pixels native frame x y x1 y1) -> (vec4 ...)
	;the pixels of a tile, row by row, each a doubles of 4
	(defq out (str-alloc (* (- x1 x) (- y1 y) 32)))
	((elem-get native +native_func) x y x1 y1 frame out 0 0)
	(map! (lambda ()
			(defq at (<< (!) 5))
			(doubles (get-double out at) (get-double out (+ at 8)) (get-double out (+ at 16)) (get-double out (+ at 24))))
		'() 0 (* (- x1 x) (- y1 y))))
