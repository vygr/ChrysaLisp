(report-header "Struct Edges: field wrap around, offsets, enums and bits, runs of them")

(structure +se 0
	(byte b)
	(ubyte ub)
	(short s)
	(ushort us)
	(int i)
	(uint ui)
	(long l))

(defq se_obj (str-alloc +se_size))

; --- sizes, note str-alloc does not clear the memory it gives ---
(assert-eq "its size" 24 +se_size)

; --- signed fields wrap, unsigned fields hold the full range ---
(setf-> se_obj (+se_b 255) (+se_ub 255) (+se_s -1) (+se_us -1) (+se_i -1) (+se_ui -1) (+se_l -1))
(assert-list-eq "a byte, ubyte, short, ushort, int, uint and long" '(-1 255 -1 65535 -1 4294967295 -1)
	(getf-> se_obj +se_b +se_ub +se_s +se_us +se_i +se_ui +se_l))

; --- a value too big for the field keeps only its low bits, the fields beside it untouched ---
(setf-> se_obj (+se_b 256) (+se_ub 256) (+se_s 32768) (+se_us 65536) (+se_i 2147483648))
(assert-list-eq "the same" '(0 0 -32768 0 -2147483648 4294967295 -1)
	(getf-> se_obj +se_b +se_ub +se_s +se_us +se_i +se_ui +se_l))

; --- offsets, a field is aligned to its own size ---
(structure +se_base 4 (int a))
(structure +se_pad 0 (byte a) (long b))
(structure +se_sub 0 (struct s 16) (byte t))
(structure +se_none 0)
(test-cases
	;a structure can start at an offset
	(list +se_base_a +se_base_size) '(4 8)
	(list +se_pad_a +se_pad_b +se_pad_size) '(0 8 16)
	(list +se_sub_s +se_sub_t +se_sub_size) '(0 16 17)
	+se_none_size 0)

; --- enums and bits ---
(enums +se_eo 5 (enum a b))
(bits +se_bt 0 (bit a b c))
(test-cases
	;an enum can start at any value, and has a size
	(list +se_eo_a +se_eo_b +se_eo_size) '(5 6 7)
	(list +se_bt_a +se_bt_b +se_bt_c) '(1 2 4)
	;and each its position, the mask (<< 1 position)
	(list +se_bt_a_bit +se_bt_b_bit +se_bt_c_bit +se_bt_size) '(0 1 2 3)
	(bits? 5 +se_bt_a) :t
	(bits? 5 +se_bt_b) :nil
	;any one of several masks will do, and a mask of none is never there
	(bits? 5 +se_bt_a +se_bt_b) :t
	;check off
	(bits? 0 0) :nil
	(bit-mask 1 4) 5)

; --- a set goes on from its name's size, a library's then an app's ---
(enums +se_ev 0 (enum close max) (erange spare 3))
(enums +se_ev +se_ev_size (enum go stop))
(bits +se_fl 0 (bit lib))
(bits +se_fl +se_fl_size (bit app))
(test-cases
	(list +se_ev_close +se_ev_max +se_ev_go +se_ev_stop +se_ev_size) '(0 1 5 6 7)
	(list +se_fl_lib +se_fl_app +se_fl_app_bit +se_fl_size) '(1 2 1 2))
;anywhere else is a set of the name made again, not the same
(assert-error "an enums of a name there is, from elsewhere" (exec '(enums +se_ev 3 (enum odd))) "Enum redefined !")
(assert-error "one that goes on with it, but has a field of it as another number" (exec '(enums +se_ev +se_ev_size (enum max))) "Enum redefined !")
(assert-error "and a bits" (exec '(bits +se_fl 5 (bit odd))) "Bit redefined !")
;a name one set makes twice, refused: a field given twice, two groups of a
;name, a field of its count
(assert-error "a field twice" (exec '(enums +se_dup 0 (enum a a))) "Enum redefined !")
(assert-error "a group twice" (exec '(enums +se_dup 0 (group g (enum a)) (group g (enum b)))) "Enum redefined !")
(assert-error "a field of its count" (exec '(enums +se_dup 0 (enum size))) "Enum redefined !")
(assert-error "a bit of another's position" (exec '(bits +se_dup 0 (bit a a_bit))) "Bit redefined !")

; --- a record's fields bound by name, each to a var of its name ---
(enums +se_rec 0 (enum from vel axis spin))
(enums +se_big 0 (enum a b c d e f g h i j k l m n o p q r s t))
(enums +se_far 40 (enum u v w x y))
(defun se-rec-fields (r)
	(enum-bind +se_rec r spin vel)
	(list vel spin))
(defun se-rec-head (r)
	(enum-bind +se_rec r from)
	from)
(defun se-rec-apart (r)
	(enum-bind +se_rec r (vel x y) spin)
	(list x y spin))
(test-cases
	;in any order, those between and after not bound
	(se-rec-fields '(10 11 12 13)) '(11 13)
	(se-rec-head '(10 11 12 13)) 10
	;a field written (field pattern ...) its slot taken apart, as (bind) does
	(se-rec-apart '(10 (1 2) 12 13)) '(1 2 13)
	(str (rest (macroexpand '(enum-bind +se_big r (t x y))))) (str (list ''(& & & & & & & & & & & & & & & & & & & (x y)) 'r))
	;the least work of the three: one or two read by themselves, one of an
	;expression too, by first, second or third where they are those
	(str (rest (macroexpand '(enum-bind +se_rec r vel)))) "(vel (#second r))"
	(str (rest (macroexpand '(enum-bind +se_rec (f x) spin)))) "(spin (#eget (f x) 3))"
	;not two of an expression, nor of a record one of them is the name of
	(str (rest (macroexpand '(enum-bind +se_rec (f x) from vel)))) "('(from vel &ignore) (f x))"
	(str (rest (macroexpand '(enum-bind +se_rec vel vel axis)))) "('(& vel axis &ignore) vel)"
	;more are a bind from the front, its gaps and end
	(str (second (macroexpand '(enum-bind +se_big r b c e)))) "'(& b c & e &ignore)"
	;a bind of a slice for a run far in
	(str (rest (macroexpand '(enum-bind +se_far r u v w x y)))) "('(u v w x y) (#slice r 40 45))"
	(str (rest (macroexpand '(enum-bind +se_big r a t)))) "(a (#first r) t (#eget r 19))")
;a field not of the record, and a record too short, refused
(assert-error "no such field" (exec '(enum-bind +se_rec r nope)) "Obj: +se_rec_nope")
(assert-error "a record too short" (se-rec-fields '(10 11)) {(bind (param ...) seq) wrong_num_of_args})

; --- within, a run of an (enums) from its first to its last, both in,
; its ends numbers as it expands, its value once ---
(enums +sr_run 0
	(enum a b c d e))
(defq sr_asked 0)
(test-cases
	(map (# (within %0 +sr_run_b +sr_run_d)) '(0 1 2 3 4)) '(:nil :t :t :t :nil)
	(progn (within (++ sr_asked) +sr_run_a +sr_run_e) sr_asked) 1)

; --- an (enums) of groups, each a run, nested, its first and last named,
; and within of a group ---
(enums +sr_kind 0
	(group small
		(enum leaf)
		(group section
			(enum wall floor)))
	(group whole
		(enum mass storey)))
(test-cases
	(list +sr_kind_leaf +sr_kind_wall +sr_kind_floor +sr_kind_mass +sr_kind_storey +sr_kind_size) '(0 1 2 3 4 5)
	(list +sr_kind_small_first +sr_kind_small_last +sr_kind_section_first +sr_kind_section_last +sr_kind_whole_first +sr_kind_whole_last) '(0 2 1 2 3 4)
	(map (# (within %0 +sr_kind_section)) '(0 1 2 3)) '(:nil :t :t :nil))

; --- an (erange field count) of an (enums), count slots, its field the
; first, and its first and last, as a group's, for (within) ---
(defq +sr_spokes 4)
(enums +sr_part 1
	(enum sky hub)
	(erange shaft +sr_spokes)
	(group rocky
		(erange rock 3)
		(enum dust))
	(erange none 0)
	(enum chunk))
(test-cases
	(list +sr_part_sky +sr_part_hub +sr_part_shaft +sr_part_rock +sr_part_dust +sr_part_chunk +sr_part_size) '(1 2 3 7 10 11 12)
	(list +sr_part_shaft_first +sr_part_shaft_last +sr_part_rock_first +sr_part_rock_last +sr_part_rocky_first +sr_part_rocky_last +sr_part_none) '(3 6 7 9 7 10 11)
	(map (# (within %0 +sr_part_shaft)) '(2 3 6 7)) '(:nil :t :t :nil)
	;its ends are numbers as it expands, and its value is asked the once
	(macroexpand '(within x +sr_part_rock)) (list (const <=) 7 'x 9))
