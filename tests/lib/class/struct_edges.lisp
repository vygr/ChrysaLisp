(report-header "Struct Edges: field wrap around, offsets, enums and bits")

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
(test-cases
	+se_size 24
	(length se_obj) 24
	(length (str-alloc 0)) 0)

; --- signed fields wrap, unsigned fields hold the full range ---
(setf-> se_obj (+se_b 255) (+se_ub 255) (+se_s -1) (+se_us -1) (+se_i -1) (+se_ui -1) (+se_l -1))
(test-cases
	(getf se_obj +se_b) -1
	(getf se_obj +se_ub) 255
	(getf se_obj +se_s) -1
	(getf se_obj +se_us) 65535
	(getf se_obj +se_i) -1
	(getf se_obj +se_ui) 4294967295
	(getf se_obj +se_l) -1)

; --- a value too big for the field keeps only its low bits ---
(setf-> se_obj (+se_b 256) (+se_ub 256) (+se_s 32768) (+se_us 65536) (+se_i 2147483648))
(test-cases
	(getf se_obj +se_b) 0
	(getf se_obj +se_ub) 0
	(getf se_obj +se_s) -32768
	(getf se_obj +se_us) 0
	(getf se_obj +se_i) -2147483648
	;the fields beside them are untouched
	(getf se_obj +se_ui) 4294967295
	(getf se_obj +se_l) -1)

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
(enums +se_en 0 (enum a b c))
(enums +se_eo 5 (enum a b))
(bits +se_bt 0 (bit a b c))
(test-cases
	(list +se_en_a +se_en_b +se_en_c) '(0 1 2)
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
	(list +se_fl_lib +se_fl_app +se_fl_app_bit +se_fl_size) '(1 2 1 2)
	;anywhere else is a set of the name made again, not the same
	(catch (eval '(enums +se_ev 3 (enum odd))) (progn :caught)) :caught
	(catch (eval '(bits +se_fl 5 (bit odd))) (progn :caught)) :caught
	;a name one set makes twice, refused: a field given twice, a field of
	;a range's or a group's end, two groups of a name, a field of its count
	(catch (eval '(enums +se_dup 0 (enum a a))) (progn :caught)) :caught
	(catch (eval '(enums +se_dup 0 (erange f 2) (enum f_first))) (progn :caught)) :caught
	(catch (eval '(enums +se_dup 0 (group g (enum a)) (group g (enum b)))) (progn :caught)) :caught
	(catch (eval '(enums +se_dup 0 (enum size))) (progn :caught)) :caught
	(catch (eval '(bits +se_dup 0 (bit a a))) (progn :caught)) :caught
	(catch (eval '(bits +se_dup 0 (bit a a_bit))) (progn :caught)) :caught)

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
	(str (rest (macroexpand '(enum-bind +se_rec r axis from)))) "(axis (#third r) from (#first r))"
	;not two of an expression, nor of a record one of them is the name of
	(str (rest (macroexpand '(enum-bind +se_rec (f x) from vel)))) "('(from vel &ignore) (f x))"
	(str (rest (macroexpand '(enum-bind +se_rec vel vel axis)))) "('(& vel axis &ignore) vel)"
	;more are a bind from the front, its gaps and end
	(str (second (macroexpand '(enum-bind +se_big r b c e)))) "'(& b c & e &ignore)"
	(str (second (macroexpand '(enum-bind +se_big r a b c)))) "'(a b c &ignore)"
	;a bind of a slice for a run far in
	(str (rest (macroexpand '(enum-bind +se_far r u v w x y)))) "('(u v w x y) (#slice r 40 45))"
	(str (rest (macroexpand '(enum-bind +se_big r a t)))) "(a (#first r) t (#eget r 19))"
	;a field not of the record, and a record too short, refused
	(catch (eval '(enum-bind +se_rec r nope)) (progn :caught)) :caught
	(catch (se-rec-fields '(10 11)) (progn :caught)) :caught)

; --- align ---
(test-cases
	(align 0 8) 0		(align 1 8) 8
	(align 8 8) 8		(align 9 8) 16
	(align 5 1) 5)
