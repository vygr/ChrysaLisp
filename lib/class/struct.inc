;;;;;;;;;;;;;;;;;;;;;;;
; structures and fields
;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defun new-field (type alloc &optional alignment)
	(defq field_name (sym (cat name "_" field)) field_type (sym (cat field_name "_t"))
		field_value (get field_name (penv)) field_type_value (get field_type (penv)))
	(setq base (align base (ifn alignment alloc)))
	;name_size is the size of the structure, and slot_fields its fields, a
	;field of that name is lost to it, even in a frame
	(if (or (eql (str field) "size") (and (eql name 'slot) (eql (str field) "fields")))
		(throw "Field name is the structure's own !" field_name))
	(unless (starts-with "slot_" field_name)
		(if (or (and field_value (nql field_value base))
				(and field_type_value (nql field_type_value type)))
			(throw "Field redefined !" field_name)))
	(push syms field_name field_type)
	(push values (num base) type)
	(push fields (list field base type))
	(++ base alloc))

(defun structure-field (base line)
	;a line that is not a union, the base after it
	(case (first line)
		(align
			(if (> (length line) 1)
				(setq base (align base (eval (second line))))
				(setq base (align base +long_size))))
		(offset
			(push syms (sym (cat name "_" (second line))))
			(push values (num base)))
		(struct
			(defq field (second line) alloc (eval (third line)))
			(new-field (str alloc) alloc +byte_size))
		(:t (each! (lambda (field)
					(case (first line)
						(byte (new-field "b" +byte_size))
						(ubyte (new-field "B" +byte_size))
						(short (new-field "s" +short_size))
						(ushort (new-field "S" +short_size))
						(int (new-field "i" +int_size))
						(uint (new-field "I" +int_size))
						(long (new-field "l" +long_size))
						(double (new-field "R" +long_size))
						(float (new-field "f" +int_size))
						(fixed (new-field "F" +long_size))
						(ptr (new-field "p" +ptr_size))
						(pptr (new-field "pp" +ptr_size))
						(pubyte (new-field "pB" +ptr_size))
						(pushort (new-field "pS" +ptr_size))
						(puint (new-field "pI" +ptr_size))
						(pdouble (new-field "pR" +ptr_size))
						(pfloat (new-field "pf" +ptr_size))
						(pfixed (new-field "pF" +ptr_size))
						(pbyte (new-field "pb" +ptr_size))
						(pshort (new-field "ps" +ptr_size))
						(pint (new-field "pi" +ptr_size))
						(plong (new-field "pl" +ptr_size))
						(nodeid (new-field "no" +node_id_size +byte_size))
						(netid (new-field "ne" +net_id_size +byte_size))))
				(list line) 1))) base)

(defun structure-line (base line)
	;a line of a structure, the base after it. A union is lines that all
	;start at the one base, and it ends where the longest of them does. A
	;union can have a union in it. This did call itself for each, by name,
	;and it is a function of a module, its name is gone once the module
	;has loaded, so a structure with a union in it could not be made. The
	;unions that are open are a list, each (lines next base longest)
	(defq open (list) todo (list line base) value :nil)
	(while todo
		(bind '(line base) todo)
		(setq todo :nil value :nil)
		(if (eql (first line) 'union)
			(push open (list line 1 base base))
			(setq value (structure-field base line)))
		;hand the value on, to the union this was a line of, and find the
		;next line that is to be done
		(defq going :t)
		(while (and going (nempty? open))
			(defq frame (last open))
			(if value (elem-set frame 3 (max (elem-get frame 3) value)))
			(bind '(lines next start longest) frame)
			(cond
				((< next (length lines))
					(elem-set frame 1 (inc next))
					(setq todo (list (elem-get lines next) start) going :nil))
				(:t (pop open)
					(setq value longest)))))
	value)

(defmacro structure (name base &rest lines)
	; (structure name base [(type field ...)] ...)
	;a function's frame, slot, says its fields as well,
	;slot_fields, ((field offset type) ...), for (vp-alloc) to note
	(defq syms (list) values (list) fields (list) base (eval base))
	(each (lambda (line)
			(setq base (structure-line base line))) lines)
	(defq field_name (sym (cat name "_size")) field_value (get field_name (penv)))
	(unless (starts-with "slot_" field_name)
		(and field_value (nql field_value base)
			(throw "Field redefined !" field_name)))
	(push syms field_name)
	(push values (num base))
	(when (eql name 'slot)
		(push syms 'slot_fields)
		(push values fields))
	(static-qq (bind ',syms ',values)))

(defun obj-args (field &optional offset)
	; (obj-args field [offset]) -> args
	; convert to obj-get/obj-set common args
	(defq type (case (defq type (eval (sym (cat field "_t"))))
			("p" +type_ptr) ("l" +type_long)
			("b" +type_byte) ("B" +type_ubyte)
			("s" +type_short) ("S" +type_ushort)
			("i" +type_int) ("I" +type_uint)
			("F" +type_fixed) ("R" +type_double) ("f" +type_float)
			(("pb" "ps" "pi" "pl" "pB" "pS" "pI" "pF" "pR" "pf" "pp") +type_pptr)
			("no" +node_id_size) ("ne" +net_id_size)
			(:t (num (str-to-num type)))))
	(list (num (+ (eval field) (ifn offset +str_data))) type))

(defmacro getf (obj field &optional offset)
	; (getf obj field [offset]) -> value
	(bind '(field type) (obj-args field offset))
	(static-qq (obj-get ,obj ,field ,type)))

(defun obj-set-args ((field value &optional offset))
	; (obj-set-args (field value [offset])) -> args
	; convert to obj-set args
	(push (obj-args field offset) value))

(defmacro setf (obj &rest args)
	; (setf obj field value [offset]) -> obj
	(bind '(field type value) (obj-set-args args))
	(static-qq (obj-set ,obj ,field ,type ,value)))

(defmacro setf-> (obj &rest fields)
	; (setf-> obj (field val [offset]) ...) -> obj
	(bind '(offsets types values)
		(map! (const list) (map (const obj-set-args) fields)))
	(static-qq (reduce! (const obj-set)
			(list ',offsets ',types (list ~values)) ,obj)))

(defmacro getf-> (obj &rest fields)
	; (getf-> obj field|(field offset) ...) -> (val ...)
	;the object is worked out the once, so it may be a (mail-read)
	(bind '(offsets types)
		(map! (const list) (map (# (if (list?? %0)
						(apply (const obj-args) %0) (obj-args %0))) fields)))
	(defq from (if (list?? obj) (gensym) obj)
		vals (static-qq (map! (# (obj-get ,from %0 %1)) '(,offsets ,types))))
	(if (list?? obj) (static-qq (progn (defq ,from ,obj) ,vals)) vals))

;;;;;;;
; enums
;;;;;;;

(defun new-enum-sym (field_name value)
	;a name of the set, refused if the set has made it already, or a set
	;of its name before gave it another value
	(defq field_value (get field_name (penv)))
	(and (or (find field_name syms) (and field_value (nql field_value value))) (throw "Enum redefined !" field_name))
	(push syms field_name)
	(push values (num value)))

(defun new-enum (size)
	(new-enum-sym (sym (cat name "_" field)) base)
	(++ base size))

(defun new-enum-end (field value)
	;one end of a group, its first or last, as an enum's field
	(new-enum-sym (sym (cat name "_" field)) value))

(defun new-enum-lines (lines)
	;the lines of an (enums), each (enum field ...), (erange field count),
	;count of them, its field the first, or (group name line ...), its
	;lines' fields a run; a range and a group their first and last named
	;name_field_first and name_field_last, so (within) asks of them: a
	;list the stack, each group's end under its lines
	(defq todo (reverse lines))
	(while (defq line (pop todo))
		(case (first line)
			(enum (each! (lambda (field) (new-enum +byte_size)) (list line) 1))
			(erange
				(defq field (second line) from base)
				(new-enum (eval (third line)))
				(new-enum-end (cat field "_first") from)
				(new-enum-end (cat field "_last") (dec base)))
			(group
				(push todo (list :end (second line) base))
				(reach (# (push todo %0)) (slice line 2 -1)))
			(:end
				(new-enum-end (cat (second line) "_first") (third line))
				(new-enum-end (cat (second line) "_last") (dec base))))))

(defmacro enums (name base &rest lines)
	; (enums name base [(enum field ...)] [(erange field count)]
	;	[(group name line ...)] ...)
	;one that starts where the set of its name ends, at its name_size, goes
	;on with it: a library's or the system's set, an app's after it
	(defq syms (list) values (list) base (eval base) start base)
	(new-enum-lines lines)
	(defq field_name (sym (cat name "_size")) field_value (get field_name (penv)))
	(and (or (find field_name syms) (and field_value (nql field_value base) (nql field_value start))) (throw "Enum redefined !" field_name))
	(push syms field_name)
	(push values (num base))
	(static-qq (bind ',syms ',values)))

(defmacro enum-bind (name seq &rest fields)
	; (enum-bind name seq field ...) -> val
	;the fields of a record of an (enums) bound from seq, each to a var of
	;its name, its slot its name_field, or one written (field pattern ...)
	;its slot taken apart by the pattern, as (bind) does: by whichever is
	;the least work of a read each, (first) (second) (third) or an
	;(elem-get), of no field taken apart, and of more than one only if seq
	;is a symbol, so read the once, and no field's name; a (bind) of seq,
	;those between skipped by & and those after not bound; or a (bind) of
	;the (slice) from the first to the last. Their costs, in tenths of a
	;ns, measured on the M4 2026-12-22 in a function with vars of its own:
	;a (first) 91, an elem-get 120; a bind 110, 36 a field, 11 a skip; a
	;slice 200 more, 17 a place of it. A (rest) is 100 less than a slice
	;from 1, and a (most) than one to the last, but a & or the &ignore is
	;less than either, so they are never the least.
	;(enum-bind +rock r vel radius) as (bind '(& vel & & radius &ignore) r)
	(defq keys (map (# (if (list? %0) (first %0) %0)) fields)
		pats (map (# (if (list? %0) (rest %0) %0)) fields)
		at (map (# (num (eval (sym (cat name "_" %0))))) keys)
		lo (reduce min at) hi (reduce max at) k (length fields) span (inc (- hi lo))
		cost_bind (+ 110 (* 36 k) (* 11 (- (inc hi) k)))
		cost_slice (+ 310 (* 36 k) (* 11 (- span k)) (* 17 span))
		cost_read (reduce (# (+ %0 (if (< %1 3) 91 120))) at 0)
		;the bind list of the slots from one to the last, each its pattern or &
		pat-from (lambda (from)
			(map! (lambda () (if (defq i (find (!) at)) (elem-get pats i) '&)) '() from (inc hi))))
	(cond
		((and (<= cost_read (min cost_bind cost_slice)) (every (const sym?) fields)
				(or (= k 1) (and (sym? seq) (not (find seq fields)))))
			(static-qq (defq ~(zip fields (map (# (if (< %0 3) (list (elem-get (list first second third) %0) seq)
				(list elem-get seq %0))) at)))))
		((< cost_slice cost_bind)
			(static-qq (bind ',(pat-from lo) (slice ,seq ,lo ,(inc hi)))))
		((< hi (dec (eval (sym (cat name "_size")))))
			(static-qq (bind ',(push (pat-from 0) '&ignore) ,seq)))
		((static-qq (bind ',(pat-from 0) ,seq)))))

;;;;;;
; bits
;;;;;;

(defun new-bit-sym (field_name value)
	;a name of the set, refused if the set has made it already, or a set
	;of its name before gave it another value
	(defq field_value (get field_name (penv)))
	(and (or (find field_name syms) (and field_value (nql field_value value))) (throw "Bit redefined !" field_name))
	(push syms field_name)
	(push values (num value)))

(defun new-bit ()
	;a bit's mask, name_field, and its position, name_field_bit
	(new-bit-sym (sym (cat name "_" field)) (<< 1 base))
	(new-bit-sym (sym (cat name "_" field "_bit")) base)
	(++ base))

(defmacro bits (name base &rest lines)
	; (bits name base [(bit field ...)] ...)
	;each field its mask, name_field, and its position, name_field_bit;
	;one that starts at its name's name_size goes on with that set
	(defq syms (list) values (list) base (eval base) start base)
	(each (lambda (line)
			(each! (lambda (field)
					(case (first line)
						(bit (new-bit))))
				(list line) 1)) lines)
	(defq field_name (sym (cat name "_size")) field_value (get field_name (penv)))
	(and (or (find field_name syms) (and field_value (nql field_value base) (nql field_value start))) (throw "Bit redefined !" field_name))
	(push syms field_name)
	(push values (num base))
	(static-qq (bind ',syms ',values)))

(defun bit-mask (&rest masks)
	; (bit-mask mask ...) -> val
	(num (apply (const logior) masks)))

(defmacro bits? (val &rest masks)
	; (bits? val mask ...) -> :t | :nil
	(if (> (length masks) 1)
		(static-qq (/= 0 (logand ,val ,(num (apply (const logior) (eval-list masks))))))
		(static-qq (/= 0 (logand ,val ~masks)))))

;module
(export-symbols '(structure getf setf getf-> setf-> enums enum-bind bits bits? bit-mask))
(env-pop)
