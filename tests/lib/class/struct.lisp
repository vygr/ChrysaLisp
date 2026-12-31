(report-header "Structs: structure, setf/getf, enums, bits")

; --- Structure setf/getf ---
(structure +st_test 0
	(byte b_sig)
	(fixed f1)
	(double r1))

(defq sobj (str-alloc +st_test_size))

(assert-list-eq "a fixed and a double" (list 123.45 (const (n2d 3.14159)))
	(getf-> (setf-> sobj (+st_test_f1 123.45) (+st_test_r1 (const (n2d 3.14159)))) +st_test_f1 +st_test_r1))

; --- Sub-structures ---
(structure +st_inner 0
	(int x y))
(structure +st_outer 0
	(byte head)
	(struct sub +st_inner_size)
	(byte tail))

(defq out_obj (str-alloc +st_outer_size))
; Access sub-struct field via nested getf (sub-structs present as strings)
(defq sub_obj (getf out_obj +st_outer_sub))

; Write back the modified sub-structure string to the parent using setf
(setf-> sub_obj
	(+st_inner_x 700)
	(+st_inner_y 800))
(setf out_obj +st_outer_sub sub_obj)
(defq res (getf-> (getf out_obj +st_outer_sub) +st_inner_x +st_inner_y))
(assert-list-eq "sub getf-> x y" '(700 800) res)
(defq st_asked 0)
(getf-> (progn (++ st_asked) out_obj) +st_outer_head +st_outer_tail)
(assert-eq "what gives the object is asked the once" 1 st_asked)

;a union, lines that all start at the one base, and it ends where the
;longest of them does. It could not be made at all: the function that
;lays a structure out called itself by name for one, and it is a function
;of a module, its name is gone once the module has loaded
(structure +ts_un 0
	(long head)
	(union
		(long wide_a wide_b)
		(uint narrow_a narrow_b narrow_c narrow_d narrow_e))
	(byte tail))
(assert-list-eq "the lines of a union start at the one place, each goes on by itself, and what follows is after the longest"
	'(8 8 16 24 28 29) (list +ts_un_wide_a +ts_un_narrow_a +ts_un_wide_b +ts_un_narrow_e +ts_un_tail +ts_un_size))
;a union in a union
(structure +ts_uu 0
	(union
		(long one)
		(union
			(byte in_a)
			(long in_b in_c))
		(int two))
	(byte tail))
(assert-list-eq "a union in a union, what follows it, and the size" '(0 8 16 17) (list +ts_uu_in_a +ts_uu_in_c +ts_uu_tail +ts_uu_size))
