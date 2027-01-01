;;;;;;;;;;;;;;;;;;
; number constants
;;;;;;;;;;;;;;;;;;

;the doubles and floats a name says better than their digits do, apart from
;vector.inc so a library that wants only these, a decoder, has them without
;the rest. Any other is written as it is, 1d 0.5d 2f. A +name is put into
;the code where it is used, the one instance of it. Bound by their names
;quoted, so the file may be read again where they are seen already, its
;names not taken for their values
(bind '(+double_pi +double_hpi +double_2pi +double_1/3 +double_-1/3)
	(list 3.141592653589793d 1.5707963267948966d 6.283185307179586d (/ 1d 3d) (/ -1d 3d)))
(bind '(+float_pi +float_hpi +float_2pi)
	(list 3.141592653589793f 1.5707963267948966f 6.283185307179586f))
;a second, +second as a double, to make a time in microseconds one in seconds
(defq +double_second (n2d +second))
