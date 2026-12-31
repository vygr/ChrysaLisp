(report-header "Numbers read of a str: the sign, the base, the point, and where it ends")

(test-cases
	(str-to-num "-0x1f") -31		(str-to-num "0XfF") 255
	(str-to-num "-0b101") -5		(str-to-num "0o17") 15
	;white space before it, and none of what comes after
	(str-to-num " \t\n5") 5			(str-to-num "5-3") 5
	(str-to-num "0b2") 0			(str-to-num "0o8") 0
	(str-to-num "-") 0				(str-to-num "x") 0
	(str-to-num "") 0				(str-to-num "007") 7
	;a newline read with it from a file is no digit: "5\n" was 44
	(str-to-num "5\n") 5			(str-to-num "3.25\n") 3.25
	;the letter of a base is one only after a leading 0
	(str-to-num "5x12") 5			(str-to-num "5b") 5
	(str-to-num "9b1") 9			(str-to-num "-7o1") -7
	;a control char is no digit
	(str-to-num (cat "1" (char 0x12))) 1
	(str-to-num (cat "0x1" (char 0x12))) 1
	;with a point it is a fixed, of any part
	(str-to-num ".5") 0.5			(str-to-num "-.5") -0.5
	(str-to-num "1.") 1.0			(str-to-num "-1.25z") -1.25
	;a second point ends it
	(str-to-num "1.2.3") 1.2		(str-to-num "1..2") 1.0
	(str-to-num "-.5.5") -0.5		(str-to-num "10.0.0.1") 10.0
	;and the reader's is the same
	(first (read (string-stream "1.2.3 "))) 1.2)

(assert-true "the largest and the least num, printed and read, are themselves"
	(every (# (= %0 (str-to-num (str %0)))) (list +max_long +min_long)))
