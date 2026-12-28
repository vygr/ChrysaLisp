(report-header "The layout of a stdio, and of what a command is told as it starts")
(import "class/stdio/struct.inc")

(assert-list-eq "four pointers in a row, the streams by number and the line" '(0 1 2 3)
	(map (# (/ (- %0 +stdio_stdin) +ptr_size)) (list +stdio_stdin +stdio_stdout +stdio_stderr +stdio_args)))
;a pipe makes the first message with these, the ids whole, the line after them
(assert-list-eq "three ids, each 24 bytes, and the reply starts at the second" (list 0 24 24 48 72)
	(list +stdio_msg_init_stdout +stdio_msg_init_reply +stdio_msg_init_stderr +stdio_msg_init_ack +stdio_msg_init_args))
