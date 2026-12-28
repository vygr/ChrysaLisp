(report-header "The layout of a str stream: a stream's, and no more")
(import "class/sstream/struct.inc")
(import "class/str/struct.inc")

(assert-eq "it is as long as a stream" +stream_size +sstream_size)
(defq sz_str (cat "ab" "cde") sz_s (string-stream sz_str))
(assert-eq "its object is the str" (weak-ref sz_str) (weak-ref (getf sz_s +stream_object 0)))
(assert-list-eq "it is at the str's first character, and ends with its last" '(0 5)
	(map (# (- %0 (+ (weak-ref sz_str) +str_data))) (list (getf sz_s +stream_bufp 0) (getf sz_s +stream_bufe 0))))
