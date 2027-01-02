;;;;;;;;;;;;;;;;;;;;;;;
; JSON Data Interchange
;;;;;;;;;;;;;;;;;;;;;;;

(import "././text/utf8.inc")

;module
(env-push)

;a container being read: :array or :object, what is read of it, what may
;come next, and of an object the key of the value to come, an array has none
(enums +json_frame 0
	(enum kind val state key))

;a container being written: it, :object or :array, its items and which is
;next, what is written of them, and its own key, :nil if it has none
(enums +json_item 0
	(enum node type items idx parts prefix))

(defun json-skip-ws (stream &optional lookahead)
	; (json-skip-ws stream [lookahead]) -> str | :nil
	(defq curr (if lookahead lookahead (read-blk stream 1)))
	(while (and curr (find curr " \t\r\n"))
		(setq curr (read-blk stream 1)))
	curr)

(defun json-read-string (stream)
	; (json-read-string stream) -> str
	(defq ss (string-stream (cat "")))
	(while (and (defq ch (read-blk stream 1)) (nql ch "\q"))
		(write-blk ss ch)
		(when (eql ch "\\")
			(if (defq esc (read-blk stream 1))
				(write-blk ss esc)
				(throw "JSON parse error: unterminated string" :nil))))
	(if (nil? ch) (throw "JSON parse error: unterminated string" :nil))
	(unescape (str ss)))

(defun json-read-number (stream first_c)
	; (json-read-number stream first_c) -> (val next_c)
	(defq ns (string-stream (cat "")) curr first_c)
	(write-blk ns curr)
	(setq curr (read-blk stream 1))
	(while (and curr (find curr "0123456789+-eE."))
		(write-blk ns curr)
		(setq curr (read-blk stream 1)))
	(defq num_str (str ns))
	(if (or (eql num_str "-") (eql num_str "+"))
		(throw "JSON parse error: invalid number" num_str))
	(defq num_val (cond
			((or (find "e" num_str) (find "E" num_str))
				(str-to-double num_str))
			((find "." num_str)
				(str-to-num num_str))
			((str-to-num num_str))))
	(list num_val curr))

(defmacro json-push-val (v)
	`(cond
		((empty? stack)
			(if has_root
				(throw "JSON parse error: multiple root elements" ,v))
			(setq root_val ,v has_root :t))
		(:t (defq top_frame (last stack))
			(case (elem-get top_frame +json_frame_kind)
				(:array
					(unless (or (eql (elem-get top_frame +json_frame_state) :expect_val_or_end)
							(eql (elem-get top_frame +json_frame_state) :expect_val))
						(throw "JSON parse error: unexpected value in array" ,v))
					(push (elem-get top_frame +json_frame_val) ,v)
					(elem-set top_frame +json_frame_state :expect_comma_or_end))
				(:object
					(unless (eql (elem-get top_frame +json_frame_state) :expect_val)
						(throw "JSON parse error: unexpected value in object" ,v))
					(pinsert (elem-get top_frame +json_frame_val) (elem-get top_frame +json_frame_key) ,v)
					(elem-set top_frame +json_frame_state :expect_comma_or_end)
					(elem-set top_frame +json_frame_key :nil))))))

(defun json-to-tre (input)
	; (json-to-tre str_or_stream) -> tree
	;what JSON says, as a tree, lib/collections/tree.inc, to be used as it is
	;or saved by (tree-save): an object a pmap, its keys keywords, an array a
	;list, and false and null both :nil
	(defq stream (if (str? input) (string-stream input) input)
		c (json-skip-ws stream) stack (list) root_val :nil has_root :nil)
	(if (nil? c) :nil
		(while (and c (or (not has_root) (nempty? stack)))
			(case c
				("{"
					(unless (or (empty? stack)
							(and (eql (elem-get (defq top_frame (last stack)) +json_frame_kind) :array)
								(or (eql (elem-get top_frame +json_frame_state) :expect_val_or_end)
									(eql (elem-get top_frame +json_frame_state) :expect_val)))
							(and (eql (elem-get top_frame +json_frame_kind) :object)
								(eql (elem-get top_frame +json_frame_state) :expect_val)))
						(throw "JSON parse error: unexpected {" :nil))
					(push stack (list :object (pmap) :expect_key_or_end :nil))
					(setq c (json-skip-ws stream)))
				("["
					(unless (or (empty? stack)
							(and (eql (elem-get (defq top_frame (last stack)) +json_frame_kind) :array)
								(or (eql (elem-get top_frame +json_frame_state) :expect_val_or_end)
									(eql (elem-get top_frame +json_frame_state) :expect_val)))
							(and (eql (elem-get top_frame +json_frame_kind) :object)
								(eql (elem-get top_frame +json_frame_state) :expect_val)))
						(throw "JSON parse error: unexpected [" :nil))
					(push stack (list :array (list) :expect_val_or_end))
					(setq c (json-skip-ws stream)))
				("}"
					(if (empty? stack)
						(throw "JSON parse error: unexpected } at top level" :nil))
					(defq top_frame (last stack))
					(unless (eql (elem-get top_frame +json_frame_kind) :object)
						(throw "JSON parse error: mismatched brackets, expected ]" :nil))
					(unless (or (eql (elem-get top_frame +json_frame_state) :expect_key_or_end)
							(eql (elem-get top_frame +json_frame_state) :expect_comma_or_end))
						(throw "JSON parse error: unexpected } in object" :nil))
					(defq popped (pop stack))
					(setq c (json-skip-ws stream))
					(json-push-val (elem-get popped +json_frame_val)))
				("]"
					(if (empty? stack)
						(throw "JSON parse error: unexpected ] at top level" :nil))
					(defq top_frame (last stack))
					(unless (eql (elem-get top_frame +json_frame_kind) :array)
						(throw "JSON parse error: mismatched brackets, expected }" :nil))
					(unless (or (eql (elem-get top_frame +json_frame_state) :expect_val_or_end)
							(eql (elem-get top_frame +json_frame_state) :expect_comma_or_end))
						(throw "JSON parse error: unexpected ] in array" :nil))
					(defq popped (pop stack))
					(setq c (json-skip-ws stream))
					(json-push-val (elem-get popped +json_frame_val)))
				(":"
					(if (empty? stack)
						(throw "JSON parse error: unexpected : at top level" :nil))
					(defq top_frame (last stack))
					(unless (and (eql (elem-get top_frame +json_frame_kind) :object)
							(eql (elem-get top_frame +json_frame_state) :expect_colon))
						(throw "JSON parse error: unexpected :" :nil))
					(elem-set top_frame +json_frame_state :expect_val)
					(setq c (json-skip-ws stream)))
				(","
					(if (empty? stack)
						(throw "JSON parse error: unexpected , at top level" :nil))
					(defq top_frame (last stack))
					(cond
						((eql (elem-get top_frame +json_frame_kind) :array)
							(unless (eql (elem-get top_frame +json_frame_state) :expect_comma_or_end)
								(throw "JSON parse error: unexpected , in array" :nil))
							(elem-set top_frame +json_frame_state :expect_val))
						((eql (elem-get top_frame +json_frame_kind) :object)
							(unless (eql (elem-get top_frame +json_frame_state) :expect_comma_or_end)
								(throw "JSON parse error: unexpected , in object" :nil))
							(elem-set top_frame +json_frame_state :expect_key))
						(:t (throw "JSON parse error: unexpected ," :nil)))
					(setq c (json-skip-ws stream)))
				("\q"
					(cond
						((and (nempty? stack)
								(eql (elem-get (defq top_frame (last stack)) +json_frame_kind) :object)
								(or (eql (elem-get top_frame +json_frame_state) :expect_key_or_end)
									(eql (elem-get top_frame +json_frame_state) :expect_key)))
							(defq k (json-read-string stream))
							(elem-set top_frame +json_frame_state :expect_colon)
							(elem-set top_frame +json_frame_key (sym (if (starts-with ":" k) k (cat ":" k))))
							(setq c (json-skip-ws stream)))
						(:t (defq str_val (json-read-string stream))
							(setq c (json-skip-ws stream))
							(json-push-val str_val))))
				(("0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "-" "+")
					(bind '(num_val next_c) (json-read-number stream c))
					(setq c (json-skip-ws stream next_c))
					(json-push-val num_val))
				("t"
					(unless (eql (read-blk stream 3) "rue")
						(throw "JSON parse error: expected true" :nil))
					(setq c (json-skip-ws stream))
					(json-push-val :t))
				("f"
					(unless (eql (read-blk stream 4) "alse")
						(throw "JSON parse error: expected false" :nil))
					(setq c (json-skip-ws stream))
					(json-push-val :nil))
				("n"
					(unless (eql (read-blk stream 3) "ull")
						(throw "JSON parse error: expected null" :nil))
					(setq c (json-skip-ws stream))
					(json-push-val :nil))
				(:t (throw "JSON parse error: unexpected character" c))))
		(when (nempty? stack)
			(throw "JSON parse error: unclosed container at EOF" :nil))
		(unless has_root
			(throw "JSON parse error: no value found" :nil))
		root_val))

(defun json-quote-str (s)
	; (json-quote-str str) -> str
	(if (eql s "") "\q\q"
		(ifn (find "q" (defq esc (escape s))) (cat "\q" esc "\q")
			(defq idxs (nums 0 0 0 1) start 0 len (length esc) idx (find "\\" esc 0))
			(while idx
				(cond
					((and (< (inc idx) len) (eql (elem-get esc (inc idx)) "q"))
						(push idxs start idx 1 3)
						(setq start (+ idx 2) idx (find "\\" esc start)))
					((and (< (inc idx) len) (eql (elem-get esc (inc idx)) "\\"))
						(setq idx (find "\\" esc (+ idx 2))))
					(:t (setq idx (find "\\" esc (+ idx 2))))))
			(push idxs start -1 0 1)
			(splice esc "\q\\\q" idxs))))

;what may be in a string of JSON only as its number, the control
;characters (escape) has no name for, or one JSON has not, \v
(defq +json_odd (char-class (cat (char 0) "-" (char 7) (char 14) "-" (char 31) "\v")))

;what is a character by itself, of any text, and what stands for a byte that is part of none
(defq +json_ascii (char-class (cat (char 0) "-" (char 127))) +json_lost "\xef\xbf\xbd")

(defun json-whole (s)
	; (json-whole str) -> str
	;text that is UTF-8 throughout, as JSON must be: itself, or with each byte that is part of no character made one
	;that says so. Code printed as text has such bytes, and so has text cut off inside a character
	(defq i (bskip +json_ascii s 0) end (length s) from 0 out (list))
	(while (< i end)
		(task-slice)
		(cond
			((> (defq size (utf8-size s i end)) 0) (setq i (+ i size)))
			(:t (push out (slice s from i) +json_lost)
				(setq i (inc i) from i)))
		(setq i (bskip +json_ascii s i)))
	(if (empty? out) s (apply (const cat) (push out (slice s from -1)))))

(defun json-escape-str (s)
	; (json-escape-str str) -> str
	;in its quotes. The odd ones are put in after the rest is escaped
	(setq s (json-whole s))
	(if (< (bskipn +json_odd s 0) (length s))
		(cat "\q" (apply (const cat) (map (# (if (bfind %0 +json_odd)
				(cat "\\u00" (byte-to-hex-str (code %0)))
				(slice (json-quote-str %0) 1 -2))) s)) "\q")
		(json-quote-str s)))

(defun json-serialize-scalar (obj)
	; (json-serialize-scalar obj) -> str
	(cond
		((eql obj :nil) "null")
		((eql obj :t) "true")
		((or (double? obj) (float? obj)) (double-to-str obj))
		((fixed? obj) (str obj))
		((num? obj) (str obj))
		((str? obj) (json-escape-str obj))
		((str obj))))

(defun json-map? (obj)
	; (json-map? obj) -> :t | :nil
	;is it a map or a set of lib/collections, a class, not a pmap
	(eql (last (type-of obj)) :hmap))

(defun json-kind (obj)
	; (json-kind obj) -> :object | :array | :nil
	;what a thing is in JSON, :nil if a scalar: a map of any kind an
	;object, a set, a list or an array of numbers an array
	(cond
		((json-map? obj) (if (rfind :Set (. obj :type_of)) :array :object))
		((pmap? obj) :object)
		((or (list? obj) (array? obj)) :array)))

(defun json-items (obj kind)
	; (json-items obj kind) -> list
	;what a container holds, of an object each its key and its value
	(cond
		((json-map? obj)
			(defq items (list))
			(. obj :each (if (eql kind :object)
				(lambda (k v) (push items (list k v)))
				(lambda (k) (push items k))))
			items)
		((eql kind :object) (partition obj 2))
		((list? obj) obj)
		((map (const identity) obj))))

(defun json-frame (obj kind prefix)
	; (json-frame obj kind prefix) -> frame
	;a container to be written, (enums +json_item)
	(list obj kind (json-items obj kind) 0 (list) prefix))

(defun json-from-tre (obj &optional comma colon)
	; (json-from-tre tree [comma colon]) -> str
	;a tree as JSON: a map of any kind an object, a set, a list or an array of
	;numbers an array, and :nil null. What is between two things, and between a name and what it is, is "," and ":"
	;if it is not said
	(setd comma "," colon ":")
	(cond
		((not (defq obj_kind (json-kind obj)))
			(json-serialize-scalar obj))
		(:t (defq stack (list (json-frame obj obj_kind :nil))
				root_res "")
			(while (nempty? stack)
				(enum-bind +json_item (last stack) node type items idx parts prefix)
				(cond
					((< idx (length items))
						(elem-set (last stack) +json_item_idx (inc idx))
						(defq curr (elem-get items idx))
						(cond
							((eql type :object)
								(bind '(k v) curr)
								(defq k_str (str k)
									k_clean (if (starts-with ":" k_str) (rest k_str) k_str)
									k_json (json-escape-str k_clean))
								(if (defq v_kind (json-kind v))
									(push stack (json-frame v v_kind k_json))
									(push parts (cat k_json colon (json-serialize-scalar v)))))
							(:t (defq v curr)
								(if (defq v_kind (json-kind v))
									(push stack (json-frame v v_kind :nil))
									(push parts (json-serialize-scalar v))))))
					(:t (pop stack)
						(defq assembled (cond
								((eql type :object) (cat "{" (join parts comma) "}"))
								(:t (cat "[" (join parts comma) "]"))))
						(cond
							((empty? stack)
								(setq root_res assembled))
							(:t (bind '(& parent_type & & parent_parts &ignore) (last stack))
								(if (eql parent_type :object)
									(push parent_parts (cat prefix colon assembled))
									(push parent_parts assembled)))))))
			root_res)))

;module
(export-symbols '(json-to-tre json-from-tre))
(env-pop)
