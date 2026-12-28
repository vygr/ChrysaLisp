(import "lib/net/json.inc")
(import "lib/collections/collections.inc")
(import "lib/collections/tree.inc")

(report-header "Network & Data: JSON Codec")

; --- 1. Parsing Scalars ---
(assert-eq "json-to-tre null" :nil (json-to-tre "null"))
(assert-eq "json-to-tre true" :t (json-to-tre "true"))
(assert-eq "json-to-tre false" :nil (json-to-tre "false"))
(assert-eq "json-to-tre integer" 42 (json-to-tre "42"))
(assert-eq "json-to-tre negative int" -10 (json-to-tre "-10"))
(assert-eq "json-to-tre string" "hello world" (json-to-tre "\qhello world\q"))
(assert-eq "json-to-tre string with escapes" "line1\nline2\ttab\r\f\b\/\\" (json-to-tre "\qline1\\nline2\\ttab\\r\\f\\b\\\/\\\\\q"))
(assert-eq "json-to-tre string with quote" "hello \qworld\q" (json-to-tre "\qhello \\\qworld\\\q\q"))
(assert-eq "json-to-tre string with unicode" "A" (json-to-tre "\q\\u0041\q"))
(assert-eq "json-to-tre string with unicode cjk" (num-to-utf8 0x4e16) (json-to-tre "\q\\u4e16\q"))
(assert-eq "json-to-tre string with surrogate pair emoji" (num-to-utf8 0x1f600) (json-to-tre "\q\\uD83D\\uDE00\q"))

; --- 2. Parsing Arrays ---
(defq arr_res (json-to-tre "[1, 2, 3]"))
(assert-true "json-to-tre array is list" (list? arr_res))
(assert-list-eq "json-to-tre array elements" '(1 2 3) arr_res)

; --- 3. Parsing Objects ---
(defq obj_res (json-to-tre "{\qname\q: \qChrysaLisp\q, \qversion\q: 1}"))
(assert-true "json-to-tre object is pmap" (pmap? obj_res))
(assert-eq "json-to-tre object field name" "ChrysaLisp" (pfind obj_res :name))
(assert-eq "json-to-tre object field version" 1 (pfind obj_res :version))

; --- 4. Nested Structures ---
(defq nested_json "{\qitems\q: [10, 20], \qmeta\q: {\qactive\q: true}}")
(defq parsed_nested (json-to-tre nested_json))
(assert-list-eq "nested array in object" '(10 20) (pfind parsed_nested :items))
(assert-eq "nested object in object" :t (pfind (pfind parsed_nested :meta) :active))

; --- 5. Stringification (json-from-tre) ---
(assert-eq "json-from-tre null" "null" (json-from-tre :nil))
(assert-eq "json-from-tre true" "true" (json-from-tre :t))
(assert-eq "json-from-tre number" "123" (json-from-tre 123))
(assert-eq "json-from-tre string" "\qtest\q" (json-from-tre "test"))
(assert-eq "json-from-tre list/array" "[1,2,3]" (json-from-tre (list 1 2 3)))

(defq sample_pmap (pmap :x 10 :y 20))
(defq stringified_pmap (json-from-tre sample_pmap))
(defq roundtrip_pmap (json-to-tre stringified_pmap))
(assert-eq "stringify/parse roundtrip pmap x" 10 (pfind roundtrip_pmap :x))
(assert-eq "stringify/parse roundtrip pmap y" 20 (pfind roundtrip_pmap :y))

; --- 6. Stream Support ---
(defq ms (string-stream "{\qstream\q: 99}"))
(defq stream_res (json-to-tre ms))
(assert-eq "json-to-tre from stream" 99 (pfind stream_res :stream))

; --- 7. A .tre file made of JSON, and JSON of the file ---
(defq json_text "{\qname\q:\qBert\q,\qage\q:42,\qlist\q:[1,2,{\qa\q:[]}],\qsub\q:{\qx y\q:null}}"
	json_tre (str-tree (tree-str (json-to-tre json_text))))
(assert-eq "json, saved as a tree, reads back" "Bert" (pfind json_tre :name))
(assert-eq "json of the tree is the json it was" json_text (json-from-tre json_tre))

; --- 8. The maps and sets a tree is mostly made of ---
(each (lambda ((name coll))
		(scatter coll :a (scatter (Emap) :b (list 1 2)))
		(assert-eq (cat name " is an object") "{\qa\q:{\qb\q:[1,2]}}" (json-from-tre coll))
		(assert-eq (cat name " by its text") "{\qa\q:{\qb\q:[1,2]}}"
			(json-from-tre (str-tree (tree-str coll)))))
	(list (list "Emap" (Emap)) (list "Fmap" (Fmap 1)) (list "Lmap" (Lmap))))
(assert-eq "a set is an array" "[7]" (json-from-tre (. (Fset 1) :insert 7)))
(assert-eq "an empty map is an empty object" "{}" (json-from-tre (Emap)))
(assert-eq "nums are an array" "[1,2,3]" (json-from-tre (nums 1 2 3)))
