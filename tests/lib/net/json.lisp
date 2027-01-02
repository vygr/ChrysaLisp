(import "lib/net/json.inc")
(import "lib/collections/collections.inc")
(import "lib/collections/tree.inc")

(report-header "Network & Data: JSON Codec")

; --- parsing: scalars, objects, one in another ---
(assert-eq "json-to-tre negative int" -10 (json-to-tre "-10"))
(assert-eq "json-to-tre string with escapes" "line1\nline2\ttab\r\f\b\/\\" (json-to-tre "\qline1\\nline2\\ttab\\r\\f\\b\\\/\\\\\q"))
(assert-eq "json-to-tre string with quote" "hello \qworld\q" (json-to-tre "\qhello \\\qworld\\\q\q"))
(assert-eq "json-to-tre string with unicode" "A" (json-to-tre "\q\\u0041\q"))
(assert-eq "json-to-tre string with unicode cjk" (num-to-utf8 0x4e16) (json-to-tre "\q\\u4e16\q"))
(assert-eq "json-to-tre string with surrogate pair emoji" (num-to-utf8 0x1f600) (json-to-tre "\q\\uD83D\\uDE00\q"))

(defq obj_res (json-to-tre "{\qname\q: \qChrysaLisp\q, \qversion\q: 1}"))
(assert-eq "json-to-tre object field name" "ChrysaLisp" (pfind obj_res :name))

(defq nested_json "{\qitems\q: [10, 20], \qmeta\q: {\qactive\q: true}}")
(defq parsed_nested (json-to-tre nested_json))
(assert-list-eq "nested array in object" '(10 20) (pfind parsed_nested :items))
(assert-eq "nested object in object" :t (pfind (pfind parsed_nested :meta) :active))

; --- from a stream ---
(defq ms (string-stream "{\qstream\q: 99}"))
(defq stream_res (json-to-tre ms))
(assert-eq "json-to-tre from stream" 99 (pfind stream_res :stream))

; --- a .tre file made of JSON, and JSON of the file ---
(defq json_text "{\qname\q:\qBert\q,\qage\q:42,\qlist\q:[1,2,{\qa\q:[]}],\qsub\q:{\qx y\q:null}}"
	json_tre (str-tree (tree-str (json-to-tre json_text))))
(assert-eq "json of the tree is the json it was" json_text (json-from-tre json_tre))

; --- the maps and sets a tree is mostly made of ---
(each (lambda ((name coll))
		(scatter coll :a (scatter (Emap) :b (list 1 2)))
		(assert-eq (cat name " is an object") "{\qa\q:{\qb\q:[1,2]}}" (json-from-tre coll)))
	(list (list "Emap" (Emap)) (list "Fmap" (Fmap 1)) (list "Lmap" (Lmap))))
(assert-eq "a set is an array" "[7]" (json-from-tre (. (Fset 1) :insert 7)))
(assert-eq "an empty map is an empty object" "{}" (json-from-tre (Emap)))
(assert-eq "nums are an array" "[1,2,3]" (json-from-tre (nums 1 2 3)))

;JSON is UTF-8: what is not is said to be lost, and what is stays as it was
(assert-list-eq "a byte of no character, one cut short, and whole ones" (list "\qT\xef\xbf\xbd\\u0004x\q" "\qa\xef\xbf\xbd\xef\xbf\xbd\q" "\q\xe2\x80\x94 \xc3\xa9\q")
	(map (const json-from-tre) (list "T\xcc\x04x" "a\xe2\x80" "\xe2\x80\x94 \xc3\xa9")))
