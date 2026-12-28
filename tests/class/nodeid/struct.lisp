(report-header "The layout of a node id: a str of 16 bytes")
(import "class/nodeid/struct.inc")

(defq nn_a (system-id))
(assert-eq "its characters are where a str's are" +str_data +nodeid_id)
(assert-eq "as many as an id has" +node_id_size (getf nn_a +str_length 0))
(assert-list-eq "with a nul after, as every str" (list (+ +nodeid_id +node_id_size) 0)
	(list +nodeid_cstr_nul (obj-get nn_a +nodeid_cstr_nul +type_byte)))
