(import "lib/nest/sender.inc")

(report-header "A world put where a GPU reads it")

(defq ts_sender (Nest-sender (floats 7f) (floats 1f 2f) 2) ts_runs (lambda ()
	; (ts_runs) -> (gen num ...)
	;what the next frame reads of what stands about
	(bind '(sent gen) (second (. ts_sender :reads)))
	(cat (list gen) (map! (# (n2i (buf-get sent (* (!) +int_size) +type_float))) '() 0 4))))
(. (. (. ts_sender :turn) :put 2 (floats 3f 4f)) :put 0 (floats 5f))
(defq ts_one (ts_runs))
(. (. ts_sender :turn) :put 2 (floats 6f 6f))
(assert-list-eq "what is written is what is read next, past what stands still, that is there in both" '((2 5 2 3 4) (3 1 2 6 6)) (list ts_one (ts_runs)))
;the last is there still, for a frame that reads it yet, and its shapes are the same to a GPU, but not those of another
(defq ts_shapes (second (first (. ts_sender :reads))))
(. ts_sender :turn)
(assert-list-eq "the one before is as it was, and the shapes are not read again" (list '(4 5 2 3 4) :t) (list (ts_runs) (= ts_shapes (second (first (. ts_sender :reads))))))
