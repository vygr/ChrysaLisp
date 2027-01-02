;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the weights of a model, in the files they are given out in, .safetensors: a
; length, a header in JSON that says where each tensor is, its type and its
; shape, and then the tensors. They are read straight from there to the GPU,
; a layer a buffer, and nothing of them is kept in Lisp but where they are
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././net/json.inc")
(import "././gpu/compute.inc")

;where a tensor is: its file, from which byte, and how many
(enums +tensor 0
	(enum file at length))

;where a matrix of bytes is in its buffer, in ints: what the bytes are, and the scale and the bias of each group
(enums +matrix 0
	(enum bytes scales biases))

;module
(env-push)

;as much as is read at once, and given to the GPU before it is waited for
(defq +weights_piece (* 16 1024 1024) +weights_given 16
	;each tensor is on a boundary of so many bytes
	+weights_align 64)

(defun weights-open (folder)
	; (weights-open path) -> tensors
	;where each tensor of all the files of a folder is, by its name
	(defq tensors (Fmap 1023))
	(each (lambda (name)
			(defq file (cat folder "/" name) stream (file-stream file) head (read-blk stream +long_size) size (get-long head 0))
			(each (lambda ((key info))
				(if (defq where (pfind info :data_offsets))
					(. tensors :insert (rest key) (list file (+ size +long_size (first where)) (- (second where) (first where))))))
				(partition (json-to-tre (read-blk stream size)) 2)))
		(sort (filter (# (ends-with ".safetensors" %0))
			(map (const first) (partition (split (pii-dirlist folder) ",") 2))) (const cmp)))
	tensors)

(defun weights-laid (tensors wanted)
	; (weights-laid tensors ((key name ...) ...)) -> (size places copies)
	;where in a buffer what is wanted goes, and what is to be read for it. A matrix of bytes is known by its key as
	;a +matrix of places, and any other tensor by the one place. Several names are laid one after another as the
	;rows of one matrix, for what takes them all at once. copies are ((tensor at) ...)
	(defq size 0 places (Fmap) copies (list))
	(each (lambda ((key &rest names))
			(. places :insert key
				(map (lambda (part)
					(defq at (/ (setq size (align size +weights_align)) +int_size))
					(each (lambda (name)
						(unless (defq tensor (. tensors :find (cat name part))) (throw "No such tensor !" (cat name part)))
						(push copies (list tensor size))
						(setq size (+ size (elem-get tensor +tensor_length)))) names)
					at) (if (. tensors :find (cat (first names) ".scales")) '(".weight" ".scales" ".biases") '("")))))
		wanted)
	(list size places copies))

(defun weights-load (laid)
	; (weights-load (size places copies)) -> (buffer places)
	;a buffer of the GPU made and filled
	(bind '(size places copies) laid)
	(unless (defq buffer (gpu-buffer (align size +weights_align))) (throw "No room on the GPU !" size))
	(defq file "" stream :nil given 0)
	;in the order they are in the files
	(each (lambda (((path at length) to))
			(unless (eql path file) (setq file path stream (file-stream path)))
			(stream-seek stream at +from_start)
			(while (> length 0)
				(gpu-write buffer to (defq piece (read-blk stream (min length +weights_piece))))
				(setq to (+ to (length piece)) length (- length (length piece)))
				;what is given is kept till the GPU has taken it
				(if (= (% (++ given) +weights_given) 0) (gpu-read buffer 0 +int_size) (task-slice))))
		(sort copies (lambda (((a_path a_at &) &) ((b_path b_at &) &))
			(if (/= 0 (defq order (cmp a_path b_path))) order (- a_at b_at)))))
	(gpu-read buffer 0 +int_size)
	(list buffer places))

;module
(export-symbols '(weights-open weights-laid weights-load))
(env-pop)
