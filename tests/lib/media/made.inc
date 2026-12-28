;what the modules of the song readers here make their files of, byte by byte

(defun made-bytes (vals)
	; (made-bytes (num ...)) -> str
	(apply (const cat) (cat (list "") (map (# (char (logand %0 0xff))) vals))))

(defun made-text (text n)
	; (made-text text n) -> str, bytes of 0 to n
	(cat text (pad "" (- n (length text)) "\x00")))

(defun made-cells (cells row chan channels)
	; (made-cells cells row chan channels) -> (note ins vol fx param)
	(defq at (* (+ (* row channels) chan) +mod_cell_size))
	(slice cells at (+ at +mod_cell_size)))

(defun made-samples (sample)
	; (made-samples sample) -> its frames, (num ...)
	(defq data (. sample :find :data))
	(map! (# (get-short data (* 2 (!)))) '() 0 (/ (length data) 2)))
