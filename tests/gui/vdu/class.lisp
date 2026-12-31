(report-header "Vdu: as it is made, and what it holds let go of")
;nothing before it, so what it needs and does not import is an error here
(import "gui/vdu/lisp.inc")
(import "gui/font/struct.inc")
(import "class/str/struct.inc")
(import "gui/lisp.inc")

;a piece of memory of a Vdu's size, full of ones and let go of, is what the
;next is made in
(defq vc_used (pad "" (- +vdu_size +str_data) "\xff"))
(undef (env) 'vc_used)
(defq vc_vdu (Vdu))
(assert-list-eq "it has no size till it is told one" '(0 0 0 0)
	(getf-> vc_vdu (+vdu_width 0) (+vdu_height 0) (+vdu_char_width 0) (+vdu_char_height 0)))
(assert-list-eq "it keeps no list of draws, it draws only the lines that change, which a view does" (list +view_flag_nocache 0)
	(map (# (logand (. %0 :get_flags) +view_flag_nocache)) (list vc_vdu (View))))

;made, loaded and let go of, the font and the textures of its characters are held as they were
(defq vc_font (create-font "fonts/Hack-Regular.ctf" 13))
(defun vc-held (chars) (list (getf vc_font +obj_count 0) (getf chars +obj_count 0)))
(defun vc-vdu (width height)
	(def (defq vdu (Vdu)) :font vc_font :vdu_width width :vdu_height height :ink +argb_white)
	(. vdu :layout)
	(. vdu :load '("one" "two") 0 0 1 1))
(defq vc_first (vc-vdu 8 4) vc_chars (getf vc_font +font_chars 0) vc_was (vc-held vc_chars))
(assert-eq "a texture each for all that can be typed but the space" (- (ascii-code "~") (ascii-code " ")) (length vc_chars))
(defq vc_second (vc-vdu 30 10))
(defq vc_both (second (vc-held vc_chars)))
(times 20 (def vc_second :vdu_width (+ 1 (!)) :vdu_height (- 40 (!))) (. vc_second :layout))
(assert-list-eq "a new size each time is its size" '(20 21) (getf-> vc_second (+vdu_width 0) (+vdu_height 0)))
(assert-list-eq "another holds the same textures, and with each new size no more of them" (list (inc (second vc_was)) (inc (second vc_was))) (list vc_both (second (vc-held vc_chars))))
(setq vc_second :nil)
(assert-list-eq "gone, all is held as it was" vc_was (vc-held vc_chars))
