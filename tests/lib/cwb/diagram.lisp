(report-header "Whiteboard diagrams: cards, rows and trees laid out by a program")

;the diagrams it fits to a page are found as it runs
;stands on the files of docs/diagrams .cwb

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/cwb/diagram.inc")

;words are as wide as their letters, and a box is the size of what is in it
(assert-true "longer words are wider, and bold wider than not"
	(and (> (dia-width "a longer word" 12) (dia-width "word" 12) 0.0) (> (dia-width "word" 12 :t) (dia-width "word" 12))))
(assert-eq "no words are no width" 0.0 (dia-width "" 12))
(bind '(dg_pill dg_w dg_h) (dia-pill ":canvas" 13))
(assert-true "a pill is its words and a little round them" (and (cwb-group? dg_pill) (= dg_w (+ (dia-width ":canvas" 13) 20.0)) (= dg_h 25.0)))

;a card is as wide as its widest row, and as tall as its rows
(bind '(dg_card dg_cw dg_ch) (dia-card "Thing" "what it is" (list (list "fields" '("int a" "int b")) (list "methods" '(":one")))))
(bind '(dg_card2 dg_cw2 dg_ch2) (dia-card "Thing" "what it is" (list (list "fields" '("int a" "int b" "a very much longer row than the others are")))))
(assert-true "a card with a longer row is wider, with a section more it is taller" (and (> dg_cw2 dg_cw) (> dg_ch dg_ch2)))
(bind '(dg_many dg_mw dg_mh) (dia-card "Thing" :nil (list (list "methods" (map! (# (cat ":a_method_with_a_name_" (str (!)))) '() 0 20)))))
(bind '(dg_few dg_fw dg_fh) (dia-card "Thing" :nil (list (list "methods" (map! (# (cat ":a_method_with_a_name_" (str (!)))) '() 0 8)))))
(assert-true "twenty rows are set in two columns, a little taller than eight and not twice" (and (> dg_mw dg_fw) (< dg_mh (* 1.3 dg_fh))))

;a row goes onto another line when it is too wide
(bind '(dg_row dg_rw dg_rh) (dia-row (map (const dia-pill) '("one" "two" "three" "four" "five" "six")) 8.0 120.0))
(assert-true "six pills in a row no wider than 120 are on more than one line" (and (<= dg_rw 120.0) (> dg_rh 50.0)))

;a tree: each thing to the right of what it comes of, and what things come of half way between them
(defq dg_nodes '(("root" :nil) ("b" "root") ("a" "root") ("a2" "a") ("a1" "a") ("lost" "nowhere")))
(bind '(dg_tree dg_tw dg_th) (dia-tree dg_nodes "a1"))
(defun dg-at (name)
	;where the pill of a name is, the top left of its group, by its words
	(some (lambda (item)
			(and (cwb-group? item) (some (# (and (cwb-group? %0) (some (# (and (cwb-shape? %0) (eql (cwb-get %0 :text) name)))
								(elem-get %0 +cwb_items)))) (elem-get item +cwb_items))
				(map! (const n2i) (list (elem-get item +cwb_m)) 2 3)))
		(elem-get dg_tree +cwb_items)))
(defun dg-xy (name)
	(some (lambda (item)
			(and (cwb-group? item) (some (# (and (cwb-group? %0) (some (# (and (cwb-shape? %0) (eql (cwb-get %0 :text) name)))
								(elem-get %0 +cwb_items)))) (elem-get item +cwb_items))
				(list (third (elem-get item +cwb_m)) (elem-get (elem-get item +cwb_m) 5))))
		(elem-get dg_tree +cwb_items)))
(assert-true "what comes of a thing is to the right of it, and its own further right still"
	(< (first (dg-xy "root")) (first (dg-xy "a")) (first (dg-xy "a1"))))
(assert-true "things that come of the same are one under another, in the order of their names"
	(and (= (first (dg-xy "a")) (first (dg-xy "b"))) (< (second (dg-xy "a1")) (second (dg-xy "a2")) (second (dg-xy "b")))))
(assert-true "what things come of is half way between the first and the last of them"
	(and (= (second (dg-xy "a")) (* 0.5 (+ (second (dg-xy "a1")) (second (dg-xy "a2")))))
		(= (second (dg-xy "root")) (* 0.5 (+ (second (dg-xy "a")) (second (dg-xy "b")))))))
(assert-true "one whose parent is not among them is a root too, at the left" (= (first (dg-xy "lost")) (first (dg-xy "root"))))

;a diagram is one picture, one group, its parts in it
(defun dg-parts (doc)
	(defq items (cwb-items doc))
	(if (and (= (length items) 1) (cwb-group? (first items))) (elem-get (first items) +cwb_items) (list)))

;the diagram of a class, and of them all, are documents the size of what is in them, that save and load
(defq dg_doc (dia-class ":canvas" "gui/canvas/class.inc" '(":obj" ":view") '(":kid")
		(list (list "fields" '("ptr pixmap")) (list "static methods" '(":create" ":fill")))))
(assert-true "the diagram of a class is a document with its parts in it, and a size"
	(and (> (. dg_doc :find :width) 100) (> (. dg_doc :find :height) 100) (>= (length (dg-parts dg_doc)) 5)))
(defq dg_stream (string-stream (cat "")))
(cwb-save dg_doc dg_stream)
(defq dg_back (cwb-load (string-stream (str dg_stream))))
(assert-list-eq "it is saved and loaded as any document is" (list (. dg_doc :find :width) (. dg_doc :find :height) (length (dg-parts dg_doc)))
	(list (. dg_back :find :width) (. dg_back :find :height) (length (dg-parts dg_back))))
(defq dg_all (dia-hierarchy '((":obj" :nil) (":num" ":obj") (":sys_mem" :nil) (":sys_task" :nil))))
(assert-true "the tree of them all has those that come of nothing set apart under it"
	(> (. dg_all :find :height) 100))

;a scene: boxes put down by name, and lines between names that leave and arrive at the sides that face
(defq dg_scene (dia-scene))
(dia-put dg_scene 'left (dia-box "left" 100 40) 0 100)
(dia-put dg_scene 'right (dia-box '("right" "of it") 100 40 :nil 12 :first) 300 100)
(dia-put dg_scene 'below (dia-box "below" 100 40) 0 300)
(dia-under dg_scene (dia-box "" 500 400) -20 -20)
(assert-list-eq "a box that is put down by a name is where it was put, the size it was made"
	'(300 100 100 40) (map (const n2i) (. (third dg_scene) :find 'right)))
(assert-list-eq "the middle of each side of it" '((300 120) (400 120) (350 100) (350 140))
	(map (# (map (const n2i) (dia-side (. (third dg_scene) :find 'right) %0))) '(:left :right :top :bottom)))
(dia-join dg_scene 'left 'right "across")
(dia-join dg_scene 'left 'below "" :none)
(dia-join dg_scene 'left 'nowhere "")
(defun dg-line-ends (item)
	;the two ends of the first line of an item that is a line or an arrow, a group of a line and its head
	(defq shape (if (cwb-group? item) (first (elem-get item +cwb_items)) item))
	(map (# (n2i (str-to-num %0))) (filter (# (not (find %0 '("M" "L" "Z")))) (split (cwb-get shape :d) " "))))
(assert-list-eq "a line to a box beside leaves by the side that faces it and arrives at the side that faces back"
	'(100 120 300 120) (dg-line-ends (first (first dg_scene))))
(assert-list-eq "and to one below, from the bottom to the top" '(50 140 50 300)
	(dg-line-ends (some (# (and (cwb-group? %0) (= (length (elem-get %0 +cwb_items)) 1) %0)) (first dg_scene))))
(assert-eq "a line to a name that is not there is no line: two lines and the words of one" 3 (length (first dg_scene)))
;a shape of its own, over the boxes or under everything
(defq dg_shapes (dia-scene))
(dia-shape (dia-shape-under dg_shapes (cwb-d-rect 0 0 10 10) :fill 0xffffffff) (cwb-d-line 0 0 10 10) :stroke 0xff000000)
(assert-true "a shape is put over the boxes, and one under everything"
	(and (= (length (second dg_shapes)) 1 (length (elem-get dg_shapes 3))) (cwb-shape? (first (second dg_shapes)))
		(eql (cwb-get (first (elem-get dg_shapes 3)) :fill) 0xffffffff)))
(defq dg_sdoc (dia-scene-doc dg_scene))
(assert-true "the document of a scene has what lies under first, then its lines, then its boxes"
	(and (= (length (dg-parts dg_sdoc)) 7) (> (. dg_sdoc :find :width) 500)))

;a box in three dimensions
(assert-list-eq "right and left come down alike, and up is up" '((9 5) (-9 5) (0 -10))
	(map (lambda ((x y z)) (map (# (n2i (+ %0 0.5))) (dia-iso x y z 10))) '((1 0 0) (0 0 1) (0 1 0))))
(assert-list-eq "a side is a colour with less light" '(0xff804020 0xffffffff) (list (dia-shade 0xffff8040 0.503) (dia-shade 0xffffffff 1.0)))
(defq dg_cube (dia-cube '(0 0 0) '(1 1 1) 10 0xffffffff) dg_cuts (dia-cube '(0 0 0) '(2 2 2) 10 0xffffffff 4))
(assert-list-eq "a cube is the three sides that are seen, and each cut three lines more" '(3 12)
	(map (# (length (elem-get %0 +cwb_items))) (list dg_cube dg_cuts)))
(bind '(dg_top dg_left dg_right) (map (# (cwb-get %0 :fill)) (elem-get dg_cube +cwb_items)))
(assert-true "each side a shade of its own, the top the lightest" (> dg_top dg_left dg_right))

;every diagram drawn for the docs fits a page of the Docs app, 80 columns
;of the terminal font: one wider is given a scroll of its own, and is read
;a piece at a time beside the words it is of
(import "gui/canvas/lisp.inc")
(def (defq dg_vdu (Vdu)) :font (create-font (first (font-info (get :font_terminal *env*))) 16) :vdu_width 80 :vdu_height 1)
(defq dg_page (first (. dg_vdu :pref_size)))
(assert-list-eq (cat "no diagram is wider than a page of the docs, " (str dg_page))
	'() (filter (# (> (first (. (canvas-load %0 0) :pref_size)) dg_page)) (sort (files-all "docs/diagrams" '(".cwb")))))
