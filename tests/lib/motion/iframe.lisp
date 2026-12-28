(report-header "I-frames: what is written of a scene, each kind of value there and back, and what cannot be")

(import "lib/motion/iframe.inc")

(defun mi-named (x) x)
(defun mi-again (scene)
	; (mi-again scene) -> rostrum, written and read
	(defq out (string-stream (cat "")))
	(iframe-write out scene (iframe-sent))
	(defq in (string-stream (str out)))
	(iframe-read in (iframe-outlines in (list))))

(assert-list-eq "a function of Lisp, and what is not one" '(:t :nil :nil :nil :nil)
	(map (const iframe-lambda?) (list mi-named (list 1 2) (list) 3 (env 1))))
(assert-list-eq "each kind of array is its own"
	(list +iframe_array_path +iframe_array_fixeds +iframe_array_nums +iframe_array_doubles +iframe_array_floats)
	(map (const iframe-array-kind) (list (path 1.0 2.0) (fixeds 1.0) (nums 1) (doubles +double_1) (floats))))

;outlines that are the same lines
(defq mi_a (list (list :t (path 0.0 0.0 1.0 2.0)) (list :nil (path 3.0 4.0)))
	mi_b (list (list :t (path 0.0 0.0 1.0 2.0)) (list :nil (path 3.0 4.0))))
(assert-true "two made alike are the same, and look it" (and (iframe-same? mi_a mi_b) (= (iframe-look mi_a) (iframe-look mi_b))))
(assert-list-eq "one closed, one point moved, one line fewer are not" '(:nil :nil :nil) (map (# (iframe-same? mi_a %0))
	(list (list (first mi_a) (list :t (path 3.0 4.0))) (list (first mi_a) (list :nil (path 3.0 5.0))) (list (first mi_a)))))
(assert-true "none are the same as none" (iframe-same? (list) (list)))

;what a new figure has need not be written
(assert-list-eq "as it was made" '(:t :t :t) (list (iframe-as-made? (Figure) :fig_x 0.0)
	(iframe-as-made? (Figure) :fig_comps (list)) (iframe-as-made? (Figure) :fig_dash :nil)))
(assert-list-eq "and not" '(:nil :nil :nil) (list (iframe-as-made? (Figure) :fig_x 1.0)
	(iframe-as-made? (Figure) :fig_comps (list 1)) (iframe-as-made? (Figure) :mi_own 0)))

;every kind of value a figure can keep, there and back
(defq mi_top (Rostrum 640 480) mi_fig (Figure "one") mi_map (Fmap 11) mi_nums (nums 1 -2 0x7fffffffffffffff))
(. mi_map :insert :a 1)
(. mi_map :insert "b" (list 2))
(def mi_fig :mi_none :nil :mi_yes :t :mi_int -5 :mi_fixed -1.25 :mi_double (const (n2d 1.1)) :mi_float (const (n2f 1.1))
	:mi_str "a \q str" :mi_empty "" :mi_sym 'plain :mi_key :key :mi_fnc mi-named
	:mi_map mi_map :mi_nums mi_nums :mi_same mi_nums :mi_path (path 1.5) :mi_doubles (doubles (const (n2d 1.1)))
	:mi_floats (floats (const (n2f 1.1))) :mi_list (list 1 (list "in" :nil) mi_nums))
(def mi_fig :fig_x 0.0 :fig_y 9.0)
(. mi_top :add_node mi_fig)
(defq mi_back (first (. (mi-again mi_top) :children)))
(each (lambda (key)
		(assert-eq (cat (str key) ", as it was") (str (get key mi_fig)) (str (get key mi_back))))
	'(:mi_none :mi_yes :mi_int :mi_fixed :mi_double :mi_float :mi_str :mi_empty :mi_sym :mi_key
		:mi_nums :mi_path :mi_doubles :mi_floats :mi_list :fig_x :fig_y))
(assert-true "a function is the one of the task" (eql (weak-ref mi-named) (weak-ref (get :mi_fnc mi_back))))
(assert-list-eq "a map has what it had" '(1 (2)) (list (. (get :mi_map mi_back) :find :a) (. (get :mi_map mi_back) :find "b")))
(assert-list-eq "a float is a float, a double a double, a path a path" '(:t :t :t)
	(map (# (if %0 :t)) (list (float? (get :mi_float mi_back)) (doubles? (get :mi_doubles mi_back)) (find :path (type-of (get :mi_path mi_back))))))

;what two keys share they share after, and it is not the one written
(push (get :mi_same mi_back) 77)
(assert-list-eq "one array under two names, and in a list" '(4 4 4)
	(list (length (get :mi_nums mi_back)) (length (get :mi_same mi_back)) (length (last (get :mi_list mi_back)))))
(assert-eq "the one written is as it was" 3 (length mi_nums))

;an outline said twice is written the once, and is one outline
(defq mi_two (Rostrum 640 480) mi_sent (iframe-sent))
(each (# (. mi_two :add_node (. (Figure) :set_outline %0))) (list mi_a mi_b (list (first mi_a))))
(iframe-write (string-stream (cat "")) mi_two mi_sent)
(assert-eq "three figures, two outlines" 2 (length (second mi_sent)))

(assert-eq "a scene with nothing in it" 0 (length (. (mi-again (Rostrum 640 480)) :children)))
(defq mi_bad (Rostrum 640 480))
(def mi_bad :mi_made (cat mi-named))
(assert-error "a function the task has no name for has no number" (mi-again mi_bad) "iframe-write: a function with no number !")
(def mi_bad :mi_made (const cat))
(assert-error "nor has a native one" (mi-again mi_bad) "iframe-write: a function with no number !")
