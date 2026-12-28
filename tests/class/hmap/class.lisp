(report-header "Environments: keys in buckets, resized and copied, and each its own")
(import "class/hmap/struct.inc")

(defun hc-buckets (e) (getf e +array_num_buckets 0))
(defq hc_syms (map! (# (sym (cat "hc_" (str (!))))) '() 0 200))
(defun hc-filled (buckets)
	(defq e (env buckets))
	(each (# (def e %0 (!))) hc_syms)
	e)
(defun hc-whole? (e)
	(and (every (# (eql (get %0 e) (!))) hc_syms) (= (length (tolist e)) (length hc_syms))))

(assert-list-eq "of any number of buckets, each key is had, the once" '(:t :t :t :t) (map (# (hc-whole? (hc-filled %0))) '(1 2 7 300)))
(assert-list-eq "the buckets asked for are made up to a power of two" '(1 2 4 8 8 16) (map (# (hc-buckets (env %0))) '(1 2 3 5 8 9)))

;resized, it is the one it was, a copy is another
(defq hc_env (hc-filled 3) hc_ref (weak-ref hc_env))
(assert-eq "resized it is the same environment" hc_ref (weak-ref (env-resize 64 hc_env)))
(assert-list-eq "of that many buckets, all in it" '(64 :t) (list (hc-buckets hc_env) (hc-whole? hc_env)))
(assert-list-eq "and down to one" '(1 :t) (progn (env-resize 1 hc_env) (list (hc-buckets hc_env) (hc-whole? hc_env))))
(defq hc_copy (env-copy hc_env 16))
(assert-list-eq "a copy has all of it, in buckets of its own number" '(16 :t) (list (hc-buckets hc_copy) (hc-whole? hc_copy)))
(def hc_copy 'hc_0 "changed")
(undef hc_copy 'hc_1)
(assert-true "what is done to a copy is not done to it" (hc-whole? hc_env))
(assert-list-eq "but is to the copy" '("changed" :nil) (list (get 'hc_0 hc_copy) (get 'hc_1 hc_copy)))

;taken out in any order, the rest are still found
(each (# (undef hc_env %0)) (filter (lambda (&ignore) (= (% (!) 3) 0)) hc_syms))
(assert-eq "a third of them taken out" 133 (length (tolist hc_env)))
(assert-true "the others are as they were" (every (# (eql (get %0 hc_env) (if (/= (% (!) 3) 0) (!)))) hc_syms))
