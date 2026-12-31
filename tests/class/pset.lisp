(report-header "Property Sets (pset)")

(defq ps (pset 'a 'b 'c))
(assert-list-eq "pset?, and a list is none" '(:t :nil) (list (if (pset? ps) :t :nil) (if (pset? (list 'a)) :t :nil)))

;syms are found by their slot, all else by eql
(defq ps_str (pset "alpha" "beta" "gamma") ps_num (pset 10 20 30))
(assert-list-eq "pfind of a sym, a str and a num, there and not" '(b :nil "beta" :nil 20 :nil)
	(list (pfind ps 'b) (pfind ps 'd) (pfind ps_str "beta") (pfind ps_str "delta") (pfind ps_num 20) (pfind ps_num 40)))
(assert-list-eq "pfindi of the first and the last, one not there, and a str" '(0 2 :nil 1)
	(list (pfindi ps 'a) (pfindi ps 'c) (pfindi ps 'd) (pfindi ps_str "beta")))

(defun ps-all (that) (map (const identity) that))
(assert-list-eq "pinsert of new keys and of ones that are there, many at a time, gives back the pset" '(a b c "s")
	(ps-all (pinsert (pinsert ps "s") 'a "s" 'b)))

;the last goes in the place of the one erased
(defq ps_del (pset 'k1 'k2 'k3 'k4))
(assert-list-eq "perase of one in the middle" '(k1 k4 k3) (ps-all (perase ps_del 'k2)))
(assert-list-eq "perase of many, some not there" '(k3) (ps-all (perase ps_del 'no1 'k1 'no2 'k4)))
(assert-list-eq "a pset of none, looked in and erased from" '(:nil 0) (list (pfind (pset) 'a) (length (perase (pset) 'a))))

; --- Hashslot Caching and Self-Repair ---
(report-header "pset: Hashslot Caching and Self-Repair")

(defun pset-get-hashslot (obj)
	(obj-get obj 12 +type_uint))

;symbols no other task has. A (gensym) is not that: each task counts its own
;from the same start, a symbol of a name is the one object for every task of
;the node, and the slot in it is written by any map it is put in or found
;in. Another test's G of the same number, bound in an environment between
;two lines here, was the slot read back as 93, the once, on the Pi
(defq hs_mine (hex-encode (task-mbox))
	hs_s0 (sym (cat "hs_s0_" hs_mine)) hs_s1 (sym (cat "hs_s1_" hs_mine)) hs_s2 (sym (cat "hs_s2_" hs_mine)))

;pinsert gives each key its slot, its index
(defq hs_ps (pinsert (pset) hs_s0 hs_s1 hs_s2))
(assert-list-eq "pinsert sets the slots" '(0 1 2) (map (const pset-get-hashslot) (list hs_s0 hs_s1 hs_s2)))

;perase puts the last in the place of the first, its slot is stale; pfind
;sees that, scans, and mends it
(perase hs_ps hs_s0)
(assert-list-eq "a stale slot, the key found all the same, and the slot mended" (list 2 hs_s2 0)
	(list (pset-get-hashslot hs_s2) (pfind hs_ps hs_s2) (pset-get-hashslot hs_s2)))
(obj-set hs_s1 12 +type_uint 999)
(assert-list-eq "a slot out of range, pfindi finds it all the same, and the slot mended" '(1 1)
	(list (pfindi hs_ps hs_s1) (pset-get-hashslot hs_s1)))

;a str key the same
(defq hs_str0 "s_key0" hs_str1 "s_key1" hs_str2 "s_key2" hs_ps_str (pinsert (pset) hs_str0 hs_str1 hs_str2))
(perase hs_ps_str hs_str0)
(assert-list-eq "a str's stale slot, the str, and the slot mended" (list 2 hs_str2 0)
	(list (pset-get-hashslot hs_str2) (pfind hs_ps_str hs_str2) (pset-get-hashslot hs_str2)))
