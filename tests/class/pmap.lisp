(report-header "Property Lists (pmap)")

;a list is no pmap, though a pmap is a list
(defq pl (pmap 'a 1 'b 2 'c 3))
(assert-list-eq "pmap?" '(:t :nil) (list (if (pmap? pl) :t :nil) (if (pmap? (list 'a 1)) :t :nil)))

;syms are found by their slot, all else by eql
(defq pl_str (pmap "name" "ChrysaLisp" "type" "OS") pl_num (pmap 100 "hundred" 200 "two hundred"))
(assert-list-eq "pfind of a sym, a str and a num, there and not" '(2 :nil "OS" :nil "two hundred" :nil)
	(list (pfind pl 'b) (pfind pl 'd) (pfind pl_str "type") (pfind pl_str "version") (pfind pl_num 200) (pfind pl_num 300)))
(assert-list-eq "pfindi of the first and the last, one not there, and a str" '(0 4 :nil 2)
	(list (pfindi pl 'a) (pfindi pl 'c) (pfindi pl 'd) (pfindi pl_str "type")))

(assert-list-eq "pinsert of new keys and of ones that are there, many at a time, gives back the pmap"
	'((a 99) (b 2) (c 3) ("s" 600))
	(partition (pinsert (pinsert pl "s" 500) 'a 99 "s" 600) 2))

;the last goes in the place of the one erased
(defq pl_del (pmap 'k1 100 'k2 200 'k3 300 'k4 400))
(assert-list-eq "perase of one in the middle" '((k1 100) (k4 400) (k3 300)) (partition (perase pl_del 'k2) 2))
(assert-list-eq "perase of many, some not there" '((k3 300)) (partition (perase pl_del 'no1 'k1 'no2 'k4) 2))
(assert-list-eq "a pmap of none, looked in and erased from" '(:nil 0) (list (pfind (pmap) 'a) (length (perase (pmap) 'a))))

; --- Hashslot Caching and Self-Repair ---
(report-header "pmap: Hashslot Caching and Self-Repair")

(defun pmap-get-hashslot (obj)
	(obj-get obj 12 +type_uint))

;symbols no other task has, not a (gensym): see tests/class/pset.lisp.
;Another task's G of the same number, bound in an environment between two
;lines here, was the slot read back as 111, twice in thirty runs on the Pi
(defq pm_mine (hex-encode (task-mbox))
	pm_s0 (sym (cat "pm_s0_" pm_mine)) pm_s1 (sym (cat "pm_s1_" pm_mine)) pm_s2 (sym (cat "pm_s2_" pm_mine)))

;pinsert gives each key its slot, the index of its entry
(defq pm_test (pinsert (pmap) pm_s0 100 pm_s1 200 pm_s2 300))
(assert-list-eq "pinsert sets the slots" '(0 1 2) (map (const pmap-get-hashslot) (list pm_s0 pm_s1 pm_s2)))

;perase puts the last entry in the place of the first, its key's slot is
;stale; pfind sees that, scans, and mends it
(perase pm_test pm_s0)
(assert-list-eq "a stale slot, the value found all the same, and the slot mended" '(2 300 0)
	(list (pmap-get-hashslot pm_s2) (pfind pm_test pm_s2) (pmap-get-hashslot pm_s2)))
(obj-set pm_s1 12 +type_uint 888)
(assert-list-eq "a slot out of range, the value found all the same, and the slot mended" '(200 1)
	(list (pfind pm_test pm_s1) (pmap-get-hashslot pm_s1)))

;a str key the same
(defq pm_str0 "m_key0" pm_str1 "m_key1" pm_str2 "m_key2"
	pm_map_str (pinsert (pmap) pm_str0 "v0" pm_str1 "v1" pm_str2 "v2"))
(perase pm_map_str pm_str0)
(assert-list-eq "a str's stale slot, its value, and the slot mended" '(2 "v2" 0)
	(list (pmap-get-hashslot pm_str2) (pfind pm_map_str pm_str2) (pmap-get-hashslot pm_str2)))
