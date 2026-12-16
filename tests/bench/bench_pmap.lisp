;the VP classes :pset and :pmap, the flat sets and maps the collections
;and (case) stand on: a key found, by a symbol, a str and a number, in a
;few and in many, there and not, put in and taken out. Eight of the thing
;each time round, so the loop is little of what is timed
(defq bp_n 20000 bp_keys (map! (# (sym (cat "bp_key_" (str (!))))) '() 0 64)
	bp_strs (map! (# (cat "bp_str_" (str (!)))) '() 0 64)
	bp_nums (map! (# (* (inc (!)) 1000003)) '() 0 64)
	bp_key (elem-get bp_keys 37) bp_none 'bp_key_none
	bp_str (elem-get bp_strs 37) bp_str_same (cat "bp_str_" "37") bp_str_none "bp_str_none"
	bp_num_first (elem-get bp_nums 32) bp_num_last (elem-get bp_nums 47) bp_num_none 7
	bp_pmap4 (pmap) bp_pmap16 (pmap) bp_pmap64 (pmap)
	bp_pset4 (pset) bp_pset16 (pset) bp_pset64 (pset)
	bp_smap16 (pmap) bp_smap64 (pmap) bp_nmap16 (pmap)
	bp_sel 'bp_case_5)
(each! (# (pinsert bp_pmap4 %0 (!)) (pinsert bp_pset4 %0)) (list bp_keys) 36 40)
(each! (# (pinsert bp_pmap16 %0 (!)) (pinsert bp_pset16 %0)) (list bp_keys) 32 48)
(each (# (pinsert bp_pmap64 %0 (!)) (pinsert bp_pset64 %0)) bp_keys)
(each! (# (pinsert bp_smap16 %0 (!))) (list bp_strs) 32 48)
(each (# (pinsert bp_smap64 %0 (!))) bp_strs)
(each! (# (pinsert bp_nmap16 %0 (!))) (list bp_nums) 32 48)

(defmacro bp-8 (c form)
	; (bp-8 count form)
	`(times ,c ,form ,form ,form ,form ,form ,form ,form ,form))

;a symbol for the key
(bench "(pfind pmap sym), 4 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pmap4 bp_key)))
(bench "(pfind pmap sym), 64 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pmap64 bp_key)))
(bench "(pfind pmap sym), of 4 then of 64, its slot not the same" (* 8 bp_n)
	(times bp_n (pfind bp_pmap4 bp_key) (pfind bp_pmap64 bp_key) (pfind bp_pmap4 bp_key) (pfind bp_pmap64 bp_key)
		(pfind bp_pmap4 bp_key) (pfind bp_pmap64 bp_key) (pfind bp_pmap4 bp_key) (pfind bp_pmap64 bp_key)))
(bench "(pfind pmap sym), not there, 4 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pmap4 bp_none)))
(bench "(pfind pmap sym), not there, 16 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pmap16 bp_none)))
(bench "(pfind pmap sym), not there, 64 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pmap64 bp_none)))
(bench "(pfindi pset sym), 64 in it" (* 8 bp_n) (bp-8 bp_n (pfindi bp_pset64 bp_key)))
(bench "(pfindi pset sym), not there, 16 in it" (* 8 bp_n) (bp-8 bp_n (pfindi bp_pset16 bp_none)))
(bench "(pfind pset sym), 4 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_pset4 bp_key)))

;a str for the key
(bench "(pfind pmap str), the str put in, 64 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_smap64 bp_str)))
(bench "(pfind pmap str), one the same as it, 64 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_smap64 bp_str_same)))
(bench "(pfind pmap str), not there, 16 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_smap16 bp_str_none)))

;a number for the key
(bench "(pfind pmap num), the first of 16" (* 8 bp_n) (bp-8 bp_n (pfind bp_nmap16 bp_num_first)))
(bench "(pfind pmap num), the last of 16" (* 8 bp_n) (bp-8 bp_n (pfind bp_nmap16 bp_num_last)))
(bench "(pfind pmap num), not there, 16 in it" (* 8 bp_n) (bp-8 bp_n (pfind bp_nmap16 bp_num_none)))

;put in and taken out
(bench "(pinsert pmap sym val), the value it has, 64 in it" (* 8 bp_n) (bp-8 bp_n (pinsert bp_pmap64 bp_key 37)))
(bench "(pinsert pmap sym val), a new value, 64 in it" (* 8 bp_n)
	(times bp_n (pinsert bp_pmap64 bp_key 1) (pinsert bp_pmap64 bp_key 2) (pinsert bp_pmap64 bp_key 1) (pinsert bp_pmap64 bp_key 2)
		(pinsert bp_pmap64 bp_key 1) (pinsert bp_pmap64 bp_key 2) (pinsert bp_pmap64 bp_key 1) (pinsert bp_pmap64 bp_key 37)))
(bench "(pinsert pset sym), there, 64 in it" (* 8 bp_n) (bp-8 bp_n (pinsert bp_pset64 bp_key)))
(bench "a pmap made, 16 syms put in it, each" (* 16 (/ bp_n 10))
	(times (/ bp_n 10) (defq bp_p (pmap)) (each! (# (pinsert bp_p %0 1)) (list bp_keys) 32 48)))
(bench "a pset made, 16 syms put in it, each" (* 16 (/ bp_n 10))
	(times (/ bp_n 10) (defq bp_p (pset)) (each! (# (pinsert bp_p %0)) (list bp_keys) 32 48)))
(bench "a pmap made, 16 nums put in it, each" (* 16 (/ bp_n 10))
	(times (/ bp_n 10) (defq bp_p (pmap)) (each! (# (pinsert bp_p %0 1)) (list bp_nums) 32 48)))
(bench "(perase pmap sym) and (pinsert) again, 16 in it" (* 4 bp_n)
	(times bp_n (perase bp_pmap16 bp_key) (pinsert bp_pmap16 bp_key 37) (perase bp_pmap16 bp_key) (pinsert bp_pmap16 bp_key 37)
		(perase bp_pmap16 bp_key) (pinsert bp_pmap16 bp_key 37) (perase bp_pmap16 bp_key) (pinsert bp_pmap16 bp_key 37)))

;a (case), a pmap made as it is read and one find as it runs
(bench "(case sym ...), 8 values" (* 8 bp_n)
	(bp-8 bp_n (case bp_sel
		(bp_case_0 0) (bp_case_1 1) (bp_case_2 2) (bp_case_3 3)
		(bp_case_4 4) (bp_case_5 5) (bp_case_6 6) (bp_case_7 7))))
(bench "(case sym ...), 8 bodies" (* 8 bp_n)
	(bp-8 bp_n (case bp_sel
		(bp_case_0 (progn 0)) (bp_case_1 (progn 1)) (bp_case_2 (progn 2)) (bp_case_3 (progn 3))
		(bp_case_4 (progn 4)) (bp_case_5 (progn 5)) (bp_case_6 (progn 6)) (bp_case_7 (progn 7)))))
(bench "(case sym ...), 8 values, no key of them" (* 8 bp_n)
	(bp-8 bp_n (case bp_none
		(bp_case_0 0) (bp_case_1 1) (bp_case_2 2) (bp_case_3 3)
		(bp_case_4 4) (bp_case_5 5) (bp_case_6 6) (bp_case_7 7))))
