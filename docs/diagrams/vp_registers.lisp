;docs/vm/vp_vm.md: the registers of the virtual processor
(defq s (dia-scene))
(dia-say s "16 integer registers, 64 bits" 0 12 12 :t +dia_ink)
(each! (# (dia-put s :nil (dia-box (if (= (!) 15) ":rsp" (cat ":r" (str (!)))) 44 30 (if (= (!) 15) +dia_gold +dia_blue) 11) (* (!) 46) 20)) '() 0 16)
(dia-say s "the stack pointer" 660 66 11)
(dia-say s "16 float registers, IEEE" 0 96 12 :t +dia_ink)
(each! (# (dia-put s :nil (dia-box (cat ":d" (str (!))) 44 30 +dia_green 11) (* (!) 46) 104)) '() 0 16)
(dia-say s "A load and store machine. Each is given a real register of the processor by its emit functions, lib/trans/." 0 160 11)
(diagram "vp_registers" (dia-scene-doc s))
