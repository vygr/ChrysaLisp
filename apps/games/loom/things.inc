;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What each kind of thing of a level looks like: the name of its sprite, the
; four letters its pictures' names start with, the frame of them it is
; shown by, whether it hangs from the ceiling, how far round it nothing
; may pass, 0 if anything may, whether it is taken by walking over it,
; and of one that moves the first and last frame of it falling, the last
; how it lies, and :gone if it is gone after it, burst into nothing; the
; frames of another sprite if they are said first, "BEXP:AE" a barrel's. As a map's editor knows them, by the number of its kind;
; only how it looks and stands, nothing of what it does. A kind not here
; is not shown: where a player starts, a place to be sent to.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defq +things_looks (pmap
	;things that move
	3004 '("POSS" "A" :nil 20 :nil "HL") 9 '("SPOS" "A" :nil 20 :nil "HL") 65 '("CPOS" "A" :nil 20 :nil "HN")
	3001 '("TROO" "A" :nil 20 :nil "IM") 3002 '("SARG" "A" :nil 20 :nil "IN") 58 '("SARG" "A" :nil 20 :nil "IN")
	3006 '("SKUL" "A" :nil 20 :nil "FK" :gone) 3005 '("HEAD" "A" :nil 20 :nil "GL") 3003 '("BOSS" "A" :nil 20 :nil "IO")
	69 '("BOS2" "A" :nil 20 :nil "IO") 68 '("BSPI" "A" :nil 20 :nil "JP") 71 '("PAIN" "A" :nil 20 :nil "HM" :gone)
	66 '("SKEL" "A" :nil 20 :nil "MQ") 67 '("FATT" "A" :nil 20 :nil "KT") 64 '("VILE" "A" :nil 20 :nil "QZ")
	16 '("CYBR" "A" :nil 20 :nil "HP") 7 '("SPID" "A" :nil 20 :nil "KS") 84 '("SSWV" "A" :nil 20 :nil "IM")
	72 '("KEEN" "A" :t 20 :nil "BL") 88 '("BBRN" "A" :nil 16 :nil "BB")
	;what is picked up
	2001 '("SHOT" "A" :nil 0 :t) 82 '("SGN2" "A" :nil 0 :t) 2002 '("MGUN" "A" :nil 0 :t) 2003 '("LAUN" "A" :nil 0 :t)
	2004 '("PLAS" "A" :nil 0 :t) 2005 '("CSAW" "A" :nil 0 :t) 2006 '("BFUG" "A" :nil 0 :t)
	2007 '("CLIP" "A" :nil 0 :t) 2048 '("AMMO" "A" :nil 0 :t) 2008 '("SHEL" "A" :nil 0 :t) 2049 '("SBOX" "A" :nil 0 :t)
	2010 '("ROCK" "A" :nil 0 :t) 2046 '("BROK" "A" :nil 0 :t) 2047 '("CELL" "A" :nil 0 :t) 17 '("CELP" "A" :nil 0 :t)
	8 '("BPAK" "A" :nil 0 :t) 2011 '("STIM" "A" :nil 0 :t) 2012 '("MEDI" "A" :nil 0 :t) 2014 '("BON1" "A" :nil 0 :t)
	2015 '("BON2" "A" :nil 0 :t) 2018 '("ARM1" "A" :nil 0 :t) 2019 '("ARM2" "A" :nil 0 :t) 2013 '("SOUL" "A" :nil 0 :t)
	83 '("MEGA" "A" :nil 0 :t) 2022 '("PINV" "A" :nil 0 :t) 2023 '("PSTR" "A" :nil 0 :t) 2024 '("PINS" "A" :nil 0 :t)
	2025 '("SUIT" "A" :nil 0 :t) 2026 '("PMAP" "A" :nil 0 :t) 2045 '("PVIS" "A" :nil 0 :t)
	5 '("BKEY" "A" :nil 0 :t) 6 '("YKEY" "A" :nil 0 :t) 13 '("RKEY" "A" :nil 0 :t)
	38 '("RSKU" "A" :nil 0 :t) 39 '("YSKU" "A" :nil 0 :t) 40 '("BSKU" "A" :nil 0 :t)
	;what stands about
	2028 '("COLU" "A" :nil 16) 30 '("COL1" "A" :nil 16) 31 '("COL2" "A" :nil 16) 32 '("COL3" "A" :nil 16)
	33 '("COL4" "A" :nil 16) 36 '("COL5" "A" :nil 16) 37 '("COL6" "A" :nil 16) 41 '("CEYE" "A" :nil 16)
	42 '("FSKU" "A" :nil 16) 43 '("TRE1" "A" :nil 16) 44 '("TBLU" "A" :nil 16) 45 '("TGRN" "A" :nil 16)
	46 '("TRED" "A" :nil 16) 47 '("SMIT" "A" :nil 16) 48 '("ELEC" "A" :nil 16) 54 '("TRE2" "A" :nil 16)
	55 '("SMBT" "A" :nil 16) 56 '("SMGT" "A" :nil 16) 57 '("SMRT" "A" :nil 16) 34 '("CAND" "A" :nil 0)
	35 '("CBRA" "A" :nil 16) 85 '("TLMP" "A" :nil 16) 86 '("TLP2" "A" :nil 16) 70 '("FCAN" "A" :nil 16)
	2035 '("BAR1" "A" :nil 16 :nil "BEXP:AE" :gone) 24 '("POL5" "A" :nil 0) 25 '("POL1" "A" :nil 16) 26 '("POL6" "A" :nil 16)
	27 '("POL4" "A" :nil 16) 28 '("POL2" "A" :nil 16) 29 '("POL3" "A" :nil 16) 79 '("POB1" "A" :nil 0)
	80 '("POB2" "A" :nil 0) 81 '("BRS1" "A" :nil 0)
	;what lies dead
	10 '("PLAY" "W" :nil 0) 12 '("PLAY" "W" :nil 0) 15 '("PLAY" "N" :nil 0) 18 '("POSS" "L" :nil 0)
	19 '("SPOS" "L" :nil 0) 20 '("TROO" "M" :nil 0) 21 '("SARG" "N" :nil 0) 22 '("HEAD" "L" :nil 0)
	23 '("SKUL" "K" :nil 0)
	;what hangs
	49 '("GOR1" "A" :t 16) 50 '("GOR2" "A" :t 16) 51 '("GOR3" "A" :t 16) 52 '("GOR4" "A" :t 16)
	53 '("GOR5" "A" :t 16) 59 '("GOR2" "A" :t 0) 60 '("GOR4" "A" :t 0) 61 '("GOR3" "A" :t 0)
	62 '("GOR5" "A" :t 0) 63 '("GOR1" "A" :t 0) 73 '("HDB1" "A" :t 0) 74 '("HDB2" "A" :t 0)
	75 '("HDB3" "A" :t 0) 76 '("HDB4" "A" :t 0) 77 '("HDB5" "A" :t 0) 78 '("HDB6" "A" :t 0)))

(defun things-look (kind)
	; (things-look kind) -> :nil | (sprite frame hangs radius [taken falls gone])
	(pfind +things_looks kind))

;module
(export-symbols '(things-look))
(env-pop)
