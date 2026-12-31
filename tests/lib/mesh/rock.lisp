(report-header "Rocks: the numbers a rock's field is given; the rock made of them is in lib/mesh/field")
(import "lib/mesh/rock.inc")
(import "lib/consts/numbers.inc")

(defq ro_seed (doubles +double_1 +double_2 +double_3) ro_squash (list +double_1 +double_1/2 +double_1/4)
	ro_cut (list +double_1 +double_0 +double_0 +double_1/2) ro_chip (cat ro_cut ro_cut))
(defun ro-val (name vals) (second (some (# (if (eql (first %0) name) %0)) vals)))
(defun ro-many (n item) (map! (lambda () item) '() 0 n))

(bind '(ro_vals ro_bufs) (rock-form ro_seed ro_squash (list ro_cut ro_cut) (list ro_cut)))
(assert-list-eq "how many cuts, bites and chips, none if not said" '(2 1 0)
	(map (# (ro-val %0 ro_vals)) '(rock_cuts_n rock_bites_n rock_chips_n)))
(assert-true "its three axes a doubles" (eql (ro-val 'rock_squash ro_vals) (doubles +double_1 +double_1/2 +double_1/4)))
(assert-list-eq "its lumps 0.55 out if not said, and as said" (list (const (n2d 0.55)) +double_1/3) (list
	(ro-val 'rock_mid ro_vals)
	(ro-val 'rock_mid (first (rock-form ro_seed ro_squash '() '() +double_1/3)))))
;in the order of the buffers of rock.shader, a buffer of nothing is one 0
(assert-list-eq "each cut four floats, then each bite, and no buffer empty" '((1.0 0.0 0.0 0.5 1.0 0.0 0.0 0.5) (1.0 0.0 0.0 0.5) (0.0))
	(map (# (map (const n2q) %0)) ro_bufs))
(assert-eq "all it may have, 8 cuts, 8 bites and 16 chips of eight" 128
	(length (third (second (rock-form ro_seed ro_squash (ro-many 8 ro_cut) (ro-many 8 ro_cut) :nil (ro-many 16 ro_chip))))))
(defq ro_error "rock-form: more cuts, bites or chips than its field takes")
(assert-error "a bite more" (rock-form ro_seed ro_squash '() (ro-many 9 ro_cut)) ro_error)
(assert-error "a chip more" (rock-form ro_seed ro_squash '() '() :nil (ro-many 17 ro_chip)) ro_error)
;what the field reads is what it is given, by name and in turn
(defq ro_text (load "lib/mesh/rock.shader"))
(assert-list-eq "each number is an input of the field, and its buffers are the cuts, the bites and the chips" '(:t ("rock_cuts" "rock_bites" "rock_chips")) (list
	(if (every (# (found? ro_text (cat " " (str (first %0))))) ro_vals) :t)
	(map (# (second (split %0 " "))) (filter (# (starts-with "(defbuffer" %0)) (split ro_text "\n")))))
