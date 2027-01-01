(report-header "Math: Iso fields of shapes and their helpers")

(import "lib/mesh/surface.inc")
(import "lib/mesh/mesh.inc")
(import "lib/math/scene.inc")
(import "lib/crypto/sha256.inc")
(import "lib/consts/numbers.inc")

;a ball, the least shape of a field, so big
(defq +test_ball 0.7d)
(defclass Iso-test-ball (size) (Iso-field size)
	(defmethod :field (x y z) (- (iso-len3 x y z) +test_ball)))

(defun iso-test-hex (data)
	(to-lower (apply (const cat) (map (# (byte-to-hex-str (code %0))) data))))

(assert-eq "the picks of a seed, the same on every node" "(0.864335298538208d 0.24240875244140625d 0.14200711250305176d)"
	(str (iso-picks 1000 3)))
(assert-eq "the picks of a seed go on as the one before them" (str (iso-picks 1000 3)) (str (slice (iso-picks 1000 5) 0 3)))
(assert-eq "a way out so long" "(1.0605752387249068e-16d 1.0d 1.7320508075688772d)"
	(str (iso-way +double_1/4 0.75d +double_2)))
(assert-true "and with no length asked for, of 1"
	(< (abs (- (apply (const iso-len3) (iso-way +double_1/8 0.75d)) +double_1)) 0.001d))
(assert-list-eq "two the same, blended, less than either, two far apart, not blended, the less" '(:t :t) (list
	(= 0.875d (iso-smooth-min +double_1 +double_1 +double_1/2))
	(= +double_0 (iso-smooth-min +double_0 +double_1 +double_1/10))))
(assert-true "how far a place is from a line" (= +double_1
	(iso-segment +double_0 +double_1 +double_0 +double_-1 +double_0 +double_0 +double_1 +double_0 +double_0)))

(defq ball (Mesh-iso (Iso-test-ball 12) +double_0))
(assert-eq "a ball of a field, so many vertices and triangles" "1248 2480"
	(str (length (. ball :get_verts)) " " (length (. ball :get_tris))))

