(report-header "Math: Iso fields of shapes and their helpers")

(import "lib/mesh/surface.inc")
(import "lib/mesh/mesh.inc")
(import "lib/math/scene.inc")
(import "lib/crypto/sha256.inc")
(import "lib/consts/numbers.inc")

;a ball, the least shape of a field, so big
(defq +test_ball (n2d 0.7))
(defclass Iso-test-ball (size) (Iso-field size)
	(defmethod :field (x y z) (- (iso-len3 x y z) +test_ball)))

(defun iso-test-hex (data)
	(to-lower (apply (const cat) (map (# (byte-to-hex-str (code %0))) data))))

(assert-eq "the picks of a seed, the same on every node" "(0x3FEBA8A280000000 0x3FCF074000000000 0x3FC22D4A00000000)"
	(str (iso-picks 1000 3)))
(assert-eq "the picks of a seed go on as the one before them" (str (iso-picks 1000 3)) (str (slice (iso-picks 1000 5) 0 3)))
(assert-eq "a way out so long" "(0x3C9E91A9FBE538A5 0x3FF0000000000000 0x3FFBB67AE8584CAA)"
	(str (iso-way +double_1/4 (const (n2d 0.75)) +double_2)))
(assert-true "and with no length asked for, of 1"
	(< (abs (- (apply (const iso-len3) (iso-way +double_1/8 (const (n2d 0.75)))) +double_1)) (const (n2d 0.001))))
(assert-list-eq "two the same, blended, less than either, two far apart, not blended, the less" '(:t :t) (list
	(= (const (n2d 0.875)) (iso-smooth-min +double_1 +double_1 +double_1/2))
	(= +double_0 (iso-smooth-min +double_0 +double_1 +double_1/10))))
(assert-true "how far a place is from a line" (= +double_1
	(iso-segment +double_0 +double_1 +double_0 +double_-1 +double_0 +double_0 +double_1 +double_0 +double_0)))

(defq ball (Mesh-iso (Iso-test-ball 12) +double_0))
(assert-eq "a ball of a field, so many vertices and triangles" "1248 2480"
	(str (length (. ball :get_verts)) " " (length (. ball :get_tris))))

