(report-header "Math: Iso fields of shapes, their helpers, and a rock")

(import "lib/mesh/rock.inc")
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
(assert-true "a way out is of length 1" (= +double_1 (apply (const iso-len3) (iso-way +double_1/4 +double_1/2))))
(assert-eq "a way out so long" "(0x3C9E91A9FBE538A5 0x3FF0000000000000 0x3FFBB67AE8584CAA)"
	(str (iso-way +double_1/4 (const (n2d 0.75)) +double_2)))
(assert-true "two the same, blended, less than either" (= (const (n2d 0.875)) (iso-smooth-min +double_1 +double_1 +double_1/2)))
(assert-true "two far apart, not blended, the less" (= +double_0 (iso-smooth-min +double_0 +double_1 +double_1/10)))
(assert-true "how far a place is from a line" (= +double_1
	(iso-segment +double_0 +double_1 +double_0 +double_-1 +double_0 +double_0 +double_1 +double_0 +double_0)))

(defq ball (Mesh-iso (Iso-test-ball 12) +double_0))
(assert-eq "a ball of a field, so many vertices and triangles" "1248 2480"
	(str (length (. ball :get_verts)) " " (length (. ball :get_tris))))

;a rock, squashed, one cut and one bite, as it was when made
(defq picks (iso-picks 1000 26)
	rock (Mesh-iso (Iso-rock 22 (doubles +double_1 +double_2 +double_0) (list (const (n2d 0.9)) (const (n2d 0.6)) (const (n2d 0.8)))
		(list (push (iso-way (first picks) (second picks)) (const (n2d 0.4))))
		(list (push (iso-way (third picks) (elem-get picks 3) (const (n2d 0.85))) +double_1/5))) +double_0))
(assert-eq "a rock, so many vertices and triangles" "3440 6864"
	(str (length (. rock :get_verts)) " " (length (. rock :get_tris))))
(assert-eq "a rock, its mesh to the bit" "ed5dc49659f148e18a054213d45c987743471b4cf1ce13fc7eab5f598ed5abca"
	(iso-test-hex (sha256 (shader-verts-str (mesh-corners-smooth rock)))))
