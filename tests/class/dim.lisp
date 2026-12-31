(report-header "Multidimensional Arrays (dim)")

; 1. Basic 2x2 matrix with nums
; Index = x + y * w
(defq d_arr (dim (nums 2 2) (nums 1 2 3 4)))
(assert-list-eq "dim-get of 1,0 and of 0,1" '(2 3) (list (dim-get d_arr (nums 1 0)) (dim-get d_arr (nums 0 1))))
; 2. Fixeds as backing
(defq d_fixeds (dim (nums 2) (fixeds 1.5 2.5)))
(assert-eq "dim-get fixeds 1" 2.5 (dim-get d_fixeds (nums 1)))

; 3. Mutation
(dim-set d_arr (nums 1 1) 99)
(assert-eq "dim-get array 1,1 after set" 99 (dim-get d_arr (nums 1 1)))

; 4. 3D array 2x2x2
; Index = x + y*w + z*w*h
(defq d3 (dim (nums 2 2 2) (nums 1 2 3 4 5 6 7 8)))
(assert-eq "dim-get 1,0,1" 6 (dim-get d3 (nums 1 0 1)))
