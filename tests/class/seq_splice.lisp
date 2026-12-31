;assures class/array
(report-header "Sequence Splice: Mixed, Reversed, Dual Input")

; Note: ChrysaLisp slice/splice reversed indices:
; If start > end, it takes indices (start-1) down to end.
; e.g. (slice "0123" 2 0) -> "10" (indices 1, 0)

; --- Strings ---
(defq s1 "ABC" s2 "123")
; 1. Dual input, mixed directions
; s1[0,1] -> "A" (forward)
; s2[2,1] -> "2" (reverse: index 1)
; s1[2,3] -> "C" (forward)
; s2[3,0] -> "321" (reverse: indices 2, 1, 0)
(defq idxs1 (nums 0 1 2 1 2 3 3 0))
(assert-eq "Splice String: Dual Mixed" "A2C321" (splice s1 s2 idxs1))

; --- Arrays ---
(defq a1 (nums 10 20 30) a2 (nums 1 2 3))
; a1[0,2] -> (10 20)
; a2[2,0] -> (2 1)
; a1[2,3] -> (30)
(defq idxs2 (nums 0 2 2 0 2 3))
(assert-true "Splice Array: Dual Mixed" (equal? (nums 10 20 2 1 30) (splice a1 a2 idxs2)))

; --- Lists ---
(defq l1 (list 'a 'b 'c) l2 (list 'x 'y 'z))
; l1[0,1] -> (a)
; l2[2,1] -> (y)
; l1[2,3] -> (c)
(defq idxs3 (nums 0 1 2 1 2 3))
(assert-list-eq "Splice List: Dual Mixed" (list 'a 'y 'c) (splice l1 l2 idxs3))

; --- Negative indices, -1 is the end ---
; s1[0,-1] -> "ABC"
; s2[-4,-1] -> "123" (-4 is length+1-4 = 3+1-4 = 0)
(defq idxs8 (nums 0 -1 -4 -1))
(assert-eq "Splice String: Dual Neg" "ABC123" (splice s1 s2 idxs8))

