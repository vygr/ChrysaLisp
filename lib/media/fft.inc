;the FFT of the natives of lib/media, lisp.vp's media_dct4 and
;lisp_tracker.vp's media_spectrum: VP, included by each

(defun media-cmul (ar ai wr wi re work)
	;the complex a times w: its re to re, its im to ar, ai and work trashed
	(vp-cpy-dd ar re)
	(vp-mul-dd wr re)
	(vp-cpy-dd ai work)
	(vp-mul-dd wi work)
	(vp-sub-dd work re)
	(vp-simd vp-mul-dd `(,wi ,wr) `(,ar ,ai))
	(vp-add-dd ai ar))

(defun media-fft (x tw n)
	;the FFT, in place, of the n complexes at x, tw its twiddles, e^(-2 pi
	;i k/n) as cos and sin, n/2 of them: stages of 2, 4 ... n, a twiddle
	;every so many of the table, len the length of a stage, half half of it
	;in bytes, step the step through the table in bytes. Trashes :r1 :r2
	;:r6 :r10-:r14, :d0-:d9
	(vp-rdef (group pair len half step tw_at xj xi groups_end)
		'(:r11 :r12 :r13 :r14 :r1 :r2 :r6 :r10 :r10))
	;a complex, its twiddle w, the re of a by it, the complexes b and c
	(vp-ddef (ar ai wr wi tr work br bi cr ci))
	(vp-cpy-cr 2 len)
	(vp-cpy-rr n step)
	(vp-shl-cr 3 step)
	(loop-start)
		(vp-cpy-rr len half)
		(vp-shl-cr 3 half)
		;each group, from group, its first in bytes
		(vp-xor-rr group group)
		(loop-start)
			;each pair of the group, pair from 0 to half, tw_at through the table
			(vp-xor-rr pair pair)
			(vp-xor-rr tw_at tw_at)
			(loop-start)
				;x[i] at group + pair, x[j] half after it, in bytes of complexes
				(vp-cpy-rr group xi)
				(vp-add-rr pair xi)
				(vp-add-rr x xi)
				;the twiddle
				(vp-load-rrd tw tw_at wr)
				(vp-add-cr 8 tw_at)
				(vp-load-rrd tw tw_at wi)
				(vp-sub-cr 8 tw_at)
				;x[j] by it, t in tr ar
				(vp-cpy-rr xi xj)
				(vp-add-rr half xj)
				(vp-simd vp-load-rcd `(,xj) '(0 8) `(,ar ,ai))
				(media-cmul ar ai wr wi tr work)
				;x[j] = x[i] - t, x[i] = x[i] + t, x[i] in b, x[j] in c
				(vp-simd vp-load-rcd `(,xi) '(0 8) `(,br ,bi))
				(vp-simd vp-cpy-dd `(,br ,bi) `(,cr ,ci))
				(vp-simd vp-sub-dd `(,tr ,ar) `(,cr ,ci))
				(vp-simd vp-add-dd `(,tr ,ar) `(,br ,bi))
				(vp-simd vp-store-drc `(,br ,bi) `(,xi) '(0 8))
				(vp-simd vp-store-drc `(,cr ,ci) `(,xj) '(0 8))
				(vp-add-cr 16 pair)
				(vp-add-rr step tw_at)
			(loop-until `(,pair = ,half))
			(vp-add-rr half group)
			(vp-add-rr half group)
			(vp-cpy-rr n groups_end)
			(vp-shl-cr 4 groups_end)
		(loop-until `(,group = ,groups_end))
		(vp-shr-cr 1 step)
		(vp-shl-cr 1 len)
	(loop-until `(,len > ,n)))
