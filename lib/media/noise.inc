;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; noise, the random numbers of the coded sound of films, AAC's noise
; bands and AC-3's dither, both of the same generator
;
; A seed is a number of 32 bits. (noise-fill doubles start end seed scale)
; -> seed, native, the doubles from start to end each the next less 2^31 by
; scale, so a scale of k/2^31 is noise of -k to k.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(ffi (path-to-absolute "./media_noise") noise-fill)
; (noise-fill doubles start end seed scale) -> seed

;module
(export-symbols '(noise-fill))
(env-pop)
