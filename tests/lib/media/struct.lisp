(report-header "Media: the numbers its natives and its Lisp agree on")
(import "lib/media/struct.inc")

;each kind of sample made the mixer's is in tests/lib/media/tracker
(assert-list-eq "the object types of AAC the standard numbers, LC, SBR and PS" '(2 5 29)
	(list +aac_type_lc +aac_type_sbr +aac_type_ps))
(assert-eq "a frame of 16 bit stereo is 4 bytes" 4 +sound_frame)
(assert-list-eq "the flags are a bit each, none twice" '(3 7)
	(list (logior +mix_flag_pingpong +mix_flag_back) (logior +itunpack_wide +itunpack_it215 +itunpack_unsigned)))
