;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What the natives of lib/media and the Lisp that calls them agree on,
; for VP and for Lisp: the mixer of a tracker's song and what makes a
; module's samples the mixer's, lib/media/lisp_tracker.vp. And of AAC what
; lib/media/aac.inc and a Matroska's reader, lib/media/mkv.inc, both know
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a voice of the mixer, media_mix, so many numbers of the player's :voices,
;a nums: its sample, -1 none, where it is in it and its step a frame,
;16.16, its weights left and right, its loop's start, -1 none, its end, in
;samples, its flags, its filter's a0 b0 b1, a0 0 none, and last two
;outputs, what is added to where it is for the sample played, 0 the one it
;is at, an Amiga's, half a sample the nearest, as a PC's tracker, and its
;ring, a sample it is times, -1 none, where that is and its step, an AHX's
;of HivelyTracker
(enums +mix 0
	(enum sample pos step left right loop end flags fa0 fb0 fb1 fy1 fy2 round ring ring_pos ring_step))

;its flags: its loop goes back and forth, and it is going back now
(bits +mix_flag 0
	(bit pingpong back))

;a voice's filter's coefficients are of so many bits, as libxmp's
(defq +filter_shift 22)

;the bytes of a frame of 16 bit stereo, a sample left and one right
(defq +sound_frame (* 2 +short_size))

;the kinds of a module's samples (media-widen) makes the mixer's: 8 bits,
;signed or not, 16 low byte first, signed or not, 8 and 16 each the change
;from the last, 16 high byte first, and a stereo one of 8 and of 16 high
;byte first, all its left then all its right
(enums +widen 0
	(enum s8 u8 s16 u16 d8 d16 s16be s8x2 s16bex2))

;how the samples of an IT are packed, (media-itunpack): of 16 bits, else 8,
;by the second form, of Impulse Tracker 2.15, and unsigned
(bits +itunpack 0
	(bit wide it215 unsigned))

;the object types of an AAC setup: its LC core, SBR, HE-AAC's, and
;parametric stereo, its v2's; and the samples of a packet, before any SBR
(defq +aac_type_lc 2 +aac_type_sbr 5 +aac_type_ps 29 +aac_frame 1024)
