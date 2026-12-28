;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The effects of the trackers by name, as the cells of a song have them,
; lib/media/mod.inc: what the readers, it.inc xm.inc med.inc ahx.inc, and
; the players of lib/media/tracker.inc both go by. An effect of ProTracker
; and of FastTracker is a digit, 0 to F and G on, one of Scream Tracker and
; of Impulse Tracker a letter, A 1. One that is of several things, E or S,
; has which in the high half of its number
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;ProTracker's, 0 to F, and which of its extended, E0 to EF
(enums +pt 0
	(enum arp up down porta vib porta_vol vib_vol trem pan offset vol_slide jump volume break extended speed))
(enums +pt_ex 0
	(enum filter fine_up fine_down gliss vib_wave finetune loop trem_wave pan retrig fine_vol_up fine_vol_down
		cut delay pattern_delay invert))

;FastTracker's, ProTracker's then its own, G to X, those between of no
;meaning to it
(enums +ft2 +pt_size
	(enum global_vol global_slide none_i none_j key_off env_pos none_m none_n none_o pan_slide none_q
		retrig none_s tremor none_u none_v none_w extra_fine))
;which of X, up or down, and what its volume column does, by its high half
(enums +ft2_fine 1
	(enum up down))
(enums +ft2_vol 6
	(enum down up fine_down fine_up vib_speed vib pan pan_left pan_right porta))

;Scream Tracker's and Impulse Tracker's, A to Z, then those of the player's
;own: the slides of Impulse Tracker's volume column, and OpenMPT's smooth
;macro
(enums +it_fx 1
	(enum speed jump break vol_slide down up porta vib tremor arp vib_vol porta_vol chan_vol chan_slide
		offset pan_slide retrig trem extended tempo fine_vib global_vol global_slide pan panbrello macro
		vol_fine_up vol_fine_down vol_up vol_down smooth_macro))
;which of S, S0 to SF, and which of S7
(enums +it_ex 0
	(enum filter gliss finetune vib_wave trem_wave panbrello_wave frame_delay notes pan surround high_offset
		loop cut delay row_delay macro))
(enums +it_notes 0
	(enum past_cut past_off past_fade nna_cut nna_cont nna_off nna_fade
		vol_env_off vol_env_on pan_env_off pan_env_on pitch_env_off pitch_env_on))

;what becomes of an IT's note at a new one of its channel, or of a duplicate
;of it, and what a duplicate is of
(enums +it_act 0
	(enum cut cont off fade))
(enums +it_dct 0
	(enum none note sample ins))

;MED's commands, as a file has them, those past 0F with gaps
(enums +med_cmd 0
	(enum arp up down porta vib porta_vol vib_vol trem hold speed vol_slide jump volume vol_slide_too synth_jump tempo))
(defq +med_cmd_fine_up 0x11 +med_cmd_fine_down 0x12 +med_cmd_pt_vib 0x14 +med_cmd_finetune 0x15
	+med_cmd_loop 0x16 +med_cmd_cut 0x18 +med_cmd_offset 0x19 +med_cmd_fine_vol_up 0x1a
	+med_cmd_fine_vol_down 0x1b +med_cmd_break 0x1d +med_cmd_pattern_delay 0x1e +med_cmd_retrig 0x1f
	+med_cmd_pan 0x2e
	;and 0F's of more than a tempo: a note twice, delayed, three times, or cut
	+med_tempo_twice 0xf1 +med_tempo_delay 0xf2 +med_tempo_thrice 0xf3 +med_tempo_cut 0xff)

;as the player has them, libxmp's: ProTracker's by its numbers, then these
(enums +medfx +pt_size
	(enum vib2 finetune fvup fvdn fpup fpdn pdelay bpm retrig hold setpan))

;AHX's and HivelyTracker's, of a step, and which of its E, and of a line of
;an instrument's list
(enums +ahx_fx 0
	(enum jump_high up down porta filter porta_vol none_6 pan none_8 square vol_slide jump volume break extended speed))
(enums +ahx_ex 0
	(enum none_0 fine_up fine_down none_3 vib none_5 none_6 none_7 none_8 none_9 fine_vol_up fine_vol_down
		cut delay none_e transpose))
(enums +ahx_list 0
	(enum filter up down square toggle jump none_6 ring_triangle ring_sawtooth pan none_a none_b volume none_d none_e speed))
