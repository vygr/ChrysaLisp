(report-header "Media: the trackers' effects, each the number its tracker has it by")
(import "lib/media/effects.inc")

(defun ef-letters (first_letter last_letter)
	; (ef-letters first last) -> (num ...)
	;the numbers of the letters of Scream Tracker and Impulse Tracker, A 1
	(map! (const !) '() (- (code first_letter) (dec (code "A"))) (- (code last_letter) (- (code "A") 2))))
(defun ef-digit (letter)
	; (ef-digit letter) -> num
	;a digit of ProTracker and on to FastTracker's X, 0 to 9 then A 10
	(if (find letter "0123456789") (- (code letter) (code "0")) (+ 10 (- (code letter) (code "A")))))

(assert-list-eq "ProTracker's, 0 to F" (map (const ef-digit) "0123456789ABCDEF")
	(list +pt_arp +pt_up +pt_down +pt_porta +pt_vib +pt_porta_vol +pt_vib_vol +pt_trem +pt_pan +pt_offset +pt_vol_slide
		+pt_jump +pt_volume +pt_break +pt_extended +pt_speed))
(assert-list-eq "its extended, E0 to EF" (map (const ef-digit) "0123456789ABCDEF")
	(list +pt_ex_filter +pt_ex_fine_up +pt_ex_fine_down +pt_ex_gliss +pt_ex_vib_wave +pt_ex_finetune +pt_ex_loop
		+pt_ex_trem_wave +pt_ex_pan +pt_ex_retrig +pt_ex_fine_vol_up +pt_ex_fine_vol_down +pt_ex_cut +pt_ex_delay
		+pt_ex_pattern_delay +pt_ex_invert))
(assert-list-eq "FastTracker's own, G H K L P R T X" (map (const ef-digit) "GHKLPRTX")
	(list +ft2_global_vol +ft2_global_slide +ft2_key_off +ft2_env_pos +ft2_pan_slide +ft2_retrig +ft2_tremor +ft2_extra_fine))
(assert-list-eq "X1 up and X2 down" '(1 2) (list +ft2_fine_up +ft2_fine_down))
(assert-list-eq "its volume column's, 6x to Fx" (map (const ef-digit) "6789ABCDEF")
	(list +ft2_vol_down +ft2_vol_up +ft2_vol_fine_down +ft2_vol_fine_up +ft2_vol_vib_speed +ft2_vol_vib +ft2_vol_pan
		+ft2_vol_pan_left +ft2_vol_pan_right +ft2_vol_porta))
(assert-list-eq "Impulse Tracker's, A to Z" (ef-letters "A" "Z")
	(list +it_fx_speed +it_fx_jump +it_fx_break +it_fx_vol_slide +it_fx_down +it_fx_up +it_fx_porta +it_fx_vib +it_fx_tremor
		+it_fx_arp +it_fx_vib_vol +it_fx_porta_vol +it_fx_chan_vol +it_fx_chan_slide +it_fx_offset +it_fx_pan_slide
		+it_fx_retrig +it_fx_trem +it_fx_extended +it_fx_tempo +it_fx_fine_vib +it_fx_global_vol +it_fx_global_slide
		+it_fx_pan +it_fx_panbrello +it_fx_macro))
(assert-list-eq "its S, S0 to SF" (map (const ef-digit) "0123456789ABCDEF")
	(list +it_ex_filter +it_ex_gliss +it_ex_finetune +it_ex_vib_wave +it_ex_trem_wave +it_ex_panbrello_wave
		+it_ex_frame_delay +it_ex_notes +it_ex_pan +it_ex_surround +it_ex_high_offset +it_ex_loop +it_ex_cut +it_ex_delay
		+it_ex_row_delay +it_ex_macro))
(assert-list-eq "its S7, S70 to S7C" (map (const ef-digit) "0123456789ABC")
	(list +it_notes_past_cut +it_notes_past_off +it_notes_past_fade +it_notes_nna_cut +it_notes_nna_cont +it_notes_nna_off
		+it_notes_nna_fade +it_notes_vol_env_off +it_notes_vol_env_on +it_notes_pan_env_off +it_notes_pan_env_on
		+it_notes_pitch_env_off +it_notes_pitch_env_on))
(assert-list-eq "what a note does at a new one, and what is a duplicate, as an IT's bytes have them" '(0 1 2 3 0 1 2 3)
	(list +it_act_cut +it_act_cont +it_act_off +it_act_fade +it_dct_none +it_dct_note +it_dct_sample +it_dct_ins))
(assert-list-eq "MED's, 00 to 0F" (map (const ef-digit) "0123456789ABCDEF")
	(list +med_cmd_arp +med_cmd_up +med_cmd_down +med_cmd_porta +med_cmd_vib +med_cmd_porta_vol +med_cmd_vib_vol
		+med_cmd_trem +med_cmd_hold +med_cmd_speed +med_cmd_vol_slide +med_cmd_jump +med_cmd_volume +med_cmd_vol_slide_too
		+med_cmd_synth_jump +med_cmd_tempo))
(assert-list-eq "AHX's, 0 to F" (map (const ef-digit) "0123456789ABCDEF")
	(list +ahx_fx_jump_high +ahx_fx_up +ahx_fx_down +ahx_fx_porta +ahx_fx_filter +ahx_fx_porta_vol +ahx_fx_none_6
		+ahx_fx_pan +ahx_fx_none_8 +ahx_fx_square +ahx_fx_vol_slide +ahx_fx_jump +ahx_fx_volume +ahx_fx_break
		+ahx_fx_extended +ahx_fx_speed))
(assert-true "the player's own are none of ProTracker's" (> +medfx_vib2 +pt_speed))
