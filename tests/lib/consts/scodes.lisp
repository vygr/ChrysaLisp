(report-header "Scancodes: those of the USB keyboard page, each of the one key")
(import "lib/consts/scodes.inc")

(defun ks-at (names) (map (# (eval (sym (cat "+sc_" %0)))) names))
(defun ks-from (n names) (map (lambda (&ignore) (+ n (!))) names))
;the runs of usage page 7, HID Usage Tables, where each begins
(assert-list-eq "the letters from 4" (ks-from 4 "abcdefghijklmnopqrstuvwxyz") (ks-at "abcdefghijklmnopqrstuvwxyz"))
(assert-list-eq "the digits from 30, 0 the last" (ks-from 30 "1234567890") (ks-at "1234567890"))
(assert-list-eq "f1 to f12 from 58, and f13 to f24 from 104" '(58 69 104 115)
	(ks-at '("f1" "f12" "f13" "f24")))
(assert-true "each of them the next" (every (# (= (eval (sym (str "+sc_f" (+ %0 1)))) (inc (eval (sym (str "+sc_f" %0))))))
	'(1 2 3 4 5 6 7 8 9 10 11 13 14 15 16 17 18 19 20 21 22 23)))
(each (lambda ((what n names)) (assert-list-eq what (ks-from n names) (ks-at names)))
	'(("return on" 40 ("return" "escape" "backspace" "tab" "space" "minus" "equals" "leftbracket" "rightbracket" "backslash" "nonushash"
			"semicolon" "apostrophe" "grave" "comma" "period" "slash" "capslock"))
		("print screen on" 70 ("printscreen" "scrolllock" "pause" "insert" "home" "pageup" "delete" "end" "pagedown" "right" "left" "down" "up"))
		("the keypad" 83 ("numlockclear" "kp_divide" "kp_multiply" "kp_minus" "kp_plus" "kp_enter" "kp_1" "kp_2" "kp_3" "kp_4" "kp_5"
			"kp_6" "kp_7" "kp_8" "kp_9" "kp_0" "kp_period" "nonusbackslash"))
		("the keypad's letters" 188 ("kp_a" "kp_b" "kp_c" "kp_d" "kp_e" "kp_f"))
		("those held with another" 224 ("lctrl" "lshift" "lalt" "lgui" "rctrl" "rshift" "ralt" "rgui"))))

;those past the keyboard page are the host's, SDL_scancode.h of SDL3
(each (lambda ((what n names)) (assert-list-eq what (ks-from n names) (ks-at names)))
	'(("mode, sleep and wake" 257 ("mode" "sleep" "wake"))
		("the media keys" 262 ("media_play" "media_pause" "media_record" "media_forward" "media_rewind" "media_next" "media_prev"
			"media_stop" "media_eject" "media_playpause" "media_select"))
		("the browser's" 280 ("ac_search" "ac_home" "ac_back" "ac_forward" "ac_stop" "ac_refresh" "ac_bookmarks"))))

;as they are in the file, a name and a number a line
(defq ks_names (list) ks_codes (list))
(lines! (lambda (line)
		(defq words (split line (const (char-class " \t()"))))
		(when (and (= (length words) 2) (starts-with "+sc_" (first words)))
			(push ks_names (first words)) (push ks_codes (str-to-num (second words)))) :nil)
	(file-stream "lib/consts/scodes.inc"))
(assert-true "they are all read" (> (length ks_codes) 200))
(assert-true "each over the one before it, so no two are one key" (every (const <) ks_codes (rest ks_codes)))
(assert-eq "and none has two" (length ks_names) (length (unique (sort (cat ks_names)))))
