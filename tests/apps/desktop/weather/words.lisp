(report-header "Weather: a long line of words as the lines that fit")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/desktop/weather/words.inc")

(defq ww_font (create-font "fonts/OpenSans-Regular.ctf" 16) ww_text "Moderate or heavy rain shower"
	ww_room (first (font-glyph-bounds ww_font "Moderate or heavy")))
(assert-list-eq "one that fits is a line" '("Sunny") (words-lines "Sunny" ww_font ww_room 2))
(assert-list-eq "one that does not is cut between words" '("Moderate or heavy" "rain shower") (words-lines ww_text ww_font ww_room 2))
(assert-list-eq "the last line of the limit has all that is left" '("Moderate or heavy rain shower") (words-lines ww_text ww_font ww_room 1))
(assert-list-eq "a word wider than the room is a line, whole" '("Moderate" "or" "heavy" "rain shower") (words-lines ww_text ww_font 1 4))
