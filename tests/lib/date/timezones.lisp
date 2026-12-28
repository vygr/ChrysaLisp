(report-header "Zones: the table whole, and places whose hours are known")

(import "lib/date/timezones.inc")

(defun tz-hours (place)
	; (tz-hours place) -> :nil | hours, of the first zone it is in
	(some (# (if (find place (last %0)) (second %0))) timezones))

(assert-true "each is letters, hours, :t or :nil, a title and places" (notany (lambda (zone)
			(bind '(letters hours summer title places) zone)
			(nand (= (length zone) 5) (str? letters) (nempty? letters) (num? hours)
					(or (nil? summer) (eql summer :t)) (starts-with "(UTC" title) (nempty? places)
					(notany (# (nand (str? %0) (or (found? %0 "/") (some (# (find %0 "0123456789")) %0) (eql %0 "UTC")))) places)))
		timezones))
(defq tz_titles (map (# (elem-get %0 3)) timezones))
(assert-eq "no title twice" (length tz_titles) (length (unique (sort (cat tz_titles)))))
;UTC-12 is the last to have a day, UTC+14 the first. There is none with a summer time out of them
(assert-true "hours there are, by quarters" (notany (# (or (< (n2q (second %0)) -12.0) (> (n2q (second %0)) 14.0)
			(/= (frac (* (n2q (second %0)) 4.0)) 0.0))) timezones))

;of places that have no summer time
(assert-list-eq "whole hours" '(2 0 9 8 7 3 -5 -10)
	(map (const tz-hours) '("Europe/Kaliningrad" "Etc/GMT" "Asia/Tokyo" "Asia/Shanghai" "Asia/Bangkok" "Asia/Riyadh" "America/Bogota" "Pacific/Honolulu")))
(assert-list-eq "and a half and three quarters" '(5.5 5.75 6.5 9.5)
	(map (const tz-hours) '("Asia/Kolkata" "Asia/Kathmandu" "Asia/Rangoon" "Australia/Darwin")))
(defun tz-of (letters)
	; (tz-of letters) -> (summer title)
	(some (# (if (eql letters (first %0)) (slice %0 2 4))) timezones))
(assert-list-eq "the S of EST is standard time, the D of EDT daylight" '((:nil :t) (:t :t))
	(map (lambda (letters said)
		(bind '(summer title) (tz-of letters))
		(list summer (found? title said))) '("EST" "EDT") '("Standard" "Daylight")))
