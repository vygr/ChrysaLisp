(report-header "Dates: the calendar, seconds to a date and back, zones, and a date as text")

(import "lib/date/date.inc")

(assert-list-eq "a leap year, by 4, not by 100, by 400" '(:t :nil :nil :t) (map (const leapyear?) '(2024 2023 1900 2000)))
(assert-list-eq "the days of a year" '(366 365) (map (const days-in-year) '(2024 1900)))
(assert-list-eq "the days of each month, months from 0" '(31 28 31 30 31 30 31 31 30 31 30 31)
	(map! (# (days-in-month (!) 2023)) '() 0 12))
(assert-list-eq "February of a leap year, and not" '(29 28) (list (days-in-month 1 2000) (days-in-month 1 1900)))
(assert-list-eq "the days of the week go round, back as well" '("Sun" "Sat" "Sun" "Sat") (map (const day-of-the-week) '(0 6 7 -1)))
(assert-list-eq "and the months" '("Jan" "Dec" "Jan" "Dec") (map (const month-of-the-year) '(0 11 12 -1)))

;days from 1970-01-01, months from 0
(each (lambda ((days stamp))
		(assert-list-eq (cat "day " (str days) " is " (str stamp)) stamp (civil-from-days days))
		(assert-eq (cat (str stamp) " is day " (str days)) days (apply days-from-civil stamp)))
	'((0 (1970 0 1)) (-1 (1969 11 31)) (59 (1970 2 1)) (11016 (2000 1 29)) (11017 (2000 2 1))
		(-719468 (0 2 1)) (-25509 (1900 1 28)) (-25508 (1900 2 1)) (19723 (2024 0 1))))
;a day on is the next day of the month, or the first of the next, for 9 years round a leap one
(defq da_was (civil-from-days 9861) da_bad 0)
(each! (lambda (&ignore)
		(bind '(yr mo dy) da_was)
		(defq now (civil-from-days (+ 9862 (!))) want (cond
				((< dy (days-in-month mo yr)) (list yr mo (inc dy)))
				((< mo 11) (list yr (inc mo) 1))
				(:t (list (inc yr) 0 1))))
		(unless (eql (str now) (str want)) (setq da_bad (inc da_bad)))
		(setq da_was now))
	(list (map! (const !) '() 0 3288)))
(assert-eq "each day follows the one before, 1997 to 2005" 0 da_bad)

;seconds, in a zone of this test's own: the functions read it by name
(defun da-in (tz fnc)
	; (da-in tz lambda) -> what it gives
	(defq *local_timezone* tz)
	(fnc))
(defq da_utc (timezone-lookup "Etc/GMT") da_tokyo (timezone-lookup "Asia/Tokyo")
	da_india (timezone-lookup "Asia/Kolkata") da_hawaii (timezone-lookup "Pacific/Honolulu"))
(assert-list-eq "hours of a zone as seconds, a half one too" '(0 32400 19800 -36000)
	(map (const timezone-offset-seconds) (list da_utc da_tokyo da_india da_hawaii)))
;sec min hour day month year, and the day of the week from Sunday
(assert-list-eq "the first second, a Thursday" '(0 0 0 1 0 1970 4) (da-in da_utc (# (date 0))))
(assert-list-eq "the one before it" '(59 59 23 31 11 1969 3) (da-in da_utc (# (date -1))))
(assert-list-eq "1000000000, a Sunday" '(40 46 1 9 8 2001 0) (da-in da_utc (# (date 1000000000))))
(assert-list-eq "in Tokyo, 9 hours on" '(40 46 10 9 8 2001 0) (da-in da_tokyo (# (date 1000000000))))
(assert-list-eq "in India, 5 and a half" '(40 16 7 9 8 2001 0) (da-in da_india (# (date 1000000000))))
(assert-list-eq "in Hawaii, the day before" '(40 46 15 8 8 2001 6) (da-in da_hawaii (# (date 1000000000))))
(assert-list-eq "back to seconds, in each" '(1000000000 1000000000 1000000000 -1)
	(list (da-in da_tokyo (# (time-from-date (date 1000000000)))) (da-in da_india (# (time-from-date (date 1000000000))))
		(da-in da_hawaii (# (time-from-date (date 1000000000)))) (da-in da_utc (# (time-from-date (date -1))))))
(assert-eq "a date with no day of the week will do" 86400 (da-in da_utc (# (time-from-date '(0 0 0 2 0 1970)))))

;as MS-DOS has it: 5 bits of hour, 6 of minute, 5 of half seconds; 7 of year, 4 of month, 5 of day
(assert-list-eq "MS-DOS, the first it can say" (list 0 0x21) (date-dos '(0 0 0 1 0 1980 2)))
(assert-list-eq "and one with every part" (list 0x645d 0x5b3f) (date-dos '(59 34 12 31 8 2025 0)))
(assert-list-eq "a year too soon is 1980" (list 0 0x21) (date-dos '(0 0 0 1 0 1970 4)))

(assert-list-eq "dates there are" '(:t :t :t) (map (const check-date)
	'((0 0 0 1 0 1970 4) (59 59 23 31 11 1969 3) (0 0 0 29 1 2000 2))))
(assert-list-eq "and are not" '(:nil :nil :nil :nil :nil :nil :nil) (map (const check-date)
	'((60 0 0 1 0 1970) (0 60 0 1 0 1970) (0 0 24 1 0 1970) (0 0 0 0 0 1970)
		(0 0 0 1 12 1970) (0 0 0 29 1 1900) (0 0 -1 1 0 1970))))

(assert-eq "as text" "Sun Sep  9 01:46:40 UTC 2001" (da-in da_utc (# (encode-date (date 1000000000)))))
(assert-eq "one there is not has none" :nil (encode-date '(0 0 24 1 0 1970 4)))
(assert-list-eq "text of one, read" '(40 46 1 19 8 2001 3) (decode-date "Wed Sep 19 01:46:40 UTC 2001"))

;the zones, by each of their fields
(assert-eq "by a place" "UTC" (first (timezone-lookup :location "Etc/GMT")))
(assert-eq "by its letters" "(UTC-10:00) Hawaii" (elem-get (timezone-lookup "HST" :abbreviation) 3))
(assert-eq "by its hours" "HST" (first (timezone-lookup :offset -10)))
(assert-eq "by its title, which kind is not said" "HST" (first (timezone-lookup "(UTC-10:00) Hawaii")))
(assert-eq "a place is not letters" :nil (timezone-lookup "Pacific/Honolulu" :abbreviation))
(assert-eq "no such place" :nil (timezone-lookup "Atlantis/Poseidonis"))

;the node's zone set, and at once put back as it was, before any other task has a turn
(defq da_node (get '*local_timezone* *root_env*) da_key (get :local_timezone *root_env*) da_here *local_timezone*
	da_set (timezone-init "Asia/Tokyo") da_got (get '*local_timezone* *root_env*) da_none (timezone-init "Atlantis/Poseidonis"))
(def *root_env* '*local_timezone* da_node :local_timezone da_key)
(setq *local_timezone* da_here)
(assert-list-eq "the node is given the zone, its place the one asked for" '(9 "Asia/Tokyo") (list (second da_got) (last da_set)))
(assert-list-eq "a place there is not is UTC" '("UTC" 0) (slice da_none 0 2))

;the hands of a clock, hours to 12, each carrying the parts of the one before
(bind '(da_sec da_min da_hour) (float-time :t))
(assert-true "the hands are on the clock" (and (<= 0.0 da_sec) (< da_sec 60.0) (<= 0.0 da_min) (< da_min 60.1) (<= 0.0 da_hour) (< da_hour 12.1)))
