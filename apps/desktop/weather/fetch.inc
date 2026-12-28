;the weather of a city now and for the days to come, as wttr.in gives it

(import "lib/net/json_get.inc")
(import "lib/net/url.inc")

(defun weather-word (thing key)
	; (weather-word thing key) -> str
	;the words wttr.in has under a key, an array of the one object
	(trim (ifn (pfind (first (ifn (pfind thing key) '(:nil))) :value) "")))

(defun weather-now (city)
	; (weather-now city) -> :nil | (area country desc code temp_c temp_f feels_c feels_f
	;	humidity wind_kmph wind_dir pressure vis_km ((date max_c min_c max_f min_f desc code) ...))
	(when (defq json (json-get (cat "http://wttr.in/" (url-encode city :t) "?format=j1")))
		(defq cur (first (pfind json :current_condition)) area (first (pfind json :nearest_area))
			name (weather-word area :areaName) desc (weather-word cur :weatherDesc)
			temp_c (ifn (pfind cur :temp_C) "0") temp_f (ifn (pfind cur :temp_F) "32"))
		(list (if (eql name "") city name) (weather-word area :country)
			(if (eql desc "") "Unknown" desc) (str-to-num (ifn (pfind cur :weatherCode) "113"))
			temp_c temp_f (ifn (pfind cur :FeelsLikeC) temp_c) (ifn (pfind cur :FeelsLikeF) temp_f)
			(ifn (pfind cur :humidity) "0") (ifn (pfind cur :windspeedKmph) "0")
			(trim (ifn (pfind cur :winddir16Point) "")) (ifn (pfind cur :pressure) "1013")
			(ifn (pfind cur :visibility) "10")
			(map (lambda (day)
					(defq noon (elem-get (pfind day :hourly) 4))
					(list (ifn (pfind day :date) "") (ifn (pfind day :maxtempC) "0") (ifn (pfind day :mintempC) "0")
						(ifn (pfind day :maxtempF) "32") (ifn (pfind day :mintempF) "32")
						(if noon (weather-word noon :weatherDesc) "")
						(str-to-num (ifn (pfind noon :weatherCode) "113"))))
				(pfind json :weather)))))
