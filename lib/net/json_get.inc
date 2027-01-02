;what an address of the web gives, JSON, as the values it is of

(import "service/net/app.inc")
(import "./http.inc")
(import "./json.inc")

;module
(env-push)

(defun json-get (url &optional headers)
	; (json-get url [headers]) -> :nil | value
	;an object, a pmap, or an array, a list. :nil if nothing came, or a
	;status that is not 200, or it is neither. What comes is from outside:
	;one that does not parse is one that did not answer
	(ensure-net-service)
	(defq value :nil)
	(catch (unless (http-why (defq resp (http-get url headers)))
			(defq body (trim (http-body-str resp)))
			(if (or (starts-with "{" body) (starts-with "[" body)) (setq value (json-to-tre body))))
		:t)
	value)

;module
(export-symbols '(json-get))
(env-pop)
