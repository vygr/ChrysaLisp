;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the robots of a battle go by: the network of whom to shoot at, ./threat_net.inc,
; of a file, as ./minds_train.lisp keeps its best. Where there is no file, or it is of a
; network of another shape, there is none, and they shoot at the nearest.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/tree.inc")
(import "./threat_net.inc")

;where that of the game is
(defq +threat_game "apps/demos/robots/minds/threat.tre")

(defun threat-played (net)
	; (threat-played net) -> decide
	;a net as it is in a game, its best
	(list (lambda (net which senses) (threat-worths net senses)) net))

(defun threat-read (&optional file)
	; (threat-read [file]) -> :nil | decide
	;what decides, (Threats), by the network of the game's file or of another
	(when (defq stream (file-stream (ifn file +threat_game)))
		(defq params (catch (tree-load stream) (list)))
		(and (nums? params) (= (length params) (reduce (# (+ %0 (nn-params %1))) *threat_models* 0))
			(threat-played (chooser-net *threat_models* params)))))
