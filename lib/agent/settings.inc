;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Which model the user has: the address of its server, or the folder it is in
; if this machine is to run it itself, the model of it, the key it asks
; for, and the folder of a small one that guesses for it, in agent_server.tre of the user's home, that git and the sync leave
; out. And what a model is never to be shown: that key and those of the mesh.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././files/config.inc")
(import "././net/url.inc")
(import "././text/searching.inc")

;module
(env-push)

(defq +settings_version 100 +settings_name "agent_server.tre" +model_url "http://127.0.0.1:8000/v1"
	;what is no shorter than this, in a file of keys, is one
	+secret_least 8)

(defun model-home ()
	; (model-home) -> path
	;the home of the user of this system, as usr/env.inc has it, with no desktop nor its *env*
	(cat "usr/" (ifn (get '*env_node_user*) (load "usr/current")) "/"))

(defun settings-file () (cat (model-home) +settings_name))

(defun model-settings ()
	; (model-settings) -> (url model key drafter)
	;the model "" is the first the server has, the key "" none, and the drafter "" the one beside the model if there is one
	(defq kept (config-kept (settings-file) +settings_version (scatter (Emap) :version +settings_version :url +model_url :model "" :key "" :drafter "")))
	(gather kept :url :model :key :drafter))

(defun model-settings-keep (url model key drafter)
	; (model-settings-keep url model key drafter)
	;for the eyes of its owner alone, as the keys of the mesh are
	(config-keep (settings-file) (scatter (Emap) :version +settings_version :url url :model model :key key :drafter drafter))
	(pii-chmod (settings-file) +file_mode_own))

(defun model-folder (url)
	; (model-folder url) -> :nil | :t
	;is it no address of a server but a folder with a model in it, that this machine runs itself
	(starts-with "/" url))

(defun model-named (folder)
	; (model-named path) -> str
	;what a model in a folder is called: the last of its path that says so, where models fetched from the web are kept
	;by a name of their own, models--who--name/snapshots/hash
	(defq parts (split folder "/"))
	(ifn (some (# (if (starts-with "models--" %0) (slice %0 (second (first (last (substr %0 "--")))) -1))) parts) (last parts)))

(defun model-host (url)
	; (model-host url) -> str
	(ifn (pfind (ifn (url-parse url) (pmap)) :host) ""))

(defun model-local? (url)
	; (model-local? url) -> :nil | :t
	;is a server on this machine, so that nothing of a talk leaves it
	(if (or (model-folder url) (find (model-host url) '("127.0.0.1" "localhost" "::1" "[::1]"))) :t))

(defun model-key-goes? (url)
	; (model-key-goes? url) -> :nil | :t
	;may a key be sent there: on this machine, or where nobody on the way can read it
	(or (model-local? url) (starts-with "https://" url)))

(defun model-secrets ()
	; (model-secrets) -> (str ...)
	;the keys there are, of a server and of the mesh, each as a line of a file has it
	(filter (# (>= (length %0) +secret_least)) (cat (list (trim (third (model-settings))))
			(reduce (lambda (out file) (cat out (map (const trim) (split (ifn (load file) "") (const (char-class "\r\n"))))))
				(cat '("mesh_key") (map (# (cat "keys/" %0)) (filter (# (not (starts-with "." %0))) (first (dir-list "keys"))))) (list)))))

(defun secrets-hide (text)
	; (secrets-hide text) -> text
	(reduce (lambda (text secret)
			(defq out "" from 0)
			(each (lambda (((x x1))) (setq out (cat out (slice text from x) "(a key, not shown)") from x1)) (substr text secret))
			(cat out (slice text from -1)))
		(model-secrets) text))

;module
(export-symbols '(+model_url +settings_name model-home model-settings model-settings-keep model-folder model-named model-host model-local? model-key-goes? secrets-hide))
(env-pop)
