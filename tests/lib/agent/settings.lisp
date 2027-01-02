(report-header "The server of a model the user has, and the keys no model is shown")

(import "lib/agent/settings.inc")

;the settings of the user of the tests, put back after
(defq se_file (cat (model-home) +settings_name) se_was (load se_file))
(if se_was (pii-remove se_file))
(assert-list-eq "this machine, its first model and no key, to begin with" (list +model_url "" "") (model-settings))
(model-settings-keep "https://a.example/v1" "m" "key-of-a-test-1")
(assert-list-eq "kept, for its owner alone" (list "https://a.example/v1" "m" "key-of-a-test-1" +file_mode_own)
	(cat (model-settings) (list (logand (third (pii-fstat se_file)) +file_mode_perms))))
(assert-eq "its key is not in what is shown, wherever it is" ":key (a key, not shown), (a key, not shown)" (secrets-hide ":key key-of-a-test-1, key-of-a-test-1"))
(if se_was (save se_was se_file) (pii-remove se_file))

(assert-list-eq "a key goes to this machine, or where nobody on the way can read it" '(:t :t :t :nil) (map (# (if (model-key-goes? %0) :t))
	'("http://127.0.0.1:8000/v1" "http://localhost/v1" "https://a.example/v1" "http://a.example/v1")))
(assert-list-eq "only a server here is here" '(:t :nil :nil) (map (# (if (model-local? %0) :t)) '("http://localhost:1/v1" "https://localhost.example/v1" "https://a.example/v1")))
