(report-header "Config: an app's settings kept, laid over its defaults by version")

(import "lib/files/config.inc")

;a file of this run's own, gone at the end
(defq tg_file (cat "tests/scratch/test_config_" (str (pii-time)) "_" (str (random 1000000000)) ".tre"))

(defun tg-defaults ()
	(scatter (Emap) :version 101 :tab 0 :name "none" :added "new"))

(defun tg-old (version)
	;a file kept by a run of that version, without :added, with :gone
	(config-keep tg_file (scatter (Emap) :version version :tab 3 :name "mine" :gone :t)))

(defq tg_c (config-kept tg_file 101 (tg-defaults)))
(assert-eq "no file, the defaults" 0 (. tg_c :find :tab))
(tg-old 100)
(defq tg_c (config-kept tg_file 101 (tg-defaults)))
(assert-eq "what was kept laid over the defaults" 3 (. tg_c :find :tab))
(assert-eq "a str kept" "mine" (. tg_c :find :name))
(assert-eq "a key added since has its default" "new" (. tg_c :find :added))
(assert-eq "the version is the app's, not the file's" 101 (. tg_c :find :version))
(assert-true "a key no longer used is passed over, carried, not read" (. tg_c :find :gone))
(tg-old 102)
(assert-eq "a file of a later version gives the defaults" 0 (. (config-kept tg_file 101 (tg-defaults)) :find :tab))
(tg-old (dec +config_since))
(assert-eq "one older than +config_since gives the defaults" 0 (. (config-kept tg_file 101 (tg-defaults)) :find :tab))

(save "((:version 101 :tab" tg_file)
(assert-eq "one that does not read gives the defaults" 0 (. (config-kept tg_file 101 (tg-defaults)) :find :tab))
(with-write-lock tg_file (tree-save (file-stream tg_file +file_open_write) (list 1 2 3)))
(assert-eq "and one that is not a map" 0 (. (config-kept tg_file 101 (tg-defaults)) :find :tab))

(pii-remove tg_file)
(assert-eq "its file gone" 0 (age tg_file))
