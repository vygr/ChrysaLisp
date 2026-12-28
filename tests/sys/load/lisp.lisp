(report-header "Load-path, task-server and task-place: where code comes from")
(import "sys/lisp.inc")

;the folder of the boot image, obj/<cpu>/<abi>/
(defq lp_words (split (load-path) "/"))
(assert-true "it is a folder, three names, of what is built" (and (ends-with "/" (load-path)) (eql (first lp_words) "obj") (= (length lp_words) 3)))
(assert-true "it has the boot image in it" (/= 0 (age (cat (load-path) "sys/boot_image"))))
(assert-error "it takes nothing" (load-path 1) {(load-path) wrong_num_of_args})
(assert-error "a server that is no folder" (task-server 1) {(task-server [folder]) wrong_types})
(assert-error "two of them" (task-server "a" "b") {(task-server [folder]) wrong_types})
(assert-error "a place that is no list" (task-place 1) {(task-place natives) wrong_types})
(assert-error "nor nothing" (task-place) {(task-place natives) wrong_types})
