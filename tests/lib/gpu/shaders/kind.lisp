(report-header "Shader kind: is a blended number a kind, one up to it or one from it")

(import "./shade_kit.inc")

;its functions give a bool, which Lisp is not given: 1 for so and 0 for not
(defq kd_prog (shader-from-text (cat (shader-text (sk-file "kind")) "\n"
	"(defun is :int (:float kind :int which) (if (is-kind kind which) 1 0))\n"
	"(defun to :int (:float kind :int which) (if (kind-to kind which) 1 0))\n"
	"(defun from :int (:float kind :int which) (if (kind-from kind which) 1 0))\n")))
(defun kd-each (name)
	;of kinds 1 to 5, each a little under and a little over, is it a 3
	(defq func (shader-vp-func kd_prog name))
	(map (# (sk-call func %0 3)) '(1.0 1.9 2.1 2.9 3.0 3.1 3.9 4.1 5.0)))

(assert-list-eq "that one, as near as blending leaves it" '(0 0 0 1 1 1 0 0 0) (kd-each 'is))
(assert-list-eq "that one or one before it" '(1 1 1 1 1 1 0 0 0) (kd-each 'to))
(assert-list-eq "that one or one after it" '(0 0 0 1 1 1 1 1 1) (kd-each 'from))
(assert-eq "the first of them, a little under 0" 1 (sk-call (shader-vp-func kd_prog 'is) -0.1 0))
