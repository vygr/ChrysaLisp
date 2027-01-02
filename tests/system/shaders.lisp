;stands on the files of apps .shader
;stands on the files of lib .shader
(report-header "Every shader of the tree, made for every GPU")

(import "lib/consts/chars.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/spirv.inc")

;A demo's module has the name of its folder, so is said to assure the
;shaders in it, and most never looked at one: one broken in each of ten
;demos was seen by two, 2026-12-30. This makes them all, each end of a
;pair with a plain one for the other, so no app's module need. A file that
;others import is made with those: it may be no whole program by itself

(defq se_main "(defun main :vec4 (:vec2 frag) (return (vec4 0.0 0.0 0.0 0.0)))" se_plain (shader-from-text se_main)
	se_zeros '("0.0" "(vec2 0.0 0.0)" "(vec3 0.0 0.0 0.0)" "(vec4 0.0 0.0 0.0 0.0)"))

(defun se-vertex (pixel)
	; (se-vertex pixel) -> program
	;a vertex shader that gives a pixel shader the varyings it reads
	(defq decs (map (lambda ((name type &ignore)) (cat "(defvarying " (str type) " " (str name) ")")) (shader-varyings pixel))
		sets (map (lambda ((name type &ignore))
				(cat "(setq " (str name) " " (elem-get se_zeros (dec (shader-size type))) ")")) (shader-varyings pixel)))
	(shader-from-text (cat (join decs "") "(defun main :vec4 () " (join sets "") "(return (vec4 0.0 0.0 0.0 1.0)))")))

;how big a shader may be with each function put in at every call, as a GPU's driver does it, in words of its
;SPIR-V. One of 6.9 million was never built by NVIDIA's, which took all the memory there was, 2027-01-02
(defq +se_spread_most 1000000)

(defun se-spread (code)
	; (se-spread spirv) -> num
	;how big that is, the biggest there is of its functions: each is its own words, and all of each it calls,
	;and is after those in the module
	(defq words (length code) at 5 sizes (Fmap 101) id 0 all 0 most 0)
	(setq words (>> words 2))
	(while (< at words)
		(defq head (get-uint code (* at +int_size)) op (logand head 0xffff) many (>> head 16))
		(if (= op +spv_op_function) (setq id (get-uint code (* (+ at 2) +int_size)) all 0))
		(setq all (+ all many (if (= op +spv_op_function_call) (. sizes :find (get-uint code (* (+ at 3) +int_size))) 0)) at (+ at many))
		(when (= op +spv_op_function_end)
			(. sizes :insert id all)
			(setq most (max most all))))
	most)

(defun se-made (text)
	; (se-made text) -> :nil | str
	;all of a program read and checked, and put in each language there is
	;for its kind: :nil, or what was wrong. The field of a mesh has inputs
	;and no main, that is put round it as it is loaded, so has one here. That of a product, or of runs
	;by turns, is made of what it says. And one too big for a driver is wrong
	(task-slice)
	(unless (some (# (and (list? %0) (or (find (first %0) '(defproduct defturns)) (and (eql (first %0) 'defun) (eql (second %0) 'main))))) (shader-read (string-stream text)))
		(setq text (cat text "\n" se_main)))
	(catch (progn
			(defq program (shader-full (shader-from-text text)) stage (shader-stage program) pair (cond
					((eql stage :pixel) (list (se-vertex program) program))
					((eql stage :vertex) (list program se_plain))))
			(cond
				(pair (each (# (apply %0 pair)) (list shader-msl-pair shader-glsl-pair))
					(defq spread (reduce (# (max %0 (se-spread %1))) (apply shader-spirv-pair pair) 0))
					(if (> spread +se_spread_most) (throw (cat "a driver would make " (str spread) " words of it !") stage)))
				((eql stage :kernel) (each (# (%0 program)) (cat (list shader-msl-kernel shader-spirv-kernel) (cond ((not (shader-product program)) '()) ((sh-turns? (shader-product program)) (list shader-msl-turns)) ((list shader-msl-product)))))))
			:nil)
		(str %0)))

(defun se-imports (file)
	; (se-imports file) -> paths
	;the files a shader imports, ./ being its own folder
	(map (lambda ((& path &ignore))
			(if (starts-with "./" path) (cat (slice file 0 (rfind "/" file)) (slice path 2 -1)) path))
		(filter (# (and (list? %0) (eql (first %0) 'import))) (shader-read (file-stream file)))))

;the demos' are not for an emulated CPU, as their modules are not. Three
;of Water's it joins to each other as it makes its reef, and they are
;made by tests/apps/demos/water_reef.lisp
(defq se_all (sort (cat (files-all "apps" '(".shader")) (files-all "lib" '(".shader"))))
	se_files (filter (# (nor (and (test-small?) (starts-with "apps/demos/" %0))
			(find %0 '("apps/demos/water/grid.shader" "apps/demos/water/light.shader"
				"apps/demos/water/reef_table.shader"))))
		se_all)
	se_imported (Fset 31))
(each (# (each (# (. se_imported :insert %0)) (se-imports %0))) se_all)
(defq se_programs (filter (# (not (. se_imported :find %0))) se_files))

(assert-list-eq "every shader is made, in every language" '()
	(filter identity (map (# (if (defq said (se-made (shader-text %0))) (cat %0 " " said))) se_programs)))
(assert-list-eq "every file one imports is there" '()
	(filter (# (= (age %0) 0)) (. se_imported :tolist)))
(assert-true "one that is wrong is said to be"
	(found? (se-made "(defun main :vec4 (:vec2 frag) (return (no_such frag)))") "unknown function"))
