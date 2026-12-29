;;;;;;;;;;;;
; Primitives
;;;;;;;;;;;;

;these are build in by the lisp class init function !!!
; (ffi "class/lisp/lisp_ffi" ffi 1)
; (ffi "class/lisp/lisp_lambda" lambda 1)
; (ffi "class/lisp/lisp_macro" macro 1)
; (ffi "class/lisp/lisp_quote" quote 1)
; (ffi "class/lisp/lisp_qquote" quasi-quote 1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Core Language and Control Flow
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/lisp/lisp_progn" progn 1)
; (progn [body]) -> 'form
(ffi "class/lisp/lisp_catch" catch 1)
; (catch form eform) -> 'form
(ffi "class/lisp/lisp_cond" cond 1)
; (cond [(tst body)] ...) -> 'form
(ffi "class/lisp/lisp_condn" condn 1)
; (condn [(tst body)] ...) -> 'form
(ffi "class/lisp/lisp_if" if 1)
; (if tst form [else_form ...]) -> 'form
(ffi "class/lisp/lisp_ifn" ifn 1)
; (ifn tst form [else_form ...]) -> 'form
(ffi "class/lisp/lisp_while" while 1)
; (while tst [body]) -> :nil
(ffi "class/lisp/lisp_until" until 1)
; (until tst [body]) -> tst
(ffi "class/lisp/lisp_throw" throw)
; (throw str form)
(ffi "class/lisp/lisp_bind" bind)
; (bind (sym ...) seq) -> val
(ffi "class/lisp/lisp_read" read)
; (read stream [last_char]) -> :nil | (form next_char)
(ffi "class/lisp/lisp_eval" eval)
; (eval form [env]) -> 'form
(ffi "class/lisp/lisp_eval_list" eval-list)
; (eval-list list [env]) -> list
(ffi "class/lisp/lisp_identity" identity)
; (identity [form]) -> :nil | form
(ffi "class/lisp/lisp_apply" apply)
; (apply lambda seq) -> form
(ffi "class/lisp/lisp_repl" repl)
; (repl stream name) -> form
(ffi "class/lisp/lisp_repl_info" repl-info 1)
; (repl-info) -> (name line)
(ffi "class/lisp/lisp_prin" prin)
; (prin [form] ...) -> :nil
(ffi "class/lisp/lisp_print" print)
; (print [form] ...) -> :nil
(ffi "class/lisp/lisp_prebind" prebind)
; (prebind form) -> form
(ffi "class/lisp/lisp_mcall" .)
; (. env sym [...]) -> form
(ffi "class/lisp/lisp_macroexpand" macroexpand)
; (macroexpand form) -> 'form

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Numeric and Vector Operations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/num/lisp_eq" =)
; (= num num ...) -> :t | :nil
(ffi "class/num/lisp_ne" /=)
; (/= num num ...) -> :t | :nil
(ffi "class/num/lisp_lt" <)
; (< num num ...) -> :t | :nil
(ffi "class/num/lisp_gt" >)
; (> num num ...) -> :t | :nil
(ffi "class/num/lisp_le" <=)
; (<= num num ...) -> :t | :nil
(ffi "class/num/lisp_ge" >=)
; (>= num num ...) -> :t | :nil
(ffi "class/num/lisp_add" +)
; (+ num num ...) -> num
(ffi "class/num/lisp_sub" -)
; (- num num ...) -> num
(ffi "class/num/lisp_mul" *)
; (* num num ...) -> num
(ffi "class/num/lisp_div" /)
; (/ num num ...) -> num
(ffi "class/num/lisp_mod" %)
; (% num num ...) -> num
(ffi "class/num/lisp_min" min)
; (min num num ...) -> num
(ffi "class/num/lisp_max" max)
; (max num num ...) -> num
(ffi "class/num/lisp_neg" neg)
; (neg num) -> num
(ffi "class/num/lisp_abs" abs)
; (abs num) -> num
(ffi "class/num/lisp_sqrt" sqrt)
; (sqrt num) -> num
(ffi "class/num/lisp_pow" pow)
; (pow num power) -> num
(ffi "class/num/lisp_sign" sign)
; (sign num) -> -1 | 0 | 1
(ffi "class/num/lisp_n2i" n2i)
; (n2i num) -> num
;the fastest conversion for each type, with no rounding mode. A fixed is
;shifted, so goes down, a double is truncated, so goes toward zero. They only
;differ for a negative value with a fraction. If it matters, use (floor) or
;(ceil) first.
(ffi "class/num/lisp_n2q" n2q)
; (n2q num) -> fixed
(ffi "class/num/lisp_n2d" n2d)
; (n2d num) -> double
(ffi "class/num/lisp_n2f" n2f)
; (n2f num) -> float
(ffi "class/num/lisp_random" random)
; (random num) -> num
(ffi "class/num/lisp_num" num)
; (num num) -> num
(ffi "class/num/lisp_shr" >>)
; (>> num cnt) -> num
(ffi "class/num/lisp_asr" >>>)
; (>>> num cnt) -> num
(ffi "class/num/lisp_shl" <<)
; (<< num cnt) -> num
(ffi "class/num/lisp_and" logand)
; (logand [num] ...) -> num
(ffi "class/num/lisp_or" logior)
; (logior [num] ...) -> num
(ffi "class/num/lisp_xor" logxor)
; (logxor [num] ...) -> num
(ffi "class/fixed/lisp_sin" sin)
; (sin fixed) -> fixed
(ffi "class/fixed/lisp_cos" cos)
; (cos fixed) -> fixed
(ffi "class/double/lisp_exp" exp)
; (exp double) -> double
(ffi "class/double/lisp_log" log)
; (log double) -> double
(ffi "class/double/lisp_tanh" tanh)
; (tanh double) -> double
(ffi "class/double/lisp_atan" atan)
; (atan double) -> double
(ffi "class/double/lisp_asin" asin)
; (asin double) -> double
(ffi "class/double/lisp_acos" acos)
; (acos double) -> double
(ffi "class/double/lisp_atan2" atan2)
; (atan2 y x) -> double
(ffi "class/fixed/lisp_frac" frac)
; (frac fixed) -> fixed
(ffi "class/fixed/lisp_floor" floor)
; (floor fixed) -> fixed
(ffi "class/fixed/lisp_ceil" ceil)
; (ceil fixed) -> fixed
(ffi "class/fixed/lisp_recip" recip)
; (recip fixed) -> fixed
(ffi "class/nums/lisp_abs" nums-abs)
; (nums-abs nums [nums]) -> nums
(ffi "class/nums/lisp_scale" nums-scale)
; (nums-scale nums scale [nums]) -> nums
(ffi "class/nums/lisp_add" nums-add)
; (nums-add nums nums [nums]) -> nums
(ffi "class/nums/lisp_add_scaled" nums-add-scaled)
; (nums-add-scaled nums nums scale [nums]) -> nums
(ffi "class/nums/lisp_convert" nums-convert)
; (nums-convert src dst [signed]) -> dst
(ffi "class/nums/lisp_div" nums-div)
; (nums-div nums nums [nums]) -> nums
(ffi "class/nums/lisp_mod" nums-mod)
; (nums-mod nums nums [nums]) -> nums
(ffi "class/nums/lisp_mul" nums-mul)
; (nums-mul nums nums [nums]) -> nums
(ffi "class/nums/lisp_sub" nums-sub)
; (nums-sub nums nums [nums]) -> nums
(ffi "class/nums/lisp_sum" nums-sum)
; (nums-sum nums) -> num
(ffi "class/nums/lisp_dot" nums-dot)
; (nums-dot nums nums) -> num
(ffi "class/nums/lisp_min" nums-min)
;(nums-min nums nums [nums]) -> nums
(ffi "class/nums/lisp_max" nums-max)
;(nums-max nums nums [nums]) -> nums
(ffi "class/fixeds/lisp_frac" fixeds-frac)
; (fixeds-frac fixeds [fixeds]) -> fixeds
(ffi "class/fixeds/lisp_floor" fixeds-floor)
; (fixeds-floor fixeds [fixeds]) -> fixeds
(ffi "class/fixeds/lisp_ceil" fixeds-ceil)
; (fixeds-ceil fixeds [fixeds]) -> fixeds
(ffi "class/double/lisp_quant" quant)
; (quant double tol) -> double
(ffi "class/doubles/lisp_quant" doubles-quant)
; (doubles-quant doubles tol [doubles]) -> doubles
(ffi "class/doubles/lisp_mat4x4_mul" mat4x4-mul)
; (mat4x4-mul doubles doubles [doubles]) -> doubles
(ffi "class/doubles/lisp_mat4x4_v4_mul" mat4x4-vec4-mul)
; (mat4x4-vec4-mul doubles doubles [doubles]) -> doubles
(ffi "class/doubles/lisp_mat4x4_v3_mul" mat4x4-vec3-mul)
; (mat4x4-vec3-mul doubles doubles [doubles]) -> doubles

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Sequence, Array, and List Operations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/seq/lisp_length" length)
; (length seq) -> num
(ffi "class/seq/lisp_eget" elem-get)
; (elem-get seq idx) -> elem
(ffi "class/seq/lisp_first" first)
; (first seq) -> :nil | elem
(ffi "class/seq/lisp_second" second)
; (second seq) -> :nil | elem
(ffi "class/seq/lisp_third" third)
; (third seq) -> :nil | elem
(ffi "class/seq/lisp_last" last)
; (last seq) -> :nil | elem
(ffi "class/seq/lisp_rest" rest)
; (rest seq) -> empty | seq
(ffi "class/seq/lisp_most" most)
; (most seq) -> empty | seq
(ffi "class/seq/lisp_find" find)
; (find elem seq [idx]) -> :nil | idx
(ffi "class/seq/lisp_rfind" rfind)
; (rfind elem seq [idx]) -> :nil | idx
(ffi "class/seq/lisp_slice" slice)
; (slice seq start end) -> seq
(ffi "class/seq/lisp_splice" splice)
; (splice seq1 seq2 idxs) -> seq
(ffi "class/seq/lisp_partition" partition)
; (partition seq [cnt]) -> (seq ...)
(ffi "class/seq/lisp_cat" cat)
; (cat seq ...) -> seq
(ffi "class/seq/lisp_pling" ! 1)
; (!) -> idx
(ffi "class/seq/lisp_each" each!)
; (each! lambda seqs [start end])
(ffi "class/seq/lisp_some" some!)
; (some! lambda seqs [mode start end]) -> :nil | val
(ffi "class/seq/lisp_map" map!)
; (map! lambda seqs [start end out]) -> out | (...)
(ffi "class/seq/lisp_filter" filter!)
; (filter! lambda seq [start end out]) -> out | (...)
(ffi "class/seq/lisp_reduce" reduce!)
; (reduce! lambda seqs init [start end]) -> val
(ffi "class/array/lisp_cap" cap)
; (cap len array ...) -> array
(ffi "class/array/lisp_fill" fill)
; (fill array length value) -> array
(ffi "class/array/lisp_clear" clear)
; (clear [idx] array ...) -> array
(ffi "class/array/lisp_push" push)
; (push array elem ...) -> array
(ffi "class/array/lisp_pop" pop)
; (pop array) -> elem | :nil
(ffi "class/array/lisp_eset" elem-set)
; (elem-set array idx elem) -> array
(ffi "class/list/lisp_merge" merge)
; (merge dlist slist) -> dlist
(ffi "class/list/lisp_pivot" pivot)
; (pivot lambda list start end)
(ffi "class/list/lisp_sort" sort)
; (sort list [fcmp start end]) -> list
(ffi "class/list/lisp_match" lmatch?)
; (lmatch? list list) -> :nil | :t
;an & of the second list, the pattern, matches anything
(ffi "class/list/lisp_copy" copy)
; (copy form) -> 'form
(ffi "class/pset/lisp_pfindi" pfindi)
; (pfindi props key) -> :nil | idx
(ffi "class/pmap/lisp_pfind" pfind)
; (pfind props key) -> :nil | val
(ffi "class/pmap/lisp_pinsert" pinsert)
; (pinsert props key [val] ...) -> props
(ffi "class/pmap/lisp_perase" perase)
; (perase props key [key] ...) -> props

;;;;;;;;;;;;;;;;;;;;
; String Operations
;;;;;;;;;;;;;;;;;;;;
(ffi "class/str/lisp_str" str)
; (str form) -> str
(ffi "class/str/lisp_tonum" str-to-num)
; (str-to-num str) -> num
(ffi "class/str/lisp_expand" expand)
; (expand str tab_width idx) -> str
(ffi "class/str/lisp_compress" compress)
; (compress str tab_width idx) -> str
(ffi "class/str/lisp_char" char)
; (char num [width]) -> str
(ffi "class/str/lisp_code" code)
; (code str [width idx]) -> num
(ffi "class/str/lisp_char_be" char-be)
; (char-be num [width]) -> str
(ffi "class/str/lisp_code_be" code-be)
; (code-be str [width idx]) -> num
(ffi "class/str/lisp_cmp" cmp)
; (cmp str str) -> + | 0 | -
(ffi "class/str/lisp_save" save)
; (save str path) -> str
(ffi "class/str/lisp_load" load)
; (load path) -> :nil | str
(ffi "class/str/lisp_create" str-alloc)
; (str-alloc size) -> str
(ffi "class/str/lisp_bfind" bfind)
; (bfind char cls) -> :nil | idx
(ffi "class/str/lisp_bskip" bskip)
; (bskip cls str idx) -> idx
(ffi "class/str/lisp_bskipn" bskipn)
; (bskipn cls str idx) -> idx
(ffi "class/str/lisp_rbskip" rbskip)
; (rbskip cls str idx) -> idx
(ffi "class/str/lisp_rbskipn" rbskipn)
; (rbskipn cls str idx) -> idx
(ffi "class/str/lisp_split" split)
; (split str [cls]) -> strs
(ffi "class/str/lisp_encode" hex-encode)
; (hex-encode str) -> str
(ffi "class/str/lisp_decode" hex-decode)
; (hex-decode str) -> str
(ffi "class/str/lisp_startw" starts-with)
; (starts-with str str) -> :nil | :t
(ffi "class/str/lisp_endw" ends-with)
; (ends-with str str) -> :nil | :t
(ffi "class/str/lisp_unescape" unescape)
; (unescape str) -> str
(ffi "class/str/lisp_escape" escape)
; (escape str) -> str
(ffi "class/str/lisp_upper" to-upper)
; (to-upper str) -> str
(ffi "class/str/lisp_lower" to-lower)
; (to-lower str) -> str

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Symbol and Environment Operations
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/sym/lisp_sym" sym)
; (sym str) -> sym
(ffi "class/sym/lisp_gensym" gensym)
; (gensym) -> sym
(ffi "class/hmap/lisp_defq" defq 1)
; (defq sym val [sym val] ...) -> val
(ffi "class/hmap/lisp_setq" setq 1)
; (setq sym val [sym val] ...) -> val
(ffi "class/hmap/lisp_def" def)
; (def env sym val [sym val] ...) -> val
(ffi "class/hmap/lisp_set" set)
; (set env sym val [sym val] ...) -> val
(ffi "class/hmap/lisp_get" get)
; (get sym [env]) -> :nil | val
(ffi "class/hmap/lisp_defx" def?)
; (def? sym [env]) -> :nil | val
(ffi "class/hmap/lisp_undef" undef)
; (undef env sym [sym] ...) -> env
(ffi "class/hmap/lisp_env" env)
; (env [num]) -> env
(ffi "class/hmap/lisp_penv" penv)
; (penv [env]) -> :nil | env
(ffi "class/hmap/lisp_resize" env-resize)
; (env-resize num [env]) -> env
(ffi "class/hmap/lisp_copy" env-copy)
; (env-copy env num) -> env
(ffi "class/hmap/lisp_tolist" tolist)
; (tolist env) -> ((sym val) ...)
(ffi "class/lisp/lisp_env_push" env-push)
; (env-push [env]) -> 'env
(ffi "class/lisp/lisp_env_pop" env-pop)
; (env-pop) -> 'env

;;;;;;;;;;;;;;;;;;;;;;;;;;
; Stream and I/O Operations
;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/stream/lisp_iostream" io-stream)
; (io-stream io) -> :nil | stream
(ffi "class/stream/lisp_sstream" string-stream)
; (string-stream str) -> stream
(ffi "class/stream/lisp_fstream" file-stream)
; (file-stream path [mode]) -> :nil | stream
(ffi "class/lstream/lisp_create" lisp-stream)
; (lisp-stream fill [seek write]) -> stream
;a stream read from Lisp functions, or written to one: fill gives the next
;str, :nil or "" at the end, anything else a fault; seek of (offset
;whence) gives where it is; write of (data flush) makes it a stream to
;write to. docs/ai_digest/streams.md
(ffi "class/stream/lisp_fault" stream-fault)
; (stream-fault stream) -> :nil | fault
;what a stream's fill gave that ended it of a fault, :nil at a plain end
(ffi "class/stream/lisp_readchar" read-char)
; (read-char stream [width]) -> :nil | num
(ffi "class/stream/lisp_writechar" write-char)
; (write-char stream list|num [width]) -> bytes
(ffi "class/stream/lisp_readchar_be" read-char-be)
; (read-char-be stream [width]) -> :nil | num
(ffi "class/stream/lisp_writechar_be" write-char-be)
; (write-char-be stream list|num [width]) -> bytes
(ffi "class/stream/lisp_readblk" read-blk)
; (read-blk stream bytes) -> :nil | str
(ffi "class/stream/lisp_writeblk" write-blk)
; (write-blk stream str) -> bytes
(ffi "class/stream/lisp_readline" read-line)
; (read-line stream) -> :nil | str
(ffi "class/stream/lisp_writeline" write-line)
; (write-line stream str) -> bytes
(ffi "class/stream/lisp_readavail" read-avail)
; (read-avail stream) -> :nil | str
(ffi "class/stream/lisp_avail" stream-avail)
; (stream-avail stream) -> num
(ffi "class/stream/lisp_flush" stream-flush)
; (stream-flush stream) -> stream
(ffi "class/stream/lisp_seek" stream-seek)
; (stream-seek stream offset whence) -> num
(ffi "class/stream/lisp_read_bits" read-bits)
; (read-bits stream (nums bit_pool bit_pool_size) num_bits) -> (data|-1)
(ffi "class/stream/lisp_write_bits" write-bits)
; (write-bits stream (nums bit_pool bit_pool_size) data num_bits) -> stream
(ffi "class/stream/lisp_fill_bits" fill-bits)
; (fill-bits stream (nums bit_pool bit_pool_size) data num_bits cnt) -> stream
(ffi "class/stream/lisp_copy_bits" copy-bits)
; (copy-bits wstream rstream (nums bit_pool bit_pool_size) (nums bit_pool bit_pool_size) num_bits cnt) -> wstream
(ffi "class/stream/lisp_mstream" memory-stream)
; (memory-stream) -> stream
(ffi "class/out/lisp_create" out-stream)
; (out-stream mbox) -> out_stream
(ffi "class/in/lisp_create" in-stream)
; (in-stream) -> in_stream
(ffi "class/in/lisp_next_msg" in-next-msg)
; (in-next-msg in_stream) -> msg
(ffi "class/stdio/lisp_create" create-stdio)
; (create-stdio) -> stdio
(ffi "class/stream/lisp_each" lines!)
; (lines! lambda stream [start end]) -> :nil | val

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Data Structure Constructors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/list/lisp_list" list)
; (list [elem ...]) -> list
(ffi "class/pset/lisp_pset" pset)
; (pset [key] ...) -> pset
(ffi "class/pmap/lisp_pmap" pmap)
; (pmap [key val] ...) -> pmap
(ffi "class/array/lisp_nums" nums)
; (nums [num ...]) -> nums
(ffi "class/array/lisp_fixeds" fixeds)
; (fixeds [fixed ...]) -> fixeds
(ffi "class/array/lisp_doubles" doubles)
; (doubles [double ...]) -> doubles
(ffi "class/floats/lisp_floats" floats)
; (floats [float ...]) -> floats
(ffi "class/bytes/lisp_bytes" bytes)
; (bytes [num ...]) -> bytes
(ffi "class/shorts/lisp_shorts" shorts)
; (shorts [num ...]) -> shorts
(ffi "class/ints/lisp_ints" ints)
; (ints [num ...]) -> ints
(ffi "class/array/lisp_path" path)
; (path [fixed ...]) -> path
(ffi "class/dim/lisp_dim" dim)
; (dim nums array) -> dim
(ffi "class/dim/lisp_dget" dim-get)
; (dim-get dim nums) -> elem
(ffi "class/dim/lisp_dset" dim-set)
; (dim-set dim nums elem) -> array

;;;;;;;;;;;;;;;;;;;;;;;;;;
; Generic Object Operations
;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "class/obj/lisp_hash" hash)
; (hash obj) -> num
(ffi "class/obj/lisp_type" type-of)
; (type-of obj) -> (... class)
(ffi "class/obj/lisp_fget" obj-get)
; (obj-get obj offset type) -> val
(ffi "class/obj/lisp_fset" obj-set)
; (obj-set obj offset type val) -> obj
(ffi "class/obj/lisp_wref" weak-ref)
; (weak-ref obj) -> num
(ffi "class/obj/lisp_oref" obj-ref)
; (obj-ref num) -> obj
(ffi "class/obj/lisp_eql" eql)
; (eql obj obj) -> :nil | :t
(ffi "class/obj/lisp_nql" nql)
; (nql obj obj) -> :nil | :t

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Platform Implementation Interface (PII)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "sys/pii/lisp_dirlist" pii-dirlist)
; (pii-dirlist path) -> info
(ffi "sys/pii/lisp_fstat" pii-fstat)
; (pii-fstat path) -> :nil | (mtime fsize mode)
(ffi "sys/pii/lisp_readchar" pii-read-char)
; (pii-read-char fd) -> char
(ffi "sys/pii/lisp_writechar" pii-write-char)
; (pii-write-char fd char) -> char
(ffi "sys/pii/lisp_remove" pii-remove)
; (pii-remove path) -> num
(ffi "sys/pii/lisp_time" pii-time)
; (pii-time) -> us
(ffi "sys/pii/lisp_exit" pii-exit)
; (pii-exit)
(ffi "sys/pii/lisp_spawn" pii-spawn)
; (pii-spawn args) -> pid | -1
(ffi "sys/pii/lisp_pid" pii-pid)
; (pii-pid) -> pid
(ffi "sys/pii/lisp_alive" pii-alive)
; (pii-alive pid) -> :nil | :t
(ffi "sys/pii/lisp_host" pii-host)
; (pii-host) -> str
;what the host program is, "cpu abi os"
(ffi "sys/pii/lisp_chmod" pii-chmod)
; (pii-chmod path mode) -> 0 | -1
(ffi "sys/pii/lisp_cpus" pii-cpus)
; (pii-cpus) -> num
(ffi "sys/pii/lisp_memory" pii-memory)
; (pii-memory) -> bytes

;;;;;;;;;;;;;;;;;;;;;;;;;;
; Kernel & System
;;;;;;;;;;;;;;;;;;;;;;;;;;
(ffi "sys/kernel/lisp_sysid" system-id)
; (system-id) -> nodeid
(ffi "sys/kernel/lisp_stats" kernel-stats)
; (kernel-stats [flush]) -> (task_count mem_total mem_avail max_stack idle_time mem_inuse)
;given flush, first what a task's end lets go of: the numbers and symbols
;no one holds, and the free blocks given back. mem_total less mem_avail is
;then what is held
(ffi "sys/load/lisp_path" load-path)
; (load-path) -> path
(ffi "sys/load/lisp_server" task-server)
; (task-server [folder]) -> :t | (folder ...)
;the task binds functions of the server of that folder under the load
;path first, "" for none; with none given, the folders of the node's
;servers
(ffi "sys/load/lisp_place" task-place)
; (task-place natives) -> :t | :nil
;native functions put in the task's function server and bound

;;;;;;;;;;;;;;;;;;;;
; Task Management
;;;;;;;;;;;;;;;;;;;;
(ffi "sys/task/lisp_flags" task-flags)
; (task-flags) -> flags
(ffi "sys/task/lisp_mailbox" task-mbox)
; (task-mbox) -> netid
(ffi "sys/task/lisp_count" task-count)
; (task-count bias) -> count
(ffi "sys/task/lisp_sleep" task-sleep)
; (task-sleep usec) -> :t
(ffi "sys/task/lisp_timeslice" task-slice)
; (task-slice)
(ffi "sys/task/lisp_priority" task-priority)
; (task-priority band) -> :t
;the band the task runs in, a +tk_priority, (task-band)
(ffi "sys/task/lisp_apps" task-apps?)
; (task-apps?) -> :t | :nil
;is an application task of this node ready to run

;;;;;;;;;;;;;;;;;;;;;;
; Mail & Messaging
;;;;;;;;;;;;;;;;;;;;;;
(ffi "sys/mail/lisp_netid" mail-mbox)
; (mail-mbox) -> netid
(ffi "sys/mail/lisp_declare" mail-declare)
; (mail-declare mbox name info) -> entry
;the service is there as long as the entry is held: let go of, by its
;task's end, an error that goes up through it, or (setq e :nil), and it is
;forgotten
(ffi "sys/mail/lisp_devices" mail-nodes)
; (mail-nodes) -> (str ...)
;each is the node id, then the id of the machine the node is on
(ffi "sys/mail/lisp_enquire" mail-enquire)
; (mail-enquire prefix) -> (str ...)
(ffi "sys/mail/lisp_poll" mail-poll)
; (mail-poll mboxs) -> :nil | idx
(ffi "sys/mail/lisp_validate" mail-validate)
; (mail-validate mbox) -> :t | :nil
(ffi "sys/mail/lisp_read" mail-read)
; (mail-read mbox) -> :nil | msg
(ffi "sys/mail/lisp_select" mail-select)
; (mail-select mboxs) -> idx
(ffi "sys/mail/lisp_send" mail-send)
; (mail-send mbox str)
(ffi "sys/mail/lisp_timeout" mail-timeout)
; (mail-timeout mbox usec id) -> mbox

(defq *root_env* (env)
	*module_class/lisp/root.inc* :t
	+byte_size 1 +short_size 2 +int_size 4 +long_size 8 +ptr_size 8
	+str_data 24 +mailbox_id_size 8 +node_id_size 16 +net_id_size 24
	+type_ptr 0 +type_pptr -1 +type_byte -2 +type_ubyte -3
	+type_short -4 +type_ushort -5 +type_int -6 +type_uint -7
	+type_long -8 +type_fixed -9 +type_double -10 +type_float -11
	+type_short_be -12 +type_ushort_be -13 +type_int_be -14 +type_uint_be -15
	+type_long_be -16 +type_double_be -17
	;the microseconds of a second, what (pii-time) counts in and every
	;sleep, wait and timeout is said in: (* 5 +second), (/ +second 60)
	+second 1000000
	defmacro `(,macro (n a &rest _)
		(,if (,get n (,penv)) (,throw "Macro override !, use redefmacro ? !" n))
		`(defq ,n (macro ,a ~_))))

(defmacro defun (n a &rest _)
	; (defun name ([arg ...]) body)
	(if (get n (penv))
		(throw "Function override !, use redefun ?" n)
		`(defq ,n (lambda ,a ~_))))

(defmacro redefun (n a &rest _)
	; (redefun name ([arg ...]) body)
	`(defq ,n (lambda ,a ~_)))

(defmacro redefmacro (n a &rest _)
	; (redefmacro name ([arg ...]) body)
	`(defq ,n (macro ,a ~_)))

(defmacro macrobind (%0)
	; (macrobind form) -> (prebind (macroexpand form))
	`(prebind (macroexpand ,%0)))

(defun exec (%0)
	; (exec form)
	(eval (macrobind %0)))

(defmacro const (%0)
	; (const form)
	(exec %0))

(defmacro static-q (%0)
	; (static-q form) -> 'form
	;static quoted
	(list (const quote) (macrobind %0)))

(defmacro static-qq (%0)
	; (static-qq form) -> `form
	;static quasi-quoted
	(list (const quasi-quote) (macrobind %0)))

(defmacro static-qqp (%0)
	; (static-qqp form) -> `form
	;static quasi-quoted, prebind only !
	(list (const quasi-quote) (prebind %0)))

(defmacro callback (f e &rest args)
	; (callback lambda env arg ...) -> (#eval `(#apply ,lambda '(,arg ...)) env)
	(list eval (list quasi-quote (list apply (list 'unquote f) (cat (list quote)
					(list (map! (lambda (a) (list 'unquote a)) (list args)))))) e))

;;;;;;;;;;;;;
; Debug stubs
;;;;;;;;;;;;;

;;;;;;;;;;;;;;
; Default opts
;;;;;;;;;;;;;;

(defmacro setd (&rest %0)
	; (setd sym val [sym val] ...)
	(reduce! (lambda (l (s v)) (push l s (list (const ifn) s v)))
		(list (partition %0 2)) (list (const setq))))

;;;;;;;;;;;;
; Predicates
;;;;;;;;;;;;

(defun lambda? (%0)
	; (lambda? form) -> :t | :nil
	(cond ((eql %0 (const lambda))) ((eql %0 'lambda))))

(defun macro? (%0)
	; (macro? form) -> :t | :nil
	(cond ((eql %0 (const macro))) ((eql %0 'macro))))

(defun quote? (%0)
	; (quote? form) -> :t | :nil
	(cond ((eql %0 (const quote))) ((eql %0 'quote))))

(defun quasi-quote? (%0)
	; (quasi-quote? form) -> :t | :nil
	(cond ((eql %0 (const quasi-quote))) ((eql %0 'quasi-quote))))

(defun array? (%0)
	; (array? form) -> :t | :nil
	(find :array (type-of %0)))

(defun list? (%0)
	; (list? form) -> :t | :nil
	(rfind :list (type-of %0)))

(defun list?? (%0)
	; (list?? form) -> :t | :nil
	(eql :list (pop (type-of %0))))

(defun pset? (%0)
	; (pset? form) -> :t | :nil
	(rfind :pset (type-of %0)))

(defun pmap? (%0)
	; (pmap? form) -> :t | :nil
	(rfind :pmap (type-of %0)))

(defun num? (%0)
	; (num? form) -> :t | :nil
	(find :num (type-of %0)))

(defun num?? (%0)
	; (num?? form) -> :t | :nil
	(eql :num (pop (type-of %0))))

(defun fixed? (%0)
	; (fixed? form) -> :t | :nil
	(find :fixed (type-of %0)))

(defun fixed?? (%0)
	; (fixed?? form) -> :t | :nil
	(eql :fixed (pop (type-of %0))))

(defun double? (%0)
	; (double? form) -> :t | :nil
	(find :double (type-of %0)))

(defun double?? (%0)
	; (double?? form) -> :t | :nil
	(eql :double (pop (type-of %0))))

(defun float? (%0)
	; (float? form) -> :t | :nil
	(find :float (type-of %0)))

(defun float?? (%0)
	; (float?? form) -> :t | :nil
	(eql :float (pop (type-of %0))))

(defun nums? (%0)
	; (nums? form) -> :t | :nil
	(find :nums (type-of %0)))

(defun nums?? (%0)
	; (nums?? form) -> :t | :nil
	(eql :nums (pop (type-of %0))))

(defun fixeds? (%0)
	; (fixeds? form) -> :t | :nil
	(find :fixeds (type-of %0)))

(defun fixeds?? (%0)
	; (fixeds?? form) -> :t | :nil
	(eql :fixeds (pop (type-of %0))))

(defun doubles? (%0)
	; (doubles? form) -> :t | :nil
	(find :doubles (type-of %0)))

(defun doubles?? (%0)
	; (doubles?? form) -> :t | :nil
	(eql :doubles (pop (type-of %0))))

(defun floats? (%0)
	; (floats? form) -> :t | :nil
	(find :floats (type-of %0)))

(defun floats?? (%0)
	; (floats?? form) -> :t | :nil
	(eql :floats (pop (type-of %0))))

(defun bytes? (%0)
	; (bytes? form) -> :t | :nil
	(find :bytes (type-of %0)))

(defun shorts? (%0)
	; (shorts? form) -> :t | :nil
	(find :shorts (type-of %0)))

(defun ints? (%0)
	; (ints? form) -> :t | :nil
	(find :ints (type-of %0)))

(defun func? (%0)
	; (func? form) -> :t | :nil
	(find :func (type-of %0)))

(defun str? (%0)
	; (str? form) -> :t | :nil
	(find :str (type-of %0)))

(defun str?? (%0)
	; (str?? form) -> :t | :nil
	(eql :str (pop (type-of %0))))

(defun sym? (%0)
	; (sym? form) -> :t | :nil
	(rfind :sym (type-of %0)))

(defun env? (%0)
	; (env? form) -> :t | :nil
	(find :hmap (type-of %0)))

(defun seq? (%0)
	; (seq? form) -> :t | :nil
	(find :seq (type-of %0)))

(defun lambda-func? (%0)
	; (lambda-func? form) -> :t | :nil
	(if (list?? %0) (lambda? (first %0))))

(defun macro-func? (%0)
	; (macro-func? form) -> :t | :nil
	(if (list?? %0) (macro? (first %0))))

(defun nil? (%0)
	; (nil? o) -> :t | :nil
	(eql %0 :nil))

(defun atom? (%0)
	; (atom? o) -> :t | :nil
	(cond
		((eql (defq %1 (pop (type-of %0))) :list) :nil)
		((eql %1 :sym) (eql (first %0) ":"))
		(:t)))

(defun msafe? (%0)
	; (msafe? o) -> :t | :nil
	(cond ((sym? %0)) ((atom? %0))))

(defun empty? (%0)
	; (empty? form) -> :t | :nil
	(if (seq? %0) (= (length %0) 0) :t))

(defun nempty? (%0)
	; (nempty? form) -> :t | :nil
	(if (seq? %0) (> (length %0) 0)))

;;;;;;;;;;;;;;
; Control flow
;;;;;;;;;;;;;;

(defmacro inc (%0)
	; (inc num) -> num
	(static-qq (+ ,%0 1)))

(defmacro dec (%0)
	; (dec num) -> num
	(static-qq (- ,%0 1)))

(defmacro ++ (%0 &optional i)
	; (++ num [num]) -> num
	(static-qq (setq ,%0 (+ ,%0 ,(ifn i 1)))))

(defmacro -- (%0 &optional i)
	; (-- num [num]) -> num
	(static-qq (setq ,%0 (- ,%0 ,(ifn i 1)))))

(defmacro not (%0)
	; (not form) -> :t | :nil
	(static-qq (if ,%0 :nil :t)))

(defmacro when (%0 &rest %1)
	; (when tst body) -> :nil | 'form
	(if (= (length %1) 1)
		(static-qq (if ,%0 ~%1))
		(static-qq (ifn ,%0 :nil ~%1))))

(defmacro unless (%0 &rest %1)
	; (unless tst body ...) -> :nil | 'form
	(static-qq (if ,%0 :nil ~%1)))

(defmacro or (&rest %0)
	; (or [tst] ...) -> :nil | tst
	(map! (const list) (list %0) 0 -1 (list (const cond))))

(defmacro and (&rest %0)
	; (and [tst] ...) -> :t | :nil | tst
	(map! (const list) (list %0) 0 -1 (list (const condn))))

(defmacro nor (&rest %0)
	; (nor [tst] ...) -> :t | :nil
	;(not (or ...)) as one (cond): :nil at the first test that is so, :t
	;if none is
	(push (map! (lambda (%1) (list %1 :nil)) (list %0) 0 -1 (list (const cond))) '(:t)))

(defmacro nand (&rest %0)
	; (nand [tst] ...) -> :t | :nil
	;(not (and ...)) as one (condn): :t at the first test that is not so,
	;:nil if all are
	(push (map! (lambda (%1) (list %1 :t)) (list %0) 0 -1 (list (const condn))) '(:nil :nil)))

(defmacro within (%0 lo &optional hi)
	; (within num group) -> :t | :nil
	; (within num lo hi) -> :t | :nil
	;is num one of a group of an (enums), from its _first to its _last, or
	;of its run from lo to hi, both in, (<= lo num hi): its constants,
	;whole numbers, put in as it expands, not looked up each time it runs
	(if hi
		(static-qq (<= ,(num (eval lo)) ,%0 ,(num (eval hi))))
		(static-qq (<= ,(num (eval (sym (cat lo "_first")))) ,%0 ,(num (eval (sym (cat lo "_last"))))))))

;;;;;;;;;;;;;;;;;;;;
; sort and randomise
;;;;;;;;;;;;;;;;;;;;

(defun swap (%0 %1 %2)
	; (swap list idx idx) -> list
	(if (= %1 %2) %0
		(defq _t (elem-get %0 %1))
		(elem-set (elem-set %0 %1 (elem-get %0 %2)) %2 _t)))

(defun shuffle (%0 &optional %1 %2)
	; (shuffle list [start end]) -> list
	(setd %1 0 %2 (length %0))
	(each! (lambda (x) (swap %0 (!) (random (inc (!)))))
		(list %0) %2 %1) %0)

;;;;;;;;;;;;;;;;;;
; lambda shortcuts
;;;;;;;;;;;;;;;;;;

(defmacro # (&rest body)
	; (# (< %9 %0 %3) ...) -> (lambda (%%0 %%3 %%9) (< %%9 %%0 %%3) ...)
	;the original template args are renamed for safety !
	(defq args (list) stack (list body))
	(while (defq lst (pop stack))
		(each! (lambda (%0)
				(if (list?? %0)
					(unless (find (first %0) '(# quote quasi-quote static-q static-qq static-qqp))
						(push stack %0))
					(when (and (sym? %0) (setq %0 (find %0 '(%0 %1 %2 %3 %4 %5 %6 %7 %8 %9))))
						(setq %0 (elem-get '(%%0 %%1 %%2 %%3 %%4 %%5 %%6 %%7 %%8 %%9) %0))
						(elem-set lst (!) %0)
						(merge args (list %0)))))
			(list lst)))
	(setq args (sort args))
	`(lambda ,args ~body))

;;;;;;;;;;;;
; Functional
;;;;;;;;;;;;

(defmacro for (s e &rest %2)
	; (for start end [body])
	(static-qq (each! (,'lambda () ~%2) '() ,s ,e)))

(defmacro times (c &rest %1)
	; (times num [body])
	(static-qq (each! (,'lambda () ~%1) '() 0 ,c)))

(defun slices (%0)
	; (slices list) -> ((s0 e0) (s1 e1) ...)
	(if (empty? %0) (list)
		(reduce! (# (cond
					((> %1 (last (last %0))) (push %0 (list %1 (inc %1))))
					((elem-set (last %0) 1 (inc %1)) %0)))
			(list (sort %0 (const -)))
			(list (list (first %0) (inc (first %0)))) 1)))

(defun each-mergeable (f s)
	; (each-mergeable lambda seq) -> seq
	(defq i -1)
	(while (< (++ i) (length s))
		(callback f (penv) (elem-get s i))) s)

(defmacro each (f &rest %1)
	; (each lambda seq ...)
	(static-qq (each! ,f (list ~%1))))

(defmacro reach (f &rest %1)
	; (reach lambda seq ...)
	(static-qq (each! ,f (list ~%1) -1 0)))

(defmacro map (f &rest %1)
	; (map lambda seq ...) -> list
	(static-qq (map! ,f (list ~%1))))

(defmacro rmap (f &rest %1)
	; (rmap lambda seq ...) -> list
	(static-qq (map! ,f (list ~%1) -1 0)))

(defmacro reduce (f s &optional i)
	; (reduce lambda seq [init]) -> form
	(cond
		(i (static-qq (reduce! ,f (list ,s) ,i)))
		((list?? s) (static-qq (reduce! ,f (list (defq ,(defq i (gensym)) ,s)) (first ,i) 1)))
		((static-qq (reduce! ,f (list ,s) (first ,s) 1)))))

(defmacro rreduce (f s &optional i)
	; (rreduce lambda seq [init]) -> form
	(cond
		(i (static-qq (reduce! ,f (list ,s) ,i -1 0)))
		((list?? s) (static-qq (reduce! ,f (list (defq ,(defq i (gensym)) ,s)) (last ,i) -2 0)))
		((static-qq (reduce! ,f (list ,s) (last ,s) -2 0)))))

(defmacro filter (f s)
	; (filter lambda seq) -> list
	(static-qq (filter! ,f ,s)))

(defmacro rfilter (f s)
	; (rfilter lambda seq) -> list
	(static-qq (filter! ,f ,s -1 0)))

(defmacro reverse (s)
	; (reverse seq) -> seq
	(static-qq (slice ,s -1 0)))

;;;;;;;;
; Scopes
;;;;;;;;

(defmacro let (l &rest %1)
	; (let ([(sym val) ...]) body)
	(static-qq ((lambda ,(map (const first) l) ~%1) ~(map (const second) l))))

(defmacro let* (l &rest %1)
	; (let* ([(sym val) ...]) body)
	(static-qq ((lambda () ,(reduce (lambda (l (var val)) (push l var val)) l (list defq)) ~%1))))

;;;;;;;;;;;;;;;;;;;;;
; Sequence predicates
;;;;;;;;;;;;;;;;;;;;;

(defmacro some (f &rest %1)
	; (some lambda seq ...) -> :nil | form
	(static-qq (some! ,f (list ~%1))))

(defmacro rsome (f &rest %1)
	; (rsome lambda seq ...) -> :nil | form
	(static-qq (some! ,f (list ~%1) :nil -1 0)))

(defmacro every (f &rest %1)
	; (every lambda seq ...) -> :nil | form
	(static-qq (some! ,f (list ~%1) :t)))

(defmacro notany (f &rest %1)
	; (notany lambda seq ...) -> :t | :nil
	(static-qq (not (some! ,f (list ~%1)))))

(defmacro notevery (f &rest %1)
	; (notevery lambda seq ...) -> :t | :nil
	(static-qq (not (some! ,f (list ~%1) :t))))

;;;;;;;;;;;
; Sequences
;;;;;;;;;;;

(defun elem-erase (%0 %1)
	; (elem-erase array idx) -> array
	;in Lisp till a release binds class/array/lisp_erase here, with a new
	;snapshot: the Lock service calls this, and a make, which builds that
	;native, has to have the Lock service
	(when %1
		(elem-set %0 %1 (last %0))
		(pop %0))
	%0)

(defun elem-erase2 (%0 %1)
	; (elem-erase2 array idx) -> array
	;looked up as it is called, so an image from before it still starts
	((ffi "class/array/lisp_erase2") %0 %1))

(defmacro erase (s b e)
	; (erase seq start end) -> seq
	(if (msafe? s)
		(static-qq (splice ,s ,s (nums 0 ,b ,e -1)))
		(static-qq (splice (defq ,(defq _s (gensym)) ,s) ,_s (nums 0 ,b ,e -1)))))

(defmacro insert (s p i)
	; (insert seq pos seq) -> seq
	(if (msafe? p)
		(static-qq (splice ,s ,i (nums 0 ,p 0 -1 ,p -1)))
		(static-qq (splice ,s ,i (nums 0 (defq ,(defq _p (gensym)) ,p) 0 -1 ,_p -1)))))

(defmacro replace (s b e i)
	; (replace seq start end seq) -> seq
	(static-qq (splice ,s ,i (nums 0 ,b 0 -1 ,e -1))))

(defmacro rotate (s i j k)
	; (rotate seq start mid end) -> seq
	(if (and (msafe? s) (msafe? i) (msafe? j) (msafe? k))
		(static-qq (splice ,s ,s (nums 0 ,i ,j ,k ,i ,j ,k -1)))
		(defq _s (gensym) _i  (gensym) _j (gensym) _k (gensym))
		(static-qq (splice (defq ,_s ,s) ,_s
				(nums 0 (defq ,_i ,i) (defq ,_j ,j) (defq ,_k ,k) ,_i ,_j ,_k -1)))))

(defmacro lists (n)
	; (lists n) -> ((list0) ... (listn-1))
	(static-qq (map! (const list) '() 0 ,n)))

(defun join (seqs seq &optional mode)
	; (join seqs seq [mode]) -> seq
	(setd mode 0)
	(defq out (reduce (# (push %0 %1 seq)) seqs
			(cap (inc (* 2 (length seqs))) (if (= (logand mode 1) 0) (list) (list seq)))))
	(if (= (logand mode 2) 0) (pop out))
	(if (empty? out) (slice seq 0 0) (apply (const cat) out)))

(defun unzip (seq cnt)
	; (unzip seq cnt) -> seqs
	(map (# (if (= (length %0) 0) (slice seq 0 0) (apply (const cat) %0)))
		(reduce (# (push (elem-get %0 (% (!) cnt)) %1) %0)
			(partition seq) (lists cnt))))

(defun zip (&rest seqs)
	; (zip seq ...) -> seq
	(if (= (length (defq out (map! (const cat) (map (const partition) seqs)))) 0)
		(slice (first seqs) 0 0) (apply (const cat) out)))

(defun unique (seq)
	; (unique seq) -> seq
	(cond
		((= (length seq) 0)
			(rest seq))
		((array? seq)
			(reduce! (# (if (eql %1 (last %0)) %0 (push %0 %1)))
				(list seq) (slice seq 0 1) 1))
		((apply (const cat)
				(reduce (# (if (eql %1 (last %0)) %0 (push %0 %1)))
					seq (list))))))

(defun flatten (lst)
	; (flatten list) -> list
	(defq out (list) stack (list lst 0))
	(while (defq idx (pop stack) lst (pop stack))
		(some! (# (cond
					((list?? %0) (push stack lst (inc (!)) %0 0) :nil)
					((push out %0)))) (list lst) :t idx)) out)

;;;;;;
; Case
;;;;;;

(defmacro pcase (key pkeys &rest body)
	; (pcase key symbols [(key|(key ...) body)] ...)
	(defq val :nil)
	(bind '(keys vals)
		(reduce (lambda (assoc (keys &rest body))
				(unless (list?? keys) (setq keys (list keys)))
				(setq body (pop (macrobind
							(if (= (length body) 1) body
								(list (cat '(progn) body))))))
				(each (# (and (sym? %0) (eql (first %0) "+") (setq %0 (eval %0)))
						(cond
							((eql %0 :t) (setq val body))
							((push (first assoc) %0) (push (second assoc) body))))
					keys) assoc)
			body (list (list) (list))))
	(if (some (# (find %0 keys (inc (!)))) keys)
		(throw "Multiple matching case keys !" keys))
	(if (or (eql val :nil) (not (find :nil vals)))
		(progn
			(defq pkl (eval pkeys)
				pkl (if (and (list?? pkl) (quote? (first pkl))) (second pkl) pkl)
				pl (reduce! (const pinsert) (list keys vals)
					(reduce (# (pinsert %0 %1 :nil)) pkl (pmap))))
			(if (and (atom? val) (every (const atom?) vals))
				(static-qq (ifn (pfind ,pl ,key) ,val))
				(static-qq (eval (ifn (pfind ,pl ,key) ',val)))))
		(if (every (const atom?) (push vals val))
			(static-qq (elem-get ',vals (ifn (find ,key ',keys) -2)))
			(static-qq (eval (elem-get ',vals (ifn (find ,key ',keys) -2)))))))

(defmacro case (key &rest body)
	; (case key [(key|(key ...) body)] ...)
	`(pcase ,key '() ~body))

;;;;;;;;;;;;;;;;
; Math functions
;;;;;;;;;;;;;;;;

(defq +min_long (<< -1 63) +max_long (>> -1 1) +min_int (<< -1 31) +max_int (>> -1 33))

(defun neg? (%0)
	; (neg? num) -> :t | :nil
	(< %0 0))

(defun pos? (%0)
	; (pos? num) -> :t | :nil
	(> %0 0))

(defun odd? (%0)
	; (odd? num) -> :t | :nil
	(= 1 (logand 1 %0)))

(defun even? (%0)
	; (even? num) -> :t | :nil
	(= 0 (logand 1 %0)))

(defun lognot (%0)
	; (lognot num) -> num
	(logxor %0 -1))

(defun log2 (%0)
	; (log2 num) -> num
	(when (and (/= 0 %0) (= %0 (logand %0 (neg %0))))
		(defq i 0)
		(while (/= 0 (setq %0 (>> %0 1)))
			(++ i)) i))

(defun ntz (%0)
	; (ntz num) -> num
	(defq n 64)
	(while (/= %0 0)
		(setq n (dec n) %0 (<< %0 1))) n)

(defun nto (%0)
	; (nto num) -> num
	(defq n 64 %0 (lognot %0))
	(while (/= %0 0)
		(setq n (dec n) %0 (<< %0 1))) n)

(defun nlz (%0)
	; (nlz num) -> num
	(if (= %0 0) 64
		(defq n 0)
		(while (> %0 0)
			(setq n (inc n) %0 (<< %0 1))) n))

(defun nlo (%0)
	; (nlo num) -> num
	(nlz (lognot %0)))

(defun bitcnt (n)
	; (bitcnt n) -> num bits
	(defq c 0)
	(while (/= n 0)
		(++ c)
		(setq n (logand n (dec n)))) c)

;;;;;;;;;;;;;;;;;;
; Fixed point math
;;;;;;;;;;;;;;;;;;

(defq +fp_shift 16 +fp_int_mask (<< -1 +fp_shift) +fp_frac_mask (lognot +fp_int_mask)
	+fp_2pi 6.2831879 +fp_pi 3.14159 +fp_hpi 1.5708008 +fp_rpi 0.3183136)

;;;;;;;;;;;
; Utilities
;;;;;;;;;;;

(defun reflow (words line_width &optional indent tab_width)
	; (reflow words line_width [indent tab_width]) -> lines
	(setd indent "" tab_width 4)
	(defq indent_len (length (expand indent tab_width 0))
		cnt indent_len line (list) lines (list))
	(each (lambda (word)
			(cond
				((and (> (setq cnt (+ cnt (length word) 1)) line_width) (> (length line) 0))
					(task-slice)
					(push lines (cat indent (join line " ")))
					(push (clear line) word)
					(setq cnt (+ indent_len (length word) 1)))
				(:t (push line word)))) words)
	(if (> (length line) 0)
		(push lines (cat indent (join line " "))) lines))

(defun usort (%0 &optional %1 %2 %3)
	; (usort list [fcmp start end]) -> list
	(unique (sort %0 %1 %2 %3)))

(defun export (e symbols)
	; (export env symbols)
	(each (# (def e %0 (get %0))) symbols))

(defun export-symbols (symbols)
	; (export-symbols symbols)
	(export (penv (penv)) symbols))

(defun export-classes (classes)
	; (export-classes classes)
	(export (penv (penv)) (reduce
			(# (push %0 %1 (sym (cat "*class_" %1 "*")) (sym (cat %1 "?")))) classes (list))))

(defmacro ascii-code (%0)
	; (ascii-code char) -> num
	(num (code %0)))

(defmacro ascii-char (%0)
	; (ascii-char num) -> char
	(char (eval %0)))

(defun ascii-upper (%0)
	; (ascii-upper num) -> num
	(if (<= (ascii-code "a") %0 (ascii-code "z"))
		(- %0 (const (num (- (ascii-code "a") (ascii-code "A"))))) %0))

(defun ascii-lower (%0)
	; (ascii-lower num) -> num
	(if (<= (ascii-code "A") %0 (ascii-code "Z"))
		(+ %0 (const (num (- (ascii-code "a") (ascii-code "A"))))) %0))

(defun align (num div)
	; (align num div) -> num
	(if (= (% num div) 0) num
		(+ (* (/ num div) div) div)))

(defun pad (v c &optional f)
	; (pad form width [str]) -> str
	(defq f (ifn f " ") v (str v) l (length v) c (- (max c l) l))
	(while (> c (length f)) (setq f (cat f f)))
	(cat (slice f 0 c) v))

(defun rpad (v c &optional f)
	; (rpad form width [str]) -> str
	(defq f (ifn f " ") v (str v) l (length v) c (- (max c l) l))
	(while (> c (length f)) (setq f (cat f f)))
	(cat v (slice f 0 c)))

(defun trim-start (s &optional cls)
	; (trim-start str [cls]) -> str
	(slice s (bskip (ifn cls " ") s 0) -1))

(defun trim-end (s &optional cls)
	; (trim-end str [cls]) -> str
	(slice s 0 (rbskip (ifn cls " ") s -1)))

(defun trim (s &optional cls)
	; (trim str [cls]) -> str
	;when it is all cls the end is before the start, and slice would reverse
	(defq b (bskip (setd cls " ") s 0))
	(slice s b (max b (rbskip cls s -1))))

;module, a double as text: its numbers, prebound into it as it is made,
;go with it, so no task has their names
(env-push)
(defq +dts_zero (n2d 0) +dts_one (n2d 1) +dts_ten (n2d 10) +dts_half (n2d 0.5)
	+dts_big (n2d 1000000000000) +dts_small (/ (n2d 1) (n2d 10000)))

(defun double-to-str (r &optional precision)
	; (double-to-str double [precision]) -> str
	(ifn (double?? r) (setq r (n2d r)))
	;one that is less than 0 is that of what it is without its sign, with
	;a - before it
	(defq sign "")
	(when (< r +dts_zero) (setq r (neg r) sign "-"))
	(cond
		;an infinity or a NaN has no digits to give, and is the only double
		;that less itself is not 0
		((/= (- r r) +dts_zero) "nan")
		;a 0 with its sign set, what the neg of a 0 is, is a 0, and has no
		;digit to find
		((<= r +dts_zero) "0.0")
		(:t
			(setd precision 8)
			(setq precision (min 14 (max 1 precision)))
			(defq exp 0 is_exp :nil)
			(when (or (>= r +dts_big)
					(< r +dts_small))
				(setq is_exp :t)
				(cond
					((>= r +dts_ten)
						(while (>= r +dts_ten)
							(setq r (/ r +dts_ten))
							(++ exp)))
					((< r +dts_one)
						(while (< r +dts_one)
							(setq r (* r +dts_ten))
							(-- exp)))))
			(defq int_part (n2i r)
				frac (- r (n2d int_part))
				max_scaled (pow 10 precision)
				pow10 (n2d max_scaled)
				scaled (n2i (+ (* frac pow10) +dts_half)))
			(when (>= scaled max_scaled)
				(++ int_part)
				(setq scaled 0)
				(when (and is_exp (>= int_part 10))
					(setq int_part 1)
					(++ exp)))
			(defq frac_str (pad (str scaled) precision "0")
				frac_clean (trim-end frac_str "0"))
			(if (eql frac_clean "") (setq frac_clean "0"))
			(if is_exp
				(cat sign (str int_part) "." frac_clean "e"
					(if (< exp 0) "-" "+")
					(pad (str (abs exp)) 2 "0"))
				(cat sign (str int_part) "." frac_clean)))))

(export-symbols '(double-to-str))
(env-pop)

(defun num-to-utf8 (%0)
	; (num-to-utf8 num) -> str
	(cond
		((>= %0 0x10000)
			(char (+ 0x808080f0 (>> %0 18) (logand (>> %0 4) 0x3f00)
					(logand (<< %0 10) 0x3f0000) (logand (<< %0 24) 0x3f000000)) 4))
		((>= %0 0x800)
			(char (+ 0x8080e0 (>> %0 12) (logand (<< %0 2) 0x3f00)
					(logand (<< %0 16) 0x3f0000)) 3))
		((>= %0 0x80)
			(char (+ 0x80c0 (>> %0 6) (logand (<< %0 8) 0x3f00)) 2))
		(:t (char %0))))

(defun byte-to-hex-str (%0)
	; (byte-to-hex-str num) -> str
	(hex-encode (char %0)))

(defun short-to-hex-str (%0)
	; (short-to-hex-str num) -> str
	(hex-encode (char-be %0 +short_size)))

(defun int-to-hex-str (%0)
	; (int-to-hex-str num) -> str
	(hex-encode (char-be %0 +int_size)))

(defun long-to-hex-str (%0)
	; (long-to-hex-str num) -> str
	(hex-encode (char-be %0 +long_size)))

(defun type-to-size (%0)
	; (type-to-size sym) -> num
	(case %0
		((i ui) +int_size)
		((s us) +short_size)
		((b ub) +byte_size)
		;ptr, long, double
		(+long_size)))

(defun lisp-nodes (&optional system)
	; (lisp-nodes [system]) -> nodes
	;the nodes known. With a system id, only those on that machine, and
	;with :t, only those on the same machine as this node, so those that
	;share its file system.
	(defq nodes (mail-nodes) me (cat (system-id)))
	(when system
		;a str of it, (system-id) gives a :nodeid
		(setq system (if (eql system :t) me (cat system)))
		(setq nodes (filter (# (eql (slice %0 +node_id_size -1) system)) nodes)))
	(defq nodes (map (# (slice %0 0 +node_id_size)) nodes))
	(if (or (not system) (eql system me))
		(merge nodes (list (slice (task-mbox) +mailbox_id_size -1))))
	nodes)

(defun lisp-systems ()
	; (lisp-systems) -> systems
	;the system ids of the machines known, this one first. A node not yet
	;heard from has no system id, all zero.
	(defq me (cat (system-id)))
	(reduce (# (if (or (find %1 %0) (eql %1 (const (cat (char 0 8) (char 0 8))))) %0 (push %0 %1)))
		(map (# (slice %0 +node_id_size -1)) (mail-nodes)) (list me)))

(defun max-length (%0)
	; (max-length list) -> max
	(reduce (# (max %0 (length %1))) %0 0))

(defun min-length (%0)
	; (min-length list) -> min
	(if (= (length %0) 0) 0
		(reduce (# (min %0 (length %1))) %0 +max_long)))

(defun time-in-seconds (%0)
	; (time-in-seconds time) -> str
	(str (/ %0 +second) "." (pad (% %0 +second) 6 "00000")))

(defun tenths (%0 &optional %1)
	; (tenths n [short]) -> str
	;so many tenths as a number to one place, 41.2; short, with no .0
	(defq %2 (% (abs %0) 10))
	(cat (if (< %0 0) "-" "") (str (/ (abs %0) 10))
		(if (and %1 (= %2 0)) "" (cat "." (str %2)))))

(defun time-as-clock (seconds &optional hours padded)
	; (time-as-clock seconds [hours padded]) -> str
	;a time as a clock shows it: of seconds m:ss, or h:mm:ss with hours, as
	;a player has where it is; of the minutes of a day h:mm, a clock's with
	;no seconds. Its first part is of two digits as the rest are if padded,
	;09:05, as a clock of the day has it
	(defq s (n2i seconds) top (if hours (/ s 3600) (/ s 60)))
	(cat (if padded (pad top 2 "0") (str top))
		(if hours (cat ":" (pad (% (/ s 60) 60) 2 "0")) "")
		":" (pad (% s 60) 2 "0")))

(defq *time_it* "")
(defmacro time-it (heading &rest body)
	; (time-it heading body)
	; print the time for the body
	(defq then (gensym) retval (gensym) tabs "  ")
	`(progn
		(prin *time_it* ,heading)
		(print)
		(setq *time_it* (cat *time_it* ,tabs))
		(defq ,then (pii-time) ,retval (progn ~body))
		(prin (setq *time_it* (slice *time_it* 0 (- -1 ,(length tabs))))
			,heading " " (time-in-seconds (- (pii-time) ,then)))
		(print)
		,retval))

;the totals of (time-add), by heading, each (nums us count longest), of
;the node
(defq *time_sums* (pmap))
(defun time-sum (heading us)
	; (time-sum heading us)
	;us added to the heading's total, one to how many times, and the
	;longest one time kept
	(ifn (defq total (pfind *time_sums* heading))
		(pinsert *time_sums* heading (nums us 1 us))
		(elem-set total 0 (+ (first total) us))
		(elem-set total 1 (inc (second total)))
		(elem-set total 2 (max (third total) us))))

(defmacro time-add (heading &rest body)
	; (time-add heading body) -> what the body gives
	; the time the body takes added to the heading's total, for what runs
	; too often to print each time, (time-report) prints them
	(defq then (gensym) retval (gensym))
	`(progn
		(defq ,then (pii-time) ,retval (progn ~body))
		(time-sum ,heading (- (pii-time) ,then))
		,retval))

(defun time-report ()
	; (time-report)
	;each heading of (time-add), its total, how many times and the longest
	;one time, the longest total first, then they are all forgotten
	(each (lambda ((heading total))
			(print heading " " (time-in-seconds (first total)) " " (second total)
				"x longest " (time-in-seconds (third total))))
		(sort (partition *time_sums* 2) (lambda (a b) (- (first (second b)) (first (second a))))))
	(clear *time_sums*))

;;;;;;;;;;;;;;;;;;;;;;
; string object fields
;;;;;;;;;;;;;;;;;;;;;;

(defmacro get-ubyte (obj idx)
	; (get-ubyte str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_ubyte)))

(defmacro get-ushort (obj idx)
	; (get-ushort str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_ushort)))

(defmacro get-uint (obj idx)
	; (get-uint str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_uint)))

(defmacro get-long (obj idx)
	; (get-long str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_long)))

(defmacro get-double (obj idx)
	; (get-double str idx) -> double
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_double)))

(defmacro get-float (obj idx)
	; (get-float str idx) -> float
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_float)))

(defmacro get-byte (obj idx)
	; (get-byte str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_byte)))

(defmacro get-short (obj idx)
	; (get-short str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_short)))

(defmacro get-int (obj idx)
	; (get-int str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_int)))

(defun sign-extend (v bits)
	; (sign-extend v bits) -> num
	;v, the low bits of a number of two's complement, as that number
	(if (and (> bits 0) (>= v (<< 1 (dec bits)))) (- v (<< 1 bits)) v))

(defmacro get-ushort-be (obj idx)
	; (get-ushort-be str idx) -> num
	;a short of a file's or the net's bytes, the high byte first, at any
	;place of them, not only an aligned one
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_ushort_be)))

(defmacro get-uint-be (obj idx)
	; (get-uint-be str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_uint_be)))

(defmacro get-short-be (obj idx)
	; (get-short-be str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_short_be)))

(defmacro get-int-be (obj idx)
	; (get-int-be str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_int_be)))

(defmacro get-long-be (obj idx)
	; (get-long-be str idx) -> num
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_long_be)))

(defmacro get-double-be (obj idx)
	; (get-double-be str idx) -> double
	(static-qq (obj-get ,obj (+ +str_data ,idx) +type_double_be)))

(defmacro get-str (obj idx byte_count)
	; (get-str str idx byte_count) -> str
	(static-qq (obj-get ,obj (+ +str_data ,idx) ,byte_count)))

(defun get-cstr (obj idx)
	; (get-cstr str idx) -> str
	(slice obj idx (find "\x00" obj idx)))

(defmacro set-byte (obj idx val)
	; (set-byte str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_byte ,val)))

(defmacro set-short (obj idx val)
	; (set-short str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_short ,val)))

(defmacro set-int (obj idx val)
	; (set-int str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_int ,val)))

(defmacro set-long (obj idx val)
	; (set-long str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_long ,val)))

(defmacro set-double (obj idx val)
	; (set-double str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_double ,val)))

(defmacro set-float (obj idx val)
	; (set-float str idx float) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_float ,val)))

(defmacro set-short-be (obj idx val)
	; (set-short-be str idx num) -> str
	;the high byte first, at any place
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_short_be ,val)))

(defmacro set-int-be (obj idx val)
	; (set-int-be str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_int_be ,val)))

(defmacro set-long-be (obj idx val)
	; (set-long-be str idx num) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_long_be ,val)))

(defmacro set-double-be (obj idx val)
	; (set-double-be str idx double) -> str
	(static-qq (obj-set ,obj (+ +str_data ,idx) +type_double_be ,val)))

(defmacro set-str (obj idx val)
	; (set-str str idx val) -> str
	(if (msafe? val)
		(static-qq (obj-set ,obj (+ +str_data ,idx) (length ,val) ,val))
		(static-qq (obj-set ,obj (+ +str_data ,idx)
				(length (defq ,(defq _val (gensym)) ,val)) ,_val))))

;;;;;;;;;
; Streams
;;;;;;;;;

(defun read-form (text)
	; (read-form str) -> :nil | form
	;the first form of a text, :nil if it is not one, a bracket short say
	(defq out :nil)
	(catch (setq out (first (read (string-stream text)))) :t)
	out)

(defun age (%0)
	; (age path) -> 0 | time seconds
	(if (setq %0 (pii-fstat %0)) (first %0) 0))

(defun load-stream (%0)
	; (load-stream path) -> :nil | stream
	(if (defq %0 (load %0)) (string-stream %0)))

(defun path-to-file ()
	; (path-to-file) -> path
	;the path to this file
	(slice (first (repl-info)) 0 (rfind "/" (first (repl-info)))))

(defun path-to-relative (target &optional current)
	; (path-to-relative target [current]) -> path
	;transform an absolute filename to a relative one
	(defq t_parts (split target "/")
		c_parts (split (ifn current (first (repl-info))) "/")
		i (or (some (# (if (nql %0 %1) (!))) t_parts c_parts)
			(min (length t_parts) (length c_parts)))
		current (join (cat
				(slice (static-q (const (map! (lambda () ".") '() 0 32)))
					0 (- (length c_parts) i))
				(slice t_parts i -1)) "/"))
	(if (> (length current) (length target)) target current))

(defun path-to-absolute (target &optional current)
	; (path-to-absolute target [current]) -> path
	;transform a relative filename to an absolute one
	(cond
		((starts-with "." target)
			(defq c_parts (split (ifn current (first (repl-info))) "/")
				p_parts (split target "/") i (rfind "." p_parts))
			(if (> i (length c_parts)) (throw "No relative path !" target))
			(join (cat (slice c_parts 0 (- -1 i)) (slice p_parts i -1)) "/"))
		(target)))

(defun dir-list (path)
	; (dir-list path) -> (names kinds)
	;what is in a folder, each name and what the host says it is, "f" a
	;file, "d" a folder, "l" a link to a file, as two lists. Not "." nor "..",
	;nor a link to a folder, nor what is none of them. Nothing for a folder
	;that is not there
	(unzip (split (ifn (pii-dirlist path) "") ",") 2))

(defun path-name (path)
	; (path-name path) -> str
	;the name of a file, the path less its folders, apps/x/y.wav -> y.wav
	(if (defq i (rfind "/" path)) (slice path i -1) path))

(defun path-dir (path)
	; (path-dir path) -> str
	;the folders of a path, apps/x/y.wav -> apps/x, "" if it has none
	(if (defq i (rfind "/" path)) (slice path 0 (dec i)) ""))

(defun path-ext (path)
	; (path-ext path) -> str
	;the extension of a file's name, with its dot, y.wav -> .wav, "" if it
	;has none. A dot it starts with is not one, .gitignore has none
	(defq name (path-name path))
	(if (and (defq i (rfind "." name)) (> i 1)) (slice name (dec i) -1) ""))

(defun path-stem (path)
	; (path-stem path) -> str
	;the name of a file less its extension, apps/x/y.wav -> y
	(defq name (path-name path))
	(slice name 0 (- (length name) (length (path-ext name)))))

(defun clamp (x lo hi)
	; (clamp x lo hi) -> x
	;x, no lower than lo and no higher than hi
	(max lo (min hi x)))

(defun import (module &optional dst_env)
	; (import path [env])
	(if (= (age (setq module (path-to-absolute module))) 0)
		(throw "No such file !" module))
	;does the import already exist ?
	(defq dst_env (ifn dst_env (penv))
		import_sym (sym (cat "*module_" module "*")))
	(unless (get import_sym dst_env)
		;if not existing import it here
		(def dst_env import_sym :t)
		(callback (const repl) dst_env (file-stream module) module)))

(defmacro import-cmd (file)
	; (import-cmd path)
	;what a pipe starts a command with, lib/task/pipe.inc, the import of
	;its file. If the load throws, the task has no main, and would go with
	;the pipe still waiting to hear it was up. So it is caught, here, in
	;the command's own task, which then takes its stdio from the pipe as
	;its main would have, says what went wrong on its stderr, and goes
	;
	;The stdio is held, in a name, till the task goes. Not held, it was let
	;go of the moment it had been looked at, before a word was written: its
	;streams said they were stopping, and what was then written came after
	;that. A pipe on another node had now and then closed by then, on both
	;stopping, and the error was lost: once in a hundred or two
	(static-qq (catch (import ,file)
			(progn (when (defq *cmd_stdio* (create-stdio))
					(write-line (io-stream 'stderr) %0)
					(stream-flush (io-stream 'stderr)))
				:t))))

(defun import-from (module &optional symbols classes)
	; (import-from module [symbols classes])
	(if (= (age (setq module (path-to-absolute module))) 0)
		(throw "No such file !" module))
	(setd symbols '() classes '())
	;import it here, we will discard it on exit
	(repl (file-stream module) module)
	;export only what was requested
	(export-symbols symbols)
	(export-classes classes))

(defmacro read-ubyte (s)
	; (read-ubyte stream) -> num
	(static-qq (read-char ,s)))

(defmacro read-ushort (s)
	; (read-ushort stream) -> num
	(static-qq (read-char ,s ,(num (neg +short_size)))))

(defmacro read-uint (s)
	; (read-uint stream) -> num
	(static-qq (read-char ,s ,(num (neg +int_size)))))

(defmacro read-byte (s)
	; (read-byte stream) -> num
	(static-qq (read-char ,s +byte_size)))

(defmacro read-short (s)
	; (read-short stream) -> num
	(static-qq (read-char ,s +short_size)))

(defmacro read-int (s)
	; (read-int stream) -> num
	(static-qq (read-char ,s +int_size)))

(defmacro read-long (s)
	; (read-long stream) -> num
	(static-qq (read-char ,s +long_size)))

(defmacro read-ushort-be (s)
	; (read-ushort-be stream) -> num
	;the high byte first
	(static-qq (read-char-be ,s ,(num (neg +short_size)))))

(defmacro read-uint-be (s)
	; (read-uint-be stream) -> num
	(static-qq (read-char-be ,s ,(num (neg +int_size)))))

(defmacro read-short-be (s)
	; (read-short-be stream) -> num
	(static-qq (read-char-be ,s +short_size)))

(defmacro read-int-be (s)
	; (read-int-be stream) -> num
	(static-qq (read-char-be ,s +int_size)))

(defmacro read-long-be (s)
	; (read-long-be stream) -> num
	(static-qq (read-char-be ,s +long_size)))

(defmacro write-byte (s n)
	; (write-byte stream list|num) -> bytes
	(static-qq (write-char ,s ,n +byte_size)))

(defmacro write-short (s n)
	; (write-short stream list|num) -> bytes
	(static-qq (write-char ,s ,n +short_size)))

(defmacro write-int (s n)
	; (write-int stream list|num) -> bytes
	(static-qq (write-char ,s ,n +int_size)))

(defmacro write-long (s n)
	; (write-long stream list|num) -> bytes
	(static-qq (write-char ,s ,n +long_size)))

(defmacro write-short-be (s n)
	; (write-short-be stream list|num) -> bytes
	;the high byte first
	(static-qq (write-char-be ,s ,n +short_size)))

(defmacro write-int-be (s n)
	; (write-int-be stream list|num) -> bytes
	(static-qq (write-char-be ,s ,n +int_size)))

(defmacro write-long-be (s n)
	; (write-long-be stream list|num) -> bytes
	(static-qq (write-char-be ,s ,n +long_size)))

;;;;;;;;;;;;;;;;;;;;;;;;;
; Compilation environment
;;;;;;;;;;;;;;;;;;;;;;;;;

;compilation options
;build_validate, :nil the normal build, every binding's checks, :t a
;validate build, with more checks as it runs
;build_vp, a build's VP stage, the folder each source file's bundle of the
;VP of its functions is kept in, obj/vp/ or obj/vp_validate/, see
;lib/asm/asm.inc, and
;build_entries the functions' VP as (vp-compile) gathers it
(defq *build_validate* :nil *build_emit* :nil *build_verb* 0 *build_vp* :nil *build_entries* :nil)

;where the source of what is built lies: the top folders of the tree that
;hold its .vp files and the .inc files they include, and the only ones the
;make, the source info of lib/files/info.inc and the reference documents
;look in for them, (files-all-source) of lib/files/files.inc. What an app
;keeps or fetches, cache/ and downloads/, media, documents and tests are
;never listed for source, whatever they come to hold. A new top folder of
;source is named here
(defq +source_roots ''("./apps" "./class" "./gui" "./lib" "./service" "./sys"))

(defun within-compile-env (_f)
	; (within-compile-env lambda)
	(defq *compile_env* (env-resize 1999))
	(defmacro defcvar (&rest b) (static-qq (def *compile_env* ~b)))
	(defmacro deffvar (&rest b) (static-qq (def *func_env* ~b)))
	(defun include (module) (import module *compile_env*))
	(catch (progn (setq _f (_f)) (undef (env) '*func_env* '*compile_env*) _f)
		(progn (undef (penv) '*func_env* '*compile_env*) :nil)))

(defun vp-compile (file)
	; (vp-compile file) -> ((name code) ...)
	;within a compile env, the VP of the functions of a source file, an
	;entry each, as a bundle has them. Nothing is translated or saved: what
	;is done with them, and where it is kept, is the caller's
	(def *compile_env* '*build_entries* (list))
	(include file)
	(get '*build_entries* *compile_env*))

;;;;;;;;;;;;;;;;;;;;;;;;
; Boot extension imports
;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/chars.inc")
(import "lib/class/struct.inc")
(import "lib/class/class.inc")
(import "lib/collections/collections.inc")
(import "lib/text/searching.inc")
(import "lib/math/bignum.inc")
;module, a double from text: its numbers, prebound into it as it is
;made, go with it
(env-push)
(defq +std_zero (n2d 0) +std_one (n2d 1) +std_ten (n2d 10) +std_e300 (pow (n2d 10) (n2d 300)))

(defun str-to-double (%0)
	; (str-to-double str) -> double
	;the nearest double to a number in decimal, 1.5, -2.5e-3, 9.97231e-09, a
	;tie to the even one. Its digits are a whole number m, and where the
	;point is and the e a power of 10. An m of up to 2^53 and a power of up
	;to 22 is one multiply or divide of two exact doubles, so the nearest.
	;Any other is worked out near enough, then put right a bit at a time,
	;m times the power checked against the halfway to the next double up
	;and down as whole numbers
	(defq digits (list) e 0 ex 0 in_frac :nil in_exp :nil exp_neg :nil)
	(each (# (cond
			((eql %0 "-") (if in_exp (setq exp_neg :t)))
			((eql %0 ".") (setq in_frac :t))
			((find %0 "eE") (setq in_exp :t))
			((defq d (find %0 "0123456789"))
				(cond
					(in_exp (setq ex (min 99999 (+ (* ex 10) d))))
					(:t (if in_frac (setq e (dec e)))
						(if (or (nempty? digits) (/= d 0)) (push digits d))))))) %0)
	(setq e (+ e (if exp_neg (neg ex) ex)))
	(while (and (nempty? digits) (= (last digits) 0)) (pop digits) (setq e (inc e)))
	(defq n (length digits) word (str-alloc 8)
		m (reduce! (# (+ (* %0 10) %1)) (list digits) 0 0 (min n 18))
		r (cond
			((= n 0) +std_zero)
			((> (+ n e) 310) (get-double (set-long word 0 0x7ff0000000000000) 0))
			((< (+ n e) -325) +std_zero)
			((and (<= n 16) (<= m 0x20000000000000) (<= -22 e 22))
				(defq p +std_one)
				(times (abs e) (setq p (* p +std_ten)))
				(if (< e 0) (/ (n2d m) p) (* (n2d m) p)))
			(:t ;near enough, from the first 18 digits, a power below -300 in
				;two, so neither is out of range
				(defq e18 (+ e (max 0 (- n 18))) z (n2d m))
				(if (< e18 -300)
					(setq z (/ (* z (pow +std_ten (n2d (+ e18 300))))
						+std_e300))
					(setq z (* z (pow +std_ten (n2d e18)))))
				;m and the power of 10 as whole numbers, lib/math/bignum.inc, m on
				;the left if the power is up, the power on the right if down, each
				;against a halfway point, a whole number times 2 to a power
				(defq big (reduce (# (bn-add (bn-mul %0 (bn-from-num 10)) (bn-from-num %1)))
						digits (bn-from-num 0))
					left (if (< e 0) big (bn-mul big (bn-pow10 e)))
					right (if (< e 0) (bn-pow10 (neg e)) (bn-from-num 1))
					b (get-long (set-double word 0 z) 0) running :t)
				(if (>= b 0x7ff0000000000000) (setq b 0x7fefffffffffffff))
				(while running
					(defq ef (>> b 52) f (logand b 0xfffffffffffff)
						fm (if (= ef 0) f (logior f 0x10000000000000))
						k (if (= ef 0) -1074 (- ef 1075))
						c (bn-cmp-shl left (bn-mul right (bn-from-num (inc (* fm 2)))) (dec k)))
					(cond
						((>= ef 2047) (setq running :nil))
						((or (> c 0) (and (= c 0) (/= (logand fm 1) 0))) (setq b (inc b)))
						((= b 0) (setq running :nil))
						((defq c (if (and (= f 0) (> ef 1))
									(bn-cmp-shl left (bn-mul right (bn-from-num (dec (* fm 4)))) (- k 2))
									(bn-cmp-shl left (bn-mul right (bn-from-num (dec (* fm 2)))) (dec k))))
							(if (or (< c 0) (and (= c 0) (/= (logand fm 1) 0)))
								(setq b (dec b))
								(setq running :nil)))))
				(get-double (set-long word 0 b) 0))))
	(if (eql (first %0) "-") (neg r) r))

(export-symbols '(str-to-double))
(env-pop)

(import "sys/lisp.inc")
(import "././lisp.inc")
(import "lib/task/options.inc")
(import "lib/text/syntax.inc")
;the files of a tree, a pipe of commands, and a farm of jobs, used by most
;commands and many apps, so held once in a node for all its tasks
(import "lib/files/files.inc")
(import "lib/task/pipe.inc")
(import "lib/task/cmd.inc")

;useful frequency trackers
;; (defq *freq_map* (Fmap 101))

;; (defun freq-update (k)
;;	(. *freq_map* :update k (# (if %0 (inc %0) 1))) k)

;; (defun freq-print ()
;;	(defq freq (list))
;;	(. *freq_map* :each (lambda (k v) (push freq (list k v))))
;;	(each (lambda ((k v)) (print k " -> " v))
;;		(reverse (sort freq (# (- (second %0) (second %1)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Boot environment, now loaded
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the boot environment is one bucket while it loads, each symbol found at
;its slot. But it is the end of every search, and a symbol that is not bound
;at all, as the first of most lists the reader expands and binds is not, was
;a scan of all of it, every time. So now it is spread over buckets, a symbol
;that is not here costs a look at one short bucket.
(env-resize 509)
