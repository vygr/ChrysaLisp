;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a talk with a language model that this machine has itself, ./model.inc, in
; the words of ./words.inc: what is said to it laid out as it was taught a
; talk is, and what it says told as it comes, in the same events as a server
; of one sends, lib/agent/chat.inc.
;
; What it has heard it still has, so of a talk that goes on only what is new is
; gone through. It can not go back a few tokens, though, as what its linear
; attentions know is of all of them: so that is put by where a talk may be
; gone on from, after what it is told of itself and at the end of each
; question, and the longest of those that a talk begins with is had back
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././net/json.inc")
(import "./model.inc")
(import "./words.inc")
(import "././text/utf8.inc")

;module
(env-push)

(defq
	;as much as is kept on disc, the most it says to one question, how likely the next token is to be one of the less
	;likely, as the model was given out, and how much of all that is likely is thought of
	+talk_cache (* 768 1024 1024) +says_most 16384 +talk_heat 1f +talk_share 0.95f
	;how many tokens are guessed at a time, and how likely all up to one have to be for it to be heard
	+talk_guesses 7 +talk_sure 0.3f +talk_common 98304 +talk_lately 32
	;a guess costs as much as so many words by themselves. When of late it gave no more, this many are said with none, and
	;then it is tried again
	+talk_worth 1.6f +talk_again 24)

;what a talk is put by as: what was heard, and when it was last gone on from
(enums +put 0
	(enum ids when))

(defun talk-put (out &rest parts)
	;texts next to one another are one, as they are cut into tokens together
	(each (lambda (part)
			(if (and (str?? part) (nempty? out) (str?? (last out))) (push out (cat (pop out) part)) (push out part))) parts))

(defun talk-laid (body)
	; (talk-laid body) -> (head rest)
	;a question as it is asked of a server, a pmap of :messages, :tools and :reasoning_effort, laid out as the model was
	;taught: each a list of texts, a str, and of the tokens that are no text, a sym. The head is all it is told of
	;itself, the same from question to question
	(defq out (list) head :nil effort (ifn (pfind body :reasoning_effort) "high") tools (ifn (pfind body :tools) '())
		start '<|im_start|> end '<|im_end|> said (# (ifn (pfind %0 :content) "")))
	(talk-put out start (cat "system\nReasoning effort is set to " effort "."))
	(when (nempty? tools)
		(talk-put out (cat "\n\n# Tools\n\nYou may call one or more functions to assist with the user query.\n\n"
			"You are provided with function signatures within <tools></tools> XML tags:\n<tools>\n"
			(apply (const cat) (map (# (cat (json-from-tre %0 ", " ": ") "\n")) tools))
			"</tools>\n\nIf you choose to call a function, use exactly this format:\n") '<tool_call>
			"\n<function={function-name}>\n<parameter={parameter-name}>\n{parameter-value}\n</parameter>\n</function>\n" '</tool_call>))
	(talk-put out end "\n")
	(each (lambda (message)
			(defq role (pfind message :role) text (said message))
			(unless (or head (eql role "system")) (setq head out out (list)))
			(cond
				((eql role "assistant")
					(talk-put out start "assistant\n" '<think>)
					(talk-put out '</think> (trim text (const (char-class " \t\r\n"))))
					(each (lambda (call)
							(defq asked (pfind call :function) given (pfind asked :arguments))
							(talk-put out '<tool_call> (cat "\n<function=" (pfind asked :name) ">\n"
								(apply (const cat) (cat '("" "") (map (lambda ((key val)) (cat "<parameter=" (rest key) ">\n" (if (str? val) val (json-from-tre val ", " ": ")) "\n</parameter>\n"))
									(partition (if (str?? given) (json-to-tre given) (ifn given '())) 2))))
								"</function>\n") '</tool_call>))
						(ifn (pfind message :tool_calls) '()))
					(talk-put out end "\n"))
				((eql role "tool") (talk-put out start (cat "tool\n" text "\n") end "\n"))
				(:t (talk-put out start (cat role "\n" text) end "\n")))) (pfind body :messages))
	(talk-put out start "assistant\n" '<think>)
	(if (eql effort "off") (talk-put out '</think>))
	(list (ifn head '()) out))

(defun talk-split (text by)
	;what is between each of a text and the next, and before the first and after the last
	(defq from 0 out (reduce (lambda (out ((x x1) &ignore)) (push out (slice text from x)) (setq from x1) out) (substr text by) (list)))
	(push out (slice text from -1)))

(defun talk-given (text tools)
	; (talk-given str tools) -> (name json)
	;what a tool it calls is called and given, from how it was taught to say so. What is not to be a str is said as JSON
	(defq given (pmap) whole (lambda (text before after)
		;what is between two texts, :nil if it is not there
		(defq from (substr text before))
		(when (nempty? from)
			(defq rest_of (slice text (second (first (first from))) -1) to (substr rest_of after))
			(if (nempty? to) (slice rest_of 0 (first (first (first to)))) rest_of))))
	(defq name (trim (ifn (whole text "<function=" ">") "") (const (char-class " \t\r\n"))))
	(defq asked (pfind (ifn (some (# (if (eql (pfind (ifn (pfind %0 :function) (pmap)) :name) name) (pfind %0 :function))) tools) (pmap)) :parameters)
		kinds (ifn (pfind (ifn asked (pmap)) :properties) (pmap)))
	(each! (lambda (piece)
			(defq mark (find ">" piece) key (sym (cat ":" (slice piece 0 (ifn mark 0)))) val (slice piece (inc (ifn mark -1)) -1))
			(defq ends (substr val "</parameter>"))
			(if (nempty? ends) (setq val (slice val 0 (first (first (last ends))))))
			;an end of a line before it and one after are not of it
			(if (starts-with "\n" val) (setq val (rest val)))
			(if (ends-with "\n" val) (setq val (most val)))
			(defq kind (pfind (ifn (pfind kinds key) (pmap)) :type))
			(pinsert given key (if (or (not kind) (eql kind "string")) val (ifn (catch (json-to-tre val) :t) val))))
		(list (talk-split text "<parameter=")) 1)
	(list name (json-from-tre given)))

(defun talk-whole (bytes)
	; (talk-whole str) -> num
	;how much of it is whole characters: what may be the start of one at the end is not
	(defq end (length bytes) i (max 0 (- end 3)))
	(while (< i end)
		(defq c (code bytes 1 i) n (cond ((< c 0xc2) 1) ((< c 0xe0) 2) ((< c 0xf0) 3) ((< c 0xf5) 4) (1)))
		(if (> (+ i n) (length bytes)) (setq end i) (++ i)))
	end)

(defclass Talk (folder &optional kept drafter) :nil
	; (Talk path [num path]) -> talk
	;one that is talked with: a model, in the folder it was given out in, that keeps so many tokens at the most, and a small
	;one that guesses for it
	(def this :words (Words folder) :language (Language folder (ifn kept 32768) drafter) :folder folder :heard (nums)
		;the tokens of a guess it has heard, and how many of them are right so far
		:round '() :right 0
		;how many words a guess gave of late, and how many are to be said before the next
		:luck 3f :rest 0 :tried :nil :puts (fill (list) +put_most :nil) :part :nil)

	(defmethod :load (&optional said)
		; (. talk :load [lambda]) -> talk
		(. (get :language this) :load said)
		this)

	(defmethod :close ()
		; (. talk :close)
		;the memory of the GPU let go of
		(. (get :language this) :close))

	(defmethod :ids (parts)
		; (. talk :ids (str | sym ...)) -> nums
		(raise :words)
		(reduce (lambda (out part) (if (str?? part) (cat out (apply (const nums) (. words :ids part))) (push out (. words :name part)))) parts (nums)))

	(defmethod :hear (ids stop?)
		; (. talk :hear nums lambda) -> :t | :nil
		;what it has not heard of these heard, from the longest of what was put by that they begin with. :nil if it was
		;stopped
		(. this :settle)
		(raise :language :heard :puts)
		(defq begins (# (and (< (length %0) (length ids)) (<= (length %0) (length heard))
				(eql %0 (slice ids 0 (length %0))) (eql %0 (slice heard 0 (length %0))))) from 0 best :nil)
		(cond
			((begins heard) (setq from (length heard)))
			(:t (each (lambda (put) (and put (begins (first put)) (> (length (first put)) from) (setq from (length (first put)) best (!)))) puts)
				(cond
					(best (. language :put_by best :t)
						(elem-set (elem-get puts best) +put_when (pii-time)))
					(:t (. language :forget)))
				(. language :go_on (slice ids 0 from))))
		;how much of it is heard is there to be asked, (:part), as a talk from another day is a minute or more
		;it is called in the language's own :hear, which has a this and a stop? of its own
		(defq talk_it this talk_stop? stop? talk_from from talk_to (length ids))
		(def this :part 0)
		(setq from (+ from (. language :hear (slice ids from -1) (lambda ()
			(def talk_it :part (/ (* (- (get :count language) talk_from) 100) (- talk_to talk_from)))
			(talk_stop?)))))
		(def this :part :nil)
		(def this :heard (slice ids 0 from))
		(= from (length ids)))

	(defmethod :hear_head (head stop?)
		; (. talk :hear_head nums lambda) -> :t | :nil
		;what it is told of itself heard, as it was another day if it was the same then, on disc, as it is long and seldom
		;another. :nil if it was stopped
		(raise :language :folder)
		(defq what (str (hash head) " " (length head) " " (get :most language) " " (pii-fstat (cat folder "/config.json"))) from (cat '("lib/language/model.inc" "lib/language/sizes.inc" "lib/language/shaders/parts.shader") +kernel_files)
			was (cache-read (cache-file "language" what from)))
		(cond
			(was (. language :had_back head was)
				(def this :heard head)
				:t)
			((. this :hear head stop?)
				(cache-made "language" what from (lambda () (. language :kept_bytes)) +talk_cache)
				:t)))

	(defmethod :put_by ()
		; (. talk :put_by)
		;what was heard put by, over the one that was gone on from the longest ago, or has the same
		(raise :heard :puts)
		(defq slot 0 oldest (pii-time))
		(some (lambda (put)
				(cond
					((not put) (setq slot (!)) :t)
					((eql (first put) heard) (setq slot (!)) :t)
					((< (second put) oldest) (setq slot (!) oldest (second put)) :nil))) puts)
		(. (get :language this) :put_by slot :nil)
		(elem-set puts slot (list heard (pii-time))))

	(defmethod :settle ()
		; (. talk :settle) -> talk
		;what it heard of a guess that was not right taken back
		(raise :round :right :luck)
		;one that was asked for and had nothing it was sure of is a guess that gave no more than the one
		(when (get :tried this)
			(def this :luck (setq luck (+ (* luck 0.875f) (* (n2f right) 0.125f))))
			(if (< luck +talk_worth) (def this :rest +talk_again :luck (+ +talk_worth 0.25f))))
		(if (< right (length round)) (. (get :language this) :only (slice round 0 right)))
		(def this :round '() :right 0)
		this)

	(defmethod :say (id)
		; (. talk :say num) -> talk
		;the next token heard, which may be already, as the next of a guess. If not it is heard with a new guess of what is
		;after it
		(raise :language :heard :round :right)
		(push heard id)
		(cond
			((and (< right (length round)) (= id (elem-get round right))) (def this :right (inc right)))
			(:t (. this :settle)
				(defq ids (list id) rest_of (get :rest this) tried :nil)
				(if (> rest_of 0) (def this :rest (dec rest_of)))
				(and (get :drafter language) (= rest_of 0) (< (+ (get :count language) +talk_guesses) (get :most language))
					(setq tried :t ids (cat ids (. language :guess id +talk_guesses +talk_sure
						;while all that was said of late is of the words that are most used, a guess is
						(if (some! (# (< %0 +talk_common)) (list heard) :t (max 0 (- (length heard) +talk_lately)) -1) +talk_common)))))
				(. language :hear ids)
				(def this :round ids :right 1 :tried tried)))
		this)

	(defmethod :pick (heat)
		; (. talk :pick float) -> num
		;the next token, by chance as likely as it is thought to be, or the most likely if there is no heat
		;after as much of a guess as is right
		(raise :right)
		(defq likely (. (get :language this) :likely (if (> right 0) (dec right))))
		(cond
			((<= heat 0f) (second (first likely)))
			(:t (defq most (first (first likely)) all 0f shares (map (lambda ((much id)) (defq share (exp (/ (- much most) heat))) (setq all (+ all share)) share) likely)
					left (* all (/ (n2f (random 0x1000000)) 16777216f)) sum 0f kept 0)
				;no more of them than are so much of all that is likely
				(while (and (< kept (length shares)) (< sum (* all +talk_share))) (setq sum (+ sum (elem-get shares kept))) (++ kept))
				(setq left (* left (/ sum all)) kept (max kept 1))
				(second (elem-get likely (ifn (some! (lambda (share) (if (<= (setq left (- left share)) 0f) (!))) (list shares) :nil 0 kept) 0))))))

	(defmethod :ask (body talk_told)
		; (. talk :ask body lambda) -> talk
		;a question, as a server is asked it, and what comes of it told as a server would say it, (talk_told event),
		;that gives :stop to leave off. (talk_told :nil) is now and then, with nothing to say
		(raise :words :language)
		;who told it is, asked in the place it is from
		(defq who (penv) told (# (callback talk_told who %0)))
		(bind '(head rest_of) (talk-laid body))
		(defq head (. this :ids head) ids (cat head (. this :ids rest_of)) stopped :nil heat (pfind body :temperature)
			heat (if heat (n2f heat) +talk_heat) name (# (. words :name %0))
			ends (list (name '<|im_end|>) (name '<|endoftext|>)) thought_end (name '</think>) call_start (name '<tool_call>) call_end (name '</tool_call>)
			said (lambda (delta) (if (eql (told (pmap :choices (list (pmap :delta delta)))) :stop) (setq stopped :t)))
			kind (if (eql (last ids) thought_end) :content :reasoning_content) bits "" space "" call :nil calls 0 many 0 begun (pmap))
		(cond
			((> (+ (length ids) +tokens_most) (get :most language))
				(told (pmap :error (pmap :message (cat "the talk is " (str (length ids)) " tokens long, and there is room for " (str (get :most language)))))))
			(:t (defq stop? (lambda () (if (eql (told :nil) :stop) (setq stopped :t))))
				;what it is told of itself is the same for every talk, so it is put by alone too
				(and (> (length head) 0) (notany (# (and %0 (eql (first %0) head))) (get :puts this)) (. this :hear_head head stop?)
					(. this :put_by))
				(unless stopped
					(if (. this :hear ids stop?) (. this :put_by)))
				(defq began (pii-time) going (not stopped) room (- (get :most language) (length ids) 1) most_said (min room (ifn (pfind body :max_tokens) +says_most)))
				(while going
					(defq id (. this :pick heat))
					(cond
						((find id ends) (setq going :nil))
						((= id thought_end) (setq kind :content bits "" space ""))
						((= id call_start) (setq call "" space ""))
						((and call (= id call_end))
							(bind '(name given) (talk-given call (ifn (pfind body :tools) '())))
							(said (pmap :tool_calls (list (pmap :index calls :id (cat "call_" (str (random 0x7fffffff))) :function (pmap :name name :arguments given)))))
							(setq call :nil calls (inc calls)))
						(call (setq call (cat call (. words :bytes_of id))))
						(:t ;what is not the whole of a character yet waits for the rest, and space for what is after it, as
							;that at the ends is not for anyone to see
							(setq bits (cat bits (. words :bytes_of id)))
							(defq whole (talk-whole bits) text (cat space (slice bits 0 whole)) end (rbskip (const (char-class " \t\r\n")) text (length text)))
							(setq bits (slice bits whole -1) space (slice text end -1) text (slice text 0 end))
							(when (nempty? text)
								(unless (pfind begun kind) (setq text (slice text (bskip (const (char-class " \t\r\n")) text 0) -1)) (pinsert begun kind :t))
								(said (pmap kind text)))))
					(when going
						(++ many)
						(. this :say id)
						(if (or stopped (>= many most_said)) (setq going :nil))))
				(defq took (max 1 (- (pii-time) began)))
				(. this :settle)
				(told (pmap :choices (list (pmap :delta (pmap) :finish_reason (cond (stopped "stop") ((> calls 0) "tool_calls") ((>= many most_said) "length") ("stop"))))
					:timings (pmap :predicted_n many :predicted_per_second (/ (* (n2d many) +double_second) (n2d took)))))))
		this))

;module
(export-symbols '(talk-laid talk-given talk-whole))
(export-classes '(Talk))
(env-pop)
