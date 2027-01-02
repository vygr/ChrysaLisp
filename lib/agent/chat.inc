;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A talk with a language model: a server of one is asked by the chat completions
; of the web, as most of them have it, on this machine or another, and its answer
; is heard a bit at a time as it is thought of.
;
; A talk is a list of messages, each a pmap: (:role "user" :content text), what
; is said to it; (:role "assistant" :content text [:tool_calls calls]), what it
; said; and (:role "tool" :tool_call_id id :content text), what came of a tool it
; called. All of the talk goes with every question: it remembers nothing.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/net/app.inc")
(import "service/talker/app.inc")
(import "././net/http.inc")
(import "././net/json.inc")
(import "././net/json_get.inc")
(import "./settings.inc")

;a tool it calls: the number of the call, what it is called and what it is given, JSON
(enums +chat_call 0
	(enum id name given))

;module
(env-push)

(defclass Chat-reply (chat_told) :nil
	; (Chat-reply lambda) -> reply
	;an answer as it comes: each bit of it is told, (chat_told :thought text) of what it thinks to itself and
	;(chat_told :text text) of what it says
	(def this :told chat_told :rest "" :text "" :thought "" :calls (list) :ended :nil :timings :nil :why :nil)

	(defmethod :feed (bytes)
		; (. reply :feed str) -> reply
		;so many bytes more, that may end anywhere
		(defq lines (split (cat (get :rest this) bytes " ") "\n"))
		;what is after the last end of a line is yet to end
		(def this :rest (most (last lines)))
		(each! (lambda (line)
				(if (starts-with "data:" line) (. this :event (trim (slice line (const (length "data:")) -1) (const (char-class " \r"))))))
			(list lines) 0 -2)
		this)

	(defmethod :event (text)
		; (. reply :event str)
		;one thing it says, JSON
		(unless (eql text "[DONE]") (. this :heard (json-to-tre text))))

	(defmethod :heard (event)
		; (. reply :heard event)
		;one thing it says
		(when event
			(if (defq why (pfind event :error)) (def this :why (if (pmap? why) (pfind why :message) (str why))))
			(if (defq timings (pfind event :timings)) (def this :timings timings))
			(when (nempty? (defq choices (ifn (pfind event :choices) '())))
				(defq choice (first choices) delta (ifn (pfind choice :delta) (pmap)))
				(if (defq ended (pfind choice :finish_reason)) (def this :ended ended))
				(each (lambda (key kind)
						(when (and (defq said (pfind delta key)) (nempty? said))
							(def this kind (cat (get kind this) said))
							((get :told this) kind said)))
					'(:reasoning_content :content) '(:thought :text))
				(each (const (lambda (call) (. this :call call))) (ifn (pfind delta :tool_calls) '())))))

	(defmethod :call (bit)
		; (. reply :call pmap)
		;a bit more of a tool it calls, one of several by its number
		(defq calls (get :calls this) at (ifn (pfind bit :index) 0) said (ifn (pfind bit :function) (pmap)))
		(while (<= (length calls) at) (push calls (list "" "" "")))
		(defq call (elem-get calls at))
		(each (lambda (field value) (if value (elem-set call field (cat (elem-get call field) value))))
			(list +chat_call_id +chat_call_name +chat_call_given) (list (pfind bit :id) (pfind said :name) (pfind said :arguments)))))

(defun chat-heads (url key)
	; (chat-heads url key) -> pmap
	;what says who asks, if there is a key and it may go there
	(if (and key (nempty? key) (model-key-goes? url)) (pmap :authorization (cat "Bearer " key)) (pmap)))

(defun chat-models (url &optional key)
	; (chat-models url [key]) -> :nil | (str ...)
	;the names of all a server has, :nil if there is none there or it does not say. Of a folder that a model was given out
	;in, which this machine runs itself, it is that one
	(if (model-folder url) (if (pii-fstat (cat url "/config.json")) (list (model-named url)))
		(if (defq models (pfind (ifn (json-get (cat url "/models") (chat-heads url key)) (pmap)) :data))
		(filter (const nempty?) (map (# (ifn (pfind %0 :id) "")) models)))))

(defun chat-model (url &optional key)
	; (chat-model url [key]) -> :nil | str
	;the name of what a server has, the first of them, :nil if there is no server
	(and (defq models (chat-models url key)) (nempty? models) (first models)))

(defun chat-state (url)
	; (chat-state url) -> :nil | str
	;if the model is in memory, for a server that has a /status with its weights, :nil of any other: "model loaded",
	;"model loading 42%", "model unloaded", it is loaded again by the next question, or "no server". One of this
	;machine's own says "model reading the talk 42%" too
	(defq page (unless (model-folder url) (json-get (cat (if (ends-with "/v1" url) (slice url 0 -4) url) "/status")))
		part (lambda (from &rest keys) (reduce (# (ifn (pfind %0 %1) (pmap))) keys from)))
	(cond
		((model-folder url) (talker-state))
		((not page) (ifn (chat-model url) "no server" :nil))
		((not (defq weights (pfind page :weights))) :nil)
		((pfind weights :restoring)
			;how much of them is there, by the memory it has
			(defq sizes (part page :memory_plan :model :memory) have (ifn (pfind (part page :memory_actual) :current_bytes) 0)
				all (reduce (# (+ %0 (ifn (pfind sizes %1) 0))) '(:target_weights_bytes :draft_weights_bytes :vision_weights_bytes) 0))
			(if (> all 0) (str "model loading " (min 99 (/ (* (n2i have) 100) (n2i all))) "%") "model loading"))
		((pfind weights :released) "model unloaded")
		("model loaded")))

(defun chat-ask-own (folder body chat_told)
	; (chat-ask-own folder body lambda) -> reply
	;as (chat-ask), of a model that this machine runs itself
	(defq chat_stop :nil chat_reply (Chat-reply (lambda (kind said) (if (eql (chat_told kind said) :stop) (setq chat_stop :t))))
		chat_why (talker-ask folder body (lambda (event)
			(if event (. chat_reply :heard event) (if (eql (chat_told :wait "") :stop) (setq chat_stop :t)))
			(if chat_stop :stop))))
	(and chat_why (not (get :why chat_reply)) (def chat_reply :why chat_why))
	chat_reply)

(defun chat-ask-server (url body chat_told &optional key)
	; (chat-ask-server url body lambda [key]) -> reply
	;a question put, a pmap of the model, the messages and what else there is to say, and its answer, :why in it if
	;there is none. As it comes it is told, (Chat-reply), and (chat_told :wait "") now and then till it does: if any
	;of those gives :stop it is left off there
	(ensure-net-service)
	(defq chat_out (memory-stream) chat_had 0 chat_stop :nil chat_reply :nil body (cat body))
	(pinsert body :stream :t)
	(setq chat_reply (Chat-reply (lambda (kind said) (if (eql (chat_told kind said) :stop) (setq chat_stop :t)))))
	(catch (progn
			(defq resp (http-request "POST" (cat url "/chat/completions") (pinsert (chat-heads url key) :content-type "application/json") (json-from-tre body) chat_out
					(lambda (got &ignore)
						(stream-seek chat_out chat_had +from_start)
						(while (and (< chat_had got) (defq more (read-blk chat_out (- got chat_had))))
							(setq chat_had (+ chat_had (length more)))
							(. chat_reply :feed more))
						(stream-seek chat_out 0 +from_end)
						(if (eql (chat_told :wait "") :stop) (setq chat_stop :t))
						(if chat_stop (throw "Stopped !" :nil)))))
			(cond
				;all of it was had, whatever became of the connection after
				((get :ended chat_reply))
				((not resp) (def chat_reply :why "no answer from the model's server"))
				((/= (pfind resp :status) 200)
					;what is wrong is said in one piece, and no stream of bits
					(stream-seek chat_out 0 +from_start)
					(. chat_reply :event (trim (ifn (read-blk chat_out 65536) "{}")))
					(unless (get :why chat_reply) (def chat_reply :why (cat "the model's server says " (str (pfind resp :status))))))))
		(progn
			(unless (and (get :ended chat_reply) (not chat_stop))
				(def chat_reply :why (if chat_stop "stopped" (cat "the talk broke off: " %0))))
			:t))
	chat_reply)

(defun chat-ask (url body chat_told &optional key)
	; (chat-ask url body lambda [key]) -> reply
	;a question put to a server, or to this machine's own model if url is the folder it is in
	(if (model-folder url) (chat-ask-own url body chat_told) (chat-ask-server url body chat_told key)))

;module
(export-symbols '(chat-state chat-models chat-model chat-ask))
(export-classes '(Chat-reply))
(env-pop)
