;;;;;;;;;;;;;;;;;
; HTTP/1.1 Client
;;;;;;;;;;;;;;;;;

(import "./url.inc")
(import "./tls.inc")
(import "service/net/app.inc")

;module
(env-push)

(defq +crlf "\r\n" +http_buf_size 4096
	; Private connection pool: [https:]host:port -> list of idle connections,
	; (in out) of http, (in out state) of https, lib/net/tls.inc
	+http_pool (Fmap 31))

(defun http-raw-in (conn)
	; (http-raw-in conn) -> stream
	;the stream the Net service writes to of a connection, under its TLS
	;if it is one of https
	(if (> (length conn) 2) (. (third conn) :find :rin) (first conn)))

(defun http-close (conn)
	; (http-close conn)
	(if (> (length conn) 2) (tls-close conn) (net-close-rpc conn)))

(defun http-pool-checkout (host port https)
	; (http-pool-checkout host port https) -> (conn is_pooled) | :nil
	;an idle connection to the host kept from before, else a new one. Of
	;https, kept, its handshake and the check of who the server is are not
	;done again, which is most of the time of a new one
	(defq key (cat (if https "https:" "") host ":" (str port))
		conns (. +http_pool :find key) live_conn :nil)
	(while (and conns (nempty? conns) (not live_conn))
		(defq conn (pop conns) in (http-raw-in conn))
		; An idle connection's mailbox must be empty and valid. If mail-poll
		; returns 0, the remote server has sent FIN/RST or unexpected data.
		(if (and (mail-validate (in-mbox in)) (not (mail-poll (list (in-mbox in))))
				(nand https (. (third conn) :find :closed)))
			(setq live_conn conn)
			(http-close conn)))
	(cond
		(live_conn
			;read from again, it is in use
			(in-set-state (http-raw-in live_conn) +stream_mail_state_started)
			(list live_conn :t))
		((defq new_conn (if https (tls-open host port) (net-open-rpc host port)))
			(list new_conn :nil))))

(defun http-pool-checkin (host port https conn headers)
	; (http-pool-checkin host port https conn headers)
	(defq key (cat (if https "https:" "") host ":" (str port))
		conn_hdr (to-lower (or (pfind headers :connection) "")))
	(cond
		((and conn
				(not (found? conn_hdr "close"))
				(= (in-get-state (http-raw-in conn)) +stream_mail_state_started)
				(nand https (. (third conn) :find :closed))
				(or (pfind headers :content-length)
					(found? (or (pfind headers :transfer-encoding) "") "chunked")))
			; Connection is reusable and framed properly; return to pool.
			; Marked as no longer read: an in stream let go of waits for
			; its sender to stop, and the Net service stops this one only
			; when the server or its idle time closes it, a minute. The
			; task that pooled it may end at any time, and not wait
			(in-set-state (http-raw-in conn) +stream_mail_state_aborted)
			(. +http_pool :update key (# (if %0 (push %0 conn) (list conn)))))
		(conn
			; Connection: close or unverified framing; close socket
			(http-close conn))))

(defun http-pool-clear ()
	; (http-pool-clear)
	; Close and flush all idle pooled sockets
	(. +http_pool :each (lambda (k conns) (each (const http-close) conns)))
	(. +http_pool :empty))

(defun http-read-headers (in)
	; (http-read-headers in) -> pmap
	(defq headers (pmap))
	(while (and (defq line (read-line in))
			(defq clean (trim-end line "\r"))
			(nql clean ""))
		(when (defq col_idx (find ":" clean))
			(defq k_str (to-lower (trim (slice clean 0 col_idx)))
				v_str (trim (slice clean (inc col_idx) -1))
				k_sym (sym (if (starts-with ":" k_str) k_str (cat ":" k_str))))
			(pinsert headers k_sym v_str)))
	headers)

(defun http-read-body (in &optional headers dest_stream progress)
	; (http-read-body in [headers dest_stream progress]) -> stream
	;progress, if given, is called after each block with the bytes had so
	;far and how many there are to be, :nil if the reply does not say
	(setd headers (pmap))
	(defq out (ifn dest_stream (memory-stream))
		te (or (pfind headers :transfer-encoding) "")
		cl (pfind headers :content-length) got 0)
	(cond
		; 1. Chunked Transfer Encoding
		((found? te "chunked")
			(defq running :t)
			(while running
				(defq chunk_line (read-line in))
				(ifn chunk_line
					(setq running :nil)
					; Chunk header: hex size [;ext]
					(defq hex_part (first (split (trim (trim-end chunk_line "\r")) ";"))
						chunk_size (if (nql hex_part "") (str-to-num (cat "0x" hex_part)) 0))
					(cond
						((= chunk_size 0)
							; Read trailers until empty line
							(while (and (defq trailer (read-line in))
									(nql (trim-end trailer "\r") "")))
							(setq running :nil))
						(:t (defq rem chunk_size)
							(while (> rem 0)
								(defq blk (read-blk in (min rem +http_buf_size)))
								(ifn blk
									(setq rem 0 running :nil)
									(write-blk out blk)
									(setq rem (- rem (length blk)) got (+ got (length blk)))
									(if progress (progress got :nil))))
							; Consume trailing CRLF after chunk payload
							(read-line in))))))
		; 2. Content-Length Framing
		(cl
			(defq rem (str-to-num cl) total rem)
			(while (> rem 0)
				(defq blk (read-blk in (min rem +http_buf_size)))
				(ifn blk
					(setq rem 0)
					(write-blk out blk)
					(setq rem (- rem (length blk)) got (+ got (length blk)))
					(if progress (progress got total)))))
		; 3. Connection: close (read until stream EOF)
		(:t (while (defq blk (read-blk in +http_buf_size))
				(write-blk out blk)
				(setq got (+ got (length blk)))
				(if progress (progress got :nil)))))
	(stream-flush out)
	(if dest_stream
		dest_stream
		(stream-seek out 0 +from_start) out))

(defun http-body-str (resp)
	; (http-body-str resp) -> str
	(defq body (pfind resp :body))
	(cond
		((not body) "")
		((str? body) body)
		((and (/= (stream-seek body 0 +from_start) -1) (defq parts (list)))
			(while (defq blk (read-blk body +http_buf_size))
				(push parts blk))
			(stream-seek body 0 +from_start)
			(apply (const cat) parts))
		("")))

(defun http-request (method url &optional headers body dest_stream progress)
	; (http-request method url [headers body dest_stream progress]) -> pmap | :nil
	;one request, and what it was answered. The body goes to dest_stream if
	;given, but not that of an answer that sends the request on, 3xx, which
	;is only a page to say so
	(setd headers (pmap))
	(defq u (if (str? url) (url-parse url) url)
		host (pfind u :host) port (pfind u :port)
		;https is over TLS, lib/net/tls.inc, its connections kept for the
		;next as http's are. Who the server is is checked there, (tls-why)
		;says why one was not talked to
		https (eql (pfind u :scheme) "https")
		path_query (url-path-query u) res :nil attempts 0)
	(while (and (not res) (< attempts 2))
		(++ attempts)
		(and host (> (length host) 0)
			(when (defq pooled (http-pool-checkout host port https))
				(bind '(conn from_pool) pooled)
				(defq in (first conn) out (second conn))
				; 1. Assemble Request Headers
				(defq req_lines (list
						(cat (to-upper method) " " path_query " HTTP/1.1")
						(if (and (/= port 80) (/= port 443))
							(str "Host: " host ":" port)
							(cat "Host: " host))
						"User-Agent: ChrysaLisp/1.0"
						"Accept: */*"))
				; 2. User Connection Header (defaults to keep-alive)
				(unless (pfind headers :connection)
					(push req_lines "Connection: keep-alive"))
				; 3. Append User Headers
				(each (lambda ((k v))
						(defq k_str (str k)
							k_name (if (starts-with ":" k_str) (rest k_str) k_str))
						(push req_lines (cat k_name ": " v)))
					(partition headers 2))
				; 4. Append Content-Length if body is present
				(and body (not (sym? body)) (> (length body) 0)
					(unless (pfind headers :content-length)
						(push req_lines (cat "Content-Length: " (str (length body))))))
				; 5. Send header block and body
				(write-blk out (cat (join req_lines +crlf) +crlf +crlf))
				(and body (not (sym? body)) (> (length body) 0)
					(write-blk out body))
				(stream-flush out)
				; 6. Read Status Line
				(defq status_line (read-line in))
				(while (and status_line (eql (trim-end status_line "\r") ""))
					(setq status_line (read-line in)))
				(cond
					(status_line
						(defq parts (split (trim-end status_line "\r") " ")
							proto (first parts)
							status (if (> (length parts) 1) (str-to-num (second parts)) 0)
							reason (if (> (length parts) 2) (join (slice parts 2 -1) " ") "")
							resp_headers (http-read-headers in)
							;a reply to a HEAD, and one of 1xx, 204 or 304, has no body,
							;whatever its Content-Length says, RFC 9110
							resp_body (if (or (eql (to-upper method) "HEAD") (< status 200) (= status 204) (= status 304))
								"" (if (<= 300 status 399)
									(http-read-body in resp_headers)
									;a progress that throws has had enough: the rest is not wanted, so
									;the connection is closed, and the error goes on
									(catch (http-read-body in resp_headers dest_stream progress)
										(progn (http-close conn) :nil)))))
						(setq res (pmap
								:status status :reason reason :proto proto
								:headers resp_headers :body resp_body))
						(http-pool-checkin host port https conn (pfind res :headers)))
					; If pooled connection dropped on first read, close and retry once
					(from_pool
						(http-close conn))
					(:t (http-close conn)
						(setq attempts 2))))))
	res)

;how many times an address that sends a get on is followed
(defq +http_hops 5)

(defun http-get (url &optional headers dest_stream progress)
	; (http-get url [headers dest_stream progress]) -> pmap | :nil
	;progress, if given, is called as the body comes, (http-read-body). An
	;address that has moved, 301 302 303 307 or 308, is followed to where it
	;says, +http_hops times at most, and never from https to http. The
	;headers are for the host asked, another it sends to is given none
	(defq hops 0 resp :nil)
	(while url
		(setq resp (http-request "GET" url headers :nil dest_stream progress))
		(defq from url to (and resp (find (pfind resp :status) '(301 302 303 307 308))
				(pfind (pfind resp :headers) :location)) url :nil)
		(when (and to (<= (++ hops) +http_hops))
			(defq moved (url-moved from to))
			(unless (and (starts-with "https://" (to-lower from)) (not (starts-with "https://" (to-lower moved))))
				(if (nql (pfind (url-parse from) :host) (pfind (url-parse moved) :host)) (setq headers :nil))
				(setq url moved))))
	resp)

(defun http-why (resp)
	; (http-why resp) -> :nil | str
	;why what a get gave is not the file asked for: nothing came, the
	;connection's reason, (tls-why), or its status if that is not 200. :nil
	;if it is the file
	(cond
		((not resp) (ifn (tls-why) "no connection"))
		((/= (pfind resp :status) 200) (cat (str (pfind resp :status)) " " (ifn (pfind resp :reason) "")))))

(defun http-post (url body &optional headers dest_stream)
	; (http-post url body [headers dest_stream]) -> pmap | :nil
	(http-request "POST" url headers body dest_stream))

(defun http-head (url &optional headers)
	; (http-head url [headers]) -> pmap | :nil
	(http-request "HEAD" url headers :nil :nil))

;module
(export-symbols '(http-request http-get http-post http-head
		http-read-headers http-read-body http-body-str http-pool-clear http-why))
(env-pop)
