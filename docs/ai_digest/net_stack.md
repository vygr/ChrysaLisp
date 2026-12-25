# The ChrysaLisp Network Stack: URL, JSON, HTTP/1.1 and HTTPS

This document provides a comprehensive technical overview of the modern network
stack and data interchange libraries located in `lib/net/`, the TLS 1.3 and
1.2 client that HTTPS runs over and the cryptography under it in `lib/crypto/`,
together with the `cmd/nettest.lisp` and `cmd/curl.lisp` command-line utilities.

The network stack bridges ChrysaLisp's message-based distributed actor
architecture with standard Internet protocols. Built entirely in idiomatic
ChrysaLisp, these libraries adhere strictly to the system's core design tenets:
vectorized string manipulation via atomic `splice`, iterative and stack-based
parsing to honor bounded thread stacks, zero-copy stream processing, and deep
integration with native Virtual Processor (VP) assembly primitives.

## 1. Architectural Overview & Design Philosophy

Traditional Lisp network implementations often rely on recursive-descent parsers
and character-by-character string accumulation. In ChrysaLisp, such patterns are
expressly avoided:

1. **Vectorized String Manipulation:** String transformations (such as percent-
   encoding, URL decoding, and JSON string escaping) avoid repeated memory
   allocation. Instead, they pre-classify character ranges using `char-class`
   tables (`bskip`, `rbskip`, `bfind`), compute coordinate spans into an integer
   vector (`nums`), and execute the transformation in a single atomic pass
   using the native `splice` primitive.

2. **Stack-Based, Non-Recursive Parsers:** ChrysaLisp tasks operate with small,
   fixed stack limits optimized for cooperative scheduling. Both the JSON parser
   (`json-parse`) and serializer (`json-stringify`) use explicit Lisp heap stacks
   to manage nested arrays and objects, eliminating the danger of call-stack
   overflows on deeply nested structures.

3. **Native VP Engine Integration:** Rather than implementing character escape
   decoding entirely in interpreted Lisp, the JSON reader scans raw escape
   boundaries and delegates decoding directly to the native `(:str :unescape)`
   VP method. This provides native C-speed parsing for Unicode code points
   (`\uXXXX`), 4-byte UTF-16 surrogate pairs (e.g., emojis), and standard control
   escapes (`\b`, `\f`, `\n`, `\r`, `\t`, `\"`, `\\`, `\/`).

4. **Stream-Centric I/O:** HTTP requests and responses operate over ChrysaLisp
   `stream` abstractions (`in-stream`, `out-stream`, `memory-stream`, `fstream`).
   Response payloads can stream directly into memory or destination file streams
   on disk with constant memory overhead.

5. **Secure Transport is Just Another Stream Pair:** An `https://` request is
   the same request over a different `(in out)` pair. `tls-open` gives two
   `lisp-stream`s that seal and open TLS records underneath, so the HTTP code
   above them reads lines and blocks exactly as it does over a plain socket.

## 2. The URL Codec (`lib/net/url.inc`)

The URL library implements RFC 3986 URI parsing, query parameter manipulation,
and high-speed percent-encoding/decoding.

### 2.1. Vectorized Percent-Encoding (`url-encode`)

The encoder uses a 769-byte precomputed lookup table (`+url_rep_table`) where
byte 0 contains `"+"` and bytes 1..768 contain the pre-rendered tokens `"%00"`
through `"%FF"`.

```vdu
(defq +url_unreserved (char-class "A-Za-z0-9_.~-")
	+cls_pct (char-class "%") +cls_pct_plus (char-class "%+"))

(defq +url_rep_table (cat "+" (apply (const cat)
	(map! (# (cat "%" (hex-encode (char (!))))) '() 0 256))))
```

* **Fast-Path Verification:** Before allocating index buffers, `(rbskip
  +url_unreserved s -1)` scans the input. If all characters are unreserved,
  the input string is returned immediately without copying.

* **Atomic Splicing:** When escaping is required, an index vector (`idxs`) is
  populated with source spans from the input string interleaved with target
  slices into `+url_rep_table`. A single `(splice s +url_rep_table idxs)` call
  assembles the encoded result.

* **Query Flag:** When `query_flag` is `:t`, spaces are encoded as `"+"` (offset
  `0..1` of `+url_rep_table`) rather than `"%20"`.

### 2.2. Vectorized Percent-Decoding (`url-decode`)

Decoding mirrors this technique against a precomputed 256-byte table containing
all single byte values (`+all_chars`):

* Fast-path scanning via `(rbskipn cls s -1)`.

* Direct 2-byte hex decoding using the native `hex-decode` primitive for `"%XX"`
  sequences.

* Conversion of `"+"` to space when `query_flag` is active.

### 2.3. Query String Handling

* **`url-query-parse (q_str)`**: Parses key-value pairs separated by `"&"` into
  a persistent hash map (`pmap`). Keys are automatically converted to keyword
  symbols (e.g., `"foo=bar"` becomes `:foo "bar"`). Keys and values are fully
  percent-decoded.

* **`url-query-format (q)`**: Formats a `pmap`, `Fmap`, `Lmap`, or association
  list into a valid `application/x-www-form-urlencoded` query string. Keyword
  colons are stripped before encoding.

### 2.4. URL Decomposition and Assembly

* **`url-parse (url_str)`**: Parses a URL string into a normalized `pmap`
  containing:

  * `:scheme`: Lowercase scheme (e.g., `"http"`, `"https"`, `"gemini"`).

  * `:user`: Decoded user authentication credentials.

  * `:host`: Hostname or IPv6 address literal (brackets stripped).

  * `:port`: Integer port number (defaults to `(url-scheme-port scheme)` if omitted).

  * `:path`: Hierarchical path (defaults to `"/"`).

  * `:query`: Raw query string.

  * `:params`: Pre-parsed `pmap` of query parameters.

  * `:fragment`: Anchor fragment without `"#"` prefix.

* **`url-format (u)`**: Reconstructs a canonical URL string from a parsed map,
  correctly quoting IPv6 host literals (`[::1]`) and omitting default ports.

* **`url-path-query (u)`**: Returns the path and query formatted for HTTP
  request lines (e.g., `"/api/v1/query?msg=hello"`).

## 3. The JSON Interchange Engine (`lib/net/json.inc`)

The JSON module provides high-performance serialization and deserialization
between JSON text and native ChrysaLisp data structures.

### 3.1. Type Mapping

* **Object (`{...}`):** Persistent hash map (`pmap`) with keyword keys (`:key`).

* **Array (`[...]`):** Sequence `list`.

* **String (`"..."`):** ChrysaLisp string (`str`).

* **Integer (`42`):** Integer (`num`).

* **Decimal (`3.14`):** 48.16 Fixed-point number (`fixed`).

* **Exponent (`1e-4`):** IEEE 64-bit double float (`double`).

* **Boolean (`true`/`false`):** `:t` / `:nil`.

* **Null (`null`):** `:nil`.

### 3.2. Streaming Parser (`json-parse`)

The parser processes an input string or open `stream`:

1. **Stack-Based Context:** An explicit `stack` list maintains open containers
   (`:object` and `:array`). Each frame tracks the container type, the
   accumulated collection, the expected next state (e.g., `:expect_colon`,
   `:expect_comma_or_end`), and the pending object key.

2. **Native Escape Delegation:** In `json-read-string`, the stream scans
   characters up to the closing quote (`"\q"`). When escape sequences (`"\\"`)
   are detected, the escape sequence is preserved in the intermediate stream
   buffer. Once closed, the accumulated string is dispatched in a single call to
   the native VP method:

```vdu
(unescape (str ss))
```

   Because `(:str :unescape)` natively implements hex parsing and UTF-8 encoding
   for `\uXXXX` (including 4-byte surrogate pairs `\uD800..\uDBFF\uDC00..\uDFFF`
   and standard `\b`, `\f`, `\n`, `\r`, `\t`, `\q`, `\\`), unescaping happens
   at bare-metal speed without creating temporary Lisp objects for every
   character.

3. **Number Recognition:** Numbers are scanned into a local buffer. Integers and
   fixed-point numbers resolve via `str-to-num`, while numbers containing `"e"`
   or `"E"` resolve via `str-to-double`.

### 3.3. Iterative Serializer (`json-stringify`)

`json-stringify` serializes any ChrysaLisp data structure into compact JSON
without recursion:

* **Container Traversal:** An explicit stack walks nested `pmap` and `list`
  structures. At each node, items are partitioned, converted to key/value pairs,
  and joined with commas.

* **Scalar Serialization:**

  * Floats use `double-to-str` to produce standards-compliant decimal strings.

  * Fixed-point numbers and integers convert directly via `str`.

  * `:nil` and `:t` map to `"null"` and `"true"`.

  * Strings are processed through `json-escape-str`, which uses `(escape s)` and
    `splice` to escape quotes and control characters.

* **Tree Shims:** Convenience functions `json-to-tre` and `json-from-tre` provide
  symmetric conversion interfaces for tree-processing pipelines.

## 4. The HTTP/1.1 Client (`lib/net/http.inc`)

The HTTP client provides a robust, connection-pooled HTTP/1.1 implementation
built on top of ChrysaLisp's network daemon (`service/net/app.inc`).

### 4.1. Network Daemon Integration

ChrysaLisp isolates raw TCP socket management within the Net service.
`lib/net/http.inc` interacts with this service through message-based Remote
Procedure Calls (RPC):

```image
docs/diagrams/http_client.cwb
```

* `(net-service)` finds the mailbox of the running service with `(mail-first "@Net")`.

* `(net-open-rpc host port)` establishes a TCP connection, returning a pair of
  connected streams: `(client_in client_out)`.

* `(net-close-rpc conn)` terminates the connection and releases socket resources.

### 4.2. Connection Pooling (`+http_pool`)

To eliminate TCP handshake latency on repeated requests, `http.inc` maintains a
private connection pool (`+http_pool`), keyed `[https:]host:port`. Plain HTTP
and HTTPS alike are kept, so a reused HTTPS connection is not handshaken and
the server is not checked again, see section 5.

1. **Checkout (`http-pool-checkout`):**

   * Retrieves idle sockets keyed by `"host:port"` or `"https:host:port"`.

   * Validates socket liveness using `(mail-validate (in-mbox in))`.

   * Polls for unexpected incoming data or remote closures via
     `(mail-poll (list (in-mbox in)))`. If the server sent a FIN or RST packet
     while idle, the stale connection is discarded and closed immediately.

   * If no valid pooled connection exists, a new one is opened via
     `net-open-rpc`, or by `tls-open` for https.

2. **Checkin (`http-pool-checkin`):**

   * Inspects the response's `Connection` header and transport framing.

   * If the server specified `Connection: close` or if transport framing could
     not be verified, the socket is closed via `net-close-rpc`.

   * If the stream is active and properly framed (via `Content-Length` or
     `chunked` transfer encoding), the connection is returned to the pool for
     subsequent requests.

3. **Automatic Stale-Socket Retry:**

   * If a reused connection drops on the initial read (server closed the
     keep-alive socket race), `http-request` detects `from_pool`, closes the
     broken connection, and transparently retries the request once on a fresh
     connection.

4. **Pool Teardown (`http-pool-clear`):**

   * Closes and flushes all idle sockets in the pool.

### 4.3. Transport Framing & Body Handling (`http-read-body`)

The client automatically detects and handles all standard HTTP/1.1 payload
framing mechanisms:

1. **Chunked Transfer Encoding:**

   * Reads chunk size lines in hexadecimal.

   * Strips optional chunk extensions (e.g., `1a0;ext=val`).

   * Streams chunk payloads in `+http_buf_size` (4096-byte) blocks.

   * Consumes terminating CRLFs and trailers until the zero-length chunk.

2. **Content-Length Framing:**

   * Reads exactly the specified number of bytes, preventing hangs on keep-alive
     connections.

3. **Connection Close Framing:**

   * Reads until stream EOF when no explicit length or chunking is declared.

4. **Zero-Copy Disk Streaming (`dest_stream`):**

   * By default, response bodies accumulate in a `memory-stream`.

   * Callers can optionally pass an open destination stream (such as an
     `fstream` targeting a file on disk). The payload is written directly to the
     destination without buffering the complete response in RAM.

### 4.4. The HTTP Request API

```vdu
(http-get url [headers dest_stream])
(http-post url body [headers dest_stream])
(http-head url [headers])
(http-request method url [headers body dest_stream])
```

Responses are returned as a persistent hash map (`pmap`):

```vdu
(pmap
	:status  200
	:reason  "OK"
	:proto   "HTTP/1.1"
	:headers (pmap :content-type "text/html" :content-length "1234" ...)
	:body    <stream>)
```

The helper `(http-body-str resp)` extracts the entire body stream as a single
string and resets the stream position to 0.

## 5. HTTPS: the TLS 1.3 and 1.2 Client (`lib/net/tls.inc`)

`https://` URLs go over a TLS client, RFC 8446 for 1.3 and RFC 5246 for 1.2,
written in ChrysaLisp with no host library: the key exchange, the cipher, the
hashes and the signature checks are all in `lib/crypto/`. `http-request` takes
a pooled connection for the scheme and host, and for https a new one is made
by `tls-open`; everything after that, headers, chunked bodies, `dest_stream`,
is the same code.

### 5.1. What It Speaks

The client offers two versions to talk:

* **TLS 1.3** (RFC 8446): an X25519 key share (`lib/crypto/x25519.inc`,
  RFC 7748), the cipher suite `TLS_CHACHA20_POLY1305_SHA256` of
  `lib/crypto/chacha20.inc`, `poly1305.inc` and `aead.inc`, RFC 8439, and keys
  by HKDF over HMAC-SHA-256 (`lib/crypto/hkdf.inc`, RFC 5869) with the labels
  of RFC 8446 section 7.1.

* **TLS 1.2** (RFC 5246): ECDHE, over X25519 or P-256, with
  ChaCha20-Poly1305 or AES-128-GCM (`lib/crypto/gcm.inc`), the server's key
  RSA or ECDSA, the 1.2 PRF of SHA-256, and the extended master secret of
  RFC 7627.

A server that will not take any of these is not talked to: the handshake
does not finish. Most large sites (GitHub, Google, example.com) speak TLS
1.3 with ChaCha20. A server of 1.2 that says in the last bytes of its random
that it has 1.3 is not talked to either: what is between may have taken the
1.3 away.

### 5.2. The Handshake

`tls-handshake` sends a ClientHello with a fresh X25519 key, reads the
ServerHello's share, and derives the handshake keys. Then, in the sealed
records, it reads:

1. **EncryptedExtensions**, added to the transcript.

2. **Certificate**, the server's chain, each certificate read by
   `x509-parse`, and checked by `x509-chain-check` (section 5.3).

3. **CertificateVerify**, a signature over the transcript so far by the key
   in the server's own certificate: proof the server holds the private key.
   ECDSA on P-256 and P-384, RSA-PSS and Ed25519 are understood
   (`tls-scheme`).

4. **Finished**, an HMAC over the transcript, which proves both sides
   derived the same keys and saw the same handshake.

Only then does the client send its own Finished and switch to the
application keys. The server's session tickets that follow are read past.

If the server has only TLS 1.2, `tls-handshake12` takes it from the same
ClientHello, which offers both versions: its Certificate, checked as above,
then a ServerKeyExchange whose share, X25519 or P-256, is signed with both
randoms by the key of that certificate, and its ServerHelloDone. A request for
one of this side's certificates is answered with none.

The client answers with its own share, and the keys are made by the 1.2 PRF
of SHA-256, of the whole handshake as RFC 7627 has it if the server took the
extension, else of the two randoms, in ChaCha20-Poly1305 or AES-128-GCM: a
ChangeCipherSpec of its own goes before its Finished, and the server's is
checked against the same PRF.

### 5.3. Who the Server Is (`lib/crypto/x509.inc`)

A connection is refused unless:

* the first certificate is for the host asked for, by one of its names, a
  `*.` name covering one label more;

* each certificate is issued by the next one sent, by name and by a
  signature that checks, up to one issued by a root (or itself a root);

* the roots are those the host machine keeps, read once per task from the
  first of `/etc/ssl/cert.pem`, `/etc/ssl/certs/ca-certificates.crt` or
  `/etc/pki/tls/certs/ca-bundle.crt`. Windows keeps none in a file, so
  there those of Git for Windows are looked for first, under
  `C:\Program Files\Git`, `(x509-root-file)`;

* every certificate on the way is in date, and every one above the server's
  may issue others;

* the server signed the handshake with its certificate's key.

The signatures are checked by `lib/crypto/ecdsa.inc` and `lib/crypto/rsa.inc`
(PKCS #1 v1.5 and PSS), on big numbers of 26 bit limbs
(`lib/math/bignum.inc`), and `lib/crypto/ed25519.inc`. Their long loops
call `task-slice`, so checking a chain does not hold up the other tasks of
the node.

**Not checked:** whether a certificate has been revoked, name constraints,
key usage limits and path length limits. A host with no roots in any of
the files above can check no server, and every `https://` fetch fails
with that reason. On Windows that is one without Git for Windows, or with
it somewhere else: install it, or copy its `usr\ssl\cert.pem` to
`C:\etc\ssl\cert.pem`.

### 5.4. The API

```vdu
(tls-open host port [unchecked]) -> :nil | (in out state)
(tls-close conn)
(tls-why) -> :nil | str        ;why the last tls-open of this task failed
*tls_unchecked*                ;:t, and no certificate is asked for
```

`in` and `out` are `lisp-stream`s. Writes are cut into records of at most
16384 bytes and sealed; reads open the next record. A close sends the
close_notify alert.

```vdu
(import "lib/net/http.inc")

(if (defq resp (http-get "https://github.com/"))
	(print (pfind resp :status))
	(print "failed: " (tls-why)))
```

`curl` prints `(tls-why)` when an `https://` fetch fails, and `curl -k` sets
`*tls_unchecked*`: the connection is still private, but who answered is
not known.

### 5.5. Two Traps Found Building It

* **Streams made inside a module.** A `lisp-stream` whose fill or write
  function is put in a backquote as `,tls-fill`, made by a function of a
  module, looks for `tls-fill` when the stream runs. By then the module's
  names are gone, the error goes into the form, and the stream says nothing.
  `tls-open` is therefore defined after the module's `env-pop`. `cmd/check.lisp`
  now reports this.

* **What a server sends is not trusted.** Lengths in a certificate or a
  handshake message are checked before any index is taken.

### 5.6. Tests

`tests/lib/net/tls.lisp` (the key schedule against Python's `hmac`, a
CertificateVerify OpenSSL signed), `tests/lib/crypto/x509.lisp` (a chain
OpenSSL made), `tests/lib/crypto/ecdsa.lisp`, `tests/lib/crypto/x25519.lisp` (the RFC vectors),
`tests/lib/crypto/chacha20.lisp`, `tests/lib/crypto/poly1305.lisp`, `tests/lib/crypto/aead.lisp`, and
`tests/lib/math/bignum.lisp`.

## 6. The `nettest` CLI Command (`cmd/nettest.lisp`)

`cmd/nettest.lisp` serves as an interactive diagnostic utility and reference
implementation demonstrating the complete network stack.

### 6.1. Command-Line Syntax

```
Usage: nettest [options] [url|host] [port]

    options:
        -h --help: this help info.

    Simple HTTP / Net service test.
    Examples:
        nettest http://example.com/
        nettest http://httpbin.org/get?msg=hello+world
```

### 6.2. Execution Flow

1. Parses command-line arguments using `lib/options/options.inc`.

2. Parses the destination URL via `url-parse` and applies optional port
   overrides.

3. Issues an HTTP GET request using `http-get`.

4. Pretty-prints the HTTP status code, status message, protocol version, and all
   received response headers.

5. Iterates through the response body stream using `lines!` to print the content
   directly to standard output.

## 7. Practical Examples & Idioms

### 7.1. Fetching and Parsing JSON from an API

```vdu
(import "lib/net/http.inc")
(import "lib/net/json.inc")

(defun fetch-user (user_id)
	(defq url (cat "http://api.example.com/users/" (str user_id)))
	(when (defq resp (http-get url (pmap :accept "application/json")))
		(when (= (pfind resp :status) 200)
			(json-parse (http-body-str resp)))))
```

### 7.2. Posting JSON Data

```vdu
(defun update-status (status_msg)
	(defq payload (json-stringify (pmap :status status_msg :active :t)))
	(http-post "http://api.example.com/status" payload
		(pmap :content-type "application/json")))
```

### 7.3. Streaming a Large File to Disk

```vdu
(defun download-file (url local_path)
	(when (defq out (file-stream local_path +file_open_write))
		(defq resp (http-get url (pmap) out))
		(stream-close out)
		(= (pfind resp :status) 200)))
```

### 7.4. Safe Parameter Encoding

```vdu
(import "lib/net/url.inc")

(defun make-search-url (query page)
	(url-format (pmap
		:scheme "http"
		:host "search.example.com"
		:path "/search"
		:params (pmap :q query :p (str page)))))
```

## 8. Summary

The ChrysaLisp network libraries demonstrate how standard internet protocols can
be cleanly expressed within a modern Lisp operating environment. By pairing
native assembly acceleration (`splice`, `(:str :unescape)`) with non-recursive
heap-stack parsers and connection pooling, and a TLS 1.3 and 1.2 client whose
cryptography is its own, from the X25519 key exchange to the checking of the
server's certificate chain, ChrysaLisp achieves robust, high-throughput
network I/O with minimal memory footprints and predictable execution times.
