(import "lib/task/options.inc")
(import "service/net/app.inc")

(defun opt-listen (opt_var)
	;a port is all digits, what is not is the first of the hosts
	(static-qq (lambda (args arg)
			(if (and (nempty? args) (nempty? (first args)) (every (# (find %0 "0123456789")) (first args)))
				(progn (setq ,opt_var (str-to-num (first args))) (rest args))
				(setq ,opt_var +mesh_tcp_port) args))))

(defq usage `(
(("-h" "--help")
"Usage: link [options] [host[:port] ...]

    options:
        -h --help: this help info.
        -l --listen [port]: listen for incoming TCP network link (default: 3333).
        -a --auto: auto-discovery mode (beacon when listening, discover when client).
        -m --mesh: link to the peers of whoever is linked to, with no discovery.
        -k --key: make a key for this machine, own, and use it, if it has none.
        -s --seal: seal the links to the hosts given, as one over the internet is.
        -v --verbose: verbose output.

    Start TCP network link driver/s.

    Network links:
        link -l 3333          ; Listen on port 3333 for incoming network links
        link -l 3333 -a       ; Listen on port 3333 and beacon for auto-discovery
        link -a               ; Auto-discover LAN peers and connect
        link -m 192.168.1.100 ; Connect to a peer, and to each peer it knows
        link 192.168.1.100    ; Connect to peer on default port 3333
        link 127.0.0.1:3333   ; Connect to peer on specified port
        link server.local     ; Connect to peer by DNS/mDNS hostname

    A machine does the first two of these by itself as it starts, the
    mesh command says how it stands. Every machine that does finds the
    others and has one link to each, none is on the way between two.

    A machine links only to machines with the same key, the file mesh_key
    at the root of the tree, each end proves it has it before the link
    carries anything. An install makes one, and link -k does if there is
    none, 64 hex digits. Put the same file on every machine of the
    network, by hand, it is never sent. The Net service sees the file
    change: it ends the links it has and joins those with the new key.
    With no key a machine has no links, it is off the network.

    A link to a host outside the private addresses, over the internet, is
    sealed: each message on it encrypted and signed. One on the LAN is
    not, and costs nothing more, unless -s says it is to be.

    If no host names given on command line and -l/-a/-m/-k not passed,
    then names are read from stdin.")
(("-l" "--listen") ,(opt-listen 'opt_l))
(("-a" "--auto") ,(opt-flag 'opt_a))
(("-m" "--mesh") ,(opt-flag 'opt_m))
(("-k" "--key") ,(opt-flag 'opt_k))
(("-s" "--seal") ,(opt-flag 'opt_s))
(("-v" "--verbose") ,(opt-flag 'opt_v))
))

(defun start-mesh (mesh_only)
	;the service makes a mesh, or says why not
	(unless (eql (net-discover-rpc mesh_only) 0)
		(print "link: no auto discovery or mesh. The Net service could not start it, the port may be in use, or the boot image is older than the source, make all boot.")))

(defun start-link (target verbose &optional seal)
	(when verbose (print "Starting network link: " target))
	(unless (eql (net-link-rpc (if (and seal (not (starts-with ":" target))) (cat "!" target) target)) 0)
		(print "link: no link. "
			(if (pii-fstat "mesh_key") "The Net service could not start it."
				"This machine has no key, the file mesh_key, and is off the network till it has. link -k makes one."))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_l :nil opt_a :nil opt_m :nil opt_k :nil opt_s :nil opt_v :nil args (options stdio usage)))
		(when opt_k
			(import "service/net/keys.inc")
			(cond
				((pii-fstat "mesh_key") (print "This machine has a key already, mesh_key. It is left as it is, key lists the keys."))
				((and (or (keys-new "own") (pii-fstat (keys-file "own"))) (keys-use "own"))
					(print "A key for this machine, own, is in use, " (keys-print (door-key)) ". key -x own says it, to put in the keyring of each machine that is to link to it, key -i."))
				((print "No key could be made."))))
		(when opt_l
			(start-link (cat ":" (str opt_l)) opt_v)
			(when opt_a
				(when opt_v (print "Advertising network link on port " opt_l " via UDP broadcast"))
				(net-beacon-rpc opt_l)))
		(when opt_m
			(when opt_v (print "Making a mesh with the peers of each link"))
			(start-mesh :t))
		(cond
			((and opt_a (not opt_l))
				(when opt_v (print "Starting LAN auto-discovery listener..."))
				(start-mesh :nil))
			((<= (length args) 1)
				(unless (or opt_l opt_m opt_k)
					;from stdin
					(lines! (# (start-link %0 opt_v opt_s) :nil) (io-stream 'stdin))))
			(:t
				;from args
				(each! (# (start-link %0 opt_v opt_s)) (list args) 1 -1)))))
