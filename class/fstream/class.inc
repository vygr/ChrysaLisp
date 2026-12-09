(include "././stream/class.inc")
(include "./struct.inc")

(def-class :fstream :stream
	(dec-method :vtable class/fstream/vtable)
	(dec-method :type class/fstream/type :override)
	(dec-method :create class/fstream/create :static (:r0 :r1) (:r0))
	(dec-method :init class/fstream/init :static (:r0 :r1 :r2 :r3) (:r0 :r1))
	(dec-method :deinit class/fstream/deinit :final)
	(dec-method :read_next class/fstream/read_next :final)
	(dec-method :write_next class/fstream/write_next :final)
	(dec-method :read_direct class/fstream/read_direct :final)
	(dec-method :write_direct class/fstream/write_direct :final)
	(dec-method :flush class/fstream/flush :final)
	(dec-method :seek class/fstream/seek :final))

(defcvar 'fstream_buf_size 4096)
