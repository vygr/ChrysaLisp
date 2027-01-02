(enums +file_open 0
	(enum read write append))

;where a (stream-seek) is from: the start, where the stream is, or its
;end; the C library's SEEK_SET, SEEK_CUR and SEEK_END, as the host has it
(enums +from 0
	(enum start here end))

(enums +mmap 0
	(enum data exec shared none))

;the files every process has open from its start
(enums +fd 0
	(enum stdin stdout stderr))

(structure +stat 0
	(long mtime fsize)
	(ushort mode))

;what (pii-fstat) says of a file, a list: when it was written, in seconds,
;how many bytes it is, and its mode
(enums +fstat 0
	(enum mtime fsize mode))

;the mode of a file, a +stat_mode or the +fstat_mode of what (pii-fstat) says:
;the bits that are its kind, a folder or a file, and who may read, write
;and run it, the bit its owner may run it by, and one that is its owner's
;alone, to read and write
(defq +file_mode_kind 0xf000 +file_mode_folder 0x4000 +file_mode_file 0x8000
	+file_mode_perms 0o777 +file_mode_run 0o100 +file_mode_own 0o600)

;what the host says it is, (pii-host), is words, a space between them, and
;no longer than this
(enums +host_word 0
	(enum cpu abi os version))
(defq +host_name_size 64)

;the version of the host each of these came in, (host-new?). One raised is
;PII_HOST_VERSION of src/host/pii.h raised, and a name here
(enums +host_can 2
	(enum kill tick rename fsync post audio pixel_buffers gpu_batch ahead))
