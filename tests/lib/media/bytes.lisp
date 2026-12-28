(report-header "Numbers of a file by their place, and nothing where it has none")

(import "lib/media/bytes.inc")

(assert-list-eq "byte-u8, byte-u16 and byte-u32, nothing past the file's end" '(0x34 0 0x3412 0 0x78563412 0 0)
	(list (byte-u8 "\x12\x34\x56\x78" 1) (byte-u8 "\x12\x34\x56\x78" 4) (byte-u16 "\x12\x34\x56\x78" 0) (byte-u16 "\x12\x34\x56\x78" 3)
		(byte-u32 "\x12\x34\x56\x78" 0) (byte-u32 "\x12\x34\x56\x78" 1) (byte-u8 "\x12" -1)))
(assert-list-eq "high first, and a byte with its sign" '(0x12345678 0 0x3456 0 0 -2 0)
	(list (byte-u32-be "\x12\x34\x56\x78" 0) (byte-u32-be "\x12\x34\x56\x78" 1) (byte-u16-be "\x12\x34\x56\x78" 1)
		(byte-u16-be "\x12\x34\x56\x78" 3) (byte-u16-be "\x12\x34" -1) (byte-s8 "\xfe" 0) (byte-s8 "\xfe" 1)))
