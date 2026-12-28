;the numbers of SQLite's file format, shared by lib/sqlite/ and its
;natives, lib/sqlite/lisp.vp. Every field of the format is big-endian

;the types of a b-tree's pages, a leaf and an interior page of an index
;and of a table
(defq +sqlite_index_interior 2 +sqlite_table_interior 5
	+sqlite_index_leaf 10 +sqlite_table_leaf 13)

;the file's header, before page 1's own head: its magic; how big a page
;is, the most of them 1; the journal modes it is written and read by,
;+sqlite_mode; how many bytes at each page's end are not used; the shares
;of a page a payload may be; how many times it was changed; how many
;pages; the freelist's first trunk page and how many are free; how many
;times the schema was changed, and its format; what sqlite3 was asked to
;keep; the largest root if it is an auto-vacuum file, else 0; how text is
;kept; the app's; the change the count of pages is good for, and what
;wrote it
(structure +sqlite_header 0
	(struct magic 16)
	(ushort page_size)
	(ubyte write_mode read_mode reserved most_share least_share leaf_share)
	(uint changes pages trunk free cookie format cache_size vacuum encoding
		user_version incremental app_id)
	(struct unused 20)
	(uint valid_for library))

;a file's modes, a rollback journal's or a write ahead log's
(enums +sqlite_mode 1
	(enum rollback wal))

;the least and the most a page is; the schema format this writes, the
;newest; UTF-8, of a header's encoding; and the version of the library a
;header says wrote it
(defq +sqlite_page_least 512 +sqlite_page_most 65536 +sqlite_newest_format 4
	+sqlite_utf8 1 +sqlite_library 3054000)

;the head of a b-tree's page: its type, its first free block, how many
;cells, where the cells start, how many bytes are lost among them, and an
;interior page's right-most child. Their pointers, 2 bytes each, follow
(structure +sqlite_btree 0
	(ubyte type)
	(struct free_block 2)
	(struct cells 2)
	(struct content 2)
	(ubyte lost)
	(uint right))
(defq +sqlite_leaf_head +sqlite_btree_right +sqlite_interior_head +sqlite_btree_size)

;the least room a cell has, room for a free block's head as it is let go
(defq +sqlite_min_cell 4)

;how much of a payload stays in its cell, (sqlite-local): of a table's
;leaf all but so many bytes of the usable room; of an index all but
;+sqlite_index_less of it, times a share, the most or the least, over
;+sqlite_shares, less +sqlite_index_cell
(defq +sqlite_table_less 35 +sqlite_index_less 12 +sqlite_index_cell 23
	+sqlite_most_share 64 +sqlite_least_share 32 +sqlite_shares 255)

;a trunk page of the freelist: the next, how many free pages it lists,
;and them
(structure +sqlite_trunk 0
	(uint next count)
	(offset leaves))

;a rollback journal's header, in a sector of its own: its magic, how many
;records follow, what each checksum starts from, how many pages the file
;had, and how big a sector and a page are. A record is a page's number,
;the page as it was, and its checksum, the nonce and each
;+sqlite_sum_step th byte back from the page's end
(structure +sqlite_journal 0
	(struct mark 8)
	(uint records nonce pages sector page_size))
(defq +sqlite_sum_step 200)
