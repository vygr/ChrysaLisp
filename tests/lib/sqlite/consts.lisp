(report-header "SQLite: the places of the file format's fields, as its document has them")

(import "lib/sqlite/consts.inc")

;1.3 of the document, The Database Header, the offset of each field
(assert-eq "the header is 100 bytes" 100 +sqlite_header_size)
(assert-list-eq "the bytes of it" '(0 16 18 19 20 21 22 23)
	(list +sqlite_header_magic +sqlite_header_page_size +sqlite_header_write_mode +sqlite_header_read_mode
		+sqlite_header_reserved +sqlite_header_most_share +sqlite_header_least_share +sqlite_header_leaf_share))
(assert-list-eq "the numbers of 4 bytes" '(24 28 32 36 40 44 48 52 56 60 64 68)
	(list +sqlite_header_changes +sqlite_header_pages +sqlite_header_trunk +sqlite_header_free
		+sqlite_header_cookie +sqlite_header_format +sqlite_header_cache_size +sqlite_header_vacuum
		+sqlite_header_encoding +sqlite_header_user_version +sqlite_header_incremental +sqlite_header_app_id))
(assert-list-eq "and the two after what is not used" '(92 96) (list +sqlite_header_valid_for +sqlite_header_library))
(assert-list-eq "a rollback journal is 1, a write ahead log 2" '(1 2) (list +sqlite_mode_rollback +sqlite_mode_wal))

;1.6, B-tree Pages
(assert-list-eq "the head of a page of a b-tree" '(0 1 3 5 7 8)
	(list +sqlite_btree_type +sqlite_btree_free_block +sqlite_btree_cells +sqlite_btree_content
		+sqlite_btree_lost +sqlite_btree_right))
(assert-list-eq "a leaf's is 8 bytes, an interior page's 12" '(8 12) (list +sqlite_leaf_head +sqlite_interior_head))
;a type is flags: 1 the keys are numbers, 2 no data, 4 data in the leaves, 8 a leaf
(assert-list-eq "a leaf is an interior page's type and 8" (list +sqlite_index_leaf +sqlite_table_leaf)
	(map (# (+ %0 8)) (list +sqlite_index_interior +sqlite_table_interior)))
(assert-list-eq "a table's has 5 of the flags, an index's 2" '(5 2) (list +sqlite_table_interior +sqlite_index_interior))

;1.5, The Freelist, and 3, The Rollback Journal
(assert-list-eq "a trunk page" '(0 4 8) (list +sqlite_trunk_next +sqlite_trunk_count +sqlite_trunk_leaves))
(assert-list-eq "a journal's header" '(0 8 12 16 20 24 28)
	(list +sqlite_journal_mark +sqlite_journal_records +sqlite_journal_nonce +sqlite_journal_pages
		+sqlite_journal_sector +sqlite_journal_page_size +sqlite_journal_size))
