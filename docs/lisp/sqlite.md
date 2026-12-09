# SQLite Databases

The SQLite library is in `lib/sqlite/`. A task opens a database file, reads
its tables and changes them, and the file stays one that SQLite itself reads,
its `sqlite3` tool or any program built on it; a file SQLite wrote this reads
the same way. It is pure Lisp, of three parts:

*	`lib/sqlite/format.inc`, the file format: varints, records, b-trees read
	in order and built dense, the file's header.

*	`lib/sqlite/parse.inc`, SQL text: its tokens, and the CREATE TABLE and
	CREATE INDEX a database's schema holds.

*	`lib/sqlite/sqlite.inc`, the API a task uses.

## Rows and values

A row is a list of values in the table's column order. A value is `:nil` for
NULL, a num for an INTEGER, a double for a REAL, a str for TEXT and `bytes`
for a BLOB. A fixed given is taken as a double.

Each column has the affinity SQLite gives it from the words of its declared
type, and a value is stored as SQLite stores it: text that is a number goes
into an INTEGER, REAL or NUMERIC column as that number, a number into a TEXT
column as its text, a whole REAL into a NUMERIC column as an integer, and a
BLOB column keeps what it is given. A REAL column's whole numbers are read
back as doubles.

An INTEGER PRIMARY KEY column is the rowid: given `:nil` a row takes the one
after the last.

## The API

```vdu
(sql-open path) -> db
(sql-close db) -> :t
(sql-tables db) -> (name ...)
(sql-schema db table) -> ((col type) ...)
(sql-columns db table) -> (col ...)
(sql-indexes db table) -> (name ...)
(sql-select db table [:columns (col ...) :where fn :order col :desc :t :limit n :offset n]) -> (row ...)
(sql-rowid db table rowid) -> :nil | row
(sql-insert db table row) -> rowid
(sql-update db table ((col value) ...) [:where fn]) -> n
(sql-delete db table [:where fn]) -> n
(sql-create-table db table (def ...)) -> :t
(sql-drop-table db table) -> :t
(sql-create-index db table (col ...) [:unique :t :name str]) -> :t
(sql-drop-index db name) -> :t
(sql-tx db thunk) -> what the thunk gives
(sql-integrity db) -> :t | str
```

A database that is not there is made by the first change, of 4096 byte
pages.

`(sql-select)` gives the rows the `:where` function gives other than `:nil`
for, the function given a row of all the columns. They come in rowid order,
or by the `:order` column, `:desc` the other way, from `:offset` and as many
as `:limit`, of the `:columns` named, or all. A column named `rowid`, `oid`
or `_rowid_`, where the table has none of that name, is the rowid.

`(sql-insert)` takes a row of all the values, or of `(col value)` pairs, a
column not named its default. `(sql-update)` sets each column named of the
rows the `:where` gives other than `:nil` for, a value that is a function
given the row as it was. Each is all or none: a NOT NULL or UNIQUE broken, or
an error in its function, and no row is changed.

`(sql-create-table db table defs)` takes each column's definition as SQL
writes it, `"id INTEGER PRIMARY KEY"`, `"name TEXT NOT NULL UNIQUE"`, and a
table constraint the same way, `"UNIQUE (a, b)"`. `(sql-create-index)` takes
each column as its name, or `"age DESC"`.

The functions given to `(sql-select)`, `(sql-update)`, `(sql-delete)` and
`(sql-tx)` are called from inside them, so they find the names those
functions have before the caller's own: those are all named `sqlite_`, so
the caller's other names are its own.

## Transactions and commits

Outside `(sql-tx)` each change is written at once. Inside, the changes are
written together when the thunk returns, and if it throws none of them are,
the error going on up. A `(sql-tx)` inside another is part of it.

A commit writes the whole file again, dense: every b-tree is rebuilt, those
of the tables not changed entry for entry, so a file shrinks as a VACUUM
would make it, with no freelist. It holds the lock service's write lock of
the file's path, and refuses if the file changed since it was read. It keeps
the old file as `<path>-clbak`, then writes `<path>-clok` to say the copy is
whole, writes the file, and removes both. An open that finds the mark puts
the copy back; one that finds the copy alone removes it.

A file with a live `-journal` or `-wal` of SQLite's is refused: SQLite opens
it first and puts it right. A WAL file that has been checkpointed is read,
and written in the rollback journal's mode.

## What it reads and does not write

A WITHOUT ROWID table, a CHECK constraint, a generated column,
AUTOINCREMENT, a collation but BINARY, an index of an expression or of part
of a table, a table with a trigger, and a file of auto-vacuum or of a schema
format before 4: these are read, and a change to them is refused, naming
why. Views and triggers are kept as they are, and never run.

## Tests

`tests/db/test_sqlite.lisp` holds the format to files the host's `sqlite3`
made, `tests/db/data/kinds.db`, every kind of value, and `big.db`, a unique
key, an index DESC, a WITHOUT ROWID table, overflow and a freelist: read,
rebuilt and read back the same. `tests/db/test_sqlite_api.lisp` the API.
