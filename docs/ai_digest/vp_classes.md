# VP Class Inheritance Hierarchy

This diagram shows the inheritance relationships between the VP classes, each
to the right of the class it comes of. It is made from the source by `make
docs`, so it is as the source is: [`vp_hierarchy.md`](../reference/vp_hierarchy.md), and each class has a
page of its own with its fields and methods under `docs/reference/vp_classes/`.

```image
docs/reference/vp_hierarchy.cwb
```

## A Method Is a Function, Named

A class's `dec-method` names the function that is its method, and that
function need not be the class's own. Inheritance says what a class is; its
`dec-method` lines say whose code runs for each method. Three uses of it:

* **Abstract methods.** `:seq` declares `:get_length`, `:ref_elem`,
  `:slice` and the rest `:virtual`, each `class/obj/null`, a slot with no
  code until a class built on it names a function of its own. An `s-call` to
  a parent's method that is `class/obj/null` makes no call at all.

* **Behaviour shared across the tree.** `:hset` and `:hmap` name
  `class/obj/eql` for their `:eql`, the identity of `:obj`, where the
  `:list` they come of has `:array`'s test, the same object in each slot.

* **Code shared across branches.** `:floats` comes of `:doubles`, for the
  maths and its place in the ladder of numbers, but its storage methods are
  `:ints`', `class/ints/slice` and the rest, the same 4 byte code. A method
  can be shared so when each call in it dispatches through the object, as
  `call` of a `:virtual` method does, so it makes and boxes what the object
  is: a function that names a class's vtable itself, as a `:push` that
  appends one of its own class does, is that class's alone.

The storage of the arrays is made this way by width, from one source in
`class/array/class.inc`: generators, `array-slice`, `array-find` and the
rest, each of a class and a width, that a class's `def-method` calls. The
width is known there and nowhere else, not to `def-class`, the vtable or an
instance, whose header and 8 slots of short storage are as they were.

## Class Descriptions

### 1. Root and Abstract Classes

**`:obj`**

* **Inherits From:** None (Root Class)

* **Purpose:** The fundamental base class for all objects in the system. It
  provides the core mechanisms for reference counting, type introspection, and
  polymorphism. Every other class ultimately inherits from `:obj`.

* **Key Methods:**

	* `:ref` / `:deref`: The core of the reference counting memory management
	  system.

	* `:init` / `:deinit`: The object constructor and destructor logic. `:deinit`
	  is `virtual`, allowing subclasses to clean up their specific resources.

	* `:type`: A `virtual` method that returns a `:list` of symbols representing
	  the object's class hierarchy (e.g., `(:num :fixed :double)`).

	* `:hash`: A `virtual` method for generating a hash value, essential for use in
	  `:hset` and `:hmap`.

	* `:print`: A `virtual` method for generating a string representation of the
	  object.

**`:seq`** (Sequence)

* **Inherits From:** `:obj`

* **Purpose:** An **abstract base class** that defines the common interface for
  all sequence-like data structures (strings, arrays, lists). It ensures that
  different kinds of sequences can be treated polymorphically by functions that
  expect to read elements by index or get a length.

* **Key Methods:** All methods are `virtual`, meaning they are intended to be
  implemented by subclasses.

	* `:get_length`: Returns the number of elements in the sequence.

	* `:ref_elem`: Retrieves an element at a given index.

	* `:slice`: Returns a new sequence containing a sub-section of the original.

	* `:cat`: Concatenates a list of sequences into a new one.

	* `:find`: Searches for an element within the sequence.

**`:stream`**

* **Inherits From:** `:obj`

* **Purpose:** An **abstract base class** for all I/O streams. It defines a
  standard API for reading from and writing to various data sources (files,
  memory, network mailboxes). It manages an internal buffer to improve
  performance.

* **Key Methods:**

	* `:read` / `:write`: Read/write blocks of data.

	* `:read_char` / `:write_char`: Handle single bytes.

	* `:flush`: A `virtual` method to commit any buffered data to the underlying
	  source.

	* `:read_next` / `:write_next`: `virtual` methods that subclasses must
	  implement to get more data from or send data to the underlying source when
	  the buffer is exhausted/full.

### 2. Concrete Data Structures

**`:array`**

* **Inherits From:** `:seq`

* **Purpose:** The base of storage, never made itself: `:list` comes of it
  for counted references, `:nums` and those of it for numbers with their
  maths, and `:bytes`, `:shorts` and `:ints` for raw storage. It implements
  the `:seq` interface and manages its own capacity, reallocating memory as
  needed, its elements 8 bytes, its storage methods made by the generators
  of `class/array/class.inc` at that width.

* **Key Methods:**

	* `:set_cap`: Manages the allocated capacity of the array.

	* `:push_back` / `:pop_back`: Adds/removes elements from the end.

	* `:get_length`: Returns the number of elements currently in the array.

	* `:get_elem`: Retrieves an element at a specific index.

	* `:erase`: Removes an element using a fast swap-and-pop technique.

**`:list`**

* **Inherits From:** `:array`

* **Purpose:** The primary general-purpose container for storing collections of
  **other objects**. It specializes `:array` by making its lifecycle methods
  object-aware.

* **Key Methods:**

	* `:deinit` / `:clear`: Overridden to call `:obj :deref` on every object it
	  contains, ensuring proper reference-counted memory management.

	* `:set_elem`: Overridden to `:deref` the old object at the target index before
	  replacing it.

	* `:ref_elem`: Returns an element and increments its reference count.

	* It inherits `:push_back`, `:pop_back`, etc., but because it stores object
	  pointers, these methods effectively manage lists of heterogeneous objects.

**`:pset`** (Property Set)

* **Inherits From:** `:list`

* **Purpose:** A specialized list designed for managing alternating keys. It
  provides optimized search and insertion operations specifically tailored to
  property set semantics.

* **Key Methods:**

	* `:pfind`: A specialized lookup mechanism that traverses offsets, stepping by
	  one pointer at a time while utilizing the symbol `str_hashslot` cache.

	* `:pinsert`: Inserts a key, either updating an existing entry
	  at its offset or appending the key end of the list
	  simultaneously.
	  
**`:pmap`** (Property List)

* **Inherits From:** `:pset`

* **Purpose:** A specialized list designed for managing alternating Key-Value
  pairs. It provides optimized search and insertion operations specifically
  tailored to property list semantics.

* **Key Methods:**

	* `:pfind`: A specialized lookup mechanism that traverses even offsets,
	  stepping by two pointers at a time while utilizing the symbol `str_hashslot`
	  cache.

	* `:pinsert`: Associates a key with a value, either updating an existing entry
	  at its offset or appending both key and value to the end of the list
	  simultaneously.
	  
**`:str`** (String)

* **Inherits From:** `:seq`

* **Purpose:** The fundamental, immutable string type. It is a vector of bytes
  with associated length and hash-caching fields.

* **Key Methods:**

	* `:create_from_cstr`, `:create_from_file`, `:create_from_long`: Constructors
	  for various sources.

	* `:cat`: Creates a new string by concatenation.

	* `:compare`, `:starts_with`, `:ends_with`: String comparison utilities.

	* `:split`: Tokenizes a string into a `:list` of new strings.

	* `:hash`: A fast, cached string hashing function.

**`:sym`** (Symbol)

* **Inherits From:** `:str`

* **Purpose:** The Lisp symbolic atom. It inherits all the properties of a
  string but adds the crucial concept of **interning**. Interned symbols are
  guaranteed to have a single, unique object instance for any given character
  sequence, allowing for fast pointer comparisons instead of slow string
  comparisons.

* **Key Methods:**

	* `:intern_str`, `:intern_cstr`, `:intern_pstr`: The core methods that find
	  or create the unique instance of a symbol in a global hash set
	  (`statics_sym_intern`).

**`:nodeid`**

* **Inherits From:** `:str`

* **Purpose:** A specialized string used to represent the unique node ID of a
  ChrysaLisp kernel instance.

* **Key Methods:**

	* `:hash`: Overridden to compute the hash based on the 128-bit `node_id` stored
	  within its string data, rather than the entire string content.

**`:netid`**

* **Inherits From:** `:str`

* **Purpose:** A specialized string used to represent the unique network ID of a
  temporary ChrysaLisp mailbox instance.

### 3. Numerical Types

**`:num`**

* **Inherits From:** `:obj`

* **Purpose:** A simple object wrapper for a standard `long` integer. It serves
  as the base class for more complex number types like `:fixed` and `:double`.

* **Key Methods:**

	* `:create`: Creates a `:num` object from a raw `long`.

	* Arithmetic methods (`:add`, `:sub`, `:mul`, etc.): These methods uniquely
	  operate on a `:list` of `:num` objects, performing a reduction (e.g., `(+)`
	  sums the list) and returning a *new* `:num` object with the result.

**`:fixed`**

* **Inherits From:** `:num`

* **Purpose:** A fixed-point number type. It stores its value as a scaled
  integer.

* **Key Methods:**

	* Overrides arithmetic methods (`:mul`, `:div`) to implement correct
	  fixed-point logic (e.g., shifting after multiplication).

	* Overrides `:print` to display the number with a decimal point.

	* Adds the fractions that drawing works in: `:frac`, `:floor`, `:ceil`,
	  `:recip`, `:sin` and `:cos`.

**`:double`**

* **Inherits From:** `:fixed`

* **Purpose:** A 64bit IEEE floating-point number format (double), Lisp's
  general real number.

* **Key Methods:**

	* Adds the real numbers beyond fixed point: `:exp`, `:log` and `:tanh`, and
	  `:quant`.

	* Overrides the arithmetic and mathematical methods (`:add`, `:sub`, `:sin`,
	  `:sqrt`, etc.), each left to override again, with the VP's float ops and
	  the `d_` functions of `sys/math`.

**`:float`**

* **Inherits From:** `:double`

* **Purpose:** A 32bit IEEE single, what a double does at the width of a GPU,
  held in the low half of `num_value`.

* **Key Methods:**

	* Overrides each method of `:double` with the VP's single ops, and the `f_`
	  functions of `sys/math` where there is one.

The classes are a ladder of what each can do, docs/lisp/numerics.md: `(fixed? x)`
is true of a double and a float, `(fixed?? x)` only of a fixed.

### 4. Vectorized Numerical Types

**`:nums`**

* **Inherits From:** `:array`

* **Purpose:** A high-performance vector of `long` integers. It is designed for
  SIMD-like, element-wise operations.

* **Key Methods:**

	* Arithmetic methods (`:add`, `:sub`, `:mul`, `:div`): These methods take two
	  source `:nums` vectors and perform the operation on each corresponding pair
	  of elements, storing the result in a destination vector. They are implemented
	  by the loops of `class/nums/class.inc`, `nums-loop-until` and
	  `nums-loop-while`.

	* `:dot`: Computes the dot product.

	* `:sum`: Computes the sum of all elements.

**`:fixeds`**

* **Inherits From:** `:nums`

* **Purpose:** A high-performance vector of fixed-point numbers.

* **Key Methods:**

	* Overrides arithmetic methods like `:mul` and `:div` to apply fixed-point
	  logic (e.g., bit-shifting) to each element-wise operation within the vector
	  loop.

**`:doubles`**

* **Inherits From:** `:fixeds`

* **Purpose:** A high-performance vector of 64bit IEEE floating-point numbers
  (doubles).

* **Key Methods:**

	* Overrides the arithmetic methods with the VP's float ops inside the
	  vector loop, each left to override again. `:dot` and `:sum` keep four
	  running sums.

**`:floats`**

* **Inherits From:** `:doubles`

* **Purpose:** A vector of 32bit floats, packed 4 bytes an element, as a GPU
  buffer has them.

* **Key Methods:**

	* Its storage methods, `:push_raw` among them, are `:ints`', named by
	  its `dec-method` lines, the same 4 byte code; its own are `:type`,
	  `:create` and `:velement`, and `:doubles`' arithmetic with single ops.

**`:bytes`**, **`:shorts`**, **`:ints`**

* **Inherit From:** `:array`

* **Purpose:** Raw storage of 1, 2 and 4 byte elements, named after the
  structure types. An element is its bits: read, a `:num` never sign
  extended; written, its low bits. They have no maths: `(nums-convert)`
  makes numbers of them, signed if asked, and them of numbers.

* **Key Methods:**

	* The storage methods of `:array`, made at their width by its generators;
	  each its own `:push_raw`, and `push` (`:array :lisp_push`) takes a
	  number's low bits, or any array's or a str's bytes, raw.

### 5. I/O Stream Implementations

**`:fstream`** (File Stream)

* **Inherits From:** `:stream`

* **Purpose:** Implements the `:stream` API for reading from and writing to
  filesystem files.

* **Key Methods:**

	* `:init`: Opens a file using `:host_os :pii_open`.

	* `:deinit`: Flushes data and closes the file handle.

	* `:read_next`: Fills the buffer by reading a block from the file.

	* `:write_next`: Flushes the buffer by writing its contents to the file.

**`:sstream`** (String Stream)

* **Inherits From:** `:stream`

* **Purpose:** Implements the `:stream` API for reading from and writing to an
  in-memory `:str` object. This is extremely useful for building strings
  piece-by-piece.

* **Key Methods:**

	* `:init`: Takes a `:str` object to use as its backing buffer.

	* `:ref_string` / `:claim_string`: Methods to get the underlying `:str` object.

	* `:write_next`: When the buffer is full, it automatically allocates a new,
	  larger `:str` object and copies the old content over, making it dynamically
	  resizable.

**`:mstream`** (Memory Stream)

* **Inherits From:** `:stream`

* **Purpose:** Implements the `:stream` API for reading from and writing to an
  in-memory list of `:str` objects. This is extremely useful for in memory
  buffering.

* **Key Methods:**

	* `:seek`: Works within the bounds of the stream. You can rewind, over read and
	  wright as you please.

	* `:write_next`: When the buffer is full, it automatically allocates a new,
	  `:str` object and pushes it on the end of the chucks list.

**`:in` / `:out`**

* **Inherits From:** `:stream`

* **Purpose:** These two classes work together to provide a reliable, sequenced,
  stream-like interface over the OS's unreliable, message-passing mail system.
  `:in` receives messages and reassembles them in order, while `:out` sends
  them.

* **Key Methods:**

	* `:in :next_msg`: The core logic for handling out-of-order message fragments
	  and ensuring the application only sees a contiguous stream of data.

	* `:out :flush`: Bundles the contents of its write buffer into a `stream_msg`
	  and sends it via `:sys_mail :send`, including sequence numbers.

### 6. System and Application-Level Classes

**`:lisp`**

* **Inherits From:** `:obj`

* **Purpose:** Represents an instance of the Lisp interpreter. It holds the
  execution context for a task, including its environment (`:hmap`), stack, and
  references to core symbols and functions.

* **Key Methods:**

	* `:init`: Sets up the Lisp environment, either by creating the root
	  environment or linking to the shared one.

	* `:repl_eval`, `:repl_apply`: The core of the evaluator and function
	  application logic.

	* `:read`: The S-expression parser.

	* `:repl_error`: The error handling and reporting mechanism.

**`:func`** (Function)

* **Inherits From:** `:obj`

* **Purpose:** Represents a callable function. Its underlying value is a raw
  pointer to the function's executable entry point. The Lisp interpreter uses
  the `:func` vtable to tell it from any other object.

* **Key Methods:**

	* `:print`: Cleverly extracts the function's symbolic path for a readable
	  representation (e.g., `#print` for `print`).

**`:hset`** / **`:hmap`** (Hash Set / Hash Map)

* **Inherits From:** `:list`

* **Purpose:** The fundamental associative data structures. Provides the core
  hashing and bucketing logic. `:hmap` adds a `:parent` pointer to model lexical
  scope, making it the central component of the Lisp environment.

* **Key Methods:**

	* `:hmap :pfind`: The hyper-optimized O(1) lookup mechanism that uses the
	  `str_hashslot` cache on symbols.

	* `:hmap :search`: Traverses the `:parent` chain to find a binding in an outer
	  scope.

	* `:hmap :pinsert` / `:set`: Adds or updates a key-value pair.

**`:stdio`**

* **Inherits From:** `:obj`

* **Purpose:** A container object that holds a task's three standard I/O streams
  (`stdin`, `stdout`, `stderr`), which are instances of `:in` and `:out`.

* **Key Methods:**

	* `:init`: Creates the `:in` and `:out` streams based on the mailboxes provided
	  in the task's initial creation message.

**`:dim`** (Dimension)

* **Inherits From:** `:obj`

* **Purpose:** Represents a multi-dimensional array or tensor.

* **Key Methods:**

	* `:init`: Takes a `:nums` object specifying the dimensions (e.g., `(nums 10
	  20)`) and a flat `:array` object containing the data. Lisp functions like
	  `dim-get` and `dim-set` use the dimension info to calculate the correct index
	  into the flat data array.
