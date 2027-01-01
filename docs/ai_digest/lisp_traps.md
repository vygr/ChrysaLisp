# Lisp Traps

Things that catch out someone new to writing ChrysaLisp Lisp, of either
kind. Each has a good reason behind it, the speed and the size of the system
are bought with them, and each is small once known. Most give an error that
points somewhere else, or no error at all, which is why they are here.

Most are checked by `tests/class/lisp/root_traps.lisp`: if one of those is
fixed its test fails, and it comes out of here. Not checked are the order of a
map, an open pipe, the clock, the names of a command, a `(defq)` in a loop and
`(obj-set)` of no bytes.

## Names

### A `+name` is a constant, and its value is put in the code

A symbol that starts with `+` is prebound, the value goes into the code in
place of the name when the function is made. If the value is a list, that
list is then run as a form.

```vdu
(defq +sizes (list 1 2 3))
(defun f () (first +sizes))
(f) ; -> (lambda ([arg ...]) body) not_a_function
```

Quote it twice, or give a list that is not a constant a `*name*`. The same
goes for `(const (list ...))`, use `(static-q (...))` for a list that is
made once.

```vdu
(defq +sizes ''(1 2 3))
(defun f () (first (static-q (1 2 3))))
```

### A key of `case` that starts with `+` is the value, not the symbol

```vdu
(case op (+ :plus) (- :minus) (:t :other))
```

With `op` the symbol `+` that is `:other`. With `-` it is `:minus`. For
symbols of operators use `cond` with `eql`, or `find` on a quoted list.

### A name in a parameter list must not be a macro

A parameter list is macro expanded with the rest. A parameter called `bits`
or `when`, both macros, is seen as a call of the macro. The error is
`(bind (param ...) seq) wrong_num_of_args`, and says nothing of the
parameter.

```vdu
(defun f (bits) bits) ; no
(defun f (nbits) nbits)
```

If a short, common name gives an error that makes no sense, try another
name.

### A local with the name of a function, alone in an `and` or an `or`

`(and a b)` is made into `(condn (a) (b))`, and `(or a b)` into `(cond (a)
(b))`. Each term is then a list of one thing, and a list is a call. When
the function is made, a name at the head of a list that is a function is
bound to it. So a local called `num`, `str`, `list`, `first`, any function,
is called, with nothing, in place of being looked at.

```vdu
(defun f (&optional num) (and num (> num 0)))
(f) ; -> (> num num ...) wrong_types, num was called, gave 0, and went on
```

At the top level, not in a function, it works, nothing is bound there. Give
the local another name, `cnt`, or write the term as a test, `(and (num? cnt)
...)`.

### `setd` can not tell `:nil` from not given

```vdu
(defun f (&optional listen) (setd listen :t) listen)
(f :nil) ; -> :t
```

`setd` gives a default to a parameter that is `:nil`, and one that was
passed as `:nil` is `:nil`. So an optional that defaults to `:t` can never
be turned off. Name it the other way round, so that not given, and `:nil`,
both mean the usual thing.

### A `#` with no `%0` in it takes no arguments

```vdu
(filter (# (/= 0 (% (!) 3))) seq) ; wrong_num_of_args
(pipe-run "echo x" (# :nil))      ; the same
```

`(# ...)` makes a lambda of as many parameters as the highest `%n` in its
body. One that uses only `(!)`, the index, or nothing of what it is given,
has none, and is then called with one. Write `(lambda (&ignore) ...)` for a
function that ignores what it is given, however many, none among them. An
`&` takes exactly one place, for skipping one before names that bind.

Not `(lambda (_) ...)`. The `_` is a name like any other, it is bound each
time the function is called, to a thing that is never looked at, and it
has a slot in the hash of the environment to be found in. An `&` in a list
of parameters, and in a `bind`, is a place that takes a thing and binds
nothing.

```vdu
(map (lambda (&ignore) 0) seq)      ; a 0 for each
(each (lambda ((name & size)) ...)) ; the first and the third of each
(bind '(a &ignore) seq)             ; the first, and no more is looked at
```

### Scope is dynamic

A name that is not a local of a function is looked for in the function
that called it, and the one that called that. So a function can read, and
`setq`, a local of its caller.

```vdu
(defun helper () (setq total 99))
(defun f () (defq total 1) (helper) total)
(f) ; -> 99
```

That is used on purpose all over the system, it is how a callback sees the
variables of the code it was given by. The trap is the helper that means a
variable of its own and forgot the `defq`, with a name like `out`, `idx` or
`total`, which every caller has. Always `defq` what is yours. And when a
variable of yours changes under you, look at what you called.

### In a module, call only what is above you

Inside `(env-push)` ... `(env-pop)` a function is bound to the functions
defined before it, as it is made. A call to one defined later is looked for
by name when it runs, and by then the module's names have gone, all but the
exported ones.

```vdu
(env-push)
(defun first-one (n) (second-one n)) ; symbol_not_bound when called
(defun second-one (n) n)
(export-symbols '(first-one))
(env-pop)
```

Put a helper above what uses it. A function that calls itself is fine if it
is exported, and is not if it is not. `((const f) ...)` inside `f` does not
help, `f` is not bound yet.

### In a module, a function given as a value needs `(const f)`

Only a call is bound as the function is made. A function named as a value,
given to another to call later, is looked for when the giver runs, and the
module's names have gone by then, though the function is above.

```vdu
(env-push)
(defun picked (x) x)
(defun gives () (Menu picked))         ; symbol_not_bound when gives runs
(defun gives-ok () (Menu (const picked)))
(export-symbols '(gives gives-ok))
(env-pop)
```

`(const picked)` is the function as it was when `gives-ok` was made. The
Whiteboard's swatches menu was given its pick function so.

### In a module, what an exported function keeps must be exported too

A function made in a module finds the functions above it as it is made,
and they stay found. A thing it keeps, a `(defq)` of the module, is looked
for when the function runs, in whatever called it. By then the module's
names have gone.

```vdu
(env-push)
(defq *held* (Fmap 11))
(defun action-pointer () (. *held* :find 1)) ; symbol_not_bound when called
(defq *event_map* (scatter (Fmap) 1 action-pointer))
(export-symbols '(*event_map*))
(env-pop)
```

Export the thing as well as what uses it. A test that loads the file and
calls the function straight away, inside the same load, does not show
this. One that calls it later, as its user will, does. The GUI service
stopped at the first finger there ever was on a desktop for this.

### In a module, a name put into a backquote is looked for when it runs

A function of a module is bound to what is above it as it is made, but not
inside a backquote. `,name` there, and `,(const name)` too, is worked out
each time the function runs, and by then a name of the module that is not
exported has gone.

```vdu
(env-push)
(defun my-fill () "more")
(defun make-stream ()
	(lisp-stream `(lambda () (,my-fill))))	; my-fill is not found when called
(export-symbols '(make-stream))
(env-pop)
```

It hid well: the error is not thrown, it is the value put in the form, and
a `(lisp-stream)` that calls the form says nothing when that fails, the
stream just ends. `lib/net/tls.inc` makes its streams after its module for
this. Take the function first, outside the backquote, `(defq f (const
my-fill))` and then `,f`, or export it, or make the form outside the module.
`check` says so, `unquote`.

### What a map gives is in no order

`(. map :each ...)` gives what is in an `Fmap` or an `Emap` in the order of
its buckets, not the order it was put in, and the order can be another one
the next time something is put in. Two things taken out of one are not the
same way round each time. If the order matters, put them in a list and
`(sort)` it by something that says the order. Two fingers on a ruler came
out the other way round now and then, which is a half turn.

### `.->` wants each method to give the object back

`(.-> obj (:a) (:b))` calls `:b` on what `:a` gave. Most methods give the
object. One that gives a number, `(. canvas :tile ...)` gives how many it
set, breaks the chain with a `wrong_types` at the next. Call it by itself.

### Your names are live while the assembler runs

Code that makes VP, inside `within-compile-env`, shares names with the
assembler. A function of yours called `vp-something`, or a constant like
`+vp_rregs`, can be the assembler's own. Give anything that is live then a
prefix the assembler does not use. There is no test of this one.

## Values

### Only `:nil` is false

`0`, `""` and an empty list are all true.

```vdu
(if (list) :yes :no) ; -> :yes
```

Ask `(empty? seq)` or `(nempty? seq)`, and `(= n 0)`.

### `:nil` is a symbol, and a symbol is a sequence

```vdu
(first (list))  ; -> :nil
(first :a)      ; -> ":", a symbol is its chars
(first :nil)    ; -> :nil, not ":"
```

`:nil` is a symbol of 4 chars, yet it has none to give: `(first :nil)`,
`(second :nil)` and the rest give `:nil`, and `(rest :nil)` and `(most
:nil)` an empty list, a new one each time. Any other symbol gives its own
chars, so `(first :a)` is `":"`, which is true.

### A quoted list is the one list, every time

```vdu
(defun f () (defq out '()) (push out 1))
(f) ; -> (1)
(f) ; -> (1 1)
```

The quoted list is part of the code, and `push` changes it. Use `(list)`
for a list that will be changed.

### `(cat lst)` is a new list of the same things, `(copy lst)` is new all the way down

`(cat lst)` is a new list of the same elements. A list inside it is the
same list in both. If the whole of it is to be copied, `(copy lst)` does,
it copies the list and every list in it, however deep.

```vdu
(defq a (list 1 (list 2 3)) b (cat a) c (copy a))
(push (second b) 9)
(second a) ; -> (2 3 9), b has the same inner list
(second c) ; -> (2 3), c has one of its own
```

Which object a thing is, is what `(weak-ref)` gives, a number, so the
two can be told apart for sure: of a form of 8 lists, not one list of its
`copy` has the number of a list of the original, and all but the top one
of its `cat` have.

It is lists that `copy` copies. What is in one that is not a list, a str,
a `nums`, an `array`, is the same one in both, and `copy` of one of those
by itself gives it back. And it is for plain lists: a map or an object is
a list underneath, and `copy` of one is a plain list of what it is made
of, no longer a map. An environment has `(env-copy)`.

### A str mailed on the one node is the str itself

A message to a task on the same node is not copied, what arrives is the
object that was sent. If the one who gets it writes into it, the sender's
is written into, and so is any list or set the sender had put it in.

```vdu
(defq mbox (mail-mbox) sent (str-alloc 8))
(mail-send mbox sent)
(set-long (mail-read mbox) 0 5)
(get-long sent 0) ; -> 5
```

The Net service kept the address of each peer in a set, and mailed the
same str to the link, which cuts it at the `:` where it lies. The key was
never found again, and every beacon made another link. Send `(cat msg)` if
you keep what you send, or if you do not know what the other end does.

### Numbers do not mix

A number with a point, `1.5`, is a fixed, 16 bits each side of the point.
A number without is an integer. A double is a third kind, made with `(n2d)`.
Arithmetic on two kinds is an error, `wrong_types`, which is easy to find.
A compare is not.

```vdu
(+ 1 1.5)  ; wrong_types
(= 1 1.0)  ; -> :nil, and no error
```

Write both as the one kind, `1.0` or `1d`, or change what is not
written there, `(n2q x)`, `(n2i x)`, `(n2d x)`.

A fixed is rounded to the nearest 1/65536 as it is read, `0.001` is
`0.00101`. A double that is exact is written `0.001d`, and `(n2d
0.001)` is that fixed made a double.

### A type is a chain of classes, and `x?` asks if a class is in it

`(type-of)` gives the classes a thing is, the one it inherits from first
and its own last. A double is a fixed, and a fixed is a num.

```vdu
(type-of 3)           ; -> (:num)
(type-of 1.5)         ; -> (:num :fixed)
(type-of 1.5d)        ; -> (:num :fixed :double)
(type-of (list))      ; -> (:seq :array :list)
(type-of (Fmap))      ; -> (:seq :array :list :hset :hmap)
```

A predicate with one `?` asks if a thing is of a class or of any class
built on it, is its class in that chain. The answer is true or it is
`:nil`. What comes back when it is true is not `:t`, it is a number as it
happens, `0` for one, and `0` is true, only `:nil` is false. It is an
answer to test, not a value to read.

```vdu
(num? 1.5d)           ; -> true, a double is a num
(list? (Fmap))        ; -> true, a map is a list
(if (num? 3) "yes")   ; -> "yes", though what (num? 3) gave was 0
```

A predicate with two, `list??`, asks if it is that class itself, the last
of the chain, and no other. There is one for each class that others are
built on and that is made itself, `list??`, `num??`, `fixed??`,
`nums??`, `fixeds??` and `str??`. `:array` is not made itself, only
`:list` and `:nums` on it, so there is no `array??`.

```vdu
(list?? (list))       ; -> :t
(list?? (Fmap))       ; -> :nil
(str? 'name)          ; -> true, a symbol is a str
(str?? 'name)         ; -> :nil
(num?? 1.5)           ; -> :nil, it is a fixed
```

So to tell a double from a fixed from a num, ask `double?` first, then
`fixed?`, then `num?`. And where a list is to be told from the things that
are built on one, a map, a class of your own, it is `list??` that is
wanted. `(. obj :type_of)` is the chain with the Lisp classes on the end
as well, `(:seq :array :list :hset :hmap :View :Label :Button)`.
[`docs/ai_digest/type_system.md`](type_system.md) has the whole of it.

### `trim` wants its characters in order

```vdu
(trim "  ab \n" " \t\r\n")              ; nothing is trimmed
(trim "  ab \n" (char-class " \t\r\n")) ; -> "ab"
```

The characters to trim are a class, searched by halves, so they have to be
in order, and a str typed as it comes to mind is not. `(char-class)` makes
one, sorted, and with ranges, `"a-z0-9"`. Given one that is not in order,
`(trim)`, `(bskip)` and the like miss some of it, and say nothing.

### `find` of a str of more than one character in a str is an error

```vdu
(find "elx" "hello") ; -> wrong_types
```

`find` takes an element, and the element of a str is a character, so a
longer str gives `wrong_types`, not an answer silently wrong. For a str
inside a str use `(substr text pattern)`, or `(split)` the text and `find`
a whole line in the list.

### The last element is at -2

An index from the end counts the place after the last as `-1`, as the end
of a `slice` is. So `(elem-get seq -2)` is the last element and
`(slice seq 0 -1)` is all of it.

### In a file run by a command, the command's names are taken

A script that a command runs, a diagram of `make docs` say, is read with all
the command has. `(defq make (lambda ...))` there is not a new `make`: where
the script then calls `(make)` it was bound, as it was read, to the function
of that name the command has. Give what a script defines names of its own.

### A `defq` in a loop of a function is to the function's own name

A `(defq)` makes a name in the environment it is run in, and the body of a
`while` is not one of its own. So in a function that has made `kept`, and
a function inside it that uses `kept`, a `(defq kept (list))` in its loop
is not a new list beside the other: it is the one name, and the inner
function has the new list from then on. A gopher runner lost its cache of
objects so, and every gopher answered "none". Give a loop's names their
own spelling. `check` says so, `again`.

### `lines!` stops at the first line its function gives other than `:nil`

```vdu
(lines! (# (push out %0)) stream) ; one line, push gives the list
(lines! (# (push out %0) :nil) stream) ; all of them
```

`(lines! fn stream)` is `some` of the lines, not `each`: it gives what the
function gave, and reads no more. A function that ends in a `push`, or an
`(and ...)` that pushes, takes the first line it keeps and no other. End it
with `:nil`. A playlist reader of the Jukebox kept one song of 29 so.

### `sort` needs to be told how, for anything but strs

`(sort (list 3 1 2))` is an error. `(sort lst (const -))` for numbers. It
sorts the list it is given, it does not make another.

### `find` of a vector of numbers is by what it holds

`find` asks with `eql`, and a nums, a doubles and their kin are the same
to `eql` if they hold the same numbers. Two of them made empty to be
filled later are the same, so `find` gives the first for either. A world
of `lib/physics` kept its gathers so, and every pair went to the first of
them. Keep the number each was put at, not the vector to look for.

```vdu
(defq a (nums) b (nums) all (list a b))
(find b all) ; -> 0
(dec (length (push all (nums)))) ; its place, kept
```

### `elem-set` gives back the sequence, not what was put in it

`(elem-set seq i val)` is `seq`. A slot made on demand and given back in
one form gives the whole list.

```vdu
(ifn (elem-get kept i) (elem-set kept i (nums))) ; the list, the first time
(unless (defq held (elem-get kept i)) (elem-set kept i (setq held (nums))))
held
```

## Errors

### What the build checks, and what it does not

A wrong number of args, a wrong type, an index past the end, are each an
error with the name of the function, in every build.
[`docs/ai_digest/exceptions.md`](exceptions.md).

Not every wrong type is caught. A set or a map
is a list to `(list? x)`, see above, and `(find k x)` or `(nempty? x)` on
one is a segmentation fault with nothing said, and what the session had
printed is lost. Ask `(list?? x)`, or the class, `(Fset? x)`, first.

### A handler that gives `:nil` passes the error on

```vdu
(catch (work) (progn (tidy-up) :nil)) ; the error carries on up
(catch (work) (progn (tidy-up) :t))   ; the error ends here
```

Both are wanted, the trap is a handler whose last form happens to be `:nil`,
a `print` is not, a `setq` to `:nil` is.

### Let go of nothing that is still open

An error that goes up through a function takes its locals with it. If one
was a `Pipe` to a command that will not end by itself, the task waits on it
for ever, and the error is never seen. `(pipe-run)` closes its pipe as an
error passes. If you hold a `Pipe` yourself, `catch`, `(. pipe :close)` or
`(. pipe :abort)`, and give `:nil` to pass the error on.

A pipe to commands that end when their stdin does is safe to let go of,
its stdin is ended first.

### A test must not be made from the clock

A number that is different every run, the time say, finds a fault one run
in many, on one machine in three. Reading `1791408183000000.0` once stopped
an x86_64 node, and nothing else. If a task of a test just vanishes on one
kind of CPU, think of a divide, and of the size of the numbers. That one is
fixed, and has tests of its own, the habit is what is left.

### A function defined again does not reach those that already call it

A call to a function is bound to the function as it was when the caller was
defined. `(redefun)` gives the name a new one, for what is defined after.
What was defined before goes on calling the old.

```vdu
(defun where () "the real place")
(defun tidy () (pii-remove (where)))
(redefun where () "somewhere safe")
(tidy)		;the real place is removed
```

So an app's functions can not be pointed somewhere else by defining one of
them again in a test that imports it. That was tried, to keep a test off
the files of a demo that was running, and it removed them. Have the app
read what is to differ from a name, a `(defq)` the test sets first, or run
the test on a copy of the source with the line changed.

### obj-set of no bytes sets an object

`(obj-set obj offset n val)` copies n bytes of val, but an n of 0 is not no
bytes: it sets an object reference there, the one there let go of. Made of
a vector that may be empty, an empty mesh, so a count of 0, it writes the
vector into the bytes of a str and frees what the bytes were taken to be,
and the node goes down later, nothing said. Copy only when there is
something to copy.

```vdu
(defq n (* (length v) +int_size) out (str-alloc n))
(if (> n 0) (obj-set out +str_data n v))
```

### The same numbers in any order hash alike

`(hash)` of a vector of numbers is the exclusive or of them all, shifted down
by one, so `(nums 1 2 3)` and `(nums 3 2 1)` have the one hash, and two that are
equal cancel out. A map keyed by such vectors, the orders things can be in say,
has them all in one bucket and finds each by looking at every one before it.
Twist's 40,320 orders of eight took 47 seconds so. Key by one number made of
them, `(nums-dot v worths)`, and it was 0.4.

## A Constant List Is Its Quoted Form In A Backquote

`(defq +names ''(a b c))` is `'(a b c)`, a list of two, `quote` and the list, so
that the pre-binder can put it in place of the name. What is worked out in a
`` `', `` of a `(defq)` is not pre-bound: `(length +names)` there is 2, not 3. Have
the size from the enum it goes by, or work it out in a function of its own, which
is pre-bound. Robots' twelve had the lights of two of them by it, with no error.
