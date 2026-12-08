# Conditionals

In this document we cover the ChrysaLisp conditional statements. The types
available, plus the tricks you can pull with them.

Note that true means *not :nil* and that's significant. Any value other than
`:nil` is *not :nil* !

### if

`(if tst form [else_form])` is a VP native code implemented conditional
statement. It's a simple way to make a test evaluation and evaluate a form if
the test is true and optionally evaluate a separate form if the test evaluates
to `:nil`.

```vdu
(if (= a 0)
	(print "a is 0")
	(print "a is not 0"))
```

The return value of the `(if ...)` is the value of the form evaluated, or `:nil`
if the form is empty.

### when

`(when tst body)` is a way to evaluate a body of statements if the test clause
is true. Not just a single form but an implicit `(progn ...)`.

```vdu
(when (> z (const (i2n focal_len)))
	(defq v (vector x y z) w (/ hsw z) h (/ hsh z))
	(bind '(sx sy sz) (vec-add v (vec-scale (vec-norm
		(vec-add v (vec-sub (elem-get dlist +dlist_light_pos) v))) r)))
	(defq x (+ (* x h) hsw) y (+ (* y h) hsh) r (* r h)
		sx (+ (* sx h) hsw) sy (+ (* sy h) hsh))
	(push out (list (vec-n2q x y z) (vec-n2q sx sy) (n2q r)
		(lighting c z) (lighting (const (vec-i2n 1 1 1)) z))))
```

### unless

`(unless tst body)` is the opposite to `(when ...)`. It just evaluates the test
form and evaluates the body if the result is `:nil`.

```vdu
(unless (eql (defq file (last route)) ".")
	(def (defq node (Button)) :text file :border 0)
	(. node :connect (inc (get :action_event this)))
	(. root :add_child node))
```

### while

`(while tst body)` is a VP native code implemented conditional statement. It's
like `(when ...)` but it'll loop while the test clause is true.

```vdu
(while (< b e)
	(push l b)
	(++ b s))
```

### until

`(until tst body)` is like `(unless ...)` but will loop until the test clause
is true.

```vdu
(until (def? :is_window window)
	(setq window (penv window)))
```

### cond

`(cond [(tst [body])] ...)` is a VP native code implemented conditional
statement. It takes a list of test forms and following bodies to evaluate if
that test form evaluates as true.

Only the first test that evaluates as true has its body evaluated. Also if the
body is empty the true value returned by the test is the returned value from
the `(cond ...)` statement ! That can be very useful. If no test clause proves
to be true then `:nil` is returned from the `(cond ...)`.

So let's see a few examples:

```vdu
(cond
	((= a 0)
		(print "a is 0"))
	((= a 1)
		(print "a is 1"))
	((= b 0)
		(print "b is 0"))
	((= b 1)
		(print "b is 1"))
	((print "no test is none :nil!")))
```

Here the tests using symbol `a` have precedence over those with symbol `b` and
the final clause will happen if no other clause.

```vdu
(cond (a :nil) (:t))
```

Here if `a` is true then return `:nil` else return `:t`. So a simple logical not.

It is possible to evaluate a test and bind the result to a symbol that's then
used in the remaining clauses ! These are not static tests based on the value
of the symbols used at the entry to the `(cond ...)` !

```vdu
(cond
	((= (defq id (getf msg +ev_msg_target_id)) +event_close)
		;close app
		)
	((= id +event_min)
		;minimize app
		)
	((= id +event_max)
		;maximize app
		)
	;ui event for window....
	((. *window* :event msg)))
```

### case

`(case key (k0 body) ((k1 k2) body) ... [(:t ...)])` is a variant of cond that
acts like a fast switch. The `key` form is evaluated and a jump is then made to
the matching body clause, or if no match, the optional `:t` clause.

```file
lib/text/tokenize.inc "case state" "(list token_list"
```

## Tricks with logical statements

`(and ...)` and `(or ...)` can be use as conditional operations as they are
implemented as if a ladder of `(if ...)` by their respective macros.

### and

For the `(and ...)` the forms will be evaluated one by one and will exit if
that clause evaluates as `:nil`. Therefore you can use it to execute a form only
if all the preceding test clauses prove to be true !

```vdu
(and (= (getf msg +ev_msg_type) +ev_type_mouse)
	(/= 0 (getf msg +ev_msg_mouse_buttons))
	(setq mouse_down (getf msg +ev_msg_mouse_buttons)))
```

In this example the mouse_down symbol is only set if the previous 2 clauses
prove to be true.

### or

For the `(or ...)` the forms will be evaluated one by one and will exit if that
clause proves to be true. Therefore you can use it to execute a form only if
all the preceding test clauses prove to be false !

```vdu
(. farm :each (lambda (key val)
	(setq working (or working (. val :find :job)))))
```

In this example the working symbol is set if working is not already set, and if
not then it is set to the value of the `(. val :find :job)` statement. So this
Farm child entry loop will only set the value of working once then quickly skip
all the next clauses.

### nor and nand

`(nor ...)` is `(not (or ...))` and `(nand ...)` is `(not (and ...))`, each
one form. `(nor ...)` gives `:nil` at the first test that is true, and `:t` if
none is; `(nand ...)` gives `:t` at the first test that is `:nil`, and `:nil`
if all are true. Like `(or ...)` and `(and ...)` they stop at the test that
decides, but they only ever give `:t` or `:nil`, never a test's own value.

```lisp
(defq a :nil b 5)
(print (nor a :nil) " " (nor a b) " " (nand b 6) " " (nand b a))
```

Each is a macro to a single `(cond ...)` or `(condn ...)`, a clause a test
giving the answer: `(nor a b)` is `(cond (a :nil) (b :nil) (:t))`, so there
is no `(not ...)` round the `(or ...)` to turn its answer over. `check` points
out a `(not (or ...))` or a `(not (and ...))` that could be one of them.
