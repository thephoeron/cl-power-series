# Faults of the original

The tests of 0.0.3 found 20 of these. The work on those found eight more, and random
expressions, compared with the same on plain lists, found three. The last is a weakness that
was known without a test before. SERIES 2.2.11 has all 32: the same tests run on it in CI. Since 0.0.4 the kernel is mended, and each entry says how.
A test calls `fixed-fault` with the name below. It expects the fault in SERIES, and the right
result in the kernel. [changes.sexp](changes.sexp) lists the results that each fix changes.

*Optimized* is the loop that SERIES makes of an expression. *Unoptimized* is what the
expression does when it can't be made into a loop, or when
`*optimize-series-expressions*` is false. The two should always agree.

## Wrong results

Nothing is reported, and the value is wrong.

### a series whose readers end at different times

```lisp
(let ((x (scan (list 1 2 3))))
  (list (collect (map-fn t #'cons x #Z(5 6)))
        (collect (catenate x #Z(7)))))
```

Optimized, the first list is `((1 . 5) (2 . 6) (3 . 6))`. It should be `((1 . 5) (2 . 6))`.
The loop has to go on after `#Z(5 6)` ends, for the other reader of `x`, and it runs the
first reader once more with the old 6.

*Fixed*: `check-termination` (`merging/on-line`) marks which parts of a loop each output needs.
The mark of `x`, which the other reader needs, went on to the first reader as well, as if `x`
needed that. So nothing stopped the first reader. The loops of such expressions change, and no
others.

### several readers that end together

```lisp
(let* ((x (map-fn t #'identity #Z(1 2 3 -1 5)))
       (y (until-if #'minusp x)))
  (list (collect y) (collect-sum y) (collect-first x)))
```

Optimized, this is `((1) 1 1)`. It should be `((1 2 3) 6 1)`. Two readers end together here,
where `y` ends, and another has ended earlier. The loop stops with the earlier one.

*Fixed*: `make-test` (`merging/on-line`) makes the test for the end of such a loop from the
conditions of its outputs, and leaves out a condition that another one covers. Of two equal
conditions it left out both. Now it keeps one of them.

### readers that put elements before an empty series

```lisp
(let ((x (scan '())))
  (list (collect (catenate #Z(4 7) x)) (collect (catenate #Z(5 8) x))))
```

Optimized, this is `(nil (5 8))`. It should be `((4 7) (5 8))`. The part of the loop that reads `x`
is turned inside out, and then begins with the first element of `x`. What it does before that
ran only once there was such an element.

*Fixed*: `convert-to-reducer` (`merging/off-line`) puts that before everything else when it does
anything. The loops of such readers change, and no others.

### a series that is read beside one that ends first

```lisp
(let* ((a (scan '(1)))
       (b (scan '(5 7))))
  (list (collect (map-fn t #'+ (catenate #Z(2) a) (catenate #Z(0 0 0) b)))
        (collect b)))
```

Optimized, this is `((2 1) nil)`. It should be `((2 1) (5 7))`. A reader of two series ends with
the first one that ends. The other readers of `b` still need all of it then. So it is with
`choose-if` and `expand`.

*Fixed*: `make-read-arg-completely` (`merging/off-line`) makes a reader go on to the end of a
series. It did so only when the reader's own code has an exit, and not when the reader ends with
another input. Now it does in both cases. The loops of such readers change, and no others.

### a SCAN-RANGE of floats from an integer

`(collect (scan-range :upto 2 :type 'single-float))` is `(0.0 1.0 2.0)` optimized and `(0 1 2)`
unoptimized. The documentation says that the series has numbers of the type, and that it starts
from the integer 0 by default. With a variable in place of the quoted type, it is `(0 1 2)`
either way.

*Fixed*: it is `(0.0 1.0 2.0)` in each case.

### the order of the values of a series function

```lisp
(defun evens-and-odds (x)
  (declare (optimizable-series-function 2))
  (values (collect (choose-if #'evenp x)) (collect (choose-if #'oddp x))))
```

For the series of 5 and 6, this gives `(5)` and `(6)`, and it should give `(6)` and `(5)`. The
values come in the order in which the parts of the loop were merged. With a LET around the
VALUES, the order is right.

*Fixed*: the function returns them as written. Only the order changes, and not the loop.

### SCAN of what COLLECT gives

`(collect (scan (collect 'vector #Z(1 2))))` is `#(1 2)` optimized. It should be `(1 2)`.
`lister-p` looks for the type in the wrong place of the call, takes the vector for a list,
and hands it on unchanged. `(collect 'vector (scan (collect 'vector #Z(1 2))))` stops with a
type error for the same reason.

*Fixed*: it reads the type from the right place. Expressions that collect a list keep the
shortcut, and the others copy.

### a sequence type that a call of LIST computes

`(collect (list 'vector t) #Z(1 2))` is a list optimized, and a vector unoptimized.
`(collect (scan (list 'vector t) (vector 1 2)))` stops with an error optimized. The call
of `list` is itself read as the type `(list 'vector)`.

*Fixed*: only a quoted type counts as one that is known when the expression is compiled. A
variable called `list` isn't taken for the type any more either.

### SCAN of a vector with a fill pointer

`(collect (scan v))`, where `v` has three elements and its fill pointer is at 2, has two
elements optimized and three unoptimized. With `(scan 'vector v)` it's two both ways.

*Fixed*: it's two both ways, as Common Lisp's sequence functions have it.

### a gatherer of a collector that goes on after its input

A gatherer of `(lambda (x) (collect (catenate x #Z(5))))` that gets 1 and 2 gives `(1 2)`,
optimized or not. It should be `(1 2 5)`. When `result-of` ends the input, only the code for
after the loop ran, and not what the loop still had to do. In the same way, a gatherer of
`(lambda (x) (collect (catenate #Z(4) x)))` that gets nothing gave `()` and not `(4)`.

*Fixed*: `gathererify` (`library/gatherers`) makes other code for a collector that does something
before its first element or after its last one. That code also runs for the result, with the
input at its end. The gatherers of other collectors keep their code.

## A loop that never ends

### a choice from two series that others read too

```lisp
(let* ((a #Z(1 2 3))
       (b #Z(4 5 6))
       (x (choose-if #'oddp (map-fn t #'* a b))))
  (list (collect a) (collect b) (collect (catenate x #Z(9)))))
```

Optimized, this never ends. Unoptimized it's `((1 2 3) (4 5 6) (9))`. With only one of `a`
and `b` read as well, it's right.

*Fixed*: the test that stops a loop once all its outputs are complete is in the same function,
`check-termination`. It came after a test that skips the first part of the loop, and that one
always skipped it here. Now it's the first.

### an unbounded series whose readers all end

```lisp
(let ((x (scan-range)))
  (list (collect-first x) (collect-first (choose-if #'plusp x))))
```

Optimized, this never ends. It should be `(0 1)`. One of the readers is made to read all of
`x`, so that the others get what they need. It had a test for the end only when all readers
have one input each, and no reader gives a value that isn't a series. It also counted one
reader twice in the place of another. The same happens with any unbounded series, with more
readers, and with a series that is chosen from another and has no further elements. With a
series that ends, the results are right, but the loop goes on to its end when nobody needs more.

*Fixed*: merging two parts of a loop (`merging/off-line`) now keeps a list of what the result is
still needed for, and of the flag for each of these needs. Once every need has a flag, each place
that sets one of them gets a test for the others, and the loop ends there. A part that goes on
after the series, like `catenate`, starts with what comes next. Loops with several readers that
can end by themselves get these tests, and are shorter when the series has more elements than
they need.

## Valid code refused

Each of these stops with an error, and works the other way or in plain Common Lisp.

### a declared number type without 0

`(let ((x #Z(5 6))) (declare (type (series (integer 1)) x)) (collect x))` can't be compiled,
and nor can `(map-fn '(integer 1 10) ...)`. A loop's variables get 0 as their first value
whatever type of numbers they have.

*Fixed*: such a variable has no first value.

### a default that isn't of the type of the elements

```lisp
(collect (spread #Z(1 0) (scan-range :from 1 :upto 2 :type 'fixnum)))
```

Optimized, this is a type error. It should be `(nil 1 2)`. The elements have a type, and the loop
declares it for the series that comes out of `spread`, which also has the default, here `nil`.
So it is with `expand` and `previous`, and with the default of `collect-first`, `collect-last`,
`collect-nth`, `collect-max` and `collect-min`, except that these have room for `nil`.

*Fixed*: the type of such a variable has room for the default, when this is a constant or a
variable with a type. With any other default it has no type. The loops for elements without a type
are as they were, and so are those with a default of their type.

### AND in the declared type of a series

`(declare (type (and series (series integer)) x))` stops for the same reason. The type is
read as `(and series integer)`, and 0 isn't of that type. ECL is the exception.

*Fixed*: it takes the element type from the parts of `and` that have one.

### a SCAN-RANGE whose type leaves out a number beside the range

`(scan-range :from 0 :upto 9 :type '(unsigned-byte 8))` is a type error, optimized. The loop
counts from one step before the first number, here -1, which isn't of the type. In the same way,
`(scan-range :from 250 :upto 255 :type '(unsigned-byte 8))` counts to 256.

*Fixed*: if the type has bounds, the loop counts in a second variable of a wider type. FIXNUM is
such a type. The loops for a type without bounds are as they were.

### readers of files and streams with a declared type

A series from `scan-file` or `scan-stream` that is declared `(series integer)` is a type
error in SBCL, CMUCL and ECL. The variable for the element also gets the mark for the end of
the file, which isn't an integer.

*Fixed*: what is read goes to a variable without a type first. All loops that read files and
streams have this one variable more.

### gatherers of collectors that end early

A gatherer of `collect-first`, `collect-nth`, `collect-and` or `collect-or` can't be used,
optimized or not. Its code jumps to a label that isn't there.

*Fixed*: the gatherer has that label. A gatherer gives what its collector makes of all the
elements in order. So once the collector has its result, `next-out` is still allowed, and
changes nothing.

### FUNCALL of a collector by name

`(funcall #'collect-sum #Z(1 2))` works optimized. Unoptimized it's an error, since
`collect-sum` is a macro.

*Fixed*: SERIES's own `funcall` turns such a call into one of the collector. Other functions
that call one, such as `mapcar` and `apply`, still can't take the collector by its name. Since
0.0.6 they can take its object, `(find-series-operator 'collect-sum)`.

### LAMBDA forms with more than required parameters

`((lambda (&optional (y 5)) y))` inside a series expression stops with a type error. The
same form with only required parameters works.

*Fixed*: `m-&-r1` asks whether the head of a form is a special operator only when it's a
symbol, and the code that is there for such forms is used.

### COMPILER-LET inside a series expression

`compiler-let` inside a series expression stops with a type error. Around one, it works.
The kernel has a function that walks it, and a later table entry takes its place.

*Fixed*: that entry is gone.

### MULTIPLE-VALUE-BIND of a series to no variable

`(multiple-value-bind () #Z(3 4) (collect #Z(1 2)))` stops with the error for a malformed
binding when it's optimized. Unoptimized, it works, and so does any value but a series.

*Fixed*: `normalize-pair` takes an empty list of variables there. In `mapping` and `iterate` it
still is error 66, both ways.

### optimizable functions whose last form is a variable

`defun` with `optimizable-series-function` fails when the last form is only the name of an
input, as in a function that gives its input back. So does an expression that comes to a
constant or a variable, as in `(let ((x #Z(1 2))) 7)`. The code that is left is an atom, and
`lift-out-vars` took it for a list.

The same function called itself by the name of that variable when it wasn't optimized.

*Fixed*: an atom has no variables to lift out, and the body of such a function is a form.

### COLLECT of an empty list beside another value

`(let ((x (scan '()))) (list (collect x) 1))` stops with the error for a variable without a value
when it's optimized. It should be `(nil 1)`. Of an empty list no loop is left, only what comes
before and after it. Both give a value to the variable of the result, and the second uses the
first. `lift-out-vars` (`code-generation/variables`) moves such values into the LET* of the loop.
It kept only the last one, which was then a variable in terms of itself.

*Fixed*: it moves the first value alone, and only when that is the value that it has in its old
place.

### COLLECT with the type SEQUENCE

`(collect 'sequence #Z(1 0 1))` is an error, and not one of SERIES's own. `make-sequence` gets
`sequence` for the type, which doesn't say what to make. The documentation asks for a
proper subtype, so it's right that this is an error, but the message didn't say why. So it is
with `collect-append`.

*Fixed*: it's error 80 of SERIES's own, which names the type.

### COLLECT with the type SIMPLE-VECTOR

`(collect 'simple-vector ...)` can't be compiled, except in CLISP. Unoptimized, it works.
With a length, as in `(simple-vector 3)`, it works both ways.

*Fixed*: it declares the variable with a type that is one, `simple-vector` alone.

### COLLECT with an array type of rank 1

`(collect '(array t 1) ...)` takes the rank 1 for the length 0, and stops at the first
element.

`(scan '(array t 1) ...)` gives no element for the same reason, optimized or not.

*Fixed*: a number there is the rank, so the length isn't known.

### unoptimized ENCAPSULATED of a scanner without elements

`encapsulated` of a `scan-fn` that gives no element is error 60 unoptimized, and an empty
series optimized.

*Fixed*: the number of outputs comes from the type, not from the first element. It's an empty
series both ways.

### PRODUCING that passes on the alterability of no input

A `propagate-alterability` declaration in `producing` that names something else than an
input is ignored optimized, and an error unoptimized.

*Fixed*: it's error 81 of SERIES's own both ways, also for an input that isn't a series.

### a warning for each unoptimized COLLECT

SBCL gives a full warning when it compiles an unoptimized `collect` without a type, or with a
symbol as its type, so `compile-file` reports a failure, though the code works. It contains
`(cadr 'list)`, and `aref` of what `make-sequence` makes for the type `list`, in places that
never run.

*Fixed*: the first place checks for a list, and the unoptimized code doesn't show the type to
`make-sequence`.

## A loop that isn't made

### PRODUCING whose first inputs are off-line

```lisp
(let ((x (scan '(1 2 3))))
  (collect (map-fn t #'+ x
                   (producing (y) ((in x) e)
                     (loop (tagbody (setq e (next-in in (terminate-producing)))
                                    (next-out y (* 10 e))))))))
```

SERIES reports restriction violation 23 and makes no loop. Its own documentation says that an
input of `producing` is on-line if the body reads it before anything else and only ends there.
Here it was off-line all the same. Where that broke no restriction, the loop was longer than it
had to be.

*Fixed*: `basic-prod-form->frag-body` (`library/producing`) looks for the jump that it puts in the
place of `(terminate-producing)`, and no longer for the form that is gone by then. Each loop with
such an input is shorter, and for each element it has one jump less. The values are the same.

## Inside the kernel

### BIND-IF* with one other form

`(bind-if* (a nil) a 2)` puts its last form in a list, `(2)`, which isn't valid. With no
other form or several, it works. Nothing in the kernel uses it with one.

*Fixed*: it takes the form itself.

## Without a test

Nothing is left here. One entry was here until 0.0.6, and is now
[a fault with a test](#producing-whose-first-inputs-are-off-line). Two more were here until 0.0.5. `delete1a` didn't stop when it had to take an item out of a
longer list without it. Now it ends with the list. `defs-1` was said to put a declaration in one
list too many when documentation comes with it. It does so for a list of the two, but it takes a
cons of them, which is what `defun` gives it. Both have tests now.

## In one Lisp

These are faults of the Lisp. Each example is plain Common Lisp, and three use the MOP.

- **ECL 21.2.1 and ABCL 1.10.0** compile a `return` from inside `mapcar` so that only `mapcar` ends,
  and the code around it goes on. This gives `(0)` and should give `nil`:

  ```lisp
  (defun f (list)
    (block nil
      (cons 0 (mapcar #'(lambda (x) (if (eql x 2) (return nil) x)) list))))
  (compile 'f)
  (f '(1 2 3))
  ```

  So a series from `to-alter` had one element too many there, unoptimized, when one of its other
  inputs ended first. Since 0.0.5 `to-alter` gives the block a name, and it's right in both.

- **ABCL 1.10.0** passes the values of a call twice in a `multiple-value-call` when another
  argument follows and the function calls itself. This gives `(1 2 1 2)` and should give
  `(1 2 nil)`:

  ```lisp
  (defun f (n)
    (if (= n 0) (values 1 2) (multiple-value-call #'list (f (- n 1)) nil)))
  (compile 'f)
  (f 1)
  ```

  `destarrify-1` of SERIES makes such calls, so the tests didn't load. Since 0.0.5 it takes the
  values into variables first.

- **ABCL 1.10.0** makes code that it can't load of a `multiple-value-bind` without variables whose
  value is an argument:

  ```lisp
  (defun f () (list (multiple-value-bind () (print 4) 5) 6))
  (compile 'f)
  ```

  One example of the tests is left out there for this.

- **ABCL 1.9.2** doesn't know that `(mod 3)` is a type of integers. `(subtypep '(mod 3) 'integer)`
  is `nil` and `nil`, and should be `t` and `t`, as it is in 1.10.0. So an optimized `scan-range` of
  that type is a type error there, as it was in every Lisp before 0.0.4, and one test fails.
  With `(unsigned-byte 8)` or `(integer 0 2)` it's right.

- **CMUCL 21f** gives a closure the wrong variables when a funcallable object calls it. This gives
  a list of the closure itself, and should give `(5)`:

  ```lisp
  (defclass f (closer-mop:funcallable-standard-object) ()
    (:metaclass closer-mop:funcallable-standard-class))
  (defun closure (x) #'(lambda () (list x)))
  (compile 'closure)
  (let ((f (make-instance 'f)))
    (closer-mop:set-funcallable-instance-function f (closure 5))
    (funcall f))
  ```

  Operators are such objects since 0.0.6, and the kernel makes their closures with CMUCL's own
  `kernel:instance-lambda`.

- **ABCL 1.10.0** compiles what a compiler macro returns without expanding all macros in it first.
  This is an error, and should give `1`:

  ```lisp
  (defun f (x) x)
  (define-compiler-macro f (x) `(symbol-macrolet ((y ,x)) y))
  (funcall (compile nil '(lambda () (f 1))))
  ```

  A user's collector begins its loop by a compiler macro since 0.0.6, which expands the loop itself
  on ABCL.

- **CLISP 2.49.93+** keeps no docstring for a name whose function is a funcallable object. **Clasp
  3.0.1** signals an error when it describes such an object. The first `print` gives `nil` in CLISP
  and should give the string:

  ```lisp
  (defclass f (closer-mop:funcallable-standard-object) ()
    (:metaclass closer-mop:funcallable-standard-class))
  (setf (fdefinition 'g) (make-instance 'f)
        (documentation 'g 'function) "What G does.")
  (print (documentation 'g 'function))
  (describe #'g)
  ```

  `(documentation #'name 'function)` and `(describe-object #'name *standard-output*)` work for an
  operator on both.
