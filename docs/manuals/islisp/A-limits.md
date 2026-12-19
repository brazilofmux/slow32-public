# Appendix A: Limits {-}

`islisp` runs on SLOW-32 with a heap of 32 MB and a stack of 4 MB,
which its build gives the linker.  Its limits are those two, almost
all; it has few tables of fixed size.  The numbers below were measured
on SLOW-32; a program's own data take room from the same heap, and the
deepest recursion depends on what each call does, so they are a guide
and not a promise.

## The text of a program {-}

| | |
|---|---|
| A line, a symbol's name, a string, a number written in the text | any length |
| Lists in lists, as `read` reads them | some 17,000 deep |
| Symbols | any number |
| The name given to `import` | 1,000 bytes or so: the library directory, the name and `.lsp` together under 1,024 |

## Data {-}

| | |
|---|---|
| Conses | some 725,000, if nothing else is in the heap |
| A string | some 14,000,000 characters of one byte in UTF-8 |
| A vector | some 3,600,000 elements |
| The rank of an array | any; its elements, as a vector's |
| An integer | as large as the heap holds: 2,000,000 bits were made, and arithmetic on such numbers is slow |
| A float | IEEE 754 double precision (chapter 10) |
| A character | any Unicode scalar value, `#\x0` to `#\x10FFFF` (chapter 9) |
| Files open at once | 125, besides the standard input, output and error |

## A running program {-}

| | |
|---|---|
| Calls in calls, of a function of one argument | some 26,000 |
| Lists in lists, compared by `equal` | some 130,000 deep |
| Lists in lists, written by `format` | some 31,000 deep |
| Arguments of one call, as `apply` gives them | some 245,000 |
| Dynamic bindings in force at once | 64,512 |

Each is reached in one of four stores, and each store, when full,
signals a `<storage-exhausted>` whose description names it: the heap
("the heap is full"), the C stack of the interpreter ("the stack is
full: recursion too deep"), the stack of values the collector must
keep, which holds every call's arguments ("the root stack is full"),
and the stack of dynamic bindings.  A `<storage-exhausted>` is not an
`<error>`, so `ignore-errors` passes it by (chapter 14); a handler of
`with-handler` takes it.

```{.islisp .run .unlike}
(defun p (x) (format (standard-output) "~S~%" x))
(defun depth (n) (if (= n 0) 0 (+ 1 (depth (- n 1)))))
(defun attempt (n)
  (block b
    (with-handler
      (lambda (c)
        (let ((s (create-string-output-stream)))
          (report-condition c s)
          (return-from b (get-output-stream-string s))))
      (depth n))))
(p (attempt 1000))
(p (attempt 1000000))
(p (attempt 1000))
```

```{.output}
1000
"the stack is full: recursion too deep"
1000
```

Each store keeps a part back: the handler runs in it, and so does the
report when no handler takes the condition.  Once the program is well
below the limit again -- the handler has left, by `return-from` or
`throw` -- the part is kept back once more.  A store full a second
time before that ends `islisp` with a message on the standard error
and the exit status 70, past every handler; so does a heap full while
its part is lent.

Easy-ISLisp stops with a segmentation fault on the deep recursion,
past every handler, and what it had written before is lost.

## Printing what has no end {-}

A circular list -- one whose `cdr`s come round to a cons already
passed -- is written to its 100,000th element and then ` ...)`.  The
standard leaves the printing of a circular object undefined; this is
`islisp`'s choice, so that writing one ends.  A list whose `car`s come
round, and a vector that holds itself, have no such cut: writing one
fills the stack, and is a `<storage-exhausted>`.
