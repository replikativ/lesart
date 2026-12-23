# Writing an interpreter

lesart is made to find references, but its parsers return the whole syntax of a
program. That is enough to run it. This guide starts with an interpreter of 25
lines, and then shows how [the demo](../dev/demo/python.clj) in this repository
runs a good part of Python.

## The syntax tree

`lesart.tree-sitter/parse` turns text into nested maps:

```clojure
(require '[lesart.tree-sitter :as tree-sitter])

(tree-sitter/parse :python "x = 2 + 3")
```

Without the outer two nodes, that is

```clojure
{:type "assignment" :from 0 :to 9
 :children [{:type "identifier" :field "left" :from 0 :to 1 :children []}
            {:type "binary_operator" :field "right" :from 4 :to 9
             :children [{:type "integer" :field "left" :from 4 :to 5 :children []}
                        {:type "integer" :field "right" :from 8 :to 9 :children []}]}]}
```

- `:type` is what the grammar calls it. Each grammar has its own names.
- `:field` is what it is to the node around it: the `left` of an assignment.
- `:from` and `:to` are where it is in the text. The tree has no text itself, and
  leaves out keywords and punctuation. So the `+` is found between the operands.

## In 25 lines

An interpreter is a function that looks at the type of a node and does what it
says. This one knows numbers, variables and arithmetic:

```clojure
(defn evaluate [source]
  (let [root  (tree-sitter/parse :python source)
        text  (fn [{:keys [from to]}] (subs source from to))
        field (fn [node name] (some #(when (= name (:field %)) %) (:children node)))]
    (letfn [(run [names node]                       ; => the names after a statement
              (case (:type node)
                "module"               (reduce run names (:children node))
                "expression_statement" (run names (first (:children node)))
                "assignment"           (assoc names (text (field node "left"))
                                              (value names (field node "right")))))
            (value [names node]                     ; => what an expression is
              (case (:type node)
                "integer"                  (parse-long (text node))
                "identifier"               (names (text node))
                "parenthesized_expression" (value names (first (:children node)))
                "binary_operator"
                (let [left (field node "left") right (field node "right")
                      operator (.trim (subs source (:to left) (:from right)))]
                  (({"+" + "-" - "*" *} operator) (value names left) (value names right)))))]
      (run {} root))))

(evaluate "x = 2 + 3 * 4\ny = (x - 4) * 10")
;; => {"x" 14, "y" 100}
```

That `*` comes before `+` is already in the tree: the parser did that.

## The demo

```console
$ clojure -M:demo dev/demo/programs/language.py
```

or from Clojure, with `dev` on the classpath:

```clojure
(require '[demo.python :as python])

(python/run "print(sum(x * x for x in range(4)))")
;; => {:out "14\n"}

(python/run "def f(x):\n    return 1 / x\n\nf(0)")
;; => {:out "" :error "ZeroDivisionError: division by zero" :line 2}
```

It has functions with closures, defaults, `*args` and `**kwargs`, classes with
multiple inheritance, `super()`, properties and operators, exceptions with
`finally`, comprehensions, slices, f-strings and integers of any size.

It does not have `yield`, `with`, `async` or `match`, and of the standard library
only some builtins and methods of strings and collections. What it does not know
it refuses before the program starts:

```clojure
(python/run "with open('x') as f: pass")
;; => {:out "" :error "Not supported: with statement" :line 1}
```

### Compile once, then run

`evaluate` above looks at the type of each node each time that it runs. In a loop
that is a lot of looking. The demo goes through the tree only once, and makes a
Clojure function of each node, which takes the scope it runs in. This is `not x`:

```clojure
"not_operator" (let [f (expr a)]                       ; once
                 (fn [scope] (not (truthy? (f scope))))) ; each time
```

### Scopes

A scope is a mutable map of names, and the scope around it. A function remembers
the one it was defined in, which is all that a closure is. Python has some rules
of its own here:

- A name that a function assigns *anywhere* belongs to it *everywhere*. So the
  names are collected before, and using one too early is an `UnboundLocalError`.
- `global` and `nonlocal` change where an assignment goes.
- Methods do not see the names of their class without `self`.

### Statements that leave

`return`, `break` and `continue` end more than themselves. Each statement returns
nil to go on, or `:break`, `:continue` or a `Return` with the value. A block stops
at the first that is not nil and hands it on, until a loop or the call takes it.
Exceptions of Python are exceptions of the JVM, with the object of Python in them.

### Values

Where the JVM has the same, it is used: strings, numbers that grow, `ArrayList` for
lists, `LinkedHashMap` for dicts, which keep their order in Python, too, and
Clojure vectors for tuples. What is different is written down: `-7 // 2` is `-4`,
`True + 1` is `2`, and `0.1 + 0.2` prints like in Python.

### What a program can reach

Only what it is given. There is no way from a value to its Java class, and names
are looked up in the scopes and a table of builtins, and nowhere else. `:modules`
adds what it can import, as Clojure functions:

```clojure
(python/run "import host\nprint(host.ask('x') + 1)"
            {:modules {"host" (python/module "host" {"ask" (fn [question] 41)})}})
;; => {:out "42\n"}
```

A program ends after a number of calls and rounds of loops, `:steps`, and when it
prints too much or makes something huge at once.

**This is not a sandbox for hostile programs.** Memory is only limited roughly, and
nobody has tried hard to get out. For that, run it in a process of its own.

### Does it do the same as Python?

[language.py](../dev/demo/programs/language.py) goes through all of the above, and
[language.txt](../dev/demo/programs/language.txt) is what CPython prints for it.
A test compares that with the interpreter. Known differences: `True` and `1.0` are
other keys of a dict than `1`, and characters like an emoji count as two.

It is at least five times slower than CPython in a small benchmark of calls,
loops and sorting.

## Other languages

`parse` also knows `:typescript`, `:tsx`, `:java`, `:go` and `:rust`. The way is
the same, but types, scopes and values are those of each language, so there is
little to share. What lesart knows of names and types does not help either: for
finding references it leaves out operators and the values of literals.
