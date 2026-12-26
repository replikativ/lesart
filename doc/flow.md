# Which code calls which

*Experimental, for Python.*

`uses` answers where a name is used. This goes further: it follows values, so it
finds that `table[key]()` calls `one`, that `x + y` calls `Money.__add__`, and that
`f(callback)` ends up calling `on_save`.

It has two parts. `lesart.python.flow` reads a file and says as facts what moves
where. `lesart.flow` has rules that put these facts together, for
[Datahike](https://github.com/replikativ/datahike), which you add to your project.

```clojure
(require '[clojure.java.io :as io]
         '[datahike.api :as d]
         '[datahike.db :as db]
         '[lesart.flow :as flow]
         '[lesart.python.flow :as python])

(def facts
  (concat (python/facts {} "shop/model.py" (slurp "shop/model.py"))
          (python/facts {} "shop/cart.py" (slurp "shop/cart.py"))))

(def shop
  (d/db-with (db/empty-db flow/schema {:schema-flexibility :read :keep-history? false})
             (flow/transaction facts)))

(d/q '[:find ?caller ?callee
       :in $ %
       :where (edge ?a ?b) [?a :name ?caller] [?b :name ?callee]]
     shop flow/rules)
;; => #{["shop.cart.total" "shop.model.Price.__add__"] …}
```

The caller is a function, or the module for code outside of functions. Names are
those of modules, classes and functions, as in `shop.model.Price.__add__`. A
function in a function is `outer.inner`, and the lambdas in it are
`outer.<lambda1>`, `outer.<lambda2>` and so on.

Ask from one side and only what is needed is computed:

```clojure
(d/q '[:find [?caller ...] :in $ % ?name
       :where [?b :name ?name] (edge ?a ?b) [?a :name ?caller]]
     shop flow/rules "shop.model.Price.save")
```

## What the rules know

| rule | says |
|---|---|
| `(edge ?a ?b)` | the code `a` calls the function `b` |
| `(target ?site ?f)` | this call, or read of a property, runs `f` |
| `(at ?place ?value)` | what can be at a place: a function, class, object or container |
| `(has ?object ?name ?value)` | what an object has under a name |
| `(extends ?c ?d)` | class `c` is `d` or inherits from it |

They cover what Python calls by itself: operators, iteration, `with`, formatting,
keys of dicts, properties, descriptors, `__getattr__`, metaclasses and what these
fall back to. A function that returns what it was given returns what *this* call
gave, so decorators do not mix up what they decorate. `isinstance` narrows what a
variable has. Some functions of the standard library are known, like
`functools.partial` and `itertools.chain`.

A variable has what the assignments before give it: `x = one`, then `x = two`, and
`x()` calls `two`. A branch that returns or raises does not count for what comes
after, nor one whose condition is a constant that never holds. For a variable that
other functions read or set, all its assignments count everywhere.

An object is known by its class, a list or dict by where it was made. What one
method stores in an attribute, every method finds, in all objects of the class. So
the rules can say that something is called which never is.

## How good is it?

Compared on the macro benchmark of
[PyCG](https://github.com/vitsalis/PyCG), with calls inside of a package. 40
packages were used to find mistakes, so the other 20 are the better hint:

| | packages | right | found |
|---|---|---|---|
| lesart | 40 | 93% | 68% |
| | 20 others | 84% | 87% |
| CodeQL 2.27.7 | 40 | 88% | 42% |
| | 20 others | 92% | 56% |

*Right* is the share of the calls found that are in the benchmark, *found* the
share of the benchmark's calls that were found. Almost two thirds of what lesart misses in
the 40 packages is in `more-itertools`, whose types are in `.pyi` files. CodeQL's Python library is made for
other questions and does not count a read of a property as a call, which the
benchmark does.

[Where text from outside gets](taint.md) uses the same rules.

A project of 5,000 lines takes about 3 seconds on one thread, a third of it for
reading.

## What it misses

- What happens in dependencies. A function of another package is only known if it
  is one of those above.
- `exec`, `eval`, and `getattr` with a name that only exists at run time. If the
  start of the name is known, as in `getattr(self, "visit_" + kind)`, all that
  start like this count.
- Types in `.pyi` files.
