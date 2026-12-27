# Clojure: what calls what, and where a value goes

*Experimental.*

lesart reads Clojure source and follows what moves where: functions that are passed
on, maps, atoms, records, protocols and multimethods, `core.async` channels. It does
not load the code. From this it answers questions ("what is affected if I change
this?") and runs checks ("does text from a request get into an SQL statement?").

The rules are Datalog for [Datahike](https://github.com/replikativ/datahike), which you
add yourself:

```clojure
(require '[datahike.api :as d]
         '[datahike.db :as db]
         '[lesart.clojure.checks :as checks]
         '[lesart.clojure.rules :as rules])

(def api
  {:q d/q :db-with d/db-with
   :empty (db/empty-db rules/schema {:schema-flexibility :read :keep-history? false})})

(def shop
  (checks/database api {} [["src/shop.clj" (slurp "src/shop.clj")]]))   ; [path text] for each file
```

`database` does all the work once: 80 files with 25,000 lines take about ten seconds,
270 files with 97,000 lines half a minute. After that a question takes milliseconds.

In some programs each value can get anywhere, like in an interpreter that calls any function
with any arguments. Such a one can take all memory. This keeps it from that:

```clojure
(require '[datahike.query.resource :as resource])

(def bounded-api
  (assoc api :bounded (fn [limit & query]
                        (try (binding [resource/*max-intermediate-slots* limit] (apply d/q query))
                             (catch Exception e (when-not (resource/limit-exceeded? e) (throw e)))))))
```

A program that is too much for the exact rules is then read with lighter ones, and
`(checks/light? d/q db)` says so. They find who calls whom about as well, but do not follow
text that goes from one function to another in a map.

## Checks

```clojure
(checks/run d/q shop checks/checks)
;; => ({:check :sql-from-outside
;;      :code "shop/find-by" :path "src/shop.clj" :line 3
;;      :from {:key ":params" :code "shop/page" :path "src/shop.clj" :line 5}
;;      :way  [{:code "shop/page" …} {:code "shop/sorted" …} {:code "shop/find-by" …}]
;;      :then []})
```

A finding that follows a value says where it was taken from outside and all places it
came through. Read `:way` before you change something: if one step is wrong, so is the
finding. The shorter the way, the surer it is, and findings with short ways come
first. `:then` has the places that are only reached through this one.

A finding about what a call does, like `:effect-in-swap`, says `:at` which place it does
that, with the calls on the `:way`. If there are many such places, it has the nearest.

| check | reports |
|---|---|
| `:sql-from-outside` | text from a request in an SQL statement |
| `:command-from-outside` | … that decides which program runs, or in the command of a shell |
| `:code-from-outside` | … that is evaluated or read as code |
| `:path-from-outside` | … that names a file |
| `:request-from-outside` | … that decides which address the program itself calls |
| `:redirect-from-outside` | … that decides where a visitor is sent |
| `:html-from-outside` | … in a page without being escaped |
| `:objects-from-outside` | data from a request that becomes objects of any class |
| `:effect-in-swap` | a function given to `swap!` that does more than give a value |
| `:blocking-in-go` | code in a `go` block that blocks, also in functions it calls |
| `:parking-in-function` | `<!` in a function inside of a `go` block |
| `:lazy-after-close` | a lazy sequence that leaves the `with-open` it reads from |
| `:unused-private` | a private definition that nothing uses |
| `:never-reached` | code that nothing uses. Needs `:namespaces` |
| `:forbidden-dependency` | code that uses a part of the project it should not know. Needs `:layers` |
| `:misspelled-key` | a key that is read but never written, one letter off one that is |

Those that need parameters run when they get them:

```clojure
(checks/run d/q shop checks/checks
            {:forbidden-dependency {:layers [["shop.core" "shop.web"]]}
             :never-reached {:namespaces "shop"}})
```

To see only what a change adds, run them on both versions. Lines may move:

```clojure
(checks/added (checks/run d/q before checks/checks) (checks/run d/q after checks/checks))
```

## Questions

```clojure
(checks/ask d/q shop (:affected checks/questions) {:name "shop/price"})
;; => ({:code "shop/total" :path "src/shop.clj" :line 4} …)
```

| question | parameter | answers |
|---|---|---|
| `:callers`, `:callees` | `:name` | who calls a function, and what it calls |
| `:affected` | `:name` | all that calls it, directly or through others |
| `:does` | `:name` | what it does besides giving a value, and where |
| `:key-reads`, `:key-writes` | `:key`, as `":item/price"` | where a key of maps is read, and put in |
| `:comes-from` | `:name` | which functions make what this one is given |
| `:ends-up` | `:name` | which functions of libraries get what this one gives |

## Checks of your own

A project knows rules that no general tool does: "the time is an argument", "only
`shop.db` talks to the database". Write them down once, in a file with EDN:

```clojure
{:checks
 {:clock
  {:about   "Take the time as an argument, so that tests can set it."
   :query   [:find ?code ?site :in $ %
             :where [?library :name "System/currentTimeMillis"]
                    [?site :names ?library]
                    [?site :in ?code]]
   :reports "(ns a) (defn f [] (System/currentTimeMillis))"
   :passes  "(ns a) (defn f [now] now)"}}

 ;; What functions do that lesart does not know.
 :library    {"legacy.db/run" {:danger [["sql" 1]]}      ; its second argument is SQL
              "legacy.db/quote" {:cleans "sql"}}
 :parameters {:forbidden-dependency {:layers [["shop.core" "shop.web"]]}}
 :without    [:misspelled-key]}
```

```clojure
(let [{:keys [own checks parameters options]} (checks/project (slurp "checks.edn"))
      code (checks/database api options files)]
  (assert (= [] (checks/failures api own options)))   ; do the checks do what their examples say?
  (checks/run d/q code checks parameters))
```

How to write one, whether you are a person or an agent:

1. **Begin with the two examples**, the code it must report and the code it must not.
   `failures` tells whether the query agrees with them. A check without both is refused.
2. **Look at the facts** of the example before you write the query:
   `(checks/facts d/q (checks/database api {} [["a.clj" example]]))`.
3. **Write the query.** Name what you find `?code` and `?site`: these give the path and
   the line. `?at` is one more place. Any other name shows up as it is.
4. **Run it on the project** and read some of what it reports. If much of it is fine,
   add such a case to `:passes` and make the query narrower.

A query can call any function on the classpath, so run only the checks of projects
whose code you would run, too, or bind `datahike.query.resolve/*symbol-resolver*` to
`safe-symbol-resolver` (and register `lesart.clojure.checks/nearly?`).

[Geschichte](https://github.com/replikativ/geschichte) does all of this for a
repository, from the command line and from a REPL: `ges code check` runs the checks,
with those in a file `lesart.edn`, and `ges code check main` reports only what is new
since the branch `main`.

### What there is to ask for

| fact | says |
|---|---|
| `[?code :name "shop/price"]` | a definition, by its full name. `:path` and `:line` say where |
| `[?code :uses ?other]` | mentions the other definition |
| `[?code :code/calls ?other]` | can call it, also as an argument or through a protocol |
| `[?code :private true]`, `:entry` | it is private; it is a test or `-main` |
| `[?site :in ?code]` | a call, read or write that is in this code, with a `:line` |
| `[?site :names ?library]` | calls this function of a library. Its `:name` is `"clojure.core/slurp"`, `"java.io.File/new"`, or `".close"` for a method |
| `[?library :effect "io"]` | what that does: `"io"`, `"output"`, `"state"`, `"blocks"` |
| `[?site :site/target ?function]` | a function of the project that the call can run |
| `[?site :site/unsure true]` | it can run any of more than eight, as when it takes a function out of a table |
| `[?site :within ?function]` | the function that the site is directly in |
| `[?site :region "go"]` | is in a `go`, `"swap!"`, `"alter"` … |
| `[?site :load/field ?key]` | reads this key. Its `:name` is `"[':item/price']"` |
| `[?site :writes ?key]` | makes a map with this key |
| `[?x :arg/site ?site]` | an argument: `[?x :arg/index 0]`, and `[?x :arg/node ?place]` for where its value is |

| rule | says |
|---|---|
| `(reaches ?code ?other)` | calls it, directly or through others |
| `(runs ?site ?function)` | the call runs it, directly or through others. Calls that are `:site/unsure` are left out |
| `(does ?site ?effect ?at)` | the call has this effect, at `?at` |
| `(moves ?place ?other)` | a value can get from one place to the other, as it is, in a map, or in a text |

"Only `shop.db` talks to the database":

```clojure
[:find ?code ?site :in $ %
 :where [?library :name ?n] [(clojure.string/starts-with? ?n "next.jdbc/")]
        [?site :names ?library] [?site :in ?code]
        [?code :name ?c] (not [(clojure.string/starts-with? ?c "shop.db/")])]
```

## What comes from outside

The keys of a Ring request: `:params` and its relatives, `:query-string`, and `:uri`,
`:headers`, `:cookies` and `:body` if the map is called `request` or `req`, or something
reads a key from it that only requests have. `:outside` in the options, or in the file of
the project, names other keys instead.

These end a way: a number, a value from a set (`(allowed x)`, `contains?`, `case`,
`=`), a pattern without wildcards (`(re-matches #"[a-z]+" x)`, but not `#".*"`),
`honey.sql/format`, escaping, and a lookup in a database.

## Macros

lesart knows those of `clojure.core` and `core.async`. For others there are three ways:

- **From a REPL**, where the code is loaded, expansion is exact. `:expand` is a function
  of the name of a namespace and a form, which gives what the form turns into:
  `{:expand (fn [ns form] (binding [*ns* (the-ns (symbol ns))] (macroexpand-1 form)))}`
- Without it, a macro of the project counts as a call of the functions that its
  template calls.
- What a macro of a library does is guessed from its shape, like `with-…` with bindings.

`[?code :unexpanded ?macro]` tells which were not expanded.

## How good is it?

We recorded which functions called which while the tests of two projects ran, and
compared. No macros were expanded:

| | calls that ran and were found | found calls of functions that ran which did run |
|---|---|---|
| Geschichte, 25,000 lines | 99.2% | 91.8% |
| Spindel, 28,000 lines | 89.9% | 84.0% |

The rules were written with Geschichte at hand, so its numbers flatter. Spindel is a
hard case: much of it is made by macros, and passes continuations around. A call that did
not run in the tests may still be right, so the second number is a lower bound.

The checks themselves have not been measured: we know of no collection of Clojure code
with known mistakes. Take what they report for a place to look at.

## What it misses

- **Two platforms.** A `.cljc` file is read as Clojure, also where ClojureScript calls
  it. `:platform :cljs` reads the other side.
- **Order.** An atom has all that was ever put into it, at any time.
- **Who asked.** A function that makes a map from its arguments gives the same map to
  all that call it, with the values of all. Long ways are often wrong for this reason.
- **Checks by other functions.** `(validate! x)` is not known to end a way. Say so in
  `:library`, if it returns what is safe: `{"shop/checked" {:cleans :all}}`.
- **What the source does not say:** `eval`, `intern`, `resolve` with names made at run
  time, reflection, and Java.
