# lesart

[![Slack](https://img.shields.io/badge/slack-join_chat-brightgreen.svg)](https://clojurians.slack.com/archives/CB7GJAN0L)
[![Clojars](https://img.shields.io/clojars/v/org.replikativ/lesart.svg)](https://clojars.org/org.replikativ/lesart)
[![CircleCI](https://circleci.com/gh/replikativ/lesart.svg?style=shield)](https://circleci.com/gh/replikativ/lesart)
[![last-commit](https://img.shields.io/github/last-commit/replikativ/lesart/main.svg)](https://github.com/replikativ/lesart)

**Who calls this, and where is it written down? Source code and documents as
Clojure data.**

*Lesart* is German for a **reading** of a text: one way to understand it, from
nothing but the text itself.

lesart finds definitions and references in Python, TypeScript and JavaScript,
Go, Java and Rust. It reads the source and nothing else: no build, no installed
dependencies, no language servers, and nothing native. The parsers are
[tree-sitter](https://tree-sitter.github.io) compiled to WebAssembly, which runs
inside the JVM.

It also reads [documents](doc/documents.md): Markdown, Word, Excel, PowerPoint,
LibreOffice and PDF. Their sections, cells and links are found in the same way.

For [Clojure](doc/clojure.md) it follows values as well: which functions a call can run,
where a value ends up, and whether text from a request gets where it does harm.

> **Experimental.** The API and the names it returns may still change between
> releases.

## Why lesart?

- 🔎 **[Uses, not matches](doc/accuracy.md)** — `task.run()` counts as a use of
  `app.model.Task.run` when the source says that `task` is a Task, also when it
  says so in another file. Measured against the compilers of each language.
- 📄 **[Documents, too](doc/documents.md)** — which formulas use this cell, which
  notes link here, and which part of the documentation names this function.
- 🧵 **[Where a value goes, in Clojure](doc/clojure.md)** — through functions, maps and
  atoms, with 16 checks and a place for your own: a query and two examples.
- 📦 **Small** — a jar of about 600 KB with all parsers, on any platform with a JVM.
  Markdown, PDF and the rules need libraries that you add.
- 🧩 **[File by file](doc/readers.md)** — each file is read on its own and gives
  plain data. Keep it, and read only what changes.
- 🌳 **[The syntax, too](doc/interpreter.md)** — the parsed tree as nested maps.
  With it we wrote an interpreter for a subset of Python, in one file.

Part of the [replikativ](https://github.com/replikativ) ecosystem.
[Geschichte](https://github.com/replikativ/geschichte) indexes the history of
Git repositories; lesart began there as its reader for Python.

## Installation

```clojure
org.replikativ/lesart {:mvn/version "VERSION"}   ; see the Clojars badge
```

From a local checkout, for development:

```clojure
org.replikativ/lesart {:local/root "../lesart"}
```

## Five-minute example

```clojure
(require '[lesart.core :as lesart])

(def project (lesart/directory "path/to/project"))
```

Take a project with a class in `src/app/model.py`, a function
`def load() -> list[Task]` in `src/app/store.py`, and this test:

```python
from app.store import load

def test_run():
    for task in load():
        task.run()
```

Nothing in the test mentions `Task`, but the source tells what `task` is:

```clojure
(lesart/uses project "app.model.Task.run")
;; => [{:path "tests/test_app.py" :line 5 :column 14 :in "test_run"}]

(lesart/definitions project "app.model.Task.run")
;; => [{:path "src/app/model.py" :line 2 :column 5 :kind :method :role :callable
;;      :name "Task.run" :text "def run(self):\n        ..." …}]

(lesart/meanings project "app.Task")   ; where a package has it from
;; => #{"app.model.Task"}
```

All that was found is in `(:files project)`, to filter as you like. These are all
types of a project, whatever its language calls them:

```clojure
(for [[path {:keys [forms]}] (:files project), form forms
      :when (= :type (:role form))]
  [path (:line form) (:name form)])
;; => (["src/app/model.py" 1 "Task"])
```

`directory` leaves out hidden directories and those of dependencies and builds.
For other files, like those of a commit, use `(lesart/project paths read)`, where
`(read path)` returns the bytes of one.

### With the documentation

```clojure
(def project
  (lesart/directory "path/to/project" {:formats (conj lesart/source :markdown)}))

(lesart/uses project "app.model.Task.run")
;; => [{:path "README.md" :line 12 :column 5 :in "Usage"}
;;     {:path "tests/test_app.py" :line 5 :column 14 :in "test_run"}]
```

Documents are only read when you ask for them. Markdown needs libraries of its
own, see [Documents](doc/documents.md).

### What things are called

By what others import them as:

| Language | Name |
|---|---|
| Python | `app.model.Task.run` |
| TypeScript, JavaScript | `src/app/model.Task.run` — the path of the module, then what is in it |
| Go | `example.org/app/model.Task.Run` |
| Java | `org.acme.Task.run` — overloads share theirs |
| Rust | `the_app.model.Task.run` |
| Documents | `doc/guide.md#use`, `budget.xlsx#Sheet1!B3` — the path, then what is in it |

lesart looks into `go.mod`, `Cargo.toml`, `tsconfig.json`, `package.json` and for
`pyproject.toml` to know them. [Readers](doc/readers.md) has the details.

## How good is it?

The share of references to a project's own definitions that lead to where the
compiler, or for Python and Rust the usual tool, says:

| | names | methods and fields |
|---|---|---|
| Go | 100% | 99.2–99.6% |
| Java | 99.4–99.7% | 99.1–99.9% |
| Python | 99.7% | 95.3% |
| TypeScript | 98.6–100% | 84.9–95.4% |
| Rust | 85.9–96.3% | 76.1–97.2% |

lesart is not a type checker and does not guess. What the source does not say is
missing, so **no uses found is a hint and no proof**. See
[Accuracy](doc/accuracy.md) for the projects, what is missed, and how to measure
it yourself.

Projects of 100 to 600 files take 1 to 8 seconds on 12 threads.

## Example: a Python interpreter

Finding references is one thing to do with a syntax tree. Running it is another:
[dev/demo/python.clj](dev/demo/python.clj) is an interpreter for a subset of
Python, with classes, closures, exceptions, comprehensions and f-strings.

```console
$ clojure -M:demo dev/demo/programs/primes.py
[2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
IndexError: list index out of range (line 5)
```

A program reaches only what you give to it. Here Clojure hands it a module:

```clojure
(require '[demo.python :as python])

(python/run "import shop
for name, price in shop.prices().items():
    print(f'{name:<6}{price * 1.05:>7.2f}')"
            {:modules {"shop" (python/module "shop" {"prices" (fn [] (java.util.LinkedHashMap. {"tea" 4, "cake" 6}))})}})
;; => {:out "tea      4.20\ncake     6.30\n"}
```

There are no files, no network and nothing of the JVM in it, and it stops after a
number of steps:

```clojure
(python/run "while True: pass" {:steps 100000})
;; => {:out "" :error "Too many steps"}
```

It is a demo and not in the jar. [Writing an interpreter](doc/interpreter.md)
starts with one of 25 lines and explains how this one works.

## Architecture

```
src/lesart/
  core.clj          public API — directory/project, definitions, uses, meanings
  project.clj       names of modules, from go.mod, Cargo.toml, tsconfig.json …
  python.clj        a reader for each language: a file becomes forms, as data
  typescript.clj
  go.clj
  java.clj
  rust.clj
  markdown.clj      readers of documents
  office.clj        … with cells.clj, addresses and formulas
  pdf.clj
  markdown/         the syntax of Markdown, with its places in the source
  python/flow.clj   what moves where in Python, as facts
  flow.clj          rules for Datahike: which code calls which
  clojure.clj       Clojure: definitions and references
  clojure/flow.clj  … what moves where, as facts, with library.clj for what
                    functions of libraries do
  clojure/rules.clj … rules for Datahike, and checks.clj with checks and questions
  names.clj         scopes and types, for all languages but Python
  alias.clj         names that stand for others, followed across files
  tree_sitter.clj   text becomes a syntax tree
  syntax.clj        helpers to read these
resources/lesart/   the parsers, as WebAssembly
build/tree-sitter/  how these are built
dev/compare/        how the accuracy is measured
dev/demo/           the interpreter
```

## Documentation

- [Readers: names, forms, and keeping an index](doc/readers.md)
- [Documents: Markdown, Office files and PDFs](doc/documents.md)
- [Accuracy: what it finds and what it misses](doc/accuracy.md)
- [Clojure: what calls what, and where a value goes](doc/clojure.md) (experimental)
- [Which code calls which, for Python](doc/flow.md) (experimental)
- [Where text from outside gets, for Python](doc/taint.md) (experimental)
- [Writing an interpreter](doc/interpreter.md)
- [Measuring against compilers](dev/compare/README.md)

## Development

```sh
clojure -M:pdf:markdown:test
clojure -M:format               # check; -M:ffix to fix
clojure -T:build jar
build/tree-sitter/build.sh      # the parsers, needs Zig; only to change their versions
```

## License

lesart is licensed under the [Apache License 2.0](LICENSE). The parsers have
[licenses](resources/lesart/PARSERS-LICENSE) of their own (MIT).
