# lesart

*Lesart*, German: a reading of a text.

Definitions and references in Python, TypeScript, JavaScript, Go, Java and Rust
source, on the JVM. Who calls this method? Where is that class defined? It reads
the source and nothing else: no build, no installed dependencies, no language
servers, nothing native. The parsers are [tree-sitter](https://tree-sitter.github.io)
as WebAssembly, which runs in the JVM.

**Experimental.** The API and the names it returns may still change.

## Use

```clojure
org.replikativ/lesart {:mvn/version "0.1.…"}
```

```clojure
(require '[lesart.core :as lesart])

(def project (lesart/directory "path/to/project"))

(lesart/definitions project "app.model.Task.run")
;; => [{:path "src/app/model.py" :line 12 :column 5 :kind :method :name "Task.run" :text "def run(self): …" …}]

(lesart/uses project "app.model.Task.run")
;; => [{:path "tests/test_app.py" :line 6 :column 14 :in "test_run"}]

(lesart/meanings project "app.Task")   ; where a package has it from
;; => #{"app.model.Task"}
```

`directory` leaves out hidden directories and those of dependencies and builds.
For anything else, like the files of a commit, there is
`(lesart/project paths read)`, where `(read path)` returns the bytes of a file.

A thing is called what others import it by:

| | |
|---|---|
| Python | `app.model.Task.run` |
| TypeScript, JavaScript | `src/app/model.Task.run`, the path of the module and what is in it |
| Go | `example.org/app/model.Task.Run` |
| Java | `org.acme.Task.run`; overloads share theirs |
| Rust | `the_app.model.Task.run` |

For this it looks into `go.mod`, `Cargo.toml`, `tsconfig.json` with its `paths`,
`package.json`, and for where a `pyproject.toml` is. See
`(doc lesart.core/readers)` and the `reader` of each language to say it yourself.

### File by file

To keep an index, read each file once and store what comes of it. That is what
[Geschichte](https://github.com/replikativ/geschichte) is to do for the history of a repository.

```clojure
(def readers (lesart/readers settings))      ; one for each language
((:read python-reader) "src/app/jobs.py" bytes)
;; => {:ns "app.jobs" :forms [{:kind :function :name "start" :defines #{"app.jobs.start"}
;;                             :uses #{"app.store.load().run"} :aliases #{} :text "…"} …]}
```

What a file cannot know, as what `load` returns, is said by the `:aliases` of
another: `["app.store.load()*" "app.model.Task*"]`. `lesart.alias/resolve-name`
puts them together.

## How good is it?

It is not a type checker. It follows scopes, imports, annotations, assignments,
loops, callbacks and what functions return. Where the source does not say what
something is, it does not guess, and the use is missing. So "no uses" is a hint
and no proof.

This is the share of references to a project's own definitions that lead to where
the tool in the second column says. These projects were also used to find mistakes, so expect
somewhat less elsewhere.

| | compared with | project | names | methods and fields |
|---|---|---|---|---|
| Go | go/types | GitHub CLI | 100% | 99.2% |
| | | Caddy | 100% | 99.6% |
| Java | javac | Gson | 99.7% | 99.9% |
| | | jsoup | 99.4% | 99.1% |
| | | Commons Lang | 99.5% | 99.1% |
| Python | Jedi | Harbor | 99.7% | 95.3% |
| TypeScript | tsc | Vue | 99.7% | 95.4% |
| | | Hono | 100% | 93.1% |
| | | Excalidraw | 98.6% | 84.9% |
| Rust | rust-analyzer | ripgrep | 96.3% | 97.2% |
| | | fd | 94.1% | 92.9% |
| | | bat | 92.0% | 92.9% |
| | | just | 85.9% | 76.1% |

Most of the rest is missing. A reference to something else than the tool says
is below 0.5% but for Harbor (1.6% of the methods and fields, often an attribute
that a subclass sets, too) and just (2% of the names).

What to expect to be missing:

- Python: parameters without annotations, `getattr`, what is made at run time.
- TypeScript: types that are computed from others, and `require`.
- Java: overloads are one thing.
- Rust: much of what is in macros, and `use x::*` of what has further ones.

It takes 1 to 8 seconds for projects of 100 to 600 files on 12 threads, and half
a second to start. [dev/compare](dev/compare) is what this was measured with.

## Development

```console
clojure -M:test
clojure -M:ffix                  # format
build/tree-sitter/build.sh       # the parsers, needs Zig: only to change their versions
```

`lesart.names` has the scopes and types for all languages but Python, whose
reader came first and has its own. A reader for another language translates syntax
to the nodes that are described there: see `lesart.go` for a short one.

[dev/demo/python.clj](dev/demo/python.clj) is an interpreter for a subset of
Python in one file, as an example of what else the syntax is good for:
`clojure -M:demo dev/demo/programs/language.py`.

## License

Copyright © 2026 Christian Weilbach and contributors. Apache License 2.0. The
parsers have [licenses](resources/lesart/PARSERS-LICENSE) of their own (MIT).
