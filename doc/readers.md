# Readers

A reader turns one file into data. `lesart.core/project` runs them over all files
and joins the results. When you keep an index of your own, use them directly.

```clojure
(require '[lesart.core :as lesart])

(def python (first (lesart/readers {:formats [:python]})))

((:read python) "src/app/store.py" bytes)
```

```clojure
{:ns "app.store"
 :forms [{:kind :module :role :module :name nil :ns "app.store"
          :text "from app import Task"
          :defines #{"app.store"}
          :uses #{"app" "app.Task"}
          :aliases #{["app.store.Task" "app.Task"]}}
         {:kind :function :role :callable :name "load" :ns "app.store"
          :text "def load() -> list[Task]: ..."
          :defines #{"app.store.load"}
          :uses #{"app.Task"}
          :aliases #{["app.store.load()[*]*" "app.Task*"] …}}]}
```

The result depends on the path, the bytes and the settings of the reader, and on
nothing else. So it can be kept with the hash of the file, and a new commit only
needs those files that it changes.

## Forms

| | |
|---|---|
| `:role` | what it is in any language: `:module`, `:type`, `:callable`, `:value`, or `:extension`, an `impl` of Rust; in [documents](documents.md) `:document`, `:section`, `:value` or `:part` |
| `:kind` | what its language calls it: `:class`, `:struct`, `:interface`, `:trait`, `:enum`, `:method`, `:function` … |
| `:name` | its name in the file, `"Task.run"`; nil for the rest of the file |
| `:text` | its source with the comments before it, without the forms in it |
| `:defines` | the names it defines for others; for a type also its fields |
| `:uses` | the names it refers to |
| `:aliases` | what names stand for, for other files |

In a `project` each form also has a `:line` and `:column`, and `:references` with
those of each use. Cells and pages have none.

Methods are forms of their own, those that an interface only declares, too. In Go
and Java, where a package has many files, no form defines the package.

## Names across files

A file that calls `load().run()` cannot know what `load` returns. It says that it
uses `app.store.load().run`, and `store.py` has the alias that tells what that is:

```clojure
["app.Task" "app.model.Task"]              ; the same thing by another name
["app.store.load()[*]*" "app.Task*"]       ; what is in each of what load returns
                                           ; is what is in a Task
```

`lesart.alias/resolve-name` follows them once all files are known:

```clojure
(lesart/meanings project "app.store.load()[*].run")
;; => #{"app.model.Task.run"}
```

## Settings

Some names depend on files that are not source. `(lesart/settings paths read)`
finds them, and `project` and `directory` do so by themselves:

| Language | from | setting |
|---|---|---|
| Go | `go.mod` | `{:modules {"" "example.org/app"}}` |
| Rust | `Cargo.toml` | `{:crates [["crates/core/src" "app_core"]]}` |
| TypeScript | `paths` and `baseUrl` of `tsconfig.json`, names in `package.json` | `{:paths [["@/" "src/"]]}` |
| Python | where a `pyproject.toml` or `setup.py` is | `{:roots ["backend"]}` |

To say it yourself, or to correct it:

```clojure
(lesart/directory "path/to/project" {:settings {:python {:roots ["services/api"]}}})
```

## Another format

A reader is a map of `:name`, `:version`, `:extensions` and `:read`, as the
docstring of `lesart.core` has it.

A language needs a grammar in `build/tree-sitter/build.sh`, and a reader that
translates its syntax to the nodes described in `lesart.names`, which does the
rest: scopes, types and aliases. [go.clj](../src/lesart/go.clj) is the shortest,
with about 200 lines.
