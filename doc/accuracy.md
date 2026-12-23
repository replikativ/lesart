# Accuracy

lesart reads each file, follows scopes, imports, base classes, annotations,
assignments, loops, callbacks and what functions return, and puts the files
together. It never runs, builds or downloads anything. So how much does it find?

## Compared with compilers

For each name in a project that is not in an import, we ask the compiler what it
refers to. This is the share of references to the project's own definitions for
which lesart says the same.

| | compared with | project | names | methods and fields |
|---|---|---|---|---|
| Go | go/types | [GitHub CLI](https://github.com/cli/cli) | 100% | 99.2% |
| | | [Caddy](https://github.com/caddyserver/caddy) | 100% | 99.6% |
| Java | javac | [Gson](https://github.com/google/gson) | 99.7% | 99.9% |
| | | [jsoup](https://github.com/jhy/jsoup) | 99.4% | 99.1% |
| | | [Commons Lang](https://github.com/apache/commons-lang) | 99.5% | 99.1% |
| Python | Jedi | [Harbor](https://github.com/laude-institute/harbor) | 99.7% | 95.3% |
| TypeScript | tsc | [Vue](https://github.com/vuejs/core) | 99.7% | 95.4% |
| | | [Hono](https://github.com/honojs/hono) | 100% | 93.1% |
| | | [Excalidraw](https://github.com/excalidraw/excalidraw) | 98.6% | 84.9% |
| Rust | rust-analyzer | [ripgrep](https://github.com/BurntSushi/ripgrep) | 96.3% | 97.2% |
| | | [fd](https://github.com/sharkdp/fd) | 94.1% | 92.9% |
| | | [bat](https://github.com/sharkdp/bat) | 92.0% | 92.9% |
| | | [just](https://github.com/casey/just) | 85.9% | 76.1% |

**These projects were also used to find mistakes**, so expect somewhat less
elsewhere. bat and just came last and are the best hint of what that means for
Rust.

Most of the rest is missing and not wrong. Below 0.5% lead to another definition
than the compiler's, but for two: 1.6% of the methods and fields in Harbor, often
an attribute that a subclass sets, too, and 2% of the names in just.

[dev/compare](../dev/compare/README.md) has the scripts, to measure other
projects.

## What it misses

In all languages, `x.run()` is only found when the source says what `x` is. That
may be in another file, but not in a dependency, which lesart does not see.

- **Python** — parameters without annotations; `getattr`, monkey patching and
  names made at run time.
- **TypeScript** — types computed from others, like a `Mutable<T>` of the
  project's own; `require` in older JavaScript.
- **Java** — overloads share a name, so uses of one are uses of all.
- **Go** — little.
- **Rust** — much of what is in macros, and `use x::*` when `x` has it from
  another `*`. This is the least complete of the five.

A call counts for the method of the type that the source names. Methods that
override it have uses of their own.
