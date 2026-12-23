# How good are the readers?

`run.sh` compares what lesart finds with what a compiler does, for each name in a
project that is not in an import:

```console
$ dev/compare/run.sh go ~/src/caddy '.*' 5
member 14335 {… 'missed': (33, 0.2), 'same': (14284, 99.6), 'unresolved': (18, 0.1)}
name 9501 {'same': (9501, 100.0)}
```

- *member* is what comes after a dot, *name* everything else.
- *same*: both lead to the same definition. *missed*: lesart says nothing.
  *unresolved*: it has a name that leads nowhere. *different*: it leads elsewhere.
- *extra*: lesart finds something where the compiler finds nothing (*nothing*,
  often as a dependency is not installed), or something that is not of the project.

With a number at the end it shows as many examples of each.

| | needs |
|---|---|
| `python` | `pip install jedi`, for `$PYTHON` |
| `typescript` | Node, and the npm package `typescript` where Node finds it or in `$TYPESCRIPT`. Paths of packages in `$TS_PATHS`, as in tsconfig.json |
| `java` | a JDK |
| `go` | Go |
| `rust` | rustup with `rust-analyzer`, and `bwrap` (bubblewrap) |

The first four only read the project. **rust-analyzer runs code of it**, the
build scripts and macros of the project and of its dependencies. `run.sh`
downloads the dependencies first and then runs it in a sandbox without network
or home directory, where the project is read-only.
