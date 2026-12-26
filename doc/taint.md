# Where text from outside gets

*Experimental, for Python.*

A web page reads `request.args["name"]`, three functions later it is part of an SQL
statement. `lesart.taint` finds this. It builds on
[Which code calls which](flow.md): text from outside is one more value that the
rules there follow, through calls, attributes, lists and dicts.

```clojure
(require '[datahike.api :as d]
         '[datahike.db :as db]
         '[lesart.flow :as flow]
         '[lesart.taint :as taint])

(def facts
  (taint/facts {} [["shop/pages.py" (slurp "shop/pages.py")]
                   ["shop/store.py" (slurp "shop/store.py")]]))

(def shop
  (d/db-with (db/empty-db flow/schema {:schema-flexibility :read :keep-history? false})
             (flow/transaction facts)))

(d/q '[:find ?function ?misuse ?offset
       :in $ %
       :where (finding ?f ?site ?m)
              [?f :name ?function] [?m :name ?misuse]
              [(get-else $ ?site :offset -1) ?offset]]
     shop taint/rules)
;; => #{["shop.store.find" "~sql" 43]}
```

`offset` is where the call starts in the file of the function.

| rule | says |
|---|---|
| `(finding ?function ?site ?misuse)` | text from outside gets to this call, or is returned as a page |
| `(warning ?function ?site ?kind)` | a call that is a problem by itself, like `hashlib.md5` |

The misuses are `~sql`, `~command`, `~code`, `~path`, `~resolved path`, `~html`,
`~url` (where a redirect leads), `~request` (what the server asks for), `~ldap`,
`~xpath`, `~deserialize` and `~session`. Warnings are `weak hash`, `weak random`,
`insecure cookie`, `debugger` and `no check of the certificate`.

A path has two: `~path` is one that can have `..` in it. After `resolve()` it is only a
`~resolved path`, which is safe if you check how it starts.

## What makes text safe

Each misuse is followed by itself, so `html.escape(x)` is safe in a page and still
not in SQL. Besides such functions, checks count:

```python
if name not in KNOWN: abort(404)        # one of a few
if not re.fullmatch(r"[a-z]+", name):   # or name.isalnum()
    return
redirect("/users/" + name)              # the start decides where it leads
```

A comparison with something that is not from outside counts, too. Only the places
after the check are safe, or in the branch where it holds.

A function that checks its argument and answers true or false is not understood. Say
so with a model.

## Models

What a library does is said in Python, in a file with the name of the module. These
come with lesart: Flask, Jinja, SQLAlchemy, `sqlite3`, `psycopg2`, `pymysql`,
`requests`, `subprocess`, `os`, `pathlib`, `pickle`, `yaml`, `lxml`, `ldap3` and
[some more](../resources/lesart/python/models). Your own go into the options:

```clojure
(taint/facts {:models {"acme/store.py" (slurp "models/acme/store.py")}} files)
```

```python
from lesart import clean, sink, user_input, warn_if

def incoming(): return user_input()                # text from outside
def find(query, limit=10): sink("sql", query)      # must not get here
def quote(text): return clean("sql", text)         # the same text, safe for SQL
def connect(url, verify=True): warn_if("no check of the certificate", verify, False)
```

Classes and methods work as in any other file. If the path is one of the program, the
model counts instead of the file. That is how to say that `is_safe_url` or
`safe_next` of your project can be trusted.

A function that nobody knows is taken to put its arguments into its result.

## How good is it?

The Python part of the [OWASP Benchmark](https://github.com/OWASP-Benchmark/BenchmarkPython)
has 1,230 small pages, and says for each if it can be attacked:

| | cases | right | found |
|---|---|---|---|
| lesart | 492 | 95% | 97% |
| | 738 others | 91% | 99% |
| Semgrep CE 1.190 | all | 58% | 32% |
| CodeQL 2.27.7 | all | 43% | 25% |

*Right* is the share of what was reported that can be attacked, *found* the share of
those pages that was reported.

**This compares less than it seems to.** The models and checks above were written
while looking at the 492 cases, and the others are made from the same templates. The
other two were not prepared for it, and have no query for some of its categories. So
the table says that text can be followed through this kind of code, not how good
lesart is with yours.

Six Flask projects say more. This counts the places of injections (SQL, code, path,
page, request) and redirects that CodeQL reports, without tests, and which of them
lesart reports as well:

| | lines | CodeQL | lesart, of these | lesart, all |
|---|---|---|---|---|
| Vulnerable-Flask-App | 340 | 3 | 2 | 2 |
| vulpy | 2,300 | 4 | 4 | 4 |
| flaskbb | 28,000 | 3 | 3 | 4 |
| CTFd | 27,000 | 4 | 3 | 4 |
| redash | 29,000 | 6 | 6 | 14 |
| changedetection.io | 57,000 | 24 | 9 | 147 |

Of the 17 that lesart does not report, 11 are behind a check that it understands: a
pattern for the name of a file, or a list of names. The first two projects were used
to find what was missing in lesart, and the others for what it reported wrongly, so
this is no independent test either.

**The last line is the bad case.** Everything there hangs on one kind of object whose
directory is made of an identifier from the address of the page. The rules know an
object by its class, so each file that it opens is reported, 127 of them. Nobody
looks through that. What can help is a model for the one function that looks the
object up.

The projects with 27,000 to 29,000 lines take 17 to 32 seconds on one thread of a
busy machine, about half of it for the rules.

## What it misses

- Text that comes back from a database or a file is not from outside.
- Which element of a list: after `pop` and the like, all of them count.
- In a list for `subprocess.run`, an argument counts like the command.
- Settings of a parser for XML, regular expressions that take forever, and what gets
  into logs.
- Django, FastAPI and other frameworks have no models yet.
- `exec` of text that was checked by its first and last letter.
