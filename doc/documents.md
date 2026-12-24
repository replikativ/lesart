# Documents

lesart reads Markdown, Office files and PDFs into the same forms as source code.
They are read when you ask for them:

```clojure
(require '[lesart.core :as lesart])

(def project
  (lesart/directory "path/to/project" {:formats (conj lesart/source :markdown)}))
```

`:formats` is any of `:python :typescript :java :go :rust`, which are
`lesart/source`, and `:markdown :office :pdf`, which are `lesart/documents`.

| Format | Files | Needs |
|---|---|---|
| `:office` | `.docx .xlsx .pptx`, `.odt .ods .odp`, their templates, and those with macros | nothing |
| `:markdown` | `.md .markdown` | flexmark, clj-yaml, hasch |
| `:pdf` | `.pdf` | PDFBox |

Add what the formats you read need:

```clojure
;; :pdf
org.apache.pdfbox/pdfbox {:mvn/version "3.0.8"}

;; :markdown
com.vladsch.flexmark/flexmark {:mvn/version "0.64.8"}
com.vladsch.flexmark/flexmark-ext-tables {:mvn/version "0.64.8"}
com.vladsch.flexmark/flexmark-ext-gfm-tasklist {:mvn/version "0.64.8"}
com.vladsch.flexmark/flexmark-ext-gfm-strikethrough {:mvn/version "0.64.8"}
com.vladsch.flexmark/flexmark-ext-footnotes {:mvn/version "0.64.8"}
com.vladsch.flexmark/flexmark-ext-wikilink {:mvn/version "0.64.8"}
clj-commons/clj-yaml {:mvn/version "1.0.29"}
org.replikativ/hasch {:mvn/version "0.4.105"}
```

Names start with the path of the file: `"doc/guide.md#use"`,
`"budget.xlsx#Sheet1!B3"`.

## Markdown

What documents say about code is found with the code. When a README has
`` `app.Task.run()` `` in it, and a package has `Task` from `app.model`:

```clojure
(lesart/uses project "app.model.Task.run")
;; => [{:path "README.md" :line 3 :column 1 :in "App"} …]

(lesart/uses project "doc/guide.md")         ; links to a file, wiki links too
(lesart/uses project "doc/guide.md#use")     ; links to a section
(lesart/uses project "[[plan]]")             ; the same for a note called Plan
```

Names count when inline code has them in full, `` `app.Task.run` `` and not
`` `run` ``.

| `:kind` | |
|---|---|
| `:document` | the text before the first heading; there is always one, and it defines the path |
| `:section` | a heading with the text up to the next one, of whatever level |
| `:property` | of the YAML at the top, `"notes/plan.md#property-status"` |

A section also has the names by which links go to it, `"doc/guide.md#use"` or
Obsidian's `"notes/plan.md#^block-id"`. Wiki links are names in lower case that
stand for a note: `"[[plan]]"` for all that are called so in any directory, and
`"[[projects/plan]]"` for one. `meanings` tells which.

### The syntax, and edits

`lesart.markdown.syntax` is the parser below it and can be used by itself. It
knows CommonMark with the tables, tasks, footnotes, wiki links and math that
GitHub and Obsidian have, and tells where in the source each thing is. `patch`
changes that source and nothing else in it:

```clojure
(require '[lesart.markdown.syntax :as markdown])

(let [text "See [[Plan]].\n"
      document (markdown/parse text)
      {:keys [target-from target-to]} (first (markdown/references document))]
  (:source (markdown/patch text (:revision document)
                           [{:from target-from :to target-to :text "Budget"}])))
;; => "See [[Budget]].\n"
```

The revision makes sure that an edit is of the text it was made for.

## Office files

```clojure
(def budget (lesart/directory "path/to/files" {:formats [:office]}))

(lesart/definitions budget "budget.xlsx#Budget!B5")
;; => [{:path "budget.xlsx" :kind :formula :role :value :name "Budget!B5"
;;      :text "=B4*(1+Assumptions!B1)" …}]

(lesart/uses budget "budget.xlsx#Assumptions!B1")   ; formulas over a cell
;; => [{:path "budget.xlsx" :in "Budget!B5"}]
```

| | `:kind` |
|---|---|
| Spreadsheets | `:value` and `:formula` for cells, `:name` for names of cells, `:comment` for what is written on an Excel cell, which it `:uses` |
| Texts | `:section`, `:document` for what is before the first heading, `:part` for comments, footnotes, headers |
| Slides | `:slide`, with its notes |

There are no lines and columns; the name says where something is.

Formulas are read and not computed. Their `:result` is what the program that saved
the file has stored. Those of LibreOffice are written as Excel does. For a
workbook with more than 5,000 cells you get formulas and text only, and an
`:error` that says so; `{:settings {:office {:every-cell? true}}}` reads all of
them. `.doc`, `.xls` and `.ppt` are not read, convert them first.

## PDFs

A PDF says where letters are and not what is a heading or a paragraph. The reader
puts lines together to paragraphs, without page numbers and repeated headers. Its
forms are sections, by the bookmarks of the file or else by large and bold lines.
Where it finds no headings, they are pages, `"scan.pdf#page-3"`. Filled-in fields
and comments are read, too.

- Reports, contracts and laws usually get good sections. Forms, invoices and
  tables get their text, but maybe not in the order in which one reads.
- Scans have no text. The `:error` of the file names such pages.
- In a file without its own fonts, spaces may depend on those of the machine.

## Files of strangers

There are limits for what a file may unpack to, for nesting, pages and cells, and
XML entities are not read. But all this happens in your process, and nothing rules
out every way to use up its memory: read such files in a process of their own.

## Comparing versions

The readers of Office files and PDFs also return `:parts`, digests of what they do
not read, like pictures or macros. The one for Office has functions to tell which
rows and columns were inserted or deleted, `:moves`, and what a cell is called
after that, `:follow` and `:undo`.
[Geschichte](https://github.com/replikativ/geschichte) uses them for differences
and history.
