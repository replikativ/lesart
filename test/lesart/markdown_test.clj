(ns lesart.markdown-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [lesart.core :as lesart]
            [lesart.markdown :as markdown]))

(defn- ->bytes ^bytes [text] (.getBytes ^String text "UTF-8"))
(defn- read-text [path & lines] ((:read (markdown/reader)) path (->bytes (str/join "\n" lines))))
(defn- named [file name] (first (filter #(= name (:name %)) (:forms file))))

(defn- names
  "What a form defines, and what stands for that."
  [{:keys [defines aliases]}]
  (into defines (map first) aliases))

(deftest sections-and-their-names
  (let [file (read-text "notes/Plan.md"
                        "Before." "" "# The `diff` *function* of [x](y.md)" "One." "- Claim ^c-1" ""
                        "## Same" "" "```" "# no heading" "```" "" "## Same" "" "Costs?" "===" "| a |" "|---|" "" "^t-1" "")]
    (is (= [[:document nil "Before."]
            [:section "The diff function of x" "# The `diff` *function* of [x](y.md)\nOne.\n- Claim ^c-1"]
            [:section "Same" "## Same\n\n```\n# no heading\n```"]
            [:section "Same" "## Same"]
            [:section "Costs?" "Costs?\n===\n| a |\n|---|\n\n^t-1"]]
           (map (juxt :kind :name :text) (:forms file))))
    (is (nil? (:error file)))
    (is (= [#{"notes/Plan.md" "[[plan]]" "[[notes/plan]]"}
            #{"notes/Plan.md#The diff function of x" "notes/Plan.md#the-diff-function-of-x"
              "[[plan#the-diff-function-of-x]]" "notes/Plan.md#^c-1" "[[plan#^c-1]]"}
            #{"notes/Plan.md#Same" "notes/Plan.md#same" "[[plan#same]]"}
            #{"notes/Plan.md#Same" "notes/Plan.md#same-1" "[[plan#same-1]]"}
            #{"notes/Plan.md#Costs?" "notes/Plan.md#costs" "[[plan#costs]]" "notes/Plan.md#^t-1" "[[plan#^t-1]]"}]
           (map names (:forms file))))
    (is (= [["[[plan#same-1]]" "notes/Plan.md#same-1"]] (:aliases (nth (:forms file) 3)))))
  (testing "an empty file and one with other line ends"
    (is (= [#{"a.md" "[[a]]"}] (map names (:forms (read-text "a.md" "")))))
    (is (= ["A" "B"] (map :name (rest (:forms (read-text "a.md" "\uFEFF# A\r\nx\r\n\r\n# B\r\n"))))))))

(deftest links-and-code-are-used
  (let [uses (fn [& lines] (:uses (first (:forms (apply read-text "notes/a.md" lines)))))]
    (is (= #{"b.md" "notes/c d.md#two-words" "notes/a.md#here" "budget.xlsx"}
           (uses "[1](../b.md) [2](c%20d.md#Two-Words) [3](#here) [4][ref] [5](https://x.org/a.md) [6](mailto:a@b.c) <https://y.org>"
                 "" "[ref]: /budget.xlsx \"Title\"")))
    (is (= #{"[[plan]]" "[[plan#open-questions]]" "[[projects/plan]]" "[[plan#^c-1]]" "[[chart.svg]]" "notes/a.md#top"}
           (uses "[[Plan#Costs#Open questions|x]] [[projects/Plan.md#^c-1]] ![[chart.svg]] [[#Top]] `[[no]]`" "<!-- [[no]] -->")))
    (is (= #{} (uses "[bad](a%ZZ.md) [root](/) [[]]")))
    (let [form (first (:forms (read-text "a.md" "`my.ns/f!` `my.ns` `f` `:my/key` `:plain` `(my.ns/g)`" "" "    my.ns/block")))]
      (is (= [#{"my.ns/f!" "my.ns"} #{:my/key}] ((juxt :uses :keywords) form))))
    (is (= #{"app.model.Task.run" "app.load" "example.org/app/model.Load"}
           (uses "`app.model.Task.run` `app.load()` `example.org/app/model.Load` `x = a.b` `run()` `1.5` `...`")))))

(deftest properties-are-forms
  (let [file (read-text "a.md" "---" "status: draft" "tags: [x, y]" "owner: \"[[People/Sam|Sam]]\"" "aliases: [The Plan]" "7: n" "---" "Text")]
    (is (= ["status: draft" "tags:\n- x\n- y"] (map #(:text (named file %)) ["status" "tags"])))
    (is (= #{"a.md#property-status"} (:defines (named file "status"))))
    (is (= #{"[[people/sam]]"} (:uses (named file "owner"))))
    (is (named file "7"))
    (is (= [#{"a.md" "[[a]]" "[[the plan]]"} "Text"] ((juxt names :text) (first (:forms file))))))
  (testing "what is not valid is kept as text"
    (let [file (read-text "a.md" "---" "a: [" "---" "# Text")]
      (is (= "Properties are no valid YAML" (:error file)))
      (is (= ["" "a: [" "# Text"] (map :text (:forms file)))))
    (is (:error (read-text "a.md" "---" "- a" "---")))
    (is (= "---\na: 1" (:text (first (:forms (read-text "a.md" "---" "a: 1"))))))
    (is (:error (read-text "a.md" "---" "x: !!java.net.URL [https://example.org]" "---")))))

(deftest files-that-cannot-be-read
  (is (thrown-with-msg? Exception #"Not UTF-8" ((:read (markdown/reader)) "a.md" (byte-array [(unchecked-byte 0xff)]))))
  (is (thrown-with-msg? Exception #"limit" (read-text "a.md" (str (apply str (repeat 200 "> ")) "x"))))
  (is (< 20000 (count (:text (first (:forms (read-text "a.md" (apply str (repeat 15000 "*a* "))))))))
      "More than an editor takes"))

(deftest positions
  (let [read (fn [& lines] (:forms ((:read (markdown/reader {:positions? true})) "a.md" (->bytes (str/join "\n" lines)))))]
    (is (= [[nil 0 []] ["A" 2 [[10 "a.md#b"] [22 "x.y"]]]] (map (juxt :name :at :references) (read "" "" "# A" "See [b](#b) and `x.y`.")))
        "of links and code")
    (is (= [0 0] (map :at (read "\uFEFF# A"))) "without a byte order mark, as others count")
    (is (= [["a" 4 []] ["b" 9 [[9 "[[c]]"]]]] (map (juxt :name :at :references) (rest (read "---" "a: 1" "b: '[[c]]'" "---"))))))
  (is (not-any? #(or (:at %) (:references %)) (:forms (read-text "a.md" "# A" "[b](#b)")))))

(deftest documentation-of-a-project
  (let [files {"src/app/model.py" "class Task:\n    def run(self): ...\n"
               "src/app/__init__.py" "from app.model import Task\n"
               "README.md" "# App\n\n`app.Task.run()` is in [model](src/app/model.py), see [guide](doc/guide.md#use).\n"
               "doc/guide.md" "---\ntitle: Guide\n---\n# Use\n[[README]] has more. `app.other`\n"}
        read #(->bytes (files %))
        project (lesart/project (keys files) read {:formats [:python :markdown]})]
    (is (= [{:path "README.md" :line 3 :column 1 :in "App"}] (lesart/uses project "app.model.Task.run"))
        "what a document names is found by where it is defined")
    (is (= [{:path "README.md" :line 3 :column 24 :in "App"}] (lesart/uses project "src/app/model.py")))
    (is (= [{:path "README.md" :line 3 :column 55 :in "App"}] (lesart/uses project "doc/guide.md#use")))
    (is (= [{:path "doc/guide.md" :line 5 :column 1 :in "Use"}]
           (lesart/uses project "[[readme]]") (lesart/uses project "README.md")))
    (is (= [#{"README.md"} #{"[[gone]]"}] (map #(lesart/meanings project %) ["[[readme]]" "[[gone]]"])))
    (is (= [["doc/guide.md" 4 1 :section]] (map (juxt :path :line :column :role) (lesart/definitions project "doc/guide.md#use"))))
    (is (= ["src/app/__init__.py" "src/app/model.py"] (keys (:files (lesart/project (keys files) read)))) "only when asked for")
    (is (thrown-with-msg? Exception #"No reader for :word" (lesart/project (keys files) read {:formats [:word]})))))

(deftest links-are-no-names-of-modules
  (let [files {"a.ts" "export * from './b';" "b.ts" "export const x = 1;" "r.md" "[a](a.ts) [b](b.ts)"}
        project (lesart/project (keys files) #(->bytes (files %)) {:formats [:typescript :markdown]})]
    (is (= [1 1] (map #(count (lesart/uses project %)) ["a.ts" "b.ts"])))))
