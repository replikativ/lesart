(ns lesart.languages-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [lesart.core :as lesart]))

(defn- project [files] (lesart/project (keys files) #(.getBytes ^String (files %) "UTF-8")))
(defn- lines [& lines] (str/join "\n" lines))
(defn- uses [project name] (mapv (juxt :path :line :in) (lesart/uses project name)))
(defn- definitions [project name] (mapv (juxt :path :line :kind :name) (lesart/definitions project name)))
(defn- unfinished [project] (into {} (keep (fn [[path {:keys [error]}]] (when error [path error]))) (:files project)))

(deftest typescript
  (let [found (project
               {"tsconfig.json" "{ // where it is\n \"compilerOptions\": {\"paths\": {\"@/*\": [\"./src/*\"],}} }"
                "src/model.ts" (lines "/** A task. */"
                                      "export class Task {"
                                      "  next?: Task;"
                                      "  constructor(public name: string) {}"
                                      "  run(): Promise<Task> { return this.stop(); }"
                                      "  private async stop() { return new Task(''); }"
                                      "}"
                                      "export const tasks: Map<string, Task> = new Map();"
                                      "export type Options = { task: Task }")
                "src/index.ts" "export { Task as Job } from './model';\nexport * from './model';"
                "src/app.tsx" (lines "import { Job, tasks, type Options } from '@/index';"
                                     "import * as model from './model';"
                                     "export function App({ task }: Options) {"
                                     "  tasks.forEach(t => t.run());"
                                     "  const [first] = [...tasks.values()].filter(t => t.name);"
                                     "  return <Row onClick={() => task.run()} />;"
                                     "}"
                                     "async function go(job: Job, other) {"
                                     "  (await job.run()).next?.run();"
                                     "  other.run();"
                                     "  { const Job = 1; Job; }"
                                     "  new model.Task('x').run();"
                                     "}")})]
    (is (= {} (:unreadable found) (unfinished found)))
    (is (= [["src/model.ts" 2 :class "Task"]] (definitions found "src/model.Task") (definitions found "src.Job")))
    (is (= [["src/app.tsx" 4 "App"] ["src/app.tsx" 6 "App"] ["src/app.tsx" 9 "go"] ["src/app.tsx" 9 "go"] ["src/app.tsx" 12 "go"]]
           (uses found "src/model.Task.run")) "Not other.run(), of which nothing is known")
    (is (= [["src/app.tsx" 5 "App"]] (uses found "src/model.Task.name")))
    (is (= [["src/model.ts" 5 "Task.run"]] (uses found "src/model.Task.stop")))
    (is (= [["src/app.tsx" 1 nil] ["src/app.tsx" 8 "go"] ["src/app.tsx" 12 "go"]]
           (filterv (comp #{"src/app.tsx"} first) (uses found "src/model.Task"))) "Not the variable")))

(deftest typescript-that-the-parser-does-not-know
  (let [found (project {"a.ts" "export function f(a: string): string\nexport function f(a: number): number\nexport function f(a) { return g(a) }\nfunction g(a) {}\nexport type * from './b'"})]
    (is (= {} (unfinished found)))
    (is (= [["a.ts" 3 "f"]] (uses found "a.g")))))

(deftest java
  (let [found (project
               {"src/main/java/org/acme/Task.java"
                (lines "package org.acme;"
                       "import java.util.*;"
                       "public class Task extends Base implements Runnable {"
                       "  enum Kind { OPEN, DONE }"
                       "  Kind kind = Kind.OPEN;"
                       "  List<Task> all = new ArrayList<>();"
                       "  @Override public void run() { stop(); for (var t : all) t.run(); }"
                       "  Task self() { return this; }"
                       "}")
                "src/main/java/org/acme/Base.java" "package org.acme;\nabstract class Base { void stop() {} }"
                "src/main/java/org/app/Main.java"
                (lines "package org.app;"
                       "import java.util.*; import org.acme.Task;"
                       "import static org.acme.Task.Kind.DONE;"
                       "class Main {"
                       "  void main(Map<String, Task> tasks) {"
                       "    new Task().self().run();"
                       "    tasks.values().stream().map(t -> t.self()).forEach(t -> t.run());"
                       "    tasks.get(\"a\").stop();"
                       "    var x = DONE;"
                       "  }"
                       "}")})]
    (is (= {} (:unreadable found) (unfinished found)))
    (is (= [["src/main/java/org/acme/Task.java" 7 :method "Task.run"]] (definitions found "org.acme.Task.run")))
    (is (= [["src/main/java/org/acme/Task.java" 7 "Task.run"] ["src/main/java/org/app/Main.java" 6 "Main.main"] ["src/main/java/org/app/Main.java" 7 "Main.main"]]
           (uses found "org.acme.Task.run")))
    (is (= [["src/main/java/org/acme/Task.java" 7 "Task.run"] ["src/main/java/org/app/Main.java" 8 "Main.main"]]
           (uses found "org.acme.Base.stop") (uses found "org.acme.Task.stop")))
    (is (= [["src/main/java/org/app/Main.java" 9 "Main.main"]] (filterv #(= "Main.main" (peek %)) (uses found "org.acme.Task.Kind.DONE"))))))

(deftest go
  (let [found (project
               {"go.mod" "module example.org/app // it\n\ngo 1.25\n"
                "model/task.go" (lines "package model"
                                       "type Base struct{}"
                                       "func (b *Base) Stop() {}"
                                       "// A Task runs."
                                       "type Task struct {"
                                       "  Base"
                                       "  Next *Task"
                                       "}"
                                       "func New() (*Task, error) { return &Task{}, nil }"
                                       "func (t *Task) Run() { helper() }")
                "model/more.go" "package model\nfunc helper() {}"
                "main.go" (lines "package main"
                                 "import m \"example.org/app/model\""
                                 "func main() {"
                                 "  task, err := m.New()"
                                 "  task.Run()"
                                 "  task.Next.Stop()"
                                 "  for _, t := range []m.Task{} { t.Run() }"
                                 "  helper := 1; _ = helper"
                                 "}")})]
    (is (= {} (:unreadable found) (unfinished found)))
    (is (= [["model/task.go" 5 :class "Task"]] (mapv #(assoc % 2 :class) (definitions found "example.org/app/model.Task"))))
    (is (= [["main.go" 5 "main"] ["main.go" 7 "main"]] (uses found "example.org/app/model.Task.Run")))
    (is (= [["main.go" 6 "main"]] (uses found "example.org/app/model.Base.Stop")))
    (is (= [["model/task.go" 10 "Task.Run"]] (uses found "example.org/app/model.helper")) "Of another file")))

(deftest rust
  (let [found (project
               {"Cargo.toml" "[package]\nname = \"the-app\"\n[dependencies]\nserde = { path = \"x\" }\n"
                "src/lib.rs" "pub mod model;\npub use model::Task;"
                "src/model.rs" (lines "#[derive(Clone)]"
                                      "pub struct Task { pub next: Option<Box<Task>> }"
                                      "pub enum Kind { Open, Done }"
                                      "impl Task {"
                                      "    pub fn new() -> Self { Task { next: None } }"
                                      "    pub fn load() -> Result<Task, String> { Ok(Self::new()) }"
                                      "    pub fn run(&self) { helper() }"
                                      "}"
                                      "fn helper() {}")
                "src/main.rs" (lines "use the_app::{Task, model::Kind::*};"
                                     "fn main() {"
                                     "    let task = Task::load().unwrap();"
                                     "    task.run();"
                                     "    if let Some(next) = &task.next { next.run() }"
                                     "    vec![Task::new()].iter().for_each(|t| t.run());"
                                     "    let kind = Done;"
                                     "}")})]
    (is (= {} (:unreadable found) (unfinished found)))
    (is (= [["src/model.rs" 7 :method "Task.run"]] (definitions found "the_app.model.Task.run") (definitions found "the_app.Task.run")))
    (is (= [["src/main.rs" 4 "main"] ["src/main.rs" 5 "main"] ["src/main.rs" 6 "main"]] (uses found "the_app.model.Task.run")))
    (is (= [["src/main.rs" 7 "main"]] (uses found "the_app.model.Kind.Done")))
    (is (= [["src/model.rs" 7 "Task.run"]] (uses found "the_app.model.helper")))))

(deftest deep-and-long-programs
  ;; What is read twice at each level takes forever, not twice as long.
  (doseq [[path before each after]
          [["a.py" "x = 1" " if a else b" ""] ["a.py" "f()" ".a(lambda y: y)" ""]
           ["a.ts" "if (a) {}" " else if (b) { c() }" ""] ["a.ts" "const x = f()" ".a(y => y)" ""] ["a.ts" "const x = 1" "|| a ? b : c" ""]
           ["A.java" "class A { void f(B b) { if (a) {}" " else if (b) { c(); }" "} }"] ["A.java" "class A { void f(B b) { b" ".a(y -> y)" "; } }"]
           ["a.go" "package a\nfunc f() { if a {}" " else if b { c() }" " }"] ["a.go" "package a\nfunc f() { x := g()" ".A(func(i int) {})" " }"]
           ["src/a.rs" "fn f() { let x = if a { 1 }" " else if b { 2 }" "; }"] ["src/a.rs" "fn f() { let x = g()" ".a(|y| y)" "; }"]]]
    (let [found (deref (future (project {path (str before (str/join (repeat 60 each)) after)})) 20000 nil)]
      (is (= {} (some-> found unfinished)) (str path each)))))

(deftest the-same-in-all-languages
  (doseq [[path type others source]
          [["a.py" "a.Task" {} "class Task:\n    size = 1\n    def run(self): pass\ndef start(): pass\nLIMIT = 1"]
           ["a.ts" "a.Task" {"a.Runs" :type "a.Runs.go" :callable "a.Kind" :type "a.Alias" :type "a.Shape" :type "a.Shape.draw" :callable}
            "export class Task { size = 1; run() {} }\nexport function start() {}\nexport const LIMIT = 1\ninterface Runs { go(): void; left: number }\nenum Kind { A }\ntype Alias = string\ntype Shape = { draw(): void }"]
           ["a.go" "a.Task" {"a.Runs" :type "a.Runs.go" :callable "a.Alias" :type}
            "package a\ntype Task struct { size int }\nfunc (t *Task) run() {}\nfunc start() {}\nconst LIMIT = 1\ntype Runs interface { go() }\ntype Alias = string"]
           ["src/a.rs" "crate.a.Task" {"crate.a.Runs" :type "crate.a.Runs.go" :callable "crate.a.Kind" :type "crate.a.again" :callable "crate.a.inner" :module}
            "struct Task { size: i32 }\nimpl Task { fn run(&self) {} }\nfn start() {}\nconst LIMIT: i32 = 1;\ntrait Runs { fn go(&self); }\nenum Kind { A }\nmacro_rules! again { () => {} }\nmod inner { }"]
           ["Task.java" "Task" {"Runs" :type "Runs.go" :callable "Kind" :type "Pair" :type}
            "class Task { int size = 1; void run() {} }\ninterface Runs { void go(); }\nenum Kind { A }\nrecord Pair(int a) {}"]]
          :let [source (cond-> source (= path "a.go") (str/replace "go()" "Go()"))
                others (cond-> others (= path "a.go") (-> (dissoc "a.Runs.go") (assoc "a.Runs.Go" :callable)))
                found (project {path source}) role #(mapv :role (lesart/definitions found %))]]
    (is (= {} (unfinished found)) path)
    (is (= [:type] (role type) (role (str type ".size"))) (str path ": a field is told with its type"))
    (is (= [:callable] (role (str type ".run"))) path)
    (when-not (= path "Task.java")
      (is (= [:callable] (role (str/replace type "Task" "start"))) path)
      (is (= [:value] (role (str/replace type "Task" "LIMIT"))) path))
    (doseq [[name expected] others] (is (= [expected] (role name)) (str path " " name)))
    (is (every? #{:module :type :callable :value :extension} (map :role (:forms (first (vals (:files found)))))) path)))

(deftest things-in-no-package
  (let [found (project {"A.java" "class A { static void f() {} }" "B.java" "class B { void g() { A.f(); } }"
                        "main.go" "package main\nfunc f() {}" "more.go" "package main\nfunc g() { f() }" "sub/x.go" "package sub\nfunc h() {}"
                        "__init__.py" "def i(): pass\ndef j(): i()"})]
    (is (= [["B.java" 1 "B.g"]] (uses found "A.f")))
    (is (= [["more.go" 2 "g"]] (uses found "main.f")))
    (is (= [["sub/x.go" 2 :function "h"]] (definitions found "sub.h")))
    (is (= [["__init__.py" 2 "j"]] (uses found "i")))))
