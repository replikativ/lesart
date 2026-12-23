(ns lesart.project-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [lesart.core :as lesart]
            [lesart.project :as project])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- settings [files] (project/settings (keys files) files))

(deftest modules-of-go
  (is (= {"" "example.org/a" "tools" "example.org/a/x"}
         (get-in (settings {"go.mod" "// c\nmodule example.org/a\n" "tools/go.mod" "module \"example.org/a/x\"" "vendor/b/go.mod" "module b"}) [:go :modules]))))

(deftest crates-of-rust
  (let [crates #(set (get-in (settings %) [:rust :crates]))]
    (is (= #{["src" "a-b"]} (crates {"Cargo.toml" "[package]\nname = \"a-b\" # it\n[dependencies.name]\nname = \"no\""})))
    (is (= #{["src" "other"]} (crates {"Cargo.toml" "[package]\nname = 'a'\n[lib]\nname = \"other\""})))
    (is (= #{["src" "a"] ["crates/core" "a"]} (crates {"Cargo.toml" "[package]\nname = \"a\"\n[[bin]]\nname = \"b\"\npath = \"crates/core/main.rs\""})))
    (is (= #{["x/src" "a"] ["x/src/bin/tool" "tool"]} (crates {"x/Cargo.toml" "[package]\nname = \"a\"" "x/src/bin/tool/main.rs" "" "x/src/bin/one.rs" ""})))
    (is (= #{} (crates {"Cargo.toml" "[workspace]\nmembers = [\"x\"]"})))))

(deftest paths-of-typescript
  (let [paths #(get-in (settings %) [:typescript :paths])]
    (is (= [["@/" "web/src/" "web"] ["lib" "web/lib" "web"]]
           (paths {"web/tsconfig.json" "/* \"a\": */ {\"compilerOptions\": {\"paths\": {\"@/*\": [\"./src/*\", \"./x/*\"], \"lib\": [\"./lib/index.ts\"],},}, // \n}"})))
    (is (= [["@v/a" "packages/a/src" ""] ["@v/a/" "packages/a/src/" ""] ["@v/b" "packages/b/src" ""] ["@v/b/" "packages/b/src/" ""]]
           (paths {"tsconfig.json" "{\"compilerOptions\": {\"paths\": {\"@v/*\": [\"packages/*/src\"]}}}" "packages/a/src/index.ts" "" "packages/b/src/x.ts" ""})))
    (is (= [["ui" "src/ui" ""] ["ui/" "src/ui/" ""]]
           (paths {"tsconfig.json" "{\"compilerOptions\": {\"baseUrl\": \"./src\"}}" "src/ui/a.ts" "" "src/a.css" ""})))
    (testing "packages by their sources"
      (is (= [["@x/a" "packages/a/src"] ["@x/a/" "packages/a/src/"] ["b" "packages/b"] ["b/" "packages/b/"]]
             (paths {"package.json" "{\"name\": \"top\"}" "packages/a/package.json" "{\"name\": \"@x/a\", \"main\": \"dist/index.js\"}" "packages/a/src/index.tsx" ""
                     "packages/b/package.json" "{\"name\": \"b\"}" "node_modules/c/package.json" "{\"name\": \"c\"}"}))))
    (testing "outside of the project, or nonsense"
      (is (= [] (paths {"tsconfig.json" "{\"compilerOptions\": {\"paths\": {\"@/*\": [\"../../x/*\"], \"a\": 1, \"b\": []}}}" "a/tsconfig.json" "[1]" "package.json" "3"}))))))

(deftest settings-that-cannot-be-read
  (let [found (settings {"tsconfig.json" "{" "go.mod" "module a"})]
    (is (= ["tsconfig.json"] (keys (:unreadable found))))
    (is (= {"" "a"} (get-in found [:go :modules])))))

(deftest roots-of-python
  (is (= ["libs/x" "backend"] (get-in (settings {"pyproject.toml" "" "backend/pyproject.toml" "" "libs/x/setup.py" ""}) [:python :roots])))
  (let [files {"backend/pyproject.toml" "" "backend/app/m.py" "x = 1" "backend/src/lib/n.py" "y = 1"}
        project (lesart/project (keys files) #(.getBytes ^String (files %)))]
    (is (= ["app.m" "lib.n"] (map :ns (vals (:files project)))) "src in it, too")))

(deftest a-project
  (let [read #(.getBytes ^String ({"a.py" "def f(): pass\n\n# About g.\n@d\ndef g(): return f()" "b.py" "from a import f as h\nh()" "c.txt" "" "d.py" "é" "big.py" (apply str (repeat 300 "x"))} %)
                         ^String (if (= % "d.py") "ISO-8859-1" "UTF-8"))
        found (lesart/project ["a.py" "b.py" "c.txt" "d.py" "big.py"] read {:max-bytes 200})]
    (is (= ["a.py" "b.py"] (keys (:files found))))
    (is (= {"d.py" "Not UTF-8" "big.py" "Too large"} (:unreadable found)))
    (is (= {:path "a.py" :line 5 :kind :function :name "g" :text "# About g.\n@d\ndef g(): return f()"}
           (select-keys (first (lesart/definitions found "a.g")) [:path :line :kind :name :text])) "The line is that of `def`")
    (is (= [{:path "a.py" :line 5 :column 17 :in "g"} {:path "b.py" :line 1 :column 15 :in nil} {:path "b.py" :line 2 :column 1 :in nil}]
           (lesart/uses found "a.f")))
    (is (= #{"a.f"} (lesart/meanings found "a.f")))
    (is (= [] (lesart/uses found "a.nothing") (lesart/definitions found "a.nothing")))
    (is (= {} (:files (lesart/project ["a.py"] read {:formats [:go]}))))))

(deftest a-directory
  (let [top (.toFile (Files/createTempDirectory "lesart" (make-array FileAttribute 0)))
        write (fn [path text] (let [file (io/file top path)] (io/make-parents file) (spit file text)))]
    (try
      (write "go.mod" "module m") (write "a.go" "package m\nfunc F() {}") (write "b/b.go" "package b\nimport \"m\"\nfunc g() { m.F() }")
      (write ".hidden/c.go" "package c") (write "node_modules/x/x.js" "f()")
      (Files/createSymbolicLink (.toPath (io/file top "loop")) (.toPath top) (make-array FileAttribute 0))
      (let [found (lesart/directory top)]
        (is (= ["a.go" "b/b.go"] (keys (:files found))))
        (is (= [["b/b.go" 3 "g"]] (map (juxt :path :line :in) (lesart/uses found "m.F")))))
      (is (thrown? Exception (lesart/directory (io/file top "missing"))))
      (finally (run! #(Files/deleteIfExists (.toPath ^java.io.File %))
                     (reverse (tree-seq #(and (.isDirectory ^java.io.File %) (not (Files/isSymbolicLink (.toPath ^java.io.File %)))) #(.listFiles ^java.io.File %) top)))))))
