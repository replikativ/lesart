(ns lesart.demo-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [are deftest is]]
            [demo.python :as python]))

(deftest the-same-as-cpython
  ;; language.txt is what `python3 language.py` prints.
  (let [program #(slurp (io/file "dev/demo/programs" %))]
    (is (= {:out (program "language.txt")} (python/run (program "language.py") {:modules {"math" (python/module "math" {"sqrt" #(Math/sqrt (double %)) "floor" #(long (Math/floor (double %)))})}})))))

(deftest programs-that-end-otherwise
  (are [source result] (= result (dissoc (python/run source {:steps 100000}) :out))
    "x = 1\n\ndef f():\n    return y\nf()" {:error "NameError: name 'y' is not defined" :line 4}
    "x = (" {:error "Syntax error"}
    "x = 1\nwith x: pass" {:error "Not supported: with statement" :line 2}
    "while True: pass" {:error "Too many steps"}
    "while True:\n    try: x = 1\n    except Exception: pass\n    finally: continue" {:error "Too many steps"}
    "def f(): f()\nf()" {:error "Nested too deeply"}
    "x = 'a' * 10 ** 12" {:error "Too much memory"}
    "x = 'a'\nwhile True: x += x" {:error "Too much memory"}
    "x = [1]\nwhile True: x += x" {:error "Too much memory"}
    "x = 9 ** 9 ** 9" {:error "Too much memory"})
  (is (= "Too much output" (:error (python/run "while True: print('a' * 1000)")))))

(deftest nothing-but-what-it-is-given
  (are [source result] (= result (:error (python/run source)))
    "import os" "ImportError: No module named 'os'"
    "open('/etc/passwd')" "NameError: name 'open' is not defined"
    "__import__('os')" "NameError: name '__import__' is not defined"
    "eval('1')" "NameError: name 'eval' is not defined"
    "().__class__" "AttributeError: 'tuple' object has no attribute '__class__'"
    "'a'.getClass()" "AttributeError: 'str' object has no attribute 'getClass'"
    "print.call" "AttributeError: 'function' object has no attribute 'call'")
  (is (= "42\n" (:out (python/run "import host\nprint(host.ask('x') + 1)" {:modules {"host" (python/module "host" {"ask" (constantly 41)})}})))))

(deftest the-guide
  ;; doc/interpreter.md has an interpreter of its own, which should run.
  (let [blocks (map second (re-seq #"(?s)```clojure\n(.*?)```" (slurp "doc/interpreter.md")))
        code (some #(when (re-find #"defn evaluate" %) %) blocks)]
    (binding [*ns* (create-ns 'lesart.guide)]
      (refer-clojure)
      (require '[lesart.tree-sitter :as tree-sitter])
      (is (= {"x" 14 "y" 100} (load-string code))))))
