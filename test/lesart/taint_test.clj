(ns lesart.taint-test
  "What text from outside reaches, in small programs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.db :as db]
            [lesart.flow :as flow]
            [lesart.taint :as taint]))

(defn- database [files]
  (d/db-with (db/empty-db flow/schema {:schema-flexibility :read :keep-history? false}) (flow/transaction (taint/facts {} files))))

(defn- findings
  "`[function misuse]` for a file with these lines, without the module `m`."
  [& lines]
  (into (sorted-set) (map (fn [[f o]] [(str/replace f #"^m\." "") (subs o 1)]))
        (d/q '[:find ?f ?o :in $ % :where (finding ?x _ ?k) [?x :name ?f] [?k :name ?o]] (database {"m.py" (str/join "\n" lines)}) taint/rules)))

(defn- warnings [& lines]
  (into (sorted-set) (d/q '[:find ?f ?k :in $ % :where (warning ?x _ ?k) [?x :name ?f]] (database {"m.py" (str/join "\n" lines)}) taint/rules)))

(defn- in-handler
  "The misuses in a function that has text from outside at `x`."
  [& lines]
  (into (sorted-set) (map second)
        (apply findings "import os, html, sqlite3, subprocess, pathlib, flask" "from flask import request" "from urllib.parse import urlparse" "def f(k):" "  x = request.args['x']" (map #(str "  " %) lines))))

(deftest text-that-moves
  (is (= #{"command"} (in-handler "os.system(x)") (in-handler "os.system('ls ' + x)") (in-handler "os.system(f'ls {x}')") (in-handler "os.system('ls %s' % x)")
         (in-handler "os.system('ls {}'.format(x))") (in-handler "os.system(' '.join(['ls', x]))") (in-handler "c = 'ls '" "c += x" "os.system(c)")
         (in-handler "os.system(x.strip().split(',')[0])") (in-handler "for y in x.split(): os.system(y)") (in-handler "subprocess.run(['sh', '-c', x])")
         (in-handler "import other" "os.system(other.changed(x))")))
  (is (= #{} (in-handler "os.system('ls')") (in-handler "y = x" "y = 'ls'" "os.system(y)") (in-handler "os.system(str(len(x)))") (in-handler "os.system('a' if x == 'a' else 'b')")))
  (testing "in dicts"
    (is (= #{"command"} (in-handler "d = {'a': 'ls', 'b': x}" "os.system(d['b'])")))
    (is (= #{} (in-handler "d = {'a': 'ls', 'b': x}" "os.system(d['a'])"))))
  (testing "through functions, for each call by itself"
    (is (= #{["f" "command"]} (findings "import os" "from flask import request" "def shell(c): return 'sh ' + c" "def f(): os.system(shell(request.args['x']))" "def g(): os.system(shell('ls'))"))))
  (testing "where a function of the program runs it"
    (is (= #{["run" "command"]} (findings "import os" "from flask import request" "def run(c): os.system(c)" "def f(): run(request.args['x'])"))))
  (testing "in objects"
    (is (= #{["Job.run" "command"]} (findings "import os" "from flask import request" "class Job:" "  def __init__(self, c): self.c = c" "  def run(self): os.system(self.c)"
                                              "def f(): Job(request.args['x']).run()")))))

(deftest places-that-do-harm
  (is (= #{"sql"} (in-handler "sqlite3.connect('a').cursor().execute('select ' + x)") (in-handler "with sqlite3.connect('a') as c: c.execute('select ' + x)")))
  (is (= #{} (in-handler "sqlite3.connect('a').cursor().execute('select ?', (x,))")))
  (is (= #{"code"} (in-handler "eval(x)")))
  (is (= #{"path" "resolved path"} (in-handler "open(x)") (in-handler "(pathlib.Path('a') / x).read_text()")))
  (is (= #{"url"} (in-handler "return flask.redirect(x)")))
  (testing "a page"
    (let [page (fn [& lines] (apply findings "import html, flask" "app = flask.Flask(__name__)" "@app.route('/a/<x>')" lines))]
      (is (= #{["f" "html"]} (page "def f(x): return '<b>' + x") (page "def f(x): return flask.make_response(f'<b>{x}</b>')")))
      (is (= #{} (page "def f(x): return html.escape(x)") (page "def f(x): return flask.jsonify(x)"))))))

(deftest text-that-is-made-safe
  (testing "for one misuse, not for others"
    (is (= #{"sql"} (in-handler "y = html.escape(x)" "sqlite3.connect('a').execute(y)"))))
  (is (= #{} (in-handler "import shlex" "os.system('ls ' + shlex.quote(x))")))
  (testing "by a check"
    (is (= #{} (in-handler "if x in ('a', 'b'): os.system(x)") (in-handler "if x not in k: return" "os.system(x)") (in-handler "if x == 'a': os.system(x)")
           (in-handler "if x.isalnum(): os.system(x)") (in-handler "if not x.isalnum() and k: return" "if not x.isalnum(): raise k" "os.system(x)")
           (in-handler "if '..' in x: return" "open(x)") (in-handler "if urlparse(x).netloc != 'a.org': return" "flask.redirect(x)")))
    (is (= #{"command"} (in-handler "if x in k: pass" "os.system(x)") (in-handler "if x.isalnum() or k: os.system(x)") (in-handler "if x not in k: os.system(x)"))))
  (testing "a path that starts right only counts without `..` in it"
    (is (= #{} (in-handler "p = (pathlib.Path('a') / x).resolve()" "if not str(p).startswith('/a'): return" "p.read_text()")))
    (is (= #{"path"} (in-handler "p = pathlib.Path('a') / x" "if not str(p).startswith('/a'): return" "p.read_text()")))))

(deftest calls-that-are-a-problem-by-themselves
  (is (= #{["m" "weak hash"]} (warnings "import hashlib" "hashlib.md5(b'')") (warnings "import hashlib" "name = 'sha1'" "hashlib.new(name)")))
  (is (= #{} (warnings "import hashlib" "hashlib.sha256(b'')" "hashlib.new('sha256')")))
  (is (= #{["m" "weak random"]} (warnings "from random import randint" "randint(0, 9)")))
  (is (= #{} (warnings "import random" "random.SystemRandom().randint(0, 9)"))))
