(ns lesart.python.flow-test
  "Which calls the rules find, in small programs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [datahike.db :as db]
            [lesart.flow :as flow]
            [lesart.python.flow :as python]))

(defn- calls-in
  "`[caller callee]` for files, a map from paths to text. Names are without that
  of the module `m`."
  [files]
  (let [facts (python/program {} files)
        db (d/db-with (db/empty-db flow/schema {:schema-flexibility :read :keep-history? false}) (flow/transaction facts))
        short #(str/replace % #"^m\." "")]
    (into #{} (map (partial mapv short))
          (d/q '[:find ?a ?b :in $ % :where (edge ?x ?y) [?x :name ?a] [?y :name ?b]] db flow/rules))))

(defn- calls [& lines] (calls-in {"m.py" (str/join "\n" lines)}))

(defn- called-by [caller & lines] (into (sorted-set) (keep (fn [[a b]] (when (= caller a) b))) (apply calls lines)))

(deftest functions-as-values
  (is (= #{["m" "f"] ["f" "g"]} (calls "def g(): pass" "def f(x): x()" "f(g)")))
  (is (= #{["m" "make"] ["m" "make.inner"]} (calls "def make():" "  def inner(): pass" "  return inner" "make()()")))
  (is (= #{"one"} (called-by "m" "def one(): pass" "def two(): pass" "table = {'a': one, 'b': two}" "table['a']()")))
  (is (= #{"one" "two"} (called-by "f" "def one(): pass" "def two(): pass" "table = {'a': one, 'b': two}" "def f(k): table[k]()")))
  (is (= #{"f" "f.<lambda1>" "<lambda1>"} (into #{} (map #(str/replace % #"^m\." "")) (called-by "m" "def f(): return lambda: 1" "f()()" "(lambda: 2)()"))))
  (testing "in **options"
    (is (= #{"g" "one"} (called-by "f" "def one(): pass" "def two(): pass" "def g(**o): return o.get('a')" "def f(): g(a=one, b=two)()")
           (called-by "f" "def one(): pass" "def two(): pass" "def g(b=None, **o): return o['a']" "def f(): g(**{'a': one, 'b': two})()"))))
  (testing "between files where a program is started from their directory"
    (is (= #{["app.main" "app.lib.f"] ["app.web.page" "app.lib.f"]}
           (calls-in {"app/main.py" "import lib\nlib.f()\n" "app/lib.py" "def f(): pass\n" "app/web/__init__.py" "from lib import f\ndef page(): f()\n"}))))
  (testing "between files"
    (is (= #{["m" "a.f"] ["a.f" "a.b.g"]}
           (calls-in {"a/__init__.py" "from .b import g as h\ndef f(): h()\n" "a/b.py" "def g(): pass\n" "m.py" "import a\na.f()\n"})))))

(deftest a-result-belongs-to-its-call
  (testing "of a function that returns what it was given"
    (is (= #{"same" "one"} (called-by "f" "def one(): pass" "def two(): pass" "def same(x): return x" "def f(): same(one)()" "def g(): same(two)()"))))
  (testing "through another one"
    (is (= #{"outer" "one"} (called-by "f" "def one(): pass" "def two(): pass" "def same(x, y=None):" "  if y: x = x" "  return x" "def outer(z): return same(z)"
                                       "def f(): outer(one)()" "def g(): outer(two)()"))))
  (testing "of a class decorator"
    (is (= #{["m" "register"] ["m" "A.__init__"]}
           (calls "def register(c): return c" "@register" "class A:" "  def __init__(self): pass" "@register" "class B:" "  def __init__(self): pass" "A()"))))
  (testing "of a method that returns the object"
    (is (= #{"Base.me" "A.go"} (called-by "f" "class Base:" "  def me(self): return self" "class A(Base):" "  def go(self): pass" "class B(Base):" "  def go(self): pass"
                                          "def f(): A().me().go()" "def g(): B().me().go()")))))

(deftest methods-of-objects
  (let [classes ["class A:" "  def run(self): self.step()" "  def step(self): pass" "class B(A):" "  def step(self): super().step()"]]
    (is (= #{["m" "A.run"] ["A.run" "A.step"] ["A.run" "B.step"] ["B.step" "A.step"]} (apply calls (concat classes ["B().run()" "A().run()"])))))
  (testing "of a parameter with a type"
    (is (= #{"A.run"} (called-by "f" "class A:" "  def run(self): pass" "def f(x: 'A | None'): x.run()")))
    (is (= #{"B.run"} (called-by "f" "from abc import ABC, abstractmethod" "class A(ABC):" "  @abstractmethod" "  def run(self): ..." "class B(A):" "  def run(self): pass"
                                 "def f(x: A): x.run()"))
        "Nothing calls an abstract method"))
  (testing "after one of two isinstance"
    (is (= #{"A.go" "B.go"} (called-by "f" "class A:" "  def go(self): pass" "class B:" "  def go(self): pass" "class C:" "  def go(self): pass"
                                       "def f(x):" "  if isinstance(x, A) or isinstance(x, B): x.go()" "f(A())" "f(B())" "f(C())"))))
  (testing "after isinstance, also if nobody calls the function"
    (is (= #{"A.go"} (called-by "f" "class A:" "  def go(self): pass" "def f(x):" "  if isinstance(x, A): x.go()" "  x.go()"))))
  (testing "after isinstance"
    (let [f (fn [& lines] (apply called-by "f" (concat ["class A:" "  def go(self): pass" "class B:" "  def go(self): pass" "def f(x):"] lines ["f(A())" "f(B())"])))]
      (is (= #{"A.go" "B.go"} (f "  x.go()")))
      (is (= #{"A.go"} (f "  if isinstance(x, A): x.go()")))
      (is (= #{"B.go"} (f "  if isinstance(x, A): pass" "  else: x.go()")))
      (is (= #{"B.go"} (f "  if isinstance(x, (A, str)): return" "  x.go()")))
      (is (= #{"A.go"} (f "  if not isinstance(x, A): raise ValueError(x)" "  x.go()")))
      (is (= #{} (f "  if isinstance(x, str): x.go()")))
      (is (= #{"A.go" "B.go"} (f "  if isinstance(x, A):" "    x = B()" "    x.go()" "  x.go()"))))))

(deftest the-order-of-statements
  (let [f (fn [& lines] (apply called-by "f" (concat ["def one(): pass" "def two(): pass" "def three(): pass" "def f(k):"] lines)))]
    (testing "a new value replaces the one before"
      (is (= #{"two"} (f "  x = one" "  x = two" "  x()")))
      (is (= #{"one" "two"} (f "  x = one" "  x()" "  x = two" "  x()")))
      (is (= #{"one"} (f "  x = one" "  y = x" "  x = two" "  y()")))
      (is (= #{"two"} (f "  x = one" "  x = y = two" "  x()" "  y()")))
      (is (= #{"two"} (f "  y = one" "  x = y = two" "  y()"))))
    (testing "after branches"
      (is (= #{"one" "two"} (f "  x = one" "  if k: x = two" "  x()")))
      (is (= #{"two" "three"} (f "  x = one" "  if k: x = two" "  else: x = three" "  x()")))
      (is (= #{"one"} (f "  x = one" "  if k:" "    x = two" "    return" "  x()")))
      (is (= #{"three"} (f "  x = one" "  if k: x = two" "  elif k > 1: raise k" "  x = three" "  x()"))))
    (testing "in loops and where something can fail"
      (is (= #{"one" "two"} (f "  x = one" "  for i in k:" "    x()" "    x = two")))
      (is (= #{"one" "two"} (f "  x = one" "  while k:" "    x = two" "  x()")))
      (is (= #{"one" "two"} (f "  x = [one]" "  for i in k: x += [two]" "  for y in x: y()")))
      (is (= #{"one" "two"} (f "  x = one" "  try:" "    x = two" "  except E: pass" "  x()")))
      (is (= #{"two"} (f "  x = one" "  try:" "    x = two" "  except E as e: return" "  x()")))
      (is (= #{"two" "three"} (f "  x = one" "  try:" "    x = two" "  except E:" "    x = three" "  x()")))
      (is (= #{"three"} (f "  x = one" "  try:" "    x = two" "  finally:" "    x = three" "  x()")))
      (is (= #{"one" "two"} (f "  x = one" "  if (x := two) and k: pass" "  x()"))))
    (testing "not for a variable that a function inside reads"
      (is (= #{"f.g"} (f "  x = one" "  def g(): x()" "  x = two" "  g()")))
      (is (= #{"one" "two"} (called-by "f.g" "def one(): pass" "def two(): pass" "def f():" "  x = one" "  def g(): x()" "  x = two" "  g()"))))
    (testing "nor for one that another function sets"
      (is (= #{"f.g" "one" "two"} (f "  x = one" "  def g():" "    nonlocal x" "    x = two" "  g()" "  x()"))))
    (testing "what is after `isinstance` ends with a new value"
      (is (= #{"A.go" "B.go"} (called-by "f" "class A:" "  def go(self): pass" "class B:" "  def go(self): pass" "def f(x):" "  assert isinstance(x, A)" "  x.go()" "  x = B()" "  x.go()" "f(A())")))
      (is (= #{"B.go"} (called-by "f" "class A:" "  def go(self): pass" "class B:" "  def go(self): pass" "def f(x):" "  if isinstance(x, A):" "    x = B()" "    x.go()" "f(A())"))))
    (testing "in the cases of `match`"
      (is (= #{"one" "two"} (f "  x = one" "  match k:" "    case 1: x = two" "    case 2: return" "  x()")))
      (is (= #{"two" "three"} (f "  x = one" "  match k:" "    case 1: x = two" "    case _: x = three" "  x()")))
      (is (= #{"three"} (f "  x = one" "  c = 'AB'[1]" "  match c:" "    case 'A': x = two" "    case 'B' | 'C': x = three" "    case _: x = one" "  x()"))))
    (testing "a condition that is always the same"
      (is (= #{"one"} (f "  n = 86" "  if 7 * 42 - n > 200: x = one" "  else: x = two" "  x()")))
      (is (= #{"two"} (f "  s = 'ABC'" "  x = one if s[1] == 'A' else two" "  x()"))))))

(deftest what-python-calls-by-itself
  (let [class (fn [& methods] (cons "class A:" (map #(str "  def " % "(self, *a): return self") methods)))
        by (fn [methods & lines] (apply called-by "f" (concat (apply class methods) ["def f(x: A, y):"] (map #(str "  " %) lines))))]
    (is (= #{"A.__add__"} (by ["__add__"] "x + 1")))
    (is (= #{"A.__radd__"} (by ["__radd__"] "1 + x")))
    (is (= #{"A.__iadd__"} (by ["__iadd__" "__add__"] "x += 1")))
    (is (= #{"A.__add__"} (by ["__add__"] "x += 1")) "`__add__` stands in for `__iadd__`")
    (is (= #{"A.__iter__" "A.__next__"} (by ["__iter__" "__next__"] "for i in x: pass")))
    (is (= #{"A.__enter__" "A.__exit__"} (by ["__enter__" "__exit__"] "with x as z: pass")))
    (is (= #{"A.__getitem__" "A.__setitem__" "A.__delitem__"} (by ["__getitem__" "__setitem__" "__delitem__"] "x[0]" "x[1] = 2" "del x[2]")))
    (is (= #{"A.__len__"} (by ["__len__"] "if x: pass")))
    (is (= #{"A.__bool__"} (by ["__len__" "__bool__"] "if x: pass")))
    (is (= #{"A.__eq__"} (by ["__eq__"] "x != y")))
    (is (= #{"A.__hash__" "A.__eq__"} (by ["__hash__" "__eq__"] "d = {}" "d[x] = 1")))
    (is (= #{"A.__str__"} (by ["__str__" "__repr__"] "f'{x}'" "'%s' % x" "'{}'.format(x)" "print(x)")))
    (is (= #{"A.__repr__"} (by ["__str__" "__repr__"] "f'{x!r}'" "'%r' % (x,)" "'{0!r}'.format(x)")))
    (is (= #{"A.__repr__"} (by ["__repr__"] "str(x)")))
    (is (= #{"A.__repr__"} (by ["__str__" "__repr__"] "str([x])")) "A list shows what is in it with `repr`")
    (is (= #{"A.__getattr__"} (by ["__getattr__" "known"] "x.other" "x.known")))
    (is (= #{"A.__setattr__"} (by ["__setattr__"] "x.other = 1")))
    (is (= #{"A.__call__"} (by ["__call__"] "x()"))))
  (is (= #{"A.__aiter__" "A.__anext__" "A.__aenter__" "A.__aexit__"}
         (called-by "f" "class A:" "  def __aiter__(self): return self" "  def __iter__(self): pass" "  async def __anext__(self): pass"
                    "  async def __aenter__(self): pass" "  async def __aexit__(self, *a): pass"
                    "async def f(x: A):" "  async for i in x: pass" "  async with x: pass")))
  (is (= #{"M.__new__" "A.__new__" "A.__init__" "A.__init_subclass__"}
         (called-by "m" "class M(type):" "  def __new__(m, *a): pass" "class A(metaclass=M):" "  def __new__(cls): pass" "  def __init__(self): pass"
                    "  def __init_subclass__(cls): pass" "class B(A): pass" "A()")))
  (is (= #{"E.__init__"} (called-by "f" "class E(Exception):" "  def __init__(self): pass" "def f(): raise E"))))

(deftest attributes-that-are-computed
  (is (= #{"A.x" "B.go"} (called-by "f" "class B:" "  def go(self): pass" "class A:" "  @property" "  def x(self): return B()" "def f(a: A): a.x.go()")))
  (is (= #{["f" "A.x"] ["A.x" "g"]} (calls "def g(v): pass" "class A:" "  @property" "  def x(self): pass" "  @x.setter" "  def x(self, v): g(v)" "def f(a: A): a.x = 1")))
  (is (= #{"A._get" "A._set"} (called-by "f" "class A:" "  def _get(self): pass" "  def _set(self, v): pass" "  x = property(_get, _set)" "def f(a: A):" "  a.x" "  a.x = 1")))
  (is (= #{"Lazy.__get__" "B.go"}
         (called-by "f" "class Lazy:" "  def __init__(self, g): self.g = g" "  def __get__(self, o, c): return self.g(o)"
                    "class B:" "  def go(self): pass" "class C:" "  def go(self): pass"
                    "class A:" "  @Lazy" "  def b(self): return B()" "  @Lazy" "  def c(self): return C()" "def f(a: A): a.b.go()"))
      "What it is comes from the function that it decorates"))

(deftest the-standard-library
  (is (= #{"g"} (called-by "f" "from functools import partial as p" "def g(a, b): pass" "def f(): p(g, 1)(2)")))
  (is (= #{"g"} (called-by "f" "import collections" "def g(): pass" "def f(): collections.defaultdict(g)")))
  (is (= #{"A.go"} (called-by "f" "import copy" "class A:" "  def go(self): pass" "def f(): copy.copy(A()).go()")))
  (is (= #{"A.go"} (called-by "f" "import itertools" "class A:" "  def go(self): pass" "def f():" "  for x in itertools.chain([A()], []): x.go()")))
  (is (= #{"f.<lambda1>"} (called-by "f" "def f(xs):" "  xs = [1]" "  xs.sort(key=lambda x: x)")))
  (is (= #{"copy"} (called-by "f" "def copy(x): pass" "class A:" "  def go(self): pass" "def f(): copy(A()).go()")) "A function that is only called like one"))

(deftest names-made-of-text
  (let [class ["class A:" "  def on_a(self): pass" "  def on_b(self): pass" "  def off(self): pass"]]
    (is (= #{"A.on_a" "A.on_b"} (apply called-by "f" (concat class ["def f(a: A, k): getattr(a, 'on_' + k)()"]))))
    (is (= #{"A.on_a" "A.on_b"} (apply called-by "f" (concat class ["def f(a: A, k):" "  name = f'on_{k}'" "  getattr(a, name.lower())()"]))))
    (is (= #{"A.off"} (apply called-by "f" (concat class ["def f(a: A): getattr(a, 'off')()"]))))))

(deftest patterns
  (is (= #{"B.go"} (called-by "f" "class B:" "  def go(self): pass" "class A:" "  def __init__(self, b): self.b = b" "A(B())"
                              "def f(x):" "  match x:" "    case A(b=y): y.go()")))
  (is (= #{"B.go"} (called-by "f" "class B:" "  def go(self): pass" "def f(x):" "  match [B(), 1]:" "    case [B() as b, *_]: b.go()" "    case [_, *rest]: pass"))))
