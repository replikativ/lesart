(ns demo.python
  "Runs a subset of Python, to show what the syntax of `lesart.tree-sitter` is
  good for besides reading. A demo, not a part of the library.

    (run \"print(sum(x * x for x in range(4)))\")   ; => {:out \"14\\n\" …}

  Each node becomes a Clojure function of the scope that it runs in, once, and
  these call each other. A program reaches only what is given to it: there are no
  files, no network, nothing of the JVM, and imports only from `:modules`.

  There are functions with closures, defaults, `*args` and `**kwargs`, classes with
  inheritance, `super()`, properties and operators, exceptions, comprehensions,
  slices and f-strings. There is no `yield`, `with`, `async` or `match`, and
  of the standard library just some builtins and methods. `True` and `1.0` are
  other keys of a dict than `1`, and characters like an emoji count as two.

  It stops programs that run or print for too long or make something huge at
  once. That is enough for a demo, not for programs of people one does not trust."
  (:require [clojure.string :as str]
            [lesart.syntax :refer [between field fields text type? typed] :as syntax]
            [lesart.tree-sitter :as tree-sitter])
  (:import [java.util ArrayList Collection HashMap LinkedHashMap LinkedHashSet List Map Set]))

(set! *warn-on-reflection* true)

;; ---------------------------------------------------------------------------
;; Values: longs and big integers, doubles, strings, booleans, nil, vectors for
;; tuples, and mutable Java collections for lists, dicts and sets.

(deftype Scope [^HashMap names parent function? locals])
(deftype PyClass [name bases ^HashMap members] Object (toString [_] (str "<class '" name "'>")))
(deftype Instance [^PyClass cls ^HashMap members])
(deftype Function [name call])
(deftype Property [function])
(deftype StaticMethod [function])
(deftype Super [^PyClass cls self])
(deftype Return [value])

(def ^:dynamic *out-buffer* nil)
(def ^:dynamic *steps* nil)
(def ^:private missing (Object.))

(defn- class-named [name & bases] (PyClass. name (vec bases) (HashMap.)))
(def ^:private object (class-named "object"))
(def ^:private exceptions
  (let [exception (class-named "Exception" object)
        lookup (class-named "LookupError" exception) arithmetic (class-named "ArithmeticError" exception) name-error (class-named "NameError" exception)]
    (into {"Exception" exception "LookupError" lookup "ArithmeticError" arithmetic "NameError" name-error}
          (for [[base names] {exception ["TypeError" "ValueError" "AttributeError" "AssertionError" "RuntimeError" "ImportError" "StopIteration"]
                              lookup ["KeyError" "IndexError"] arithmetic ["ZeroDivisionError" "OverflowError"] name-error ["UnboundLocalError"]}
                name names]
            [name (class-named name base)]))))

(defn- exception ^Instance [cls args]
  (Instance. cls (doto (HashMap.) (.put "args" (vec args)))))
(defn- throw-instance [instance] (throw (ex-info "Python exception" {:type ::raised :value instance})))
(defn- fail [kind & message] (throw-instance (exception (exceptions kind) [(apply str message)])))

(defn- step!
  "Counts against the limit, so that a program ends."
  []
  (let [^longs steps *steps* left (aget steps 0)]
    (when (zero? left) (throw (ex-info "Too many steps" {:type ::limit})))
    (aset steps 0 (dec left))))

(declare call attribute py-repr)

(defn- type-name [x]
  (cond (nil? x) "NoneType" (boolean? x) "bool" (integer? x) "int" (float? x) "float" (string? x) "str" (vector? x) "tuple"
        (instance? List x) "list" (instance? Map x) "dict" (instance? Set x) "set" (instance? Function x) "function"
        (instance? PyClass x) "type" (instance? Instance x) (.-name ^PyClass (.-cls ^Instance x)) :else "object"))

(defn- ancestors-of
  "The classes in which to look for a member, that itself first."
  [^PyClass cls]
  (letfn [(join [lists]
            (when-let [lists (seq (remove empty? lists))]
              (if-let [next (some (fn [[c]] (when-not (some #(some #{c} (rest %)) lists) c)) lists)]
                (cons next (join (map #(if (= next (first %)) (rest %) %) lists)))
                (fail "TypeError" "Cannot create a consistent method resolution order"))))]
    (cons cls (join (concat (map ancestors-of (.-bases cls)) [(.-bases cls)])))))

(defn- member [cls name]
  (let [found (some (fn [^PyClass c] (when (.containsKey ^HashMap (.-members c) name) [(.get ^HashMap (.-members c) name)])) (ancestors-of cls))]
    (if found (first found) missing)))

(defn- special [x name] (when (instance? Instance x) (let [found (member (.-cls ^Instance x) name)] (when-not (identical? missing found) found))))
(defn- is-a? [cls x] (and (instance? Instance x) (boolean (some #(identical? cls %) (ancestors-of (.-cls ^Instance x))))))

(defn- truthy? [x]
  (cond (nil? x) false (boolean? x) x (number? x) (not (zero? x)) (string? x) (not= "" x) (instance? Collection x) (not (.isEmpty ^Collection x))
        (instance? Map x) (not (.isEmpty ^Map x))
        :else (if-let [f (or (special x "__bool__") (special x "__len__"))] (truthy? (call f [x])) true)))

(defn- number [x] (cond (true? x) 1 (false? x) 0 (number? x) x))
(defn- whole
  "One kind of number for what is equal: these are keys, too."
  [x]
  (if (or (instance? Integer x) (and (instance? clojure.lang.BigInt x) (nil? (.-bipart ^clojure.lang.BigInt x)))) (long x) x))

(defn- equal? [a b]
  (let [x (number a) y (number b)]
    (cond (and x y) (== x y)
          (and (vector? a) (vector? b)) (and (= (count a) (count b)) (every? true? (map equal? a b)))
          (or (vector? a) (vector? b)) false
          (and (instance? List a) (instance? List b)) (and (= (count a) (count b)) (every? true? (map equal? a b)))
          (and (instance? Map a) (instance? Map b)) (and (= (count a) (count b)) (every? (fn [[k v]] (and (.containsKey ^Map b k) (equal? v (.get ^Map b k)))) a))
          (special a "__eq__") (truthy? (call (special a "__eq__") [a b]))
          (or (instance? Instance a) (instance? Instance b)) (identical? a b)
          :else (= a b))))

(defn- unsupported [operator a b] (fail "TypeError" "unsupported operand type(s) for " operator ": '" (type-name a) "' and '" (type-name b) "'"))

(defn- order
  "Negative, zero or positive, as a is less than, equal to or more than b."
  [operator a b]
  (let [x (number a) y (number b)]
    (cond (and x y) (compare x y)
          (and (string? a) (string? b)) (compare a b)
          (or (and (vector? a) (vector? b)) (and (instance? List a) (instance? List b) (not (vector? a)) (not (vector? b))))
          (or (some (fn [[p q]] (when-not (equal? p q) (order operator p q))) (map vector a b)) (compare (count a) (count b)))
          :else (fail "TypeError" "'" operator "' not supported between instances of '" (type-name a) "' and '" (type-name b) "'"))))

(defn- iterable
  "What there is to go through, lazily."
  [x]
  (cond (string? x) (map str x)
        (instance? Map x) (vec (.keySet ^Map x))
        (or (sequential? x) (instance? Collection x)) x
        (special x "__iter__") (let [i (call (special x "__iter__") [x])]
                                 (if (special i "__next__")
                                   ((fn more [] (lazy-seq (let [value (try (call (special i "__next__") [i])
                                                                           (catch clojure.lang.ExceptionInfo e (if (is-a? (exceptions "StopIteration") (:value (ex-data e))) missing (throw e))))]
                                                            (when-not (identical? missing value) (cons value (more)))))))
                                   (iterable i)))
        :else (fail "TypeError" "'" (type-name x) "' object is not iterable")))

(defn- py-list ^ArrayList [xs] (let [found (ArrayList.)] (run! #(.add found %) xs) found))
(defn- py-dict ^LinkedHashMap [pairs] (let [found (LinkedHashMap.)] (run! (fn [[k v]] (.put found k v)) pairs) found))
(defn- hashable [x]
  (if (or (and (instance? List x) (not (vector? x))) (instance? Map x) (instance? Set x)) (fail "TypeError" "unhashable type: '" (type-name x) "'") x))

;; ---------------------------------------------------------------------------
;; As text

(defn- float-text [^double x]
  (cond (zero? x) (Double/toString x) (Double/isNaN x) "nan" (Double/isInfinite x) (if (pos? x) "inf" "-inf")
        :else (let [size (Math/abs x)]
                (if (and (<= 1e-4 size) (< size 1e16))
                  (let [plain (.toPlainString (BigDecimal. (Double/toString x)))] (if (str/includes? plain ".") plain (str plain ".0")))
                  (let [[_ digits exponent] (re-matches #"(.*)E(.*)" (Double/toString x)) exponent (parse-long exponent)]
                    (str (str/replace digits #"\.0$" "") "e" (if (neg? exponent) "-" "+") (format "%02d" (abs exponent))))))))

(defn py-repr [x]
  (cond (nil? x) "None" (true? x) "True" (false? x) "False" (float? x) (float-text x)
        (string? x) (let [quote (if (and (str/includes? x "'") (not (str/includes? x "\""))) "\"" "'")]
                      (str quote (str/escape x (cond-> {\\ "\\\\" \newline "\\n" \tab "\\t" \return "\\r"} (= quote "'") (assoc \' "\\'"))) quote))
        (vector? x) (if (= 1 (count x)) (str "(" (py-repr (first x)) ",)") (str "(" (str/join ", " (map py-repr x)) ")"))
        (instance? List x) (str "[" (str/join ", " (map py-repr x)) "]")
        (instance? Map x) (str "{" (str/join ", " (map (fn [[k v]] (str (py-repr k) ": " (py-repr v))) x)) "}")
        (instance? Set x) (if (.isEmpty ^Set x) "set()" (str "{" (str/join ", " (map py-repr x)) "}"))
        (special x "__repr__") (call (special x "__repr__") [x])
        (is-a? (exceptions "Exception") x) (str (type-name x) "(" (str/join ", " (map py-repr (.get ^HashMap (.-members ^Instance x) "args"))) ")")
        (instance? Instance x) (str "<" (type-name x) " object>")
        (instance? Function x) (str "<function " (.-name ^Function x) ">")
        :else (str x)))

(defn py-str [x]
  (cond (string? x) x
        (special x "__str__") (call (special x "__str__") [x])
        (and (is-a? (exceptions "Exception") x) (not (special x "__repr__")))
        (let [args (.get ^HashMap (.-members ^Instance x) "args")]
          (case (count args) 0 "" 1 (if (is-a? (exceptions "KeyError") x) (py-repr (first args)) (py-str (first args))) (py-repr args)))
        :else (py-repr x)))

(defn- formatted
  "`f\"{x:>8.2f}\"`"
  [x spec]
  (if (= "" spec) (py-str x)
      (let [[_ fill align sign zero width comma precision kind] (or (re-matches #"(?:(.)?([<>^]))?(\+)?(0)?(\d+)?(,)?(?:\.(\d+))?([dfsxbe%])?" spec)
                                                                    (fail "ValueError" "Invalid format specifier '" spec "'"))
            n (number x) precision (some-> precision parse-long)
            decimal (fn [n digits] (.toPlainString (.setScale (BigDecimal. (double n)) (int digits) java.math.RoundingMode/HALF_EVEN)))
            body (cond (nil? n) (let [s (py-str x)] (if precision (subs s 0 (min precision (count s))) s))
                       (= "%" kind) (str (decimal (* 100 n) (or precision 6)) "%")
                       (= "x" kind) (.toString (biginteger n) 16) (= "b" kind) (.toString (biginteger n) 2)
                       (or (= "f" kind) precision) (decimal n (or precision 6))
                       :else (py-str n))
            body (if comma (let [[whole part] (str/split body #"\." 2)] (str (str/replace whole #"\B(?=(\d{3})+$)" ",") (when part (str "." part)))) body)
            body (if (and sign n (not (neg? n))) (str "+" body) body)
            room (max 0 (- (if width (parse-long width) 0) (count body))) fill (or fill (if (and zero n) "0" " "))
            pad #(str/join (repeat % fill))]
        (case (or align (if n ">" "<"))
          "<" (str body (pad room)) "^" (str (pad (quot room 2)) body (pad (- room (quot room 2))))
          (if (and zero n (re-find #"^[+-]" body)) (str (subs body 0 1) (pad room) (subs body 1)) (str (pad room) body))))))

;; ---------------------------------------------------------------------------
;; Operators

(defn- repeated [xs n]
  (let [n (max 0 (long n)) size (* n (count xs))]
    (when (< 10000000 size) (throw (ex-info "Too much memory" {:type ::limit})))
    (cond (string? xs) (str/join (repeat n xs)) (vector? xs) (into [] cat (repeat n xs)) :else (py-list (mapcat identity (repeat n xs))))))

(defn- power [x y]
  (cond (or (float? x) (float? y) (neg? y)) (if (and (zero? x) (neg? y)) (fail "ZeroDivisionError" "0.0 cannot be raised to a negative power") (Math/pow x y))
        (< 1000000 (* (.bitLength (biginteger x)) (double y))) (throw (ex-info "Too much memory" {:type ::limit}))
        :else (whole (bigint (.pow (biginteger x) (int y))))))

(defn- floor-divide [x y]
  (cond (zero? y) (fail "ZeroDivisionError" (if (or (float? x) (float? y)) "float floor division by zero" "integer division or modulo by zero"))
        (or (float? x) (float? y)) (Math/floor (/ (double x) (double y)))
        :else (let [q (quot x y)] (whole (if (and (not (zero? (rem x y))) (not= (neg? x) (neg? y))) (dec' q) q)))))

(defn- modulo [x y]
  (cond (zero? y) (fail "ZeroDivisionError" (if (or (float? x) (float? y)) "float modulo" "integer modulo by zero"))
        (or (float? x) (float? y)) (let [r (rem (double x) (double y))] (if (and (not (zero? r)) (not= (neg? r) (neg? (double y)))) (+ r y) r))
        :else (whole (mod x y))))

(def ^:private methods-of
  {"+" ["__add__" "__radd__"] "-" ["__sub__" "__rsub__"] "*" ["__mul__" "__rmul__"] "/" ["__truediv__" "__rtruediv__"] "//" ["__floordiv__" "__rfloordiv__"]
   "%" ["__mod__" "__rmod__"] "**" ["__pow__" "__rpow__"] "&" ["__and__" "__rand__"] "|" ["__or__" "__ror__"] "^" ["__xor__" "__rxor__"]})

(defn- operate [operator a b]
  (let [x (number a) y (number b) list? #(and (instance? List %) (not (vector? %)))]
    (when-not (and x y)
      (let [[own other] (methods-of operator)]
        (cond (special a own) [(call (special a own) [a b])]
              (special b other) [(call (special b other) [b a])]
              :else (case operator
                      "+" (cond (and (or (string? a) (instance? List a)) (or (string? b) (instance? List b)) (< 10000000 (+ (count a) (count b)))) (throw (ex-info "Too much memory" {:type ::limit}))
                                (and (string? a) (string? b)) [(str a b)] (and (vector? a) (vector? b)) [(into a b)]
                                (and (list? a) (list? b)) [(doto (ArrayList. ^List a) (.addAll ^List b))])
                      "*" (cond (and (integer? y) (or (string? a) (instance? List a))) [(repeated a y)] (and (integer? x) (or (string? b) (instance? List b))) [(repeated b x)])
                      "-" (when (and (instance? Set a) (instance? Set b)) [(doto (LinkedHashSet. ^Set a) (.removeAll ^Set b))])
                      "&" (when (and (instance? Set a) (instance? Set b)) [(doto (LinkedHashSet. ^Set a) (.retainAll ^Set b))])
                      "|" (cond (and (instance? Set a) (instance? Set b)) [(doto (LinkedHashSet. ^Set a) (.addAll ^Set b))]
                                (and (instance? Map a) (instance? Map b)) [(doto (LinkedHashMap. ^Map a) (.putAll ^Map b))])
                      nil))))))

(defn- binary [operator]
  (let [numeric (case operator
                  "+" +' "-" -' "*" *' "**" power "//" floor-divide "%" modulo
                  "/" (fn [x y] (if (zero? y) (fail "ZeroDivisionError" (if (or (float? x) (float? y)) "float division by zero" "division by zero")) (/ (double x) (double y))))
                  "&" bit-and "|" bit-or "^" bit-xor "<<" #(whole (bigint (.shiftLeft (biginteger %1) (int %2)))) ">>" #(whole (bigint (.shiftRight (biginteger %1) (int %2))))
                  (throw (ex-info (str "Not supported: " operator) {:type ::syntax})))]
    (fn [a b]
      (if (and (number? a) (number? b))
        (whole (numeric a b))
        (if-let [[found] (operate operator a b)] found
                (let [x (number a) y (number b)] (if (and x y) (whole (numeric x y)) (unsupported operator a b))))))))

(defn- contains [xs x]
  (cond (string? xs) (str/includes? xs x) (instance? Map xs) (.containsKey ^Map xs x) (instance? Set xs) (.contains ^Set xs x)
        (special xs "__contains__") (truthy? (call (special xs "__contains__") [xs x]))
        :else (boolean (some #(equal? % x) (iterable xs)))))

(defn- comparison [operator]
  (let [ordered (fn [test method] (fn [a b] (if-let [f (special a method)] (truthy? (call f [a b])) (test (order operator a b) 0))))]
    (case operator
      "==" equal? "!=" (complement equal?) "<" (ordered < "__lt__") ">" (ordered > "__gt__") "<=" (ordered <= "__le__") ">=" (ordered >= "__ge__")
      "in" #(contains %2 %1) "not in" #(not (contains %2 %1))
      "is" #(or (identical? %1 %2) (and (integer? %1) (= %1 %2))) "is not" #(not (or (identical? %1 %2) (and (integer? %1) (= %1 %2)))))))

;; ---------------------------------------------------------------------------
;; Attributes, items and calls

(defn- place [xs i kind]
  (when-not (integer? i) (fail "TypeError" kind " indices must be integers or slices, not " (type-name i)))
  (let [n (count xs) at (if (neg? i) (+ n i) i)]
    (if (and (<= 0 at) (< at n)) (int at) (fail "IndexError" kind " index out of range"))))

(defn- slice [xs from to by]
  (let [n (count xs) by (or by 1) _ (when (zero? by) (fail "ValueError" "slice step cannot be zero"))
        clamp (fn [i default low high] (if (nil? i) default (min high (max low (if (neg? i) (+ i n) i)))))
        [from to] (if (pos? by) [(clamp from 0 0 n) (clamp to n 0 n)] [(clamp from (dec n) -1 (dec n)) (clamp to -1 -1 (dec n))])
        at #(if (string? xs) (.charAt ^String xs %) (nth xs %))
        found (map at (range from to by))]
    (cond (string? xs) (apply str found) (vector? xs) (vec found) :else (py-list found))))

(defn- item [xs i]
  (cond (instance? Map xs) (let [found (.getOrDefault ^Map xs i missing)]
                             (if (identical? missing found) (throw-instance (exception (exceptions "KeyError") [i])) found))
        (string? xs) (str (.charAt ^String xs (place xs i "string")))
        (instance? List xs) (.get ^List xs (place xs i (type-name xs)))
        (special xs "__getitem__") (call (special xs "__getitem__") [xs i])
        :else (fail "TypeError" "'" (type-name xs) "' object is not subscriptable")))

(defn- set-item [xs i value]
  (cond (instance? Map xs) (.put ^Map xs (hashable i) value)
        (and (instance? List xs) (not (vector? xs))) (.set ^List xs (place xs i "list assignment") value)
        (special xs "__setitem__") (call (special xs "__setitem__") [xs i value])
        :else (fail "TypeError" "'" (type-name xs) "' object does not support item assignment")))

(defn call
  ([f args] (call f args nil))
  ([f args named]
   (step!)
   (cond
     (instance? Function f) ((.-call ^Function f) args named)
     (instance? PyClass f) (let [self (Instance. f (HashMap.)) init (member f "__init__")]
                             (when (is-a? (exceptions "Exception") self) (.put ^HashMap (.-members self) "args" (vec args)))
                             (cond (not (identical? missing init)) (call init (cons self args) named)
                                   (and (seq args) (not (is-a? (exceptions "Exception") self))) (fail "TypeError" (.-name ^PyClass f) "() takes no arguments"))
                             self)
     (instance? StaticMethod f) (call (.-function ^StaticMethod f) args named)
     (special f "__call__") (call (special f "__call__") (cons f args) named)
     :else (fail "TypeError" "'" (type-name f) "' object is not callable"))))

(defn- bound [f self] (Function. (.-name ^Function f) (fn [args named] (call f (cons self args) named))))

(defn- sorted [xs named]
  (let [key (get named "key") by (if key (mapv (fn [x] [(call key [x]) x]) (iterable xs)) (mapv #(vector % %) (iterable xs)))
        less #(order "<" (first %1) (first %2))
        less (fn [a b] (if (special (first a) "__lt__") (cond (truthy? (call (special (first a) "__lt__") [(first a) (first b)])) -1 (truthy? (call (special (first b) "__lt__") [(first b) (first a)])) 1 :else 0) (less a b)))]
    (py-list (map second (sort (if (truthy? (get named "reverse")) #(less %2 %1) less) by)))))

(defn- strip [s chars where]
  (let [in? (if chars #(str/includes? chars (str %)) #(Character/isWhitespace (char %)))
        s (if (= where :right) s (apply str (drop-while in? s)))]
    (if (= where :left) s (subs s 0 (loop [i (count s)] (if (and (pos? i) (in? (.charAt ^String s (dec i)))) (recur (dec i)) i))))))

(def ^:private builtin-methods
  {String {"upper" str/upper-case "lower" str/lower-case "title" #(str/replace % #"\p{L}+" str/capitalize) "capitalize" str/capitalize
           "strip" (fn ([s] (strip s nil :both)) ([s c] (strip s c :both))) "lstrip" (fn ([s] (strip s nil :left)) ([s c] (strip s c :left))) "rstrip" (fn ([s] (strip s nil :right)) ([s c] (strip s c :right)))
           "split" (fn ([s] (py-list (re-seq #"\S+" s))) ([s by] (py-list (str/split s (re-pattern (java.util.regex.Pattern/quote by)) -1))))
           "splitlines" (fn [s] (py-list (str/split-lines s)))
           "join" (fn [s xs] (str/join s (map #(if (string? %) % (fail "TypeError" "expected str instance, " (type-name %) " found")) (iterable xs))))
           "replace" str/replace "startswith" str/starts-with? "endswith" str/ends-with? "find" (fn [^String s ^String x] (.indexOf s x)) "count" (fn [s x] (dec (count (str/split s (re-pattern (java.util.regex.Pattern/quote x)) -1))))
           "isdigit" #(boolean (re-matches #"\d+" %)) "isalpha" #(boolean (re-matches #"\p{L}+" %)) "isupper" #(and (= % (str/upper-case %)) (not= % (str/lower-case %)))
           "ljust" (fn [s n] (str s (str/join (repeat (- n (count s)) " ")))) "rjust" (fn [s n] (str (str/join (repeat (- n (count s)) " ")) s)) "zfill" (fn [s n] (str (str/join (repeat (- n (count s)) "0")) s))}
   List {"append" (fn [^List xs x] (.add xs x) nil) "extend" (fn [^List xs more] (.addAll xs (py-list (iterable more))) nil)
         "insert" (fn [^List xs i x] (.add xs (int (min (count xs) (if (neg? i) (max 0 (+ (count xs) i)) i))) x) nil)
         "pop" (fn ([^List xs] (when (.isEmpty xs) (fail "IndexError" "pop from empty list")) (.remove xs (int (dec (count xs))))) ([^List xs i] (.remove xs (int (place xs i "pop")))))
         "remove" (fn [^List xs x] (if-let [i (first (keep-indexed #(when (equal? x %2) %1) xs))] (.remove xs (int i)) (fail "ValueError" "list.remove(x): x not in list")) nil)
         "index" (fn [xs x] (or (first (keep-indexed #(when (equal? x %2) %1) xs)) (fail "ValueError" (py-repr x) " is not in list")))
         "count" (fn [xs x] (count (filter #(equal? x %) xs))) "reverse" (fn [^List xs] (java.util.Collections/reverse xs) nil) "copy" py-list "clear" (fn [^List xs] (.clear xs) nil)
         "sort" (with-meta (fn [^List xs named] (let [found (sorted xs named)] (.clear xs) (.addAll xs found) nil)) {:named true})}
   Map {"get" (fn ([^Map m k] (.get m k)) ([^Map m k default] (.getOrDefault m k default))) "keys" #(py-list (iterable %)) "values" (fn [^Map m] (py-list (.values m))) "items" (fn [m] (py-list (map (fn [[k v]] [k v]) m)))
        "pop" (fn ([^Map m k] (let [found (item m k)] (.remove m k) found)) ([^Map m k default] (if (.containsKey m k) (.remove m k) default)))
        "setdefault" (fn [^Map m k default] (when-not (.containsKey m k) (.put m k default)) (.get m k)) "update" (fn [^Map m ^Map more] (.putAll m more) nil) "copy" (fn [^Map m] (LinkedHashMap. m)) "clear" (fn [^Map m] (.clear m) nil)}
   Set {"add" (fn [^Set s x] (.add s (hashable x)) nil) "discard" (fn [^Set s x] (.remove s x) nil) "remove" (fn [^Set s x] (when-not (.remove s x) (throw-instance (exception (exceptions "KeyError") [x]))) nil)
        "union" (binary "|") "intersection" (binary "&") "difference" (binary "-")}})

(defn- of-builtin
  "A Clojure function as one of Python."
  [name f & [self]]
  (Function. name (fn [args named]
                    (let [args (if self (cons self args) args)]
                      (try (whole (if (:named (meta f)) (apply f (concat args [named])) (apply f args)))
                           (catch clojure.lang.ArityException _ (fail "TypeError" name "() takes other arguments"))
                           (catch RuntimeException e
                             (if (ex-data e) (throw e) (fail "TypeError" name "() does not take '" (str/join "', '" (map type-name args)) "'"))))))))

(defn attribute [x name]
  (let [none #(fail "AttributeError" "'" (type-name x) "' object has no attribute '" name "'")
        found-in (fn [classes self]
                   (let [found (some (fn [^PyClass c] (when (.containsKey ^HashMap (.-members c) name) [(.get ^HashMap (.-members c) name)])) classes) [value] found]
                     (cond (nil? found) missing (instance? Property value) (call (.-function ^Property value) [self])
                           (instance? StaticMethod value) (.-function ^StaticMethod value) (instance? Function value) (bound value self) :else value)))
        value (cond
                (instance? Instance x) (let [own (.getOrDefault ^HashMap (.-members ^Instance x) name missing)]
                                         (cond (not (identical? missing own)) own (= "__class__" name) (.-cls ^Instance x)
                                               :else (found-in (ancestors-of (.-cls ^Instance x)) x)))
                (instance? Super x) (let [self (.-self ^Super x) found (found-in (rest (drop-while #(not (identical? % (.-cls ^Super x))) (ancestors-of (.-cls ^Instance self)))) self)]
                                      (if (and (identical? missing found) (= "__init__" name))
                                        (Function. name (fn [args _] (when (is-a? (exceptions "Exception") self) (.put ^HashMap (.-members ^Instance self) "args" (vec args))) nil))
                                        found))
                (instance? PyClass x) (if (= "__name__" name) (.-name ^PyClass x)
                                          (let [found (member x name)] (if (instance? StaticMethod found) (.-function ^StaticMethod found) found)))
                (and (instance? Function x) (= "__name__" name)) (.-name ^Function x)
                :else (if-let [f (some (fn [[type table]] (when (and (instance? type x) (not (and (vector? x) (not (#{"count" "index"} name))))) (table name))) builtin-methods)]
                        (of-builtin name f x) missing))]
    (if (identical? missing value) (none) value)))

(defn- to-int [x & [base]]
  (cond (string? x) (or (some-> (re-matches #"\s*([+-]?\w+)\s*" (str/replace x "_" "")) second (#(try (whole (bigint (BigInteger. ^String % (int (or base 10))))) (catch NumberFormatException _ nil))))
                        (fail "ValueError" "invalid literal for int() with base " (or base 10) ": " (py-repr x)))
        (float? x) (whole (bigint (bigdec (if (neg? x) (Math/ceil x) (Math/floor x))))) (number x) (number x)
        :else (fail "TypeError" "int() argument must be a string or a number, not '" (type-name x) "'")))

(defn- best [operator]
  (with-meta (fn [& args]
               (let [named (last args) args (butlast args) xs (seq (if (next args) args (iterable (first args)))) key (if-let [key (get named "key")] #(call key [%]) identity)]
                 (cond xs (reduce (fn [a b] (if ((if (= "<" operator) neg? pos?) (order operator (key b) (key a))) b a)) xs)
                       (contains? named "default") (get named "default") :else (fail "ValueError" "iterable argument is empty"))))
    {:named true}))

(def ^:private builtins
  (merge
   exceptions
   {"object" object}
   (into {} (for [[name f]
                  {"print" (with-meta (fn [& args]
                                        (let [named (last args) text (str (str/join (get named "sep" " ") (map py-str (butlast args))) (get named "end" "\n")) ^StringBuilder out *out-buffer*]
                                          (when (< 1000000 (+ (.length out) (count text))) (throw (ex-info "Too much output" {:type ::limit})))
                                          (.append out text) nil)) {:named true})
                   "len" #(cond (special % "__len__") (call (special % "__len__") [%]) (or (string? %) (instance? Collection %) (instance? Map %)) (count %) :else (fail "TypeError" "object of type '" (type-name %) "' has no len()"))
                   "range" range "str" (fn ([] "") ([x] (py-str x))) "repr" py-repr "int" (fn ([] 0) ([x] (to-int x)) ([x base] (to-int x base)))
                   "float" #(if (string? %) (or (parse-double (str/trim %)) (fail "ValueError" "could not convert string to float: " (py-repr %))) (double (number %)))
                   "bool" truthy? "list" (fn ([] (ArrayList.)) ([xs] (py-list (iterable xs)))) "tuple" (fn ([] []) ([xs] (vec (iterable xs))))
                   "set" (fn ([] (LinkedHashSet.)) ([xs] (LinkedHashSet. ^Collection (py-list (map hashable (iterable xs))))))
                   "dict" (with-meta (fn [& args] (let [more (last args) [xs] (butlast args)] (doto (py-dict (if (instance? Map xs) xs (map iterable xs))) (.putAll (or more {}))))) {:named true})
                   "sum" (fn ([xs] (reduce (binary "+") 0 (iterable xs))) ([xs start] (reduce (binary "+") start (iterable xs))))
                   "min" (best "<") "max" (best ">") "abs" #(abs (number %)) "sorted" (with-meta (fn [xs named] (sorted xs named)) {:named true}) "reversed" #(reverse (iterable %))
                   "enumerate" (fn ([xs] (map-indexed vector (iterable xs))) ([xs start] (map-indexed #(vector (+ start %1) %2) (iterable xs)))) "zip" (fn [& xss] (apply map vector (map iterable xss)))
                   "map" (fn [f & xss] (apply map (fn [& args] (call f args)) (map iterable xss))) "filter" (fn [f xs] (filter #(truthy? (if f (call f [%]) %)) (iterable xs)))
                   "any" #(boolean (some truthy? (iterable %))) "all" #(every? truthy? (iterable %)) "round" (fn ([x] (whole (bigint (.setScale (bigdec x) 0 java.math.RoundingMode/HALF_EVEN)))) ([x n] (.doubleValue (.setScale (BigDecimal. (double x)) (int n) java.math.RoundingMode/HALF_EVEN))))
                   "divmod" (fn [a b] [((binary "//") a b) ((binary "%") a b)]) "pow" (binary "**") "chr" #(String. (Character/toChars %)) "ord" #(.codePointAt ^String % 0) "hash" hash "id" #(System/identityHashCode %)
                   "type" #(if (instance? Instance %) (.-cls ^Instance %) (class-named (type-name %)))
                   "isinstance" (fn [x cls] (boolean (some #(if (instance? PyClass %) (is-a? % x) (or (= (.-name ^Function %) (type-name x)) (and (= "int" (.-name ^Function %)) (boolean? x)))) (if (vector? cls) cls [cls]))))
                   "issubclass" (fn [a b] (boolean (some #(identical? b %) (ancestors-of a)))) "callable" #(or (instance? Function %) (instance? PyClass %) (some? (special % "__call__")))
                   "getattr" (fn ([x name] (attribute x name)) ([x name default] (try (attribute x name) (catch clojure.lang.ExceptionInfo e (if (is-a? (exceptions "AttributeError") (:value (ex-data e))) default (throw e))))))
                   "hasattr" (fn [x name] (try (attribute x name) true (catch clojure.lang.ExceptionInfo e (if (is-a? (exceptions "AttributeError") (:value (ex-data e))) false (throw e)))))
                   "setattr" (fn [^Instance x name value] (.put ^HashMap (.-members x) name value) nil)
                   "property" #(Property. %) "staticmethod" #(StaticMethod. %)}]
              [name (of-builtin name f)]))))

;; ---------------------------------------------------------------------------
;; Names

(defn- lookup [^Scope scope name]
  (loop [^Scope scope scope]
    (if (nil? scope)
      (let [found (get builtins name missing)] (if (identical? missing found) (fail "NameError" "name '" name "' is not defined") found))
      (let [found (.getOrDefault ^HashMap (.-names scope) name missing)]
        (cond (not (identical? missing found)) found
              (and (.-locals scope) (contains? (.-locals scope) name))
              (fail "UnboundLocalError" "cannot access local variable '" name "' where it is not associated with a value")
              :else (recur (.-parent scope)))))))

(defn- for-functions
  "The scope that functions in it see: not the names of a class."
  [^Scope scope] (if (= :class (.-function? scope)) (.-parent scope) scope))

(defn- targets [node]
  (case (:type node) "identifier" [(text node)] ("pattern_list" "tuple_pattern" "list_pattern" "list_splat_pattern") (mapcat targets (:children node)) nil))

(defn- assigned
  "The names that belong to a function as something in it assigns them."
  [nodes]
  (let [found (mapcat (fn walk [node]
                        (case (:type node)
                          ("lambda" "list_comprehension" "set_comprehension" "dictionary_comprehension" "generator_expression") nil
                          ("function_definition" "class_definition") [(text (field node "name"))]
                          ("assignment" "augmented_assignment" "for_statement") (concat (targets (field node "left")) (mapcat walk (:children node)))
                          "named_expression" (cons (text (field node "name")) (mapcat walk (:children node)))
                          "as_pattern" (map text (:children (field node "alias")))
                          "import_statement" (map #(text (or (field % "alias") %)) (:children node))
                          ("global_statement" "nonlocal_statement") (map #(vector (text %)) (:children node))
                          (mapcat walk (:children node))))
                      nodes)]
    (reduce disj (set (filter string? found)) (map first (filter vector? found)))))

;; ---------------------------------------------------------------------------
;; Expressions: a function of the scope for each node

(declare expr statement block)
(def ^:dynamic ^:private *names-elsewhere* {})
(def ^:dynamic ^:private *self* nil)
(def ^:dynamic ^:private *modules* {})

(defn- not-supported [node]
  (throw (ex-info (str "Not supported: " (str/replace (:type node) "_" " ")) {:type ::syntax :at (:from node)})))

(defn- target
  "A function of the scope and a value, that assigns it."
  [node]
  (case (:type node)
    "identifier" (let [name (text node)]
                   (if-let [where (*names-elsewhere* name)]
                     (fn [scope value] (.put ^HashMap (.-names ^Scope (where scope)) name value))
                     (fn [scope value] (.put ^HashMap (.-names ^Scope scope) name value))))
    "attribute" (let [object (expr (field node "object")) name (text (field node "attribute"))]
                  (fn [scope value]
                    (let [x (object scope)]
                      (.put ^HashMap (cond (instance? Instance x) (.-members ^Instance x) (instance? PyClass x) (.-members ^PyClass x)
                                           :else (fail "AttributeError" "'" (type-name x) "' object has no attribute '" name "'")) name value))))
    "subscript" (let [object (expr (field node "value")) i (expr (field node "subscript"))]
                  (fn [scope value] (set-item (object scope) (i scope) value)))
    ("pattern_list" "tuple_pattern" "list_pattern" "tuple" "list" "expression_list")
    (let [parts (:children node) splat (first (keep-indexed #(when (type? %2 "list_splat_pattern") %1) parts)) size (count parts)
          assign (mapv #(target (if (type? % "list_splat_pattern") (first (:children %)) %)) parts)]
      (fn [scope value]
        (let [xs (vec (if (instance? Collection value) value (take (inc size) (iterable value)))) n (count xs)
              xs (cond (and (nil? splat) (= n size)) xs
                       (and splat (<= (dec size) n)) (let [after (- n (- size splat 1))] (-> (subvec xs 0 splat) (conj (py-list (subvec xs splat after))) (into (subvec xs after))))
                       (or splat (< n size)) (fail "ValueError" "not enough values to unpack (expected " (when splat "at least ") (if splat (dec size) size) ", got " n ")")
                       :else (fail "ValueError" "too many values to unpack (expected " size ")"))]
          (run! (fn [i] ((assign i) scope (xs i))) (range size)))))
    (not-supported node)))

(defn- escaped [text]
  (case (.charAt ^String text 1)
    \n "\n" \t "\t" \r "\r" \0 "\u0000" \\ "\\" \' "'" \" "\"" \newline ""
    (\x \u \U) (String. (Character/toChars (Integer/parseInt (subs text 2) 16))) text))

(defn- string-parts
  "Text and functions, of a string or f-string."
  [node]
  (let [raw? (re-find #"(?i)^\w*r" (text (first (:children node))))]
    (mapcat (fn [{:keys [from to children] :as part}]
              (case (:type part)
                ("string_start" "string_end") nil
                "string_content" (if (or raw? (empty? children)) [(text part)]
                                     (let [ends (concat (map :from children) [to]) starts (cons from (map :to children))]
                                       (interleave (map #(subs syntax/*text* %1 %2) starts ends)
                                                   (concat (map #(let [t (text %)] (if (str/starts-with? t "\\") (escaped t) (subs t 0 1))) children) [""]))))
                "interpolation" (let [value (expr (field part "expression")) conversion (some-> (field part "type_conversion") text)
                                      spec (some-> (field part "format_specifier"))
                                      prefix (when (re-find #"=\s*(?:[!:}]|$)" (subs syntax/*text* (:to (field part "expression")) to)) (str (text (field part "expression")) "="))
                                      convert (if (or (= "!r" conversion) (and prefix (nil? spec) (nil? conversion))) py-repr identity)
                                      pieces (when spec (let [inner (filter #(type? % "interpolation" "format_expression") (:children spec))]
                                                          (concat (map (fn [from n] [(subs syntax/*text* from (:from n)) (expr (or (field n "expression") (first (:children n))))]) (cons (inc (long (:from spec))) (map :to inner)) inner)
                                                                  [[(subs syntax/*text* (if (seq inner) (:to (last inner)) (inc (long (:from spec)))) (:to spec))]])))]
                                  [(fn [scope] (str prefix (formatted (convert (value scope)) (str/join (map (fn [[t f]] (str t (when f (py-str (f scope))))) pieces)))))])
                (not-supported part)))
            (:children node))))

(defn- string-of [parts]
  (let [parts (remove #(= "" %) parts)]
    (if (every? string? parts) (constantly (str/join parts))
        (fn [scope] (let [out (StringBuilder.)] (run! #(.append out ^String (if (string? %) % (% scope))) parts) (str out))))))

(defn- arguments
  "A function that returns the positional arguments and those with names."
  [node]
  (if (type? node "generator_expression")
    (let [f (expr node)] (fn [scope] [[(f scope)] nil]))
    (let [parts (vec (for [arg (:children node)]
                       (case (:type arg)
                         "keyword_argument" [:named (text (field arg "name")) (expr (field arg "value"))]
                         "list_splat" [:splat nil (expr (first (:children arg)))] "dictionary_splat" [:names nil (expr (first (:children arg)))]
                         [:one nil (expr arg)])))]
      (if (every? #(= :one (first %)) parts)
        (let [parts (mapv peek parts)] (fn [scope] [(mapv #(% scope) parts) nil]))
        (fn [scope] (reduce (fn [[args named] [kind name f]]
                              (let [value (f scope)]
                                (case kind :one [(conj args value) named] :splat [(into args (iterable value)) named]
                                      :named [args (assoc named name value)] :names [args (into (or named {}) value)])))
                            [[] nil] parts))))))

(defn- function
  "A function of the scope that makes one of Python."
  [name params body]
  (let [name* name
        params (vec (for [p (some-> params :children)]
                      (case (:type p)
                        "identifier" {:name (text p)}
                        ("default_parameter" "typed_default_parameter") {:name (text (field p "name")) :default (expr (field p "value"))}
                        "typed_parameter" (let [inner (first (:children p))] (assoc (if (type? inner "identifier") {:name (text inner)} {:name (text (first (:children inner)))}) :kind (case (:type inner) "list_splat_pattern" :rest "dictionary_splat_pattern" :names nil)))
                        "list_splat_pattern" {:name (text (first (:children p))) :kind :rest} "dictionary_splat_pattern" {:name (text (first (:children p))) :kind :names}
                        "keyword_separator" {:kind :rest} "positional_separator" {:kind :nothing}
                        (not-supported p))))
        params (filterv #(not= :nothing (:kind %)) params)
        [positional named-only] (split-with (comp nil? :kind) params)
        others (into {} (keep (fn [{:keys [kind name]}] (when kind [kind name]))) params) splat? (contains? others :rest)
        named-only (remove :kind named-only) positional (vec positional) size (count positional)
        parts (if (map? body) [body] body)
        locals (into (assigned parts) (keep :name) params)
        elsewhere (into {} (mapcat (fn walk [node]
                                     (case (:type node) ("function_definition" "class_definition" "lambda") nil
                                           "global_statement" (for [n (:children node)] [(text n) (fn [scope] (loop [^Scope s scope] (if-let [parent (.-parent s)] (recur parent) s)))])
                                           "nonlocal_statement" (for [n (:children node) :let [name (text n)]]
                                                                  [name (fn [scope] (loop [^Scope s (.-parent ^Scope scope)] (cond (nil? s) (fail "NameError" "no binding for nonlocal '" name "' found") (.containsKey ^HashMap (.-names s) name) s :else (recur (.-parent s)))))])
                                           (mapcat walk (:children node)))) parts))
        run (binding [*names-elsewhere* elsewhere *self* (:name (first positional))]
              (if (map? body) (let [value (expr body)] (fn [scope] (Return. (value scope)))) (block body)))]
    (fn [defined-in]
      (let [parent (for-functions defined-in) defaults (into {} (keep (fn [{:keys [name default]}] (when default [name (default defined-in)]))) params)]
        (Function. name
                   (fn [args named]
                     (let [names (HashMap.) args (if (vector? args) args (vec args)) given (count args)
                           absent (fn [name] (cond (contains? named name) (get named name) (contains? defaults name) (get defaults name)
                                                   :else (fail "TypeError" name* "() missing a required argument: '" name "'")))]
                       (dotimes [i size] (let [name (:name (positional i))] (.put names name (if (< i given) (args i) (absent name)))))
                       (doseq [{:keys [name]} named-only] (.put names name (absent name)))
                       (if (< size given)
                         (if-let [rest-name (:rest others)] (.put names rest-name (subvec args size)) (fail "TypeError" name* "() takes " size " positional arguments but " given " were given"))
                         (when (:rest others) (.put names (:rest others) [])))
                       (when named
                         (let [known (into #{} (map :name) (concat positional named-only)) more (remove (comp known key) named)]
                           (if (:names others) (.put names (:names others) (py-dict more))
                               (when (seq more) (fail "TypeError" name* "() got an unexpected keyword argument '" (key (first more)) "'")))
                           (doseq [{:keys [name]} (take given positional) :when (contains? named name)] (fail "TypeError" name* "() got multiple values for argument '" name "'"))))
                       (when (and (nil? named) (:names others)) (.put names (:names others) (LinkedHashMap.)))
                       (let [result (run (Scope. names parent true locals))]
                         (when (instance? Return result) (.-value ^Return result))))))))))

(defn- comprehension
  "Adds what `value` returns, of each round, with `add`."
  [node value]
  (let [clauses (vec (for [clause (:children node) :when (type? clause "for_in_clause" "if_clause")]
                       (if (type? clause "if_clause") [:if (expr (first (:children clause)))]
                           [:for (target (field clause "left")) (expr (field clause "right"))])))]
    ;; The first `for` is of the scope around it, the rest of its own.
    (fn [scope add]
      (let [inner (Scope. (HashMap.) (for-functions scope) true nil)]
        ((fn go [i]
           (if (= i (count clauses)) (add (value inner))
               (let [[kind a b] (clauses i)]
                 (if (= kind :if) (when (truthy? (a inner)) (go (inc i)))
                     (run! (fn [x] (step!) (a inner x) (go (inc i))) (iterable (b (if (zero? i) scope inner))))))))
         0)
        nil))))

(defn- operator-between [a b] (str/replace (str/trim (str/replace (between a b) #"[()]" "")) #"\s+" " "))

(defn- expr [node]
  (let [children (:children node) [a b c] children]
    (case (:type node)
      "identifier" (let [name (text node)] (fn [scope] (lookup scope name)))
      "integer" (let [t (str/lower-case (str/replace (text node) "_" "")) [_ base digits] (re-matches #"0([xob])(.*)" t)
                      value (whole (bigint (BigInteger. ^String (or digits t) (case base "x" 16 "o" 8 "b" 2 10))))] (constantly value))
      "float" (constantly (parse-double (str/replace (text node) "_" "")))
      "true" (constantly true) "false" (constantly false) "none" (constantly nil)
      "string" (string-of (string-parts node))
      "concatenated_string" (string-of (mapcat string-parts children))
      "parenthesized_expression" (expr a)
      "expression_list" (let [fs (mapv expr children)] (fn [scope] (mapv #(% scope) fs)))
      ("tuple" "list" "set")
      (let [fs (mapv #(if (type? % "list_splat") [true (expr (first (:children %)))] [false (expr %)]) children)
            all (fn [scope] (reduce (fn [found [splat? f]] (if splat? (into found (iterable (f scope))) (conj found (f scope)))) [] fs))]
        (case (:type node) "tuple" all "list" #(py-list (all %)) "set" #(LinkedHashSet. ^Collection (map hashable (all %)))))
      "dictionary" (let [pairs (vec (for [p children] (if (type? p "pair") [(expr (field p "key")) (expr (field p "value"))] [nil (expr (first (:children p)))])))]
                     (fn [scope] (let [found (LinkedHashMap.)]
                                   (run! (fn [[k v]] (if k (.put found (hashable (k scope)) (v scope)) (.putAll found ^Map (v scope)))) pairs) found)))
      "binary_operator" (let [x (field node "left") y (field node "right") f (binary (operator-between x y)) x (expr x) y (expr y)] (fn [scope] (f (x scope) (y scope))))
      "unary_operator" (let [f (expr a)] (case (subs (text node) 0 1)
                                           "-" (fn [scope] (let [x (f scope)] (cond (number x) (if (float? x) (* -1.0 x) (whole (-' (number x)))) (special x "__neg__") (call (special x "__neg__") [x]) :else (fail "TypeError" "bad operand type for unary -: '" (type-name x) "'"))))
                                           "+" f "~" (fn [scope] (bit-not (f scope)))))
      "not_operator" (let [f (expr a)] (fn [scope] (not (truthy? (f scope)))))
      "boolean_operator" (let [x (field node "left") y (field node "right") and? (= "and" (operator-between x y)) x (expr x) y (expr y)]
                           (fn [scope] (let [value (x scope)] (if (= and? (truthy? value)) (y scope) value))))
      "comparison_operator" (let [first* (expr a) more (mapv (fn [p q] [(comparison (operator-between p q)) (expr q)]) children (rest children))]
                              (fn [scope] (loop [x (first* scope) more (seq more)]
                                            (if-let [[[test f] & more] more] (let [y (f scope)] (if (test x y) (if more (recur y more) true) false)) true))))
      "conditional_expression" (let [then (expr a) test (expr b) else (expr c)] (fn [scope] (if (truthy? (test scope)) (then scope) (else scope))))
      "named_expression" (let [assign (target (field node "name")) f (expr (field node "value"))] (fn [scope] (let [value (f scope)] (assign scope value) value)))
      "attribute" (let [object (expr (field node "object")) name (text (field node "attribute"))] (fn [scope] (attribute (object scope) name)))
      "subscript" (let [object (expr (field node "value")) i (field node "subscript")]
                    (if (type? i "slice")
                      ;; What is left out can only be told by the colons.
                      (let [parts (loop [at (:from i) nodes (:children i) parts [nil]]
                                    (if-let [n (first nodes)]
                                      (recur (:to n) (rest nodes) (conj (pop (into parts (repeat (count (filter #{\:} (subs syntax/*text* at (:from n)))) nil))) (expr n)))
                                      (into parts (repeat (count (filter #{\:} (subs syntax/*text* at (:to i)))) nil))))]
                        (fn [scope] (let [[from to by] (map #(when % (% scope)) parts) x (object scope)]
                                      (if (or (string? x) (instance? List x)) (slice x from to by) (fail "TypeError" "'" (type-name x) "' object is not subscriptable")))))
                      (let [is (fields node "subscript") i (if (next is) (let [fs (mapv expr is)] (fn [scope] (mapv #(% scope) fs))) (expr i))]
                        (fn [scope] (item (object scope) (i scope))))))
      "call" (let [f (field node "function") args (arguments (field node "arguments"))]
               (if (and (= "super" (text f)) (empty? (:children (field node "arguments"))))
                 (let [self *self*] (fn [scope] (Super. (lookup scope "__class__") (lookup scope self))))
                 (let [f (expr f)] (fn [scope] (let [callee (f scope) [args named] (args scope)] (call callee args named))))))
      "lambda" (function "<lambda>" (field node "parameters") (field node "body"))
      ("list_comprehension" "generator_expression") (let [run (comprehension node (expr (field node "body")))] (fn [scope] (let [found (ArrayList.)] (run scope #(.add found %)) found)))
      "set_comprehension" (let [run (comprehension node (expr (field node "body")))] (fn [scope] (let [found (LinkedHashSet.)] (run scope #(.add found (hashable %))) found)))
      "dictionary_comprehension" (let [body (field node "body") k (expr (field body "key")) v (expr (field body "value")) run (comprehension node (fn [scope] [(hashable (k scope)) (v scope)]))]
                                   (fn [scope] (let [found (LinkedHashMap.)] (run scope (fn [[k v]] (.put found k v))) found)))
      (not-supported node))))

;; ---------------------------------------------------------------------------
;; Statements: a function that returns nil, or :break, :continue or a Return

(defn- block [node]
  (let [statements (object-array (map statement (if (map? node) (:children node) node))) size (alength statements)]
    (fn [scope]
      (loop [i 0]
        (when (< i size)
          (let [result ((aget statements i) scope)]
            (if (nil? result) (recur (inc i)) result)))))))

(defn- effect [f] (fn [scope] (f scope) nil))

(defn- decorated [node f]
  (let [decorators (mapv #(expr (first (:children %))) (reverse (typed node "decorator")))]
    (fn [scope] (reduce (fn [value decorator] (call (decorator scope) [value])) (f scope) decorators))))

(defn- definition [node]
  (let [name (text (field node "name"))]
    (if (type? node "function_definition")
      (function name (field node "parameters") (:children (field node "body")))
      (let [bases (mapv expr (:children (field node "superclasses"))) run (binding [*names-elsewhere* {}] (block (field node "body")))]
        (fn [scope]
          (let [members (HashMap.) cell (HashMap.) cls (PyClass. name (or (seq (mapv #(% scope) bases)) [object]) members)]
            (.put cell "__class__" cls)
            (run (Scope. members (Scope. cell (for-functions scope) true nil) :class nil))
            cls))))))

(defn- plain-statement [node]
  (let [[a b] (:children node) f #(some-> (field node %) block)]
    (case (:type node)
      "expression_statement" (cond (type? a "assignment" "augmented_assignment") (statement a) (nil? b) (effect (expr a)) :else (effect (let [fs (mapv expr (:children node))] (fn [scope] (run! #(% scope) fs)))))
      "assignment" (if-let [right (field node "right")]
                     (let [chain (loop [right right found [(field node "left")]] (if (type? right "assignment") (recur (field right "right") (conj found (field right "left"))) [right found]))
                           value (expr (first chain)) assign (mapv target (second chain))]
                       (effect (fn [scope] (let [value (value scope)] (run! #(% scope value) assign)))))
                     (constantly nil))
      "augmented_assignment" (let [left (field node "left") right (field node "right") operator (str/replace (operator-between left right) #"=$" "") f (binary operator) read (expr left) value (expr right) write (target left)]
                               (effect (fn [scope] (let [x (read scope) y (value scope)]
                                                     ;; It changes a list, and makes no other.
                                                     (if (and (= "+" operator) (instance? List x) (not (vector? x)) (< (count x) 5000000)) (.addAll ^List x (py-list (iterable y))) (write scope (f x y)))))))
      "return_statement" (if a (let [f (expr a)] (fn [scope] (Return. (f scope)))) (constantly (Return. nil)))
      "pass_statement" (constantly nil) "break_statement" (constantly :break) "continue_statement" (constantly :continue)
      ("global_statement" "nonlocal_statement") (constantly nil)
      "if_statement" (let [branches (vec (for [n (cons node (fields node "alternative"))]
                                           (if (type? n "else_clause") [(constantly true) (block (field n "body"))] [(expr (field n "condition")) (block (field n "consequence"))])))]
                       (fn [scope] (when-let [[_ run] (first (drop-while (fn [[test]] (not (truthy? (test scope)))) (seq branches)))] (run scope))))
      ("while_statement" "for_statement")
      (let [body (f "body") else (some-> (field node "alternative") (field "body") block)
            while? (type? node "while_statement") test (when while? (expr (field node "condition")))
            assign (when-not while? (target (field node "left"))) xs (when-not while? (expr (field node "right")))]
        (fn [scope]
          (loop [left (when-not while? (seq (iterable (xs scope))))]
            (if (if while? (truthy? (test scope)) left)
              (do (step!)
                  (when-not while? (assign scope (first left)))
                  (let [result (body scope)]
                    (case result (nil :continue) (recur (when-not while? (next left))) :break nil result)))
              (when else (else scope))))))
      ("function_definition" "class_definition") (let [make (definition node) name (target (field node "name"))] (effect (fn [scope] (name scope (make scope)))))
      "decorated_definition" (let [inner (field node "definition") make (decorated node (definition inner)) name (target (field inner "name"))] (effect (fn [scope] (name scope (make scope)))))
      "raise_statement" (if a (let [f (expr a)] (fn [scope] (let [x (f scope)] (throw-instance (if (instance? PyClass x) (call x []) x)))))
                            (fn [scope] (throw-instance (lookup scope "__raised__"))))
      "assert_statement" (let [test (expr a) message (some-> b expr)] (effect (fn [scope] (when-not (truthy? (test scope)) (throw-instance (exception (exceptions "AssertionError") (when message [(message scope)])))))))
      "delete_statement" (let [things (mapv (fn [n] (if (type? n "subscript") (let [x (expr (field n "value")) i (expr (field n "subscript"))] (fn [scope] (call (attribute (x scope) "pop") [(i scope)])))
                                                        (if (type? n "identifier") (let [name (text n)] (fn [scope] (lookup scope name) (.remove ^HashMap (.-names ^Scope scope) name))) (not-supported node))))
                                            (if (type? a "expression_list") (:children a) [a]))]
                           (effect (fn [scope] (run! #(% scope) things))))
      "import_statement" (let [names (vec (for [n (:children node)] [(text (or (field n "name") n)) (target (or (field n "alias") (first (:children n)))) (text n)])) modules *modules*]
                           (effect (fn [scope] (doseq [[name assign] names] (assign scope (or (modules name) (fail "ImportError" "No module named '" name "'")))))))
      "try_statement"
      (let [body (f "body") else (some-> (first (typed node "else_clause")) (field "body") block) finally* (some-> (first (typed node "finally_clause")) :children last block)
            handlers (vec (for [clause (typed node "except_clause")
                                :let [parts (:children clause) as (first (typed clause "as_pattern")) kind (cond as (first (:children as)) (next parts) (first parts))]]
                            [(some-> kind expr) (some-> as (field "alias") :children first target) (block (last parts))]))
            guarded (fn [scope]
                      (let [result (try (body scope)
                                        (catch clojure.lang.ExceptionInfo e
                                          (let [{:keys [type value]} (ex-data e)
                                                handler (when (= ::raised type)
                                                          (some (fn [[kind assign run]] (when (or (nil? kind) (let [k (kind scope)] (some #(is-a? % value) (if (vector? k) k [k])))) [assign run])) handlers))]
                                            (if-let [[assign run] handler]
                                              (do (when assign (assign scope value)) (.put ^HashMap (.-names ^Scope scope) "__raised__" value) [(run scope)])
                                              (throw e)))))]
                        (cond (vector? result) (first result) (and (nil? result) else) (else scope) :else result)))]
        (if-not finally* guarded
                (fn [scope]
                  (let [[result e] (try [(guarded scope)] (catch clojure.lang.ExceptionInfo e (when (= ::limit (:type (ex-data e))) (throw e)) [nil e]))
                        instead (finally* scope)]
                    (cond (some? instead) instead e (throw e) :else result)))))
      (not-supported node))))

(defn- line-of [source at] (inc (count (filter #{\newline} (subs source 0 at)))))

(defn- statement [node]
  (let [source syntax/*text* run (plain-statement node)]
    (fn [scope]
      (try (run scope)
           (catch clojure.lang.ExceptionInfo e
             ;; Where it comes from is where it is seen first.
             (when-let [value (:value (ex-data e))] (.putIfAbsent ^HashMap (.-members ^Instance value) "__line__" (line-of source (:from node))))
             (throw e))))))

(defn module
  "A module to import of Clojure functions and values: `{\"sqrt\" #(Math/sqrt %)}`."
  [name members]
  (Instance. (class-named "module") (HashMap. ^Map (update-vals members #(if (fn? %) (of-builtin name %) %)))))

(defn run
  "Runs `source` and returns what it prints as `:out`, and as `:error` why it ended
  otherwise. `:modules` are what it can import, by name, see `module`. It is
  stopped after `:steps` calls and rounds of loops."
  ([source] (run source nil))
  ([source {:keys [modules steps]}]
   (binding [*out-buffer* (StringBuilder.) *steps* (long-array [(or steps 10000000)]) *modules* (or modules {}) syntax/*text* source]
     (let [without (fn without [node] (update node :children #(into [] (comp (remove (fn [n] (type? n "comment" "line_continuation"))) (map without)) %)))
           error (try
                   (let [root (without (tree-sitter/parse :python source))]
                     (if (:error? root) {:error "Syntax error"}
                         (do ((block root) (Scope. (doto (HashMap.) (.put "__name__" "__main__")) nil true nil)) nil)))
                   (catch clojure.lang.ExceptionInfo e
                     (let [{:keys [type value at]} (ex-data e)]
                       (case type
                         ::raised {:error (str (type-name value) (let [text (py-str value)] (when (seq text) (str ": " text)))) :line (.get ^HashMap (.-members ^Instance value) "__line__")}
                         ::syntax {:error (ex-message e) :line (when at (line-of source at))}
                         ::limit {:error (ex-message e)}
                         (throw e))))
                   (catch StackOverflowError _ {:error "Nested too deeply"}))]
       (merge {:out (str *out-buffer*)} error)))))

(defn -main [path & _]
  (let [{:keys [out error line]} (run (slurp path) {:modules {"math" (module "math" {"pi" Math/PI "sqrt" #(Math/sqrt (double %)) "floor" #(long (Math/floor (double %)))})}})]
    (print out) (flush)
    (when error (binding [*out* *err*] (println (str error (when line (str " (line " line ")")))))))
  (shutdown-agents))
