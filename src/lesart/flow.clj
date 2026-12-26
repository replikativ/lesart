(ns lesart.flow
  "Which values reach which places, and so which code calls which: rules for
  Datahike over the facts of `lesart.python.flow`.")

(def schema
  (into {} (concat
            (for [a [:new :assign :typed :instance :binds :self :base :star
                     :import :from-module :returns :calls :spread :spread-keywords :keywords :view :super-self :in
                     :load/base :load/field :from/module :from/name :super/class :super/field :decorated/node :decorated/by
                     :slot/of :slot/field :slot/node :store/base :store/field :store/node
                     :arg/site :arg/node :keyword/site :keyword/name :keyword/node
                     :param/of :param/node :param-name/of :param-name/name :param-name/node :rest/of :rest/node
                     :receives/node :receives/class :receives/function :prefix/node :prefix/base :prefix/of :calls-keyword :callee :parameter-of :gets :sets :falls-back :stores :creates :hashed/key :hashed/in :picks :partial :joins :raises :only :except :class-of :implements :type-alias :field/of :field/name :field/key
                     :label :derives :guards :equal :answers :cleans :sink/kind :sink/node :warn/of :warn/node]]
              [a {:db/valueType :db.type/ref :db/cardinality :db.cardinality/many}])
            {:name {:db/unique :db.unique/identity} :calls-argument {:db/cardinality :db.cardinality/many} :says {:db/cardinality :db.cardinality/many}})))

(def rules
  '[;; What is at a place: what it has by itself, and what others put there.
    [(at ?n ?o) (gives ?n ?o)]
    [(at ?n ?o) [?n :assign ?m] (at ?m ?o)]
    [(at ?p ?o) (receiver _ ?p ?o)]
    [(at ?p ?o) (given _ ?p ?a) (at ?a ?o)]
    [(at ?p ?v) [?s :spread ?n] (target ?s ?g) [?q :param/of ?g] [?q :param/node ?p] (at ?n ?v)]
    [(at ?p ?v) [?s :spread ?n] (target ?s ?g) [?q :rest/of ?g] [?q :rest/node ?p] (at ?n ?v)]
    [(at ?p ?v) [?s :spread-keywords ?n] (target ?s ?g) [?q :param-name/of ?g] [?q :param-name/name ?k] [?q :param-name/node ?p] (at ?n ?o) (has ?o ?k ?v)]
    [(at ?p ?i) [?r :receives/node ?p] [?r :receives/class ?c] [?r :receives/kind :instance] (extends ?d ?c) [?d :instance ?i]]
    [(at ?p ?d) [?r :receives/node ?p] [?r :receives/class ?c] [?r :receives/kind :class] (extends ?d ?c)]
    ;; A function that returns what it was given returns what this call gave.
    [(at ?s ?v) (target ?s ?g) (out ?g ?p) (given ?s ?p ?a) (at ?a ?v)]
    [(at ?s ?o) [?s :calls ?n] (receiver ?n ?p ?o) [?g :self ?p] (out ?g ?p)]

    [(gives ?n ?o) [?n :new ?o]]
    [(gives ?n ?o) [?n :typed ?c] (at ?c ?d) (extends ?e ?d) [?e :instance ?o]]
    [(gives ?n ?o) [?n :typed ?m] (type-at ?m ?t) (at ?t ?o)]
    [(gives ?n ?o) [?n :implements ?f] [?s :slot/field ?f] [?s :slot/of ?c] (extends ?d ?c) [?d :instance ?o]]
    [(type-at ?n ?t) [?n :type-alias ?t]]
    [(type-at ?n ?t) [?n :assign ?m] (type-at ?m ?t)]
    [(type-at ?n ?t) [?n :from/module ?m] [?n :from/name ?f] [?s :slot/of ?m] [?s :slot/field ?f] [?s :slot/node ?q] (type-at ?q ?t)]
    [(gives ?n ?o) [?n :import ?o] [?o :module true]]
    [(gives ?n ?o) [?n :import ?m] (not [?m :module true]) [?o :name "?"]]
    [(gives ?n ?o) [?n :from/module ?m] [?n :from/name ?f] (has ?m ?f ?o)]
    [(gives ?n ?o) [?n :from/module ?m] (not [?m :module true]) [?o :name "?"]]
    [(gives ?n ?v) [?n :load/base ?b] [?n :load/field ?f] (at ?b ?o) (has ?o ?f ?v)]
    [(gives ?n ?o) [?o :name "?"] [?n :load/base ?b] (at ?b ?o)]
    [(gives ?n ?o) [?o :name "?"] [?n :calls ?f] (at ?f ?o)]
    [(gives ?n ?v) [?n :decorated/node ?m] [?n :decorated/by ?f] [?u :name "?"] (at ?f ?u) (at ?m ?v)]
    [(gives ?n ?v) [?n :super/class ?c] [?n :super/field ?f] [?c :base ?b] (at ?b ?e) (supplies ?e ?f ?d) (holds ?d ?f ?x) (bound ?x ?v)]
    [(gives ?s ?i) (makes ?s ?c) [?c :instance ?i]]
    [(gives ?s ?v) (target ?s ?g) (out ?g ?n) (gives ?n ?v)]
    ;; What it returns can also be a parameter of a function around it.
    [(gives ?s ?v) (target ?s ?g) (out ?g ?p) [?p :parameter-of ?f] [?g :label ?l] (not [?f :label ?l]) (at ?p ?v)]
    [(gives ?n ?o) [?n :joins ?m] (at ?m ?o) [?o :container true]]
    ;; What is left of a variable after `isinstance`.
    [(gives ?t ?o) [?t :only ?x] (at ?x ?o) [?c :instance ?o] [?t :class-of ?k] (names ?k ?d) (is-a ?c ?d)]
    [(gives ?t ?o) [?t :only ?x] (at ?x ?o) [?t :class-of ?k] (not (names ?k _)) (not [?k :builtin true])]
    [(gives ?t ?o) [?t :only ?x] (at ?x ?o) [?t :class-of ?k] [?k :builtin true] (not [_ :instance ?o])]
    [(gives ?t ?o) [?t :only ?x] (at ?x ?o) [?t :class-of ?k] [?k :builtin true] [?c :instance ?o] (loose ?c)]
    [(gives ?t ?o) [?t :only _] [?o :name "?"]]
    [(gives ?t ?o) [?t :only _] [?t :class-of ?k] (names ?k ?d) [?d :instance ?o]]
    [(gives ?t ?o) [?t :except ?x] (at ?x ?o) (not-join [?t ?o] [?t :class-of ?k] (names ?k ?d) [?c :instance ?o] (is-a ?c ?d))]
    ;; Classes by what the source says, without a look at what is where.
    [(names ?p ?c) [?p :new ?c] [?c :class true]]
    [(names ?p ?m) [?p :new ?m] [?m :module true]]
    [(names ?p ?m) [?p :import ?m] [?m :module true]]
    [(names ?p ?c) [?p :assign ?q] (names ?q ?c)]
    [(names ?p ?c) [?p :from/module ?m] [?p :from/name ?f] [?s :slot/of ?m] [?s :slot/field ?f] [?s :slot/node ?q] (names ?q ?c)]
    [(names ?p ?c) [?p :load/base ?b] [?p :load/field ?f] (names ?b ?m) [?s :slot/of ?m] [?s :slot/field ?f] [?s :slot/node ?q] (names ?q ?c)]
    [(is-a ?c ?d) [?c :instance ?i] [?d :instance ?i]]
    [(is-a ?c ?d) [?c :base ?b] (names ?b ?e) (is-a ?e ?d)]
    [(loose ?c) [?c :base ?b] (not (names ?b _))]
    [(loose ?c) [?c :base ?b] (names ?b ?e) (loose ?e)]
    ;; getattr with a name of which only the start is known.
    [(gives ?n ?v) [?l :prefix/node ?n] [?l :prefix/base ?b] (at ?b ?o) [?l :prefix/of ?f] (has ?o ?f ?v)]

    ;; The places from which a function returns what is there.
    [(out ?g ?n) [?g :returns ?n]]
    [(out ?g ?m) (out ?g ?n) [?n :assign ?m]]
    [(out ?g ?a) (out ?g ?s) (target ?s ?h) (out ?h ?p) (given ?s ?p ?a)]

    ;; The object that a method is called on, for the parameter that gets it.
    [(receiver ?n ?p ?i) [?n :load/base ?b] [?n :load/field ?f] (at ?b ?i) [?c :instance ?i] (offers ?c ?f ?x)
     (not [?x :class-method true]) [?x :binds ?v] [?v :self ?p]]
    [(receiver ?n ?p ?c) [?n :load/base ?b] [?n :load/field ?f] (at ?b ?c) [?c :class true] (offers ?c ?f ?x)
     [?x :class-method true] [?x :binds ?v] [?v :self ?p]]
    [(receiver ?n ?p ?o) [?n :super/class ?c] [?n :super/field ?f] [?n :super-self ?s] [?c :base ?b] (at ?b ?e) (supplies ?e ?f ?d) (holds ?d ?f ?x) [?x :binds ?v] [?v :self ?p] (at ?s ?o)]
    [(receiver ?n ?p ?i) [_ :calls ?n] (at ?n ?i) [?c :instance ?i] [?f :name "__call__"] (offers ?c ?f ?x) [?x :binds ?v] [?v :self ?p]]
    [(receiver ?s ?p ?i) (makes ?s ?c) [?c :instance ?i] [?f :name "__init__"] (offers ?c ?f ?x) [?x :binds ?v] [?v :self ?p]]
    [(receiver ?n ?p ?i) [?l :prefix/node ?n] [?l :prefix/base ?b] (at ?b ?i) [?c :instance ?i] [?l :prefix/of ?f] (offers ?c ?f ?x) [?x :binds ?v] [?v :self ?p]]

    ;; The argument that a call gives a parameter.
    [(given ?s ?p ?n) [?a :arg/site ?s] [?a :arg/index ?i] [?a :arg/node ?n] (target ?s ?g) [?q :param/of ?g] [?q :param/index ?i] [?q :param/node ?p]]
    [(given ?s ?p ?n) [?a :arg/site ?s] [?a :arg/index ?i] [?a :arg/node ?n] (target ?s ?g) [?q :rest/of ?g] [?q :rest/index ?j] [(<= ?j ?i)] [?q :rest/node ?p]]
    [(given ?s ?p ?n) [?a :keyword/site ?s] [?a :keyword/name ?k] [?a :keyword/node ?n] (target ?s ?g)
     [?q :param-name/of ?g] [?q :param-name/name ?k] [?q :param-name/node ?p]]
    ;; Methods of lists and dicts.
    [(gives ?s ?v) (container-call ?s ?m ?o) [?m :gives true] (not [?s :picks]) (holds ?o ?k ?v) [?k :element true]]
    [(gives ?s ?v) (container-call ?s ?m ?o) [?m :gives true] [?s :picks ?k] (has ?o ?k ?v)]
    [(gives ?s ?v) (container-call ?s ?m _) [?m :gives true] [?a :arg/site ?s] [?a :arg/index 1] [?a :arg/node ?n] (at ?n ?v)]
    [(gives ?s ?o) (container-call ?s ?m ?o) [?m :itself true]]
    [(gives ?s ?v) (container-call ?s _ _) [?s :view ?v]]

    [(container-call ?s ?m ?o) [?s :calls ?n] [?n :load/field ?m] [?m :of-containers true] [?n :load/base ?b] (at ?b ?o) [?o :container true]]

    ;; What a call runs.
    [(target ?s ?g) [?s :calls ?n] (at ?n ?g) [?g :label]]
    [(target ?s ?g) (makes ?s ?c) [?f :name "__init__"] (offers ?c ?f ?x) [?x :binds ?g]]
    [(target ?s ?v) (makes ?s ?c) [?f :name "__new__"] (offers ?c ?f ?x) [?x :creates ?v]]
    [(receiver ?s ?p ?c) (makes ?s ?c) [?f :name "__new__"] (offers ?c ?f ?x) [?x :creates ?v] [?v :self ?p]]
    [(target ?s ?g) [?s :calls ?n] (at ?n ?i) [?c :instance ?i] [?f :name "__call__"] (offers ?c ?f ?x) [?x :binds ?g]]
    [(target ?s ?v) (makes ?s ?c) [?f :name "__post_init__"] (offers ?c ?f ?x) [?x :binds ?v]]
    [(receiver ?s ?p ?i) (makes ?s ?c) [?c :instance ?i] [?f :name "__post_init__"] (offers ?c ?f ?x) [?x :binds ?v] [?v :self ?p]]
    ;; What `functools.partial` made calls what it was made of.
    [(target ?s ?g) [?s :calls ?n] (at ?n ?o) [?o :partial ?t] (target ?t ?g)]
    ;; Text for a list or dict has text for all that is in it.
    [(target ?s ?v) [?s :calls ?n] [?n :load/field ?m] [?m :of-text true] [?n :load/base ?b] (at ?b ?o) [?o :container true]
     (holds ?o ?k ?i) [?k :name ?key] [?k :index true] [?c :instance ?i] [?f :name "__repr__"] (offers ?c ?f ?x) [?x :binds ?v]]
    ;; Functions that others call with what they get: `re.sub(p, f, text)`.
    [(target ?s ?g) [?s :calls ?n] [?u :name "?"] (at ?n ?u) [?s :callee ?m] [?m :calls-argument ?i]
     [?a :arg/site ?s] [?a :arg/index ?i] [?a :arg/node ?f] (at ?f ?g) [?g :label]]
    [(target ?s ?g) [?s :calls ?n] [?u :name "?"] (at ?n ?u) [?s :callee ?m] [?m :calls-keyword ?k]
     [?a :keyword/site ?s] [?a :keyword/name ?k] [?a :keyword/node ?f] (at ?f ?g) [?g :label]]
    [(makes ?s ?c) [?s :calls ?n] (at ?n ?c) [?c :class true]]
    [(makes ?s ?c) [?s :raises ?n] (at ?n ?c) [?c :class true]]

    ;; What an object has under a name.
    [(holds ?o ?f ?v) [?s :slot/of ?o] [?s :slot/field ?f] [?s :slot/node ?n] (at ?n ?v)]
    ;; `**options` has the arguments for which there is no parameter.
    [(holds ?o ?k ?v) [?a :keyword/site ?s] [?a :keyword/name ?k] [?a :keyword/node ?n] (target ?s ?g) [?g :keywords ?o] (not (has-parameter ?g ?k)) (at ?n ?v)]
    [(holds ?o ?k ?v) [?s :spread-keywords ?n] (target ?s ?g) [?g :keywords ?o] (at ?n ?x) [?x :container true] (holds ?x ?k ?v) [?k :element true] (not (has-parameter ?g ?k))]
    [(has-parameter ?g ?k) [?q :param-name/of ?g] [?q :param-name/name ?k]]
    ;; An `__init__` that Python writes for the fields of a class.
    [(holds ?i ?f ?v) (makes ?s ?c) [?c :instance ?i] (extends ?c ?d) [?q :field/of ?d] [?q :field/name ?f] [?q :field/index ?j]
     [?a :arg/site ?s] [?a :arg/index ?j] [?a :arg/node ?n] (at ?n ?v)]
    [(holds ?i ?f ?v) (makes ?s ?c) [?c :instance ?i] (extends ?c ?d) [?q :field/of ?d] [?q :field/name ?f] [?q :field/key ?k]
     [?a :keyword/site ?s] [?a :keyword/name ?k] [?a :keyword/node ?n] (at ?n ?v)]
    [(holds ?o ?f ?v) [?s :store/base ?b] [?s :store/field ?f] [?s :store/node ?n] (at ?b ?o) (not [?o :unknown true]) (at ?n ?v)]
    [(holds ?o ?f ?v) (container-call ?s ?m ?o) [?m :adds ?i] [?a :arg/site ?s] [?a :arg/index ?i] [?a :arg/node ?n] (at ?n ?v) [?f :name "[]"]]
    [(holds ?o ?f ?v) (container-call ?s ?m ?o) [?m :adds-all true] [?a :arg/site ?s] [?a :arg/node ?n] (at ?n ?x) [?x :container true]
     (holds ?x ?k ?v) [?k :element true] [?f :name "[]"]]

    [(has ?o ?f ?v) (holds ?o ?f ?v) (not [?o :class true])]
    [(has ?m ?f ?v) [?m :star ?x] (has ?x ?f ?v)]
    [(has ?c ?f ?v) [?c :class true] (offers ?c ?f ?v) (not [?v :class-method true]) (not [?v :property true])]
    [(has ?c ?f ?v) [?c :class true] (offers ?c ?f ?x) [?x :class-method true] [?x :binds ?v]]
    [(has ?i ?f ?c) [?c :instance ?i] [?f :name "__class__"]]
    [(has ?i ?f ?v) [?c :instance ?i] (offers ?c ?f ?x) (bound ?x ?v)]
    [(has ?o ?f ?v) [?o :container true] [?f :key true] [?e :name "[]"] (holds ?o ?e ?v)]
    [(has ?o ?f ?v) [?o :container true] [?f :name "[]"] (holds ?o ?k ?v) [?k :element true]]
    [(has ?o ?f ?v) [?o :container true] (not [?o :mapping true]) [?f :name "[*]"] (holds ?o ?k ?v) [?k :element true]]
    [(has ?o ?f ?v) [?o :mapping true] [?f :name "[*]"] [?k :name "[key]"] (holds ?o ?k ?v)]

    ;; What a function in a class is for an instance. Properties and other
    ;; descriptors are not there themselves, a function is called for them.
    [(bound ?x ?v) [?x :binds ?v] (not [?x :property true])]
    [(bound ?x ?v) (at _ ?x) (not [?x :binds]) (not [?x :gets]) [?x :name ?n] [?v :name ?n]
     (not-join [?x] [?e :instance ?x] [?s :slot/of ?e] [?s :slot/field ?f] [?f :name "__get__"])]

    ;; What Python calls to read `n`.
    [(read ?n ?c ?f ?i) [?n :load/base ?b] [?n :load/field ?f] (at ?b ?i) [?c :instance ?i]]
    [(target ?n ?v) (read ?n ?c ?f _) (offers ?c ?f ?x) [?x :property true] [?x :binds ?v]]
    [(target ?n ?v) [?n :super/class ?c] [?n :super/field ?f] [?c :base ?b] (at ?b ?e) (supplies ?e ?f ?d) (holds ?d ?f ?x) [?x :property true] [?x :binds ?v]]
    [(target ?n ?g) (read ?n ?c ?f _) (offers ?c ?f ?x) [?x :gets ?m] (at ?m ?g) [?g :label]]
    [(receiver ?n ?p ?i) (read ?n ?c ?f ?i) (offers ?c ?f ?x) [?x :gets ?m] (at ?m ?g) [?q :param/of ?g] [?q :param/index 0] [?q :param/node ?p]]
    [(read-by ?n ?v) (read ?n ?c ?f _) [?m :name "__get__"] (descriptor ?c ?f ?m _ ?v)]
    ;; All objects of a class like `cached_property` share the code of its
    ;; `__get__`. What it is for one of them is in the function that it decorates.
    [(gives ?n ?v) (read ?n ?c ?f _) [?m :name "__get__"] (descriptor ?c ?f ?m _ _) (supplies ?c ?f ?d) [?s :slot/of ?d] [?s :slot/field ?f] [?s :slot/node ?y]
     [?y :assign ?t] [?t :decorated/node ?w] [?w :new ?g] [?g :returns ?r] (at ?r ?v)]
    [(receiver ?n ?p ?x) (read ?n ?c ?f _) [?m :name "__get__"] (descriptor ?c ?f ?m ?x ?v) [?v :self ?p]]
    [(receiver ?n ?p ?i) (read ?n ?c ?f ?i) [?m :name "__get__"] (descriptor ?c ?f ?m _ ?v) [?q :param/of ?v] [?q :param/index 0] [?q :param/node ?p]]
    [(receiver ?n ?p ?c) (read ?n ?c ?f _) [?m :name "__get__"] (descriptor ?c ?f ?m _ ?v) [?q :param/of ?v] [?q :param/index 1] [?q :param/node ?p]]
    [(target ?n ?v) [?m :name "__getattr__"] (offers ?c ?m ?x) [?x :binds ?v] (read ?n ?c ?f _) (not [?f :special true]) (plain ?c ?f)]
    [(receiver ?n ?p ?i) [?m :name "__getattr__"] (offers ?c ?m ?x) [?x :binds ?v] [?v :self ?p] (read ?n ?c ?f ?i) (not [?f :special true]) (plain ?c ?f)]
    [(descriptor ?c ?f ?m ?x ?v) [?s :slot/field ?m] [?s :slot/of ?d] (extends ?e ?d) [?e :instance ?x] (offers ?c ?f ?x) (offers ?e ?m ?h) [?h :binds ?v]]

    ;; What Python calls to write.
    [(written ?s ?c ?f ?i) [?s :store/base ?b] [?s :store/field ?f] (at ?b ?i) [?c :instance ?i]]
    [(takes ?s ?v) (written ?s ?c ?f _) (offers ?c ?f ?x) [?x :setter true] [?x :binds ?v]]
    [(receiver ?s ?p ?i) (written ?s ?c ?f ?i) (offers ?c ?f ?x) [?x :setter true] [?x :binds ?v] [?v :self ?p]]
    [(takes-second ?s ?g) (written ?s ?c ?f _) (offers ?c ?f ?x) [?x :sets ?m] (at ?m ?g) [?g :label]]
    [(receiver ?s ?p ?i) (written ?s ?c ?f ?i) (offers ?c ?f ?x) [?x :sets ?m] (at ?m ?g) [?q :param/of ?g] [?q :param/index 0] [?q :param/node ?p]]
    [(takes-second ?s ?v) (written ?s ?c ?f _) [?m :name "__set__"] (descriptor ?c ?f ?m _ ?v)]
    [(receiver ?s ?p ?x) (written ?s ?c ?f _) [?m :name "__set__"] (descriptor ?c ?f ?m ?x ?v) [?v :self ?p]]
    [(receiver ?s ?p ?i) (written ?s ?c ?f ?i) [?m :name "__set__"] (descriptor ?c ?f ?m _ ?v) [?q :param/of ?v] [?q :param/index 0] [?q :param/node ?p]]
    [(takes-second ?s ?v) (written ?s ?c ?f _) (not [?f :index true]) [?m :name "__setattr__"] (offers ?c ?m ?x) [?x :binds ?v]]
    [(receiver ?s ?p ?i) (written ?s ?c ?f ?i) (not [?f :index true]) [?m :name "__setattr__"] (offers ?c ?m ?x) [?x :binds ?v] [?v :self ?p]]
    [(target ?s ?g) (takes ?s ?g)]
    [(target ?s ?g) (takes-second ?s ?g)]
    [(given ?s ?p ?n) (takes ?s ?g) [?s :store/node ?n] [?q :param/of ?g] [?q :param/index 0] [?q :param/node ?p]]
    [(given ?s ?p ?n) (takes-second ?s ?g) [?s :store/node ?n] [?q :param/of ?g] [?q :param/index 1] [?q :param/node ?p]]

    ;; What is a key of a dict or in a set.
    [(target ?s ?v) [?s :hashed/key ?k] [?s :hashed/in ?b] (at ?b ?o) [?o :hashing true] (at ?k ?i) [?c :instance ?i] [?m :of-keys true] (offers ?c ?m ?x) [?x :binds ?v]]
    [(target ?s ?v) [?s :hashed/key ?k] [?s :hashed/in ?b] (at ?b ?o) [?o :container true] (at ?k ?i) [?c :instance ?i] [?m :name "__eq__"] (offers ?c ?m ?x) [?x :binds ?v]]

    ;; The class from which a class has a name.
    [(supplies ?c ?f ?d) [?c :class true] [?s :slot/of ?c] [?s :slot/field ?f] [?s :slot/of ?d]]
    [(supplies ?c ?f ?d) [?s :store/base ?b] (at ?b ?c) [?c :class true] [?s :store/field ?f] [?c :instance ?i] [?d :instance ?i]]
    [(supplies ?c ?f ?d) [?c :base ?b] (at ?b ?e) (supplies ?e ?f ?d) (not-join [?c ?f] [?s :slot/of ?c] [?s :slot/field ?f])]

    ;; What an instance of a class finds under a name, and other names that
    ;; Python tries for those that no class on the way up has.
    [(offers ?c ?f ?x) (supplies ?c ?f ?d) (holds ?d ?f ?x) (not [?x :abstract true])]
    [(offers ?c ?f ?x) [?f :falls-back ?g] (plain ?c ?f) (offers ?c ?g ?x)]
    [(plain ?c ?f) (looked-up ?f) [?c :class true] (not [?c :base]) (not-join [?c ?f] [?s :slot/of ?c] [?s :slot/field ?f]) (not [?c :stores ?f])]
    [(plain ?c ?f) [?c :base ?b] (at ?b ?e) (plain ?e ?f) (not-join [?c ?f] [?s :slot/of ?c] [?s :slot/field ?f]) (not [?c :stores ?f])]
    [(looked-up ?f) [?f :falls-back]]
    [(looked-up ?f) [_ :load/field ?f]]

    [(extends ?c ?d) [?c :instance ?i] [?d :instance ?i]]
    [(extends ?c ?d) [?c :base ?b] (at ?b ?e) (extends ?e ?d)]

    [(edge ?a ?b) (target ?s ?g) [?s :in ?a] [?g :label ?b]]
    [(edge ?a ?b) (read-by ?s ?g) [?s :in ?a] [?g :label ?b]]])

(def ^:private container-methods
  "What the methods of lists, sets and dicts do."
  (concat
   (for [[m i] {"append" 0 "add" 0 "appendleft" 0 "insert" 1 "setdefault" 1 "write" 0}] {:name m :of-containers true :adds i})
   (for [m ["extend" "update" "extendleft"]] {:name m :of-containers true :adds-all true})
   (for [m ["pop" "get" "popleft" "setdefault" "getvalue"]] {:name m :of-containers true :gives true})
   (for [m ["copy"]] {:name m :of-containers true :itself true})
   (for [m ["values" "items"]] {:name m :of-containers true})
   (for [[m i] {"sub" [0 1] "subn" [0 1] "reduce" [0] "starmap" [0] "takewhile" [0] "dropwhile" [0] "filterfalse" [0] "accumulate" [1] "groupby" [1]
                "call_soon" [0] "call_later" [1] "submit" [0] "apply" [0] "register" [0] "run_in_executor" [1] "to_thread" [0] "map" [0]}
         i i]
     {:name m :calls-argument i})
   (for [[m k] {"Thread" "target" "Process" "target" "Timer" "function" "groupby" "key" "nsmallest" "key" "nlargest" "key"}]
     {:name m :calls-keyword (str "['" k "']")})
   [{:name "?" :unknown true} {:name "[]" :element true} {:name "[*]"} {:name "[key]"} {:name "__hash__" :of-keys true}]
   (map (fn [m] {:name m}) ["__init__" "__call__" "__new__" "__get__" "__set__" "__getattr__" "__setattr__" "__eq__" "__post_init__"])
   [{:name "__repr__" :of-text true}]
   (for [[m n] (into {"str" "repr", "format" "str", "bool" "len", "ne" "eq", "iter" "getitem", "contains" "iter"}
                     (map (fn [op] [(str "i" op) op])) ["add" "sub" "mul" "truediv" "floordiv" "mod" "pow" "matmul" "and" "or" "xor" "lshift" "rshift"])]
     (cond-> {:name (str "__" m "__") :falls-back (str "__" n "__")} (#{"str" "format"} m) (assoc :of-text true)))))

(def misuses
  "The ways in which text from outside can do harm."
  ["sql" "command" "code" "path" "resolved path" "html" "url" "request" "ldap" "xpath" "deserialize" "session" "xxe"])

(defn transaction
  "The facts as data for an empty database with `schema`."
  [facts]
  (let [prefixes (volatile! []) ids (volatile! {}) made (volatile! 0) out (volatile! (transient []))
        id (fn [name] (or (@ids name) (let [n (vswap! made inc)] (vswap! ids assoc name n) (vswap! out conj! [:db/add n :name name]) n)))
        add (fn [e a v] (vswap! out conj! [:db/add e a v]))
        row (fn [& avs] (let [e (vswap! made inc)] (doseq [[a v] (partition 2 avs)] (add e a v)) e))]
    (doseq [m container-methods, [a v] (dissoc m :name)] (add (id (:name m)) a (if (#{:calls-keyword :falls-back} a) (id v) v)))
    (doseq [m container-methods] (id (:name m)))
    (when (some #(#{:source :sink} (first %)) facts)
      (doseq [kind misuses, :let [n (id (str "~" kind))]] (add n :taint true) (add n :unknown true))
      (doseq [m ["startswith" "endswith" "isalnum" "isalpha" "isdigit" "isdecimal" "isnumeric" "isidentifier" "islower" "isupper" "isspace"
                 "find" "rfind" "index" "rindex" "count" "__eq__" "__ne__" "__lt__" "__gt__" "__le__" "__ge__" "__bool__" "__len__" "__contains__" "__hash__" "__int__" "__float__"
                 ;; what these make is said by `:derives`
                 "__add__" "__radd__" "__iadd__" "__mod__" "__rmod__" "__mul__" "__rmul__"]]
        (add (id m) :of-number true)))
    (doseq [[op a b c d] facts]
      (case op
        (:new :assign :typed :instance :binds :self :star :import :spread :spread-keywords :keywords :view :super-self :in :callee :parameter-of :gets :sets :stores :creates :picks :partial :joins :raises :only :except :class-of :implements :type-alias)
        (add (id a) op (id b))
        :call (add (id a) :calls (id b))
        :return (add (id a) :returns (id b))
        :function (add (id a) :label (id b))
        :base (add (id a) :base (id c))
        (:module :class :class-method :property :setter :hashing :abstract) (add (id a) op true)
        :container (add (id a) :container true)
        :mapping (do (add (id a) :container true) (add (id a) :hashing true) (add (id a) :mapping true))
        :load (do (add (id a) :load/base (id b)) (add (id a) :load/field (id c)))
        :from (do (add (id a) :from/module (id b)) (add (id a) :from/name (id c)))
        :super (do (add (id a) :super/class (id b)) (add (id a) :super/field (id c)))
        :decorated (do (add (id a) :decorated/node (id b)) (add (id a) :decorated/by (id c)))
        :slot (row :slot/of (id a) :slot/field (id b) :slot/node (id c))
        :store (do (add (id a) :store/base (id b)) (add (id a) :store/field (id c)) (when d (add (id a) :store/node (id d))))
        :hashed (do (add (id a) :hashed/key (id b)) (add (id a) :hashed/in (id c)))
        :field (row :field/of (id a) :field/index b :field/name (id c) :field/key (id d))
        (:derives :guards :equal :answers) (add (id a) op (id b))
        (:says :offset) (add (id a) op b)
        (:model :textual :handler) (add (id a) op true)
        :source (doseq [kind misuses] (add (id a) :new (id (str "~" kind))))
        :cleans (doseq [kind (if (= "*" b) misuses [b])] (add (id a) :cleans (id (str "~" kind))))
        :sink (row :sink/kind (id (str "~" b)) :sink/node (id c))
        :warn (row :warn/of (id a) :warn/kind b)
        :warn-if (row :warn/node (id c) :warn/kind b :warn/value d)
        :arg (row :arg/site (id a) :arg/index b :arg/node (id c))
        :receives (row :receives/node (id a) :receives/class (id b) :receives/function (id c) :receives/kind d)
        :load-prefix (vswap! prefixes conj [(row :prefix/node (id a) :prefix/base (id b)) c])
        :keyword (row :keyword/site (id a) :keyword/name (id b) :keyword/node (id c))
        :param (row :param/of (id a) :param/index b :param/node (id c))
        :param-name (row :param-name/of (id a) :param-name/name (id b) :param-name/node (id c))
        :rest (row :rest/of (id a) :rest/index b :rest/node (id c))))
    (when (seq @prefixes)
      (doseq [name (distinct (keep (fn [[op _ b c]] (case op :slot b :store c nil)) facts)), [e start] @prefixes :when (.startsWith ^String name ^String start)]
        (add e :prefix/of (id name))))
    ;; what is stored under an unknown key can be under any that is read
    (let [read (into #{} (keep (fn [[op _ b c]] (case op :load c :picks b nil))) facts)]
      (doseq [[^String name n] @ids]
        (when (#{"?str" "?int" "?float" "?bool" "?bytes" "?bytearray" "?complex" "?list" "?tuple" "?dict" "?set" "?frozenset"} name) (add n :builtin true))
        (when (.startsWith name "[") (add n :index true) (add n :special true))
        (when (re-matches #"__\w+__" name) (add n :special true)))
      (doseq [[name n] @ids :when (re-matches #"(?s)\[('.*'|\d+)\]" name)]
        (add n :element true)
        (when (read name) (add n :key true))))
    (persistent! @out)))
