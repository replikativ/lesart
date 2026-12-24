(ns lesart.syntax
  "For readers that translate the syntax of `lesart.tree-sitter`."
  (:require [clojure.string :as str]
            [lesart.tree-sitter :as tree-sitter])
  (:import [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:dynamic *text* nil)

(defn text ^String [{:keys [from to] :as node}] (when node (subs *text* from to)))
(defn fields [node name] (filter #(= name (:field %)) (:children node)))
(defn field [node name] (first (fields node name)))
(defn typed [node & types] (filter #(some #{(:type %)} types) (:children node)))
(defn type? [node & types] (boolean (some #{(:type node)} types)))
(defn but [node & names] (remove #(some #{(:field %)} names) (:children node)))
(defn at [node op & more] (merge {:op op :from (:from node) :to (:to node)} (apply hash-map more)))
(defn member [node object name] (at node :member :object object :name (text name) :at (:from name)))
(defn between [a b] (subs *text* (:to a) (:from b)))
(defn comments [root] (filter #(str/includes? (:type %) "comment") (tree-seq :children :children root)))

(defn- without-comments [node]
  (cond-> node
    (seq (:children node)) (assoc :children (into [] (comp (remove #(str/includes? (:type %) "comment")) (map without-comments)) (:children node)))))

(defn decode [^bytes payload]
  (let [text (String. payload StandardCharsets/UTF_8)]
    (when-not (java.util.Arrays/equals payload (.getBytes text StandardCharsets/UTF_8))
      (throw (ex-info "Not UTF-8" {:type ::unreadable})))
    (cond-> text (str/starts-with? text "\uFEFF") (subs 1))))

(defn read-file
  "Reads with `f`, a function of the syntax. Text with errors is tried again as
  `repair` returns it, which keeps positions. `f` is not given the comments in
  the syntax, but as a second argument."
  [parser payload repair f]
  (binding [*text* (decode payload)]
    (let [root (tree-sitter/parse parser *text*)
          again (when (and repair (:error? root)) (tree-sitter/parse parser (repair *text*)))
          root (if (and again (not (:error? again))) again root)]
      (cond-> (f (without-comments root) (comments root)) (:error? root) (assoc :error "Has syntax errors")))))
