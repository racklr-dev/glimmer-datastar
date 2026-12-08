;; jolt.datastar.edn — hiccup as pure data, for a native glimmer client.
;; The HTML renderer resolves function components [f & args] -> (apply f args)
;; as it writes; the EDN path needs the same resolution but as data, because
;; #object[...] has no EDN reader. resolve-element walks the hiccup tree,
;; resolving function components recursively, so hiccup->edn pr-str's a tree
;; of only keywords/strings/maps/vectors/numbers/nil.
(ns jolt.datastar.edn
  (:require [clojure.string :as str]))

(defn resolve-element
  "Walk one hiccup form to plain data. A vector whose head is a function is a
  component: it is applied to its arguments and the result re-walked. Keyword-
  headed vectors and plain maps/seqs/atoms pass through (maps and seqs are
  walked so nested components resolve too)."
  [x]
  (cond
    (vector? x)
    (let [head (first x)
          md (meta x)
          data-meta (into {} (filter (fn [[k _]] (str/starts-with? (name k) "data-")) md))]
      (if (fn? head)
        (recur (apply head (rest x)))
        (let [attrs? (and (map? (second x)) (second x))
              body (if attrs? (cons (merge data-meta attrs?) (nnext x)) (rest x))]
          (into [(resolve-element head)] (map resolve-element) body))))

    (map? x)
    (into {} (map (fn [[k v]] [k (resolve-element v)]) x))

    (seq? x)
    (doall (map resolve-element x))

    :else x))

(defn hiccup->edn
  "Hiccup rendered as an EDN string a native client's edn codec can read."
  [hiccup]
  (pr-str (resolve-element hiccup)))
