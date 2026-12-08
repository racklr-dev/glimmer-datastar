(ns jolt.datastar.edn-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [jolt.datastar.edn :as de]))

(defn comp [x] [:div {:id "c"} x])

(deftest resolves-function-components
  (is (= [:div {:id "c"} "hi"]
         (de/resolve-element [comp "hi"])))
  (is (= [:div [:span "x"]]
         (de/resolve-element [:div [:span "x"]]))))

(deftest hiccup->edn-reads
  (let [s (de/hiccup->edn [comp "hi"])]
    (is (= [:div {:id "c"} "hi"] (edn/read-string s)))))

(deftest with-meta-data-keys-survive-edn
  (is (= [:div {:data-show "$view == 1"} "x"]
         (edn/read-string (de/hiccup->edn (with-meta [:div {} "x"] {:data-show "$view == 1"})))))
  (is (= [:div {} "x"]
         (edn/read-string (de/hiccup->edn (with-meta [:div {} "x"] {:other :thing}))))))
