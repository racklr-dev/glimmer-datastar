;; jolt.datastar.widget — map the glimmer widget vocabulary (glimmer-tui's
;; :vbox/:hbox/:label/:frame/:scroll/:button/:entry …) to semantic HTML, so a
;; view written once in glimmer widgets renders in the browser through
;; jolt.datastar.html and in the terminal through glimmer-tui. Pure: transform
;; takes a [tag props & children] hiccup node and returns an equivalent plain-
;; HTML node, or nil when tag is not a widget.
;;
;; The mapping is the "one widget vocabulary, two surfaces" seam (faraday's
;; TUI/console meld). A prop that is the widget's label (a :label/:button's
;; :label, a :frame's title) becomes real content, not an attribute; layout is
;; carried by a small class + inline-flex convention.
(ns jolt.datastar.widget
  (:require [clojure.string :as str]))

(defn- class-of [attrs]
  (when-let [c (:class attrs)] (if (string? c) [c] (vec c))))

(defn- with-class [elem attrs class-names]
  (let [merged (str/join " " (concat (class-of attrs) class-names))]
    [elem (if (empty? merged) attrs (assoc attrs :class merged))]))

(defn- text-node [props]
  (str (or (:label props) (:text props) "")))

(defn transform
  "[tag props & children] -> a plain-HTML hiccup node for a glimmer widget, or
  nil when tag is not a widget."
  [[tag & more]]
  (let [props (when (map? (first more)) (first more))
        children (if props (rest more) more)]
    (case tag
      :vbox (let [[e a] (with-class :div props ["vbox"])]
              (into [e (assoc a :style (str (or (:style a) "") "display:flex;flex-direction:column;"))] children))
      :hbox (let [[e a] (with-class :div props ["hbox"])]
              (into [e (assoc a :style (str (or (:style a) "") "display:flex;flex-direction:row;"))] children))
      :box  (into (with-class :div props ["box"]) children)
      :label (conj (with-class :span (dissoc props :label :text) ["label"]) (text-node props))
      :frame (let [[e a] (with-class :fieldset props ["frame"])]
               (into [e a] (cons [:legend (str (or (:label props) ""))] children)))
      :scroll (into (with-class :div (assoc props :style (str (or (:style props) "") "overflow:auto;")) ["scroll"]) children)
      :button (conj (with-class :button (dissoc props :label :text) ["button"]) (text-node props))
      :checkbutton (conj (with-class :button (dissoc props :label) ["checkbutton"]) (text-node props))
      :entry (with-class :input (dissoc props :value :text) ["entry"])
      :separator [:hr (dissoc props :label)]
      :listbox (into (with-class :ul props ["listbox"]) children)
      :table (into (with-class :table props ["table"]) children)
      :progress (conj (with-class :div (dissoc props :label) ["progress"]) (text-node props))
      :spinner (conj (with-class :span (dissoc props :label) ["spinner"]) (text-node props))
      :paginator (into (with-class :div props ["paginator"]) children)
      :help (into (with-class :div props ["help"]) children)
      nil)))

(defn widget?
  "True when tag is a glimmer widget (not an ordinary HTML tag)."
  [tag]
  (boolean (some? (transform [tag]))))
