;; jolt.datastar.widget — map the glimmer widget vocabulary (glimmer-tui's
;; :vbox/:hbox/:label/:frame/:scroll/:button/:entry …) to semantic HTML, so a
;; view written once in glimmer widgets renders in the browser through
;; jolt.datastar.html and in the terminal through glimmer-tui. Pure: transform
;; takes a [tag props & children] hiccup node and returns an equivalent plain-
;; HTML node, or nil when tag is not a widget.
;;
;; Terminal-only props (layout/colour/style) are DROPPED rather than leaked as
;; junk HTML attributes; the ones with an unambiguous CSS spelling (:bold, :dim)
;; become inline style; :color (a theme name, not a CSS colour) becomes a
;; color-<name> class hook for a stylesheet. :label/:text/:value become content.
(ns jolt.datastar.widget
  (:require [clojure.string :as str]))

(def ^:private terminal-props
  "Props the terminal interprets that have no HTML meaning: layout, focus,
  theme colour, text attributes. Dropped so they never render as bare HTML
  attributes like border=\"rounded\" or margin=\"0 1\"."
  #{:bg :underline :blink :reverse :sensitive
    :label :text :value
    :margin :padding :spacing :vexpand :hexpand :orientation :align
    :border :brackets :label-align :scrollbar
    :keys :frames :descriptions :header})

(defn- class-of [attrs]
  (when-let [c (:class attrs)] (if (string? c) [c] (vec c))))

(defn- with-class [elem attrs class-names]
  (let [merged (str/join " " (concat (class-of attrs) class-names))]
    [elem (if (empty? merged) attrs (assoc attrs :class merged))]))

(defn- cleaned [props]
  "props with terminal-only keys removed and the mappable style keys
  (:bold :dim :color) folded into inline CSS / a color-<name> class."
  (let [bold? (:bold props) dim? (:dim props) color (:color props)
        decls (cond-> []
                bold? (conj "font-weight:bold")
                dim? (conj "opacity:0.6"))
        style (if (seq decls) (str/join ";" decls) (:style props))
        p (-> (apply dissoc props terminal-props)
              (dissoc :bold :dim :color :style)
              (cond-> style (assoc :style style)))
        p (if color (update p :class #(str/join " " (remove nil? [% (str "color-" (name color))]))) p)]
    p))

(defn- text-node [props]
  (str (or (:label props) (:text props) "")))

(defn transform
  "[tag props & children] -> a plain-HTML hiccup node for a glimmer widget, or
  nil when tag is not a widget."
  [[tag & more]]
  (let [props (when (map? (first more)) (first more))
        children (if props (rest more) more)]
    (case tag
      :vbox (let [[e a] (with-class :div (cleaned props) ["vbox"])]
              (into [e (assoc a :style (str (or (:style a) "") "display:flex;flex-direction:column;"))] children))
      :hbox (let [[e a] (with-class :div (cleaned props) ["hbox"])]
              (into [e (assoc a :style (str (or (:style a) "") "display:flex;flex-direction:row;"))] children))
      :box  (into (with-class :div (cleaned props) ["box"]) children)
      :label (conj (with-class :span (cleaned props) ["label"]) (text-node props))
      :frame (let [[e a] (with-class :fieldset (cleaned props) ["frame"])]
               (into [e a] (cons [:legend (str (or (:label props) ""))] children)))
      :scroll (into (with-class :div (assoc (cleaned props) :style (str (or (:style (cleaned props)) "") "overflow:auto;")) ["scroll"]) children)
      :button (conj (with-class :button (cleaned (dissoc props :label :text)) ["button"]) (text-node props))
      :checkbutton (conj (with-class :button (cleaned (dissoc props :label)) ["checkbutton"]) (text-node props))
      :entry (with-class :input (cleaned (dissoc props :value :text)) ["entry"])
      :separator [:hr (cleaned props)]
      :listbox (into (with-class :ul (cleaned props) ["listbox"]) children)
      :table (into (with-class :table (cleaned props) ["table"]) children)
      :progress (conj (with-class :div (cleaned (dissoc props :label)) ["progress"]) (text-node props))
      :spinner (conj (with-class :span (cleaned (dissoc props :label)) ["spinner"]) (text-node props))
      :paginator (into (with-class :div (cleaned props) ["paginator"]) children)
      :help (into (with-class :div (cleaned props) ["help"]) children)
      nil)))

(defn widget?
  "True when tag is a glimmer widget (not an ordinary HTML tag)."
  [tag]
  (boolean (some? (transform [tag]))))
