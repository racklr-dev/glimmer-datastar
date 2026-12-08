;; jolt.datastar.widget-test — pin the widget→HTML mapping: each glimmer widget
;; maps to a semantic HTML element, label-carrying widgets lift their :label
;; into content, and a non-widget tag maps to nil (rendered as-is by html.clj).
(ns jolt.datastar.widget-test
  (:require [clojure.test :refer [deftest is]]
            [jolt.datastar.widget :as w]
            [jolt.datastar.html :as h]))

(deftest layout-widgets-map-to-div-with-flex
  (is (= :div (first (w/transform [:vbox {}]))))
  (is (= :div (first (w/transform [:hbox {}]))))
  (is (clojure.string/includes? (get-in (w/transform [:vbox {}]) [1 :style]) "flex-direction:column"))
  (is (clojure.string/includes? (get-in (w/transform [:hbox {}]) [1 :style]) "flex-direction:row")))

(deftest label-and-button-lift-label-into-content
  (is (= "hi" (last (w/transform [:label {:label "hi"}]))))
  (is (= "go" (last (w/transform [:button {:label "go"}]))))
  (is (= :span (first (w/transform [:label {:label "hi"}]))))
  (is (= :button (first (w/transform [:button {:label "go"}])))))

(deftest frame-puts-title-in-a-legend
  (let [[e a & children] (w/transform [:frame {:label "runs"} [:p "x"]])]
    (is (= :fieldset e))
    (is (= :legend (first (first children))))
    (is (= "runs" (second (first children))))))

(deftest non-widget-tag-is-nil
  (is (nil? (w/transform [:div {}])))
  (is (nil? (w/transform [:p "x"])))
  (is (false? (w/widget? :div)))
  (is (w/widget? :vbox)))

(deftest html-round-trips-a-widget-tree
  (is (= "<div class=\"vbox\" style=\"display:flex;flex-direction:column;\"><span class=\"label\">hi</span></div>"
         (h/html [:vbox {} [:label {:label "hi"}]]))))

(deftest terminal-props-do-not-leak-as-html-attrs
  ;; :bold maps to font-weight, :color to a color-<name> class, and the rest
  ;; (:border :vexpand :margin :label) are dropped, never bare HTML attributes.
  (let [label (h/html [:label {:label "x" :bold true :color :bright-cyan}])]
    (is (clojure.string/includes? label "font-weight:bold"))
    (is (clojure.string/includes? label "color-bright-cyan"))
    (is (not (clojure.string/includes? label "label="))))
  (let [frame (h/html [:frame {:label "runs" :border :rounded :vexpand true :margin [0 1]} [:p "x"]])]
    (is (not (clojure.string/includes? frame "border=")))
    (is (not (clojure.string/includes? frame "margin=")))
    (is (not (clojure.string/includes? frame "vexpand"))))
  (is (clojure.string/includes? (h/html [:button {:label "go" :data-on:click "$view=1"}]) "data-on:click")))

(deftest layout-props-map-to-css
  ;; :spacing/:margin/:padding/:vexpand/:hexpand become gap/margin/padding/
  ;; flex-grow, not dropped and not bare attributes.
  (let [hbox (h/html [:hbox {:spacing 1 :margin [0 1]} [:label {:label "a"}]])]
    (is (clojure.string/includes? hbox "gap:8px"))
    (is (clojure.string/includes? hbox "margin:0px 8px"))
    (is (not (clojure.string/includes? hbox "spacing=")))
    (is (not (clojure.string/includes? hbox "margin="))))
  (is (clojure.string/includes? (h/html [:frame {:label "r" :vexpand true} [:p "x"]]) "flex-grow:1")))

(let [s (clojure.test/run-tests 'jolt.datastar.widget-test)]
  (when-not (zero? (+ (:fail s) (:error s))) (System/exit 1)))
