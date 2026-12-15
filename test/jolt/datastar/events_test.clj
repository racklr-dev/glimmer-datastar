(ns jolt.datastar.events-test
  (:require [clojure.test :refer [deftest is]]
            [jolt.datastar.events :as ev]
            [jolt.datastar.core :as ds]))

(deftest dispatch-advances-db
  (let [app (ev/make-app)]
    (ev/register-handler! (:handlers app) :inc
                          (fn [db] [(assoc db :n (inc (:n db 0)))]))
    (ev/app-dispatch app :inc)
    (ev/app-dispatch app :inc)
    (is (= {:n 2} @(get-in app [:db])))))

(deftest sub-recomputes-after-invalidate
  (let [app (ev/make-app)]
    (ev/register-handler! (:handlers app) :inc
                          (fn [db] [(assoc db :n (inc (:n db 0)))]))
    (ev/app-dispatch app :inc)
    (is (= 1 @(ev/app-sub app :n (fn [db _] (:n db 0)))))))

(deftest data-on-dispatches-server-side
  (let [app (ev/make-app)]
    (ev/register-handler! (:handlers app) :inc
                          (fn [db] [(assoc db :n (inc (:n db 0)))]))
    (let [mw (ds/wrap-datastar (fn [_] {:status 200 :body "<div>ok</div>"})
                               {:app app})]
      (mw {:request-method :post :uri "/x"
           :query-string "datastar-event=inc" :headers {}})
      (is (= {:n 1} @(get-in app [:db]))))))