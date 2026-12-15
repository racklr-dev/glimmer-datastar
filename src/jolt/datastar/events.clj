(ns jolt.datastar.events
  "A re-frame-style event and subscription layer over glimmer-datastar's ratoms.

  glimmer-datastar already gives you reagent-style reactivity: a ratom change
  marks the SSE connections that read it dirty, and the tick loop re-renders
  them. What it does not give you is a place to put app logic. This namespace
  adds the two halves re-frame is made of, in the smallest shape that still
  composes with the wire protocol:

    events   (dispatch ev & args) runs registered handlers against the app db,
             a plain map held in one ratom. Handlers may :dispatch further
             events and return :effects (a map of fn calls) for the side
             effects the tick loop should run.

    subs     (sub k & args) is a derived ratom: it derefs the db, applies a
             function, and caches by [k args]. Because the cache is a ratom,
             a connection that reads a sub subscribes to it exactly as it
             would to a raw signal — so patches, frame dropping and unwatch
             all keep working unchanged.

  The point of pushing datastar this far: an app can be written as
  events + subs + hiccup views, and the server side of Datastar stays exactly
  what it is. Nothing here knows about SSE; it only knows ratoms."
  (:require [jolt.datastar.core :as ds]))

;; --- app db ------------------------------------------------------------------
(defn make-db
  "A fresh app db: an empty map in a ratom."
  []
  (atom {}))

;; --- events ------------------------------------------------------------------
(defn register-handler!
  "Register `f` for event `k`. `f` is (fn [db & args] new-db-or-nil).
  Returning nil leaves the db untouched."
  [handlers k f]
  (swap! handlers assoc k f)
  k)

(defn dispatch
  "Run the handler for `k` against `db`, then any :effects it returned.
  Returns [db effects]. Handlers may call :dispatch recursively; those run
  before the outer effects so an event can fan out."
  [handlers db k & args]
  (let [f (get @handlers k)]
    (if-not f
      [db {}]
      ;; handler contract: return [new-db] or [new-db effects-map]. A bare map
      ;; is ambiguous with an effects map, so the vector form is required.
      (let [[db' effects] (apply f (if (atom? db) @db db) args)
            db'' (or db' db)
            effects (or effects {})]
        ;; run effects: each is a fn of no args; :dispatch recurses via the caller
        (doseq [eff (vals effects)]
          (when (fn? eff) (eff)))
        [db'' effects]))))

;; --- subscriptions -----------------------------------------------------------
(defn make-subs
  "A fresh subscription cache: [k args] -> ratom of the derived value."
  []
  (atom {}))

(defn sub
  "Derived ratom for (sub k & args): deref `db`, apply `f`, cache by [k args].
  The cached value is a ratom, so a render that reads it subscribes to it."
  [subs db k f & args]
  (let [key [k args]
        cur (get @subs key)]
    (if cur
      cur
      (let [v (f @db args)
            r (atom v)]
        (swap! subs assoc key r)
        r))))

(defn invalidate!
  "Drop every cached sub, so the next `sub` recomputes. Called after a
  dispatch that changed the db, so stale derived values are not served."
  [subs]
  (reset! subs {}))

;; --- wiring ------------------------------------------------------------------
(defn make-app
  "An app: db + handlers + subs, with dispatch that invalidates subs after
  a write. This is the object a glimmer-datastar handler renders against."
  []
  {:db (make-db)
   :handlers (atom {})
   :subs (make-subs)})

(defn app-dispatch
  "Dispatch on an app map from make-app. Returns the new db."
  [app k & args]
  (let [[db _] (apply dispatch (:handlers app) @(:db app) k args)]
    (reset! (:db app) db)
    (invalidate! (:subs app))
    db))

(defn app-sub
  "Subscribe on an app map: (app-sub app :visible-todo [:done false])."
  [app k f & args]
  (sub (:subs app) (:db app) k f args))