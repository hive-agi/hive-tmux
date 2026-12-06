(ns hive-tmux.resolve-test
  "Contract for late-bound resolution of optional hive-mcp collaborators.

   `requiring-resolve` on a namespace whose transitive deps are absent throws
   NoClassDefFoundError. That is an Error, not an Exception, so a guard written
   as `(guard Exception nil ...)` lets exactly the optional-dependency case
   escape. Every try-resolve in hive-tmux must absorb any Throwable, and there
   must be one definition of it, not one per namespace."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-tmux.init]
            [hive-tmux.swarm-bridge]
            [hive-tmux.terminal]
            [hive-tmux.vessel]))

(def ^:private users
  "Namespaces that late-bind hive-mcp and so need try-resolve."
  '[hive-tmux.terminal hive-tmux.vessel hive-tmux.init hive-tmux.swarm-bridge])

(defn- ns-try-resolve
  "The var a namespace sees as try-resolve, whether it interns its own or
   refers a shared one."
  [ns-sym]
  (or (ns-resolve (the-ns ns-sym) 'try-resolve)
      (throw (ex-info "namespace has no try-resolve" {:ns ns-sym}))))

(defn- throws-error [_] (throw (NoClassDefFoundError. "absent dep")))

(deftest an-error-from-requiring-resolve-is-absorbed
  (doseq [n users]
    (testing (str n " absorbs an Error")
      (is (nil? (with-redefs [requiring-resolve throws-error]
                  ((deref (ns-try-resolve n)) 'whatever/f)))
          (str n "/try-resolve let an Error escape")))))

(deftest a-namespace-that-throws-an-error-at-load-gives-nil
  (doseq [n users]
    (is (nil? ((deref (ns-try-resolve n))
               'hive-tmux.resolve-fixture.throwing/f))
        (str n "/try-resolve did not absorb a failing load"))))

(deftest ordinary-resolution-still-works
  (doseq [n users
          :let [try-resolve (deref (ns-try-resolve n))]]
    (is (= #'clojure.core/inc (try-resolve 'clojure.core/inc)))
    (is (nil? (try-resolve 'clojure.core/definitely-not-a-var-here)))
    (is (nil? (try-resolve 'no.such.namespace.anywhere/f)))))

(deftest there-is-one-definition
  (testing "no hive-tmux namespace interns its own try-resolve"
    (is (empty? (for [n users
                      :when (= n (-> (ns-try-resolve n) meta :ns ns-name))]
                  n)))))
