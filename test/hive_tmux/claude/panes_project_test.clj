(ns hive-tmux.claude.panes-project-test
  "Every `panes` row carries :project, the hive project id of the pane's cwd,
   resolved by the resolver pane senses use (host/project-of), once per
   distinct cwd per call. An unknown cwd adds no key."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-tmux.claude.host :as host]
            [hive-tmux.claude.panes :as panes]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn- line [pane command cwd]
  (str/join "\t" [pane "1" "1" "1" "100" command cwd "title" "/dev/pts/1"]))

(def ^:private claude-lines
  [(line "%1" "claude" "/w/app")
   (line "%2" "claude" "/w/tools/cli")
   (line "%3" "claude" "/tmp")])

(def ^:private projects {"/w/app" "app" "/w/tools/cli" "cli"})

(defn- stub-host
  "A host over LINES whose :project-of is PROJECT-OF (none when nil),
   recording every cwd it is asked about in CALLS."
  [lines project-of calls]
  (cond-> {:tmux!      (fn [argv & _]
                         {:exit 0 :err ""
                          :out (if (= "list-panes" (first argv)) (str/join "\n" lines) "")})
           :sessions   (constantly [])
           :transcript (constantly nil)
           :sleep!     (fn [_])
           :now-ms     (constantly 0)}
    project-of (assoc :project-of (fn [cwd] (swap! calls conj cwd) (project-of cwd)))))

(deftest rows-carry-the-project-of-their-cwd
  (let [rows (panes/panes (stub-host claude-lines projects (atom [])) {})]
    (is (= [["%1" "app"] ["%2" "cli"] ["%3" nil]]
           (mapv (juxt :pane :project) rows)))
    (is (not (contains? (last rows) :project)) "an unresolved cwd adds no :project key")))

(deftest rows-of-every-provider-carry-it
  (let [lines [(line "%1" "claude" "/w/app")
               (line "%2" "codex" "/w/app")
               (line "%3" "agy" "/w/tools/cli")]
        rows (panes/panes (stub-host lines projects (atom [])) {:provider :all})]
    (is (= [[:claude "app"] [:codex "app"] [:agy "cli"]]
           (mapv (juxt :provider :project) rows)))))

(deftest each-cwd-is-resolved-once-per-call
  (let [calls (atom [])
        lines (conj claude-lines (line "%4" "claude" "/w/app"))]
    (panes/panes (stub-host lines projects calls) {})
    (is (= {"/w/app" 1 "/w/tools/cli" 1 "/tmp" 1} (frequencies @calls)))))

(deftest a-host-without-project-of-adds-nothing
  (let [rows (panes/panes (stub-host claude-lines nil nil) {})]
    (is (= 3 (count rows)))
    (is (not-any? #(contains? % :project) rows))))

(deftest project-of-treats-global-blank-and-throws-as-none
  (testing "global means no project"
    (is (nil? (host/project-of (constantly "global") "/x"))))
  (testing "a blank answer is no project"
    (is (nil? (host/project-of (constantly "") "/x"))))
  (testing "a resolver that throws is no project"
    (is (nil? (host/project-of (fn [_] (throw (Exception. "boom"))) "/x"))))
  (testing "a blank or nil cwd is never resolved"
    (is (nil? (host/project-of (constantly "p") "")))
    (is (nil? (host/project-of (constantly "p") nil))))
  (testing "no resolver loaded is no project"
    (is (nil? (host/project-of nil "/x"))))
  (testing "a real project id comes through"
    (is (= "app" (host/project-of (constantly "app") "/x")))))

(deftest cli-host-exposes-project-of
  (is (fn? (:project-of (host/cli-host {})))))
