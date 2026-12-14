(ns hive-tmux.claude.papercuts-test
  "Three tmux papercuts, driven with fake screens and rows only: a status line
   that offers `/clear`, a session status the screen contradicts, and a
   /compact left queued by a timed-out job."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-tmux.claude.compact :as compact]
            [hive-tmux.claude.panes :as panes]
            [hive-tmux.claude.screen :as screen]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:private recap-footer
  "new task? /clear to save 274.4k tokens · current: 2.1.329 · latest: 2.1.330 ✔ Update installed · Restart to update")

(deftest a-new-task-footer-still-names-the-context
  (is (= 274400 (screen/ctx-tokens-of recap-footer)))
  (is (= 1200000 (screen/ctx-tokens-of "new task? /clear to save 1.2m tokens · current: 2.1.329")))
  (is (= 260803 (screen/ctx-tokens-of "new task? /clear to save 260803 tokens · x")))
  (is (= 260803 (screen/ctx-tokens-of "260803 tokens · /goal active (3m)")) "the usual line is unchanged")
  (is (nil? (screen/ctx-tokens-of "new task? /clear to save lots tokens · x")))
  (is (nil? (screen/ctx-tokens-of "we ought to save 5k tokens · x"))))

(deftest a-goal-ended-pane-with-the-recap-footer-reads-idle
  (let [facts (screen/read-screen
               ["Goal achieved"
                "※ recap: shipped"
                recap-footer
                "────────────── peer one ─"
                "❯ "])]
    (is (= 274400 (:ctx-tokens facts)))
    (is (false? (:busy? facts)))))

(deftest a-session-status-the-screen-contradicts-is-unknown
  (let [pane {:pane "%1" :target "s:0.1" :cwd "/w" :title "" :tty "/dev/pts/1"}
        session {:name "alpha" :cwd "/w" :sessionId "sid" :status "waiting" :updatedAt 1}
        facts {:footer-name "alpha" :ctx-tokens 10}]
    (testing "waiting while the spinner runs: unknown, and busy by the screen"
      (let [row (panes/pane-row pane (assoc facts :busy? true :activity "Working") [session])]
        (is (= :unknown (:status row)))
        (is (true? (:busy? row)))))
    (testing "waiting with a dialog on screen agrees"
      (is (= :waiting (:status (panes/pane-row pane (assoc facts :dialog {:kind :menu}) [session])))))
    (testing "waiting on an idle screen is the session's own word"
      (is (= :waiting (:status (panes/pane-row pane facts [session])))))
    (testing "busy with a dialog on screen: unknown"
      (is (= :unknown (:status (panes/pane-row pane (assoc facts :dialog {:kind :menu})
                                               [(assoc session :status "busy")])))))))

(deftest a-timed-out-compact-names-the-text-it-left-queued
  (let [data (compact/orphan-compact-data ["wrap up" "/compact"] "/compact")]
    (is (true? (:orphan-compact data)))
    (is (re-find #"supersede=true" (:hint data))))
  (is (nil? (compact/orphan-compact-data ["wrap up"] "/compact")))
  (is (nil? (compact/orphan-compact-data [] "/compact"))))
