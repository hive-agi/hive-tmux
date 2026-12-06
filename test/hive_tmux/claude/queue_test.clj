(ns hive-tmux.claude.queue-test
  "`tmux say queue=true`: mid-turn delivery into a BUSY pane (card
   20261120021807-1a6075cf, follow-up 2). The pre-checks are pure over
   recorded screens: fixtures/busy-*.txt are `tmux capture-pane -p` READS of
   live busy panes (2026-11-20, a /goal turn of 2h12m and a turn with a tip
   line), nothing typed; recorded-stop-hook-queued-compact-2.1.330.ansi shows
   Claude Code's `⎿ Queued · ctrl+x ctrl+s` marker under a queued message.
   The dialog, normal-mode and draft variants are those recordings with one
   line changed. No with-redefs: the boundary runs against the scripted host."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-tmux.claude.compact :as compact]
            [hive-tmux.claude.compact-test :as ct]
            [hive-tmux.claude.queue :as queue]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn- lines-of [f]
  (str/split-lines (slurp (io/file "test/hive_tmux/claude/fixtures" f))))

(def busy-goal (lines-of "busy-goal-turn.txt"))
(def busy-tip (lines-of "busy-tip-line.txt"))
(def queued-compact (lines-of "recorded-stop-hook-queued-compact-2.1.330.ansi"))

(defn- replace-line [lines pred f] (mapv #(if (pred %) (f %) %) lines))
(defn- prompt? [l] (str/starts-with? (str/trim (str/replace l "\u00a0" " ")) "❯"))

(def normal-mode (replace-line busy-goal #(str/includes? % "-- INSERT --") #(str/replace % "-- INSERT --" "-- NORMAL --")))
(def no-mode (replace-line busy-goal #(str/includes? % "-- INSERT --") #(str/replace % "-- INSERT -- " "")))
(def with-draft (replace-line busy-goal prompt? (constantly "❯ half a sentence")))
(def with-dialog
  (into (vec (drop-last 5 busy-goal))
        [" Do you want to proceed?" " ❯ 1. Yes" "   2. Yes, and don't ask again" "   3. No, and tell Claude what to do differently"]))

;;; Promote: pure over recorded screens

(deftest the-recordings-are-busy-with-an-nbsp-prompt
  (doseq [lines [busy-goal busy-tip]]
    (is (some #(= "❯\u00a0" %) lines) "the live prompt is the glyph and a no-break space")))

(deftest a-busy-pane-with-an-empty-prompt-may-be-queued
  (is (= {:ok? true :insert? false} (queue/queue-check "wrap now" busy-goal)))
  (is (= {:ok? true :insert? false} (queue/queue-check "wrap now" busy-tip)) "a tip line is not a dialog")
  (is (= {:ok? true :insert? false} (queue/queue-check "wrap now" queued-compact))
      "the queued-messages hint in the composer is not anyone's input"))

(deftest vim-normal-mode-enters-insert-first
  (is (= {:ok? true :insert? true} (queue/queue-check "wrap now" normal-mode))))

(deftest refusals
  (is (= :open-dialog (:refuse (queue/queue-check "wrap now" with-dialog))))
  (is (= {:refuse :human-typing :input "half a sentence"} (queue/queue-check "wrap now" with-draft)))
  (is (= :vim-mode-unknown (:refuse (queue/queue-check "wrap now" no-mode))))
  (is (= :no-prompt (:refuse (queue/queue-check "wrap now" (remove prompt? busy-goal)))))
  (is (= :slash-command (:refuse (queue/queue-check "/compact" busy-goal))))
  (is (= :multi-line (:refuse (queue/queue-check "one\ntwo" busy-goal)))))

(deftest dialog-lines
  (is (queue/dialog-line? " Do you want to proceed?"))
  (is (queue/dialog-line? " ❯ 1. Yes"))
  (is (not (queue/dialog-line? "❯\u00a0")))
  (is (not (queue/dialog-line? "  ⎿  Tip: Use /btw to ask a side question"))))

(deftest the-outcome-needs-the-queued-marker
  (is (= {:delivery :queued} (queue/queue-outcome "/compact" queued-compact))
      "the recorded marker under the text proves it queued")
  (let [o (queue/queue-outcome "wrap now" queued-compact)]
    (is (= :unconfirmed (:delivery o)) "a marker under OTHER text proves nothing for this one"))
  (let [o (queue/queue-outcome "wrap now" busy-goal)]
    (is (= :unconfirmed (:delivery o)) "an empty composer alone is not proof")
    (is (seq (:tail o))))
  (let [o (queue/queue-outcome "wrap now" with-draft)]
    (is (= :not-queued (:delivery o)))
    (is (= "half a sentence" (:composer o)))
    (is (seq (:tail o)))))

;;; Boundary, against the scripted host held busy

(def ^:private marker "  ⎿  Queued · ctrl+x ctrl+s to send now")

(defn- busy-host
  "The scripted host with %9 busy for good. With QUEUES? the screen draws a
   line submitted while busy the way Claude Code 2.1.330 does: `❯ text` over
   the Queued marker, above the spinner."
  ([] (busy-host false))
  ([queues?]
   (let [{:keys [state host]} (ct/scripted-host {:tokens 450000 :goal? false})
         tmux! (:tmux! host)]
     (swap! state assoc :busy-polls Long/MAX_VALUE)
     {:state state
      :host (assoc host :tmux! (fn queue-tmux
                                 ([argv] (queue-tmux argv nil))
                                 ([argv stdin]
                                  (let [r (tmux! argv stdin)]
                                    (when (= ["send-keys" "Enter"] [(first argv) (last argv)])
                                      ;; still busy after the submit: the turn did not end
                                      (swap! state assoc :busy-polls Long/MAX_VALUE))
                                    (if (and queues? (= "capture-pane" (first argv)) (seq (:sent @state)))
                                      (update r :out #(str (str/join "\n" (mapcat (fn [t] [(str "❯ " t) marker ""]) (:sent @state)))
                                                           "\n" %))
                                      r)))))})))

(defn- keys-sent [state] (filterv #(= "send-keys" (first %)) (:argv @state)))

(deftest without-queue-a-busy-pane-is-still-skipped
  (let [{:keys [state host]} (busy-host)
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "x" :wait-idle? false))]
    (is (= [:skipped :busy] [(:status job) (:reason job)]))
    (is (empty? (:sent @state)))
    (is (empty? (keys-sent state)))))

(deftest queue-types-into-a-busy-pane-and-reports-queued
  (let [{:keys [state host]} (busy-host true)
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap now" :queue? true
                                        :wait-idle? false))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (= :queued (:delivery job)))
    (is (true? (:delivered job)))
    (is (= :queue (:typed-step job)))
    (is (= ["wrap now"] (:sent @state)) "one Enter, the text only")
    (is (= [["send-keys" "-t" "%9" "-l" "wrap now"] ["send-keys" "-t" "%9" "Enter"]] (keys-sent state))
        "insert mode already: no `i`")))

(deftest an-empty-composer-without-the-marker-is-unconfirmed
  (let [{:keys [host]} (busy-host false)
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap now" :queue? true))]
    (is (= [:done :unconfirmed false] [(:status job) (:delivery job) (:delivered job)])
        (pr-str (dissoc job :steps)))))

(deftest queue-refuses-with-text-at-the-prompt
  (let [{:keys [state host]} (busy-host true)]
    (swap! state assoc :human "a human draft")
    (let [job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap now" :queue? true))]
      (is (= [:skipped :human-typing] [(:status job) (:reason job)]) (pr-str (dissoc job :steps)))
      (is (= "a human draft" (get-in job [:error :input])))
      (is (empty? (keys-sent state)) "not one key was sent"))))

(deftest queue-refuses-multi-line-text
  (let [{:keys [state host]} (busy-host true)
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "one\ntwo" :queue? true))]
    (is (= [:failed :multi-line-queue] [(:status job) (:reason job)]))
    (is (empty? (keys-sent state)))))

(deftest queue-enters-insert-mode-first-in-vim-normal-mode
  (let [{:keys [state host]} (busy-host true)
        tmux! (:tmux! host)
        host (assoc host :tmux! (fn normal-tmux
                                  ([argv] (normal-tmux argv nil))
                                  ([argv stdin]
                                   (cond-> (tmux! argv stdin)
                                     (= "capture-pane" (first argv))
                                     (update :out str/replace "-- INSERT --" "-- NORMAL --")))))
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap now" :queue? true))]
    (is (= :queued (:delivery job)) (pr-str (dissoc job :steps)))
    (is (= [["send-keys" "-t" "%9" "i"]
            ["send-keys" "-t" "%9" "-l" "wrap now"]
            ["send-keys" "-t" "%9" "Enter"]]
           (keys-sent state))
        "i, then the text, then one Enter")))

(deftest a-dialog-on-a-busy-pane-is-never-typed-into
  (let [{:keys [state host]} (busy-host true)
        tmux! (:tmux! host)
        host (assoc host :tmux! (fn dialog-tmux
                                  ([argv] (dialog-tmux argv nil))
                                  ([argv stdin]
                                   (cond-> (tmux! argv stdin)
                                     (= "capture-pane" (first argv))
                                     (update :out str "\n Do you want to proceed?\n ❯ 1. Yes\n   2. No\n")))))
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap now" :queue? true))]
    (is (= [:skipped :open-dialog] [(:status job) (:reason job)]) (pr-str (dissoc job :steps)))
    (is (empty? (keys-sent state)))))
