(ns hive-tmux.claude.compact-queue-time-test
  "What a compact job remembers from the moment it was queued, and when it may
   be cancelled: the session it was queued on (pane ids are reused after a
   restart), the goal the pane had then, and a cancel once the compaction ran
   (frictions 20261121215246-181557dd, 20261125121909-0bd1d993,
   20261124131625-612514ed). Against the scripted host of `compact-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-tmux.claude.compact :as compact]
            [hive-tmux.claude.compact-test :as ct]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(deftest session-moved-is-a-pure-comparison
  (is (true? (compact/session-moved? {:session-id "a"} {:session-id "b"})))
  (is (false? (compact/session-moved? {:session-id "a"} {:session-id "a"})))
  (is (false? (compact/session-moved? {} {:session-id "b"})) "a job queued with no session follows the pane")
  (is (false? (compact/session-moved? {:session-id "a"} {})) "an unread row proves nothing")
  (is (false? (compact/session-moved? {:session-id "a" :compacted? true} {:session-id "b"}))
      "once compacted, the re-seed goes to the pane the job compacted"))

(deftest a-pane-that-shows-another-session-is-skipped-and-nothing-is-typed
  (let [{:keys [state host]} (ct/scripted-host {:tokens 450000 :goal? false})
        calls (atom 0)
        ;; The first read is the queue-time one; the pane is another session after it.
        host (assoc host :sessions
                    (fn [] [{:pid 200 :sessionId (if (<= (swap! calls inc) 1) "sid-1" "sid-2")
                             :name "peer one" :cwd "/srv/peer" :status "idle" :updatedAt 1}]))
        job (compact/start! "%9" (assoc ct/fast :host host))]
    (is (= [:skipped :session-changed] [(:status job) (:reason job)]) (pr-str (dissoc job :steps)))
    (is (= "sid-1" (get-in job [:error :queued-session])))
    (is (= "sid-2" (get-in job [:error :session-now])))
    (is (empty? (:sent @state)) "nothing was typed into the other session")))

(deftest a-compacted-job-may-be-cancelled-so-a-say-can-reseed
  (testing "before it compacted, a typed step still refuses"
    (is (= {:refuse :already-typed :step :compact}
           (compact/cancel-verdict {:status :running :typed-step :compact}))))
  (testing "after the compaction ran and the job still waits, the cancel is allowed"
    (is (true? (:cancel? (compact/cancel-verdict {:status :running :typed-step :compact :compacted? true})))))
  (testing "an ended job is not active"
    (is (= :not-active (:refuse (compact/cancel-verdict {:status :done :compacted? true}))))
    (is (= :already-typed (:refuse (compact/cancel-verdict {:status :done :typed-step :compact :compacted? true}))))))

(deftest a-goal-that-ended-before-the-capture-is-restored-from-queue-time
  (let [{:keys [state host]} (ct/scripted-host {:tokens 450000 :goal? true
                                                :transcript [(#'ct/goal-line ct/goal-text)]})
        reads (atom 0)
        tmux! (:tmux! host)
        ;; Capture 1 is the queue-time read (goal active); the goal ends at the
        ;; wrap turn's boundary, before the job reaches its goal capture.
        host (assoc host :tmux!
                    (fn [argv & more]
                      (when (and (= "capture-pane" (first argv)) (= 2 (swap! reads inc)))
                        (swap! state assoc :goal? false))
                      (apply tmux! argv more)))
        job (compact/start! "%9" (assoc ct/fast :host host))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (= ct/goal-text (:queue-goal job)))
    (is (= (str "/goal " ct/goal-text) (last (:sent @state))) "the goal comes back after the re-seed")))

(deftest the-screen-proves-a-compaction-when-nothing-else-can
  (is (= 1 (compact/compacted-screen-count ["x" "✻ Conversation compacted (ctrl+o for history)"])))
  (is (= {:by :screen} (compact/screen-compacted 0 ["✻ Conversation compacted"])))
  (is (nil? (compact/screen-compacted 1 ["✻ Conversation compacted"])) "a line from an earlier compaction proves nothing")
  (is (nil? (compact/screen-compacted nil ["✻ Conversation compacted"]))))
