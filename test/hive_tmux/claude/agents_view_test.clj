(ns hive-tmux.claude.agents-view-test
  "Card 20261120201007-44c3d904: a pane that fell back to the `claude agents`
   list (its background session exited) is never typed into, and a
   background-work pill (`2 shells`) is never read as someone's input.
   Screens use the strings Claude Code 2.1.337 draws (read from its binary);
   jobs run against the scripted host of `compact-test`, no tmux."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-tmux.claude.compact :as compact]
            [hive-tmux.claude.compact-test :as ct]
            [hive-tmux.claude.screen :as screen]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def agents-list-screen
  "The shape friction 20261120200909-5708ce91 reported on %9."
  ["  ● peer one                                   exited"
   "That session exited. Press Enter to resume it"
   "   388197 tokens · ◎ /goal active (3m)"
   "──────────────────────────────── peer one ─"
   "❯\u00a0\u001b[2mdescribe a task for a new session\u001b[0m"
   "────────────────────────────────"
   "  66 awaiting input · claude agents"])

(def shells-screen
  ["● Done."
   "✻ Worked for 2s"
   "   120000 tokens"
   "──────────────── peer one ─"
   "❯\u00a0                                                      · 2 shells"
   "────────────────"
   "  -- INSERT -- ⏵⏵ auto mode on · 2 shells"])

(deftest the-agents-list-is-read-as-a-view-not-a-prompt
  (let [s (screen/read-screen agents-list-screen)]
    (is (= {:kind :agents-list :exited? true
            :evidence "That session exited. Press Enter to resume it"}
           (:agents-view s))))
  (testing "the list without an exit notice is still the list"
    (is (= {:kind :agents-list :exited? false :evidence "describe a task for a new session"}
           (:agents-view (screen/read-screen (assoc agents-list-screen 1 "")))))))

(deftest a-normal-pane-has-no-agents-view
  (is (nil? (:agents-view (screen/read-screen shells-screen))))
  (testing "a reply that quotes the mark high in the conversation is conversation"
    (is (nil? (:agents-view (screen/read-screen
                             (into ["● It said: That session exited. Press Enter to resume it"
                                    "" "a" "b" "c" "d" "e" "f" "g" "h"]
                                   shells-screen)))))))

(deftest a-shells-pill-is-not-input
  (testing "the pill drawn on the prompt row"
    (is (nil? (:input (screen/read-screen shells-screen)))))
  (testing "the pill on a line of its own inside the box"
    (is (nil? (:input (screen/read-screen
                       (vec (concat (subvec shells-screen 0 4) ["❯\u00a0" "   · 2 shells · 1 monitor"]
                                    (subvec shells-screen 5))))))))
  (testing "typed text stays input, and so does a pill after it"
    (is (= "deploy now" (:input (screen/read-screen (assoc shells-screen 4 "❯ deploy now        · 2 shells")))))
    (is (= "fix 2 shells" (:input (screen/read-screen (assoc shells-screen 4 "❯ fix 2 shells"))))))
  (is (screen/pill-line? "· 2 shells · 1 monitor"))
  (is (screen/pill-line? "3 background agents"))
  (is (not (screen/pill-line? "shells")))
  (is (not (screen/pill-line? "kill 2 shells"))))

(defn- on-screen
  "The scripted host of `compact-test`, its pane showing LINES."
  [lines]
  (let [{:keys [state host]} (ct/scripted-host {:tokens 450000 :goal? true})]
    {:state state
     :host (assoc host :tmux! (let [tmux! (:tmux! host)]
                                (fn f
                                  ([argv] (f argv nil))
                                  ([argv stdin]
                                   (if (= "capture-pane" (first argv))
                                     (do (swap! state update :argv conj argv)
                                         {:exit 0 :out (str/join "\n" lines) :err ""})
                                     (tmux! argv stdin))))))}))

(deftest compact-refuses-an-exited-session-and-types-nothing
  (let [{:keys [state host]} (on-screen agents-list-screen)
        job (compact/start! "%9" (assoc ct/fast :host host :force? true))]
    (is (= [:skipped :session-exited] [(:status job) (:reason job)]) (pr-str (dissoc job :steps)))
    (is (true? (get-in job [:error :agents-view :exited?])))
    (is (str/includes? (str (get-in job [:error :hint])) "%9"))
    (is (empty? (:sent @state)))
    (is (not-any? #(= "send-keys" (first %)) (:argv @state)) "not even the Enter that would resume it")))

(deftest say-refuses-an-exited-session-and-types-nothing
  (doseq [wait-idle? [true false]]
    (let [{:keys [state host]} (on-screen agents-list-screen)
          job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "wrap up" :wait-idle? wait-idle?))]
      (is (= [:skipped :session-exited] [(:status job) (:reason job)]) (pr-str (dissoc job :steps)))
      (is (not-any? #(#{"send-keys" "paste-buffer"} (first %)) (:argv @state))))))

(deftest the-human-guard-names-the-exited-session
  (is (= :session-exited
         (:reason (compact/human-guard {:agents-view {:kind :agents-list :exited? true}})))))

(deftest say-delivers-beside-a-shells-pill
  ;; Friction 20261120195844-769d373c: an empty prompt with `· 2 shells` in
  ;; the box was read as pending input and the say was skipped.
  (let [{:keys [state host]} (ct/scripted-host {:tokens 100000 :goal? false})
        tmux! (:tmux! host)
        host (assoc host :tmux! (fn f
                                  ([argv] (f argv nil))
                                  ([argv stdin]
                                   (let [r (tmux! argv stdin)]
                                     (if (= "capture-pane" (first argv))
                                       (update r :out str/replace "\n────────────\n  -- INSERT"
                                               "\n   · 2 shells\n────────────\n  -- INSERT")
                                       r)))))
        job (compact/start! "%9" (assoc ct/fast :host host :kind :say :text "next card"))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (= ["next card"] (:sent @state)))))
