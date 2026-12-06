(ns hive-tmux.agy.panes-test
  ":agy panes end to end through the host port: inventory (never joined to
   Claude session files), `read` and `say`, with the guards that keep a sender
   from typing over a person or into a dialog.

   The host is a stub over the agy fixtures: no tmux, no ~/.claude, no clock.
   Nothing is sent to a real pane. No `with-redefs`: the agy behaviour is
   reached through the same port a live pane uses."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-tmux.agy.say :as agy-say]
            [hive-tmux.claude.compact :as compact]
            [hive-tmux.claude.host :as host]
            [hive-tmux.claude.panes :as panes]
            [hive-tmux.claude.registry :as registry]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn- fixture
  [name]
  (str/split-lines (slurp (io/resource (str "hive_tmux/agy/fixtures/" name ".txt")))))

(def ^:private pane-line
  "%3\t1\t3\t1\t201461\tagy\t/srv/peer\tcartan\t/dev/pts/9")

(def ^:private claude-line
  "%9\t1\t1\t1\t100\tclaude\t/srv/peer\tpeer one\t/dev/pts/1")

(def ^:private claude-screen
  "A Claude peer at rest, so the sweep has something to compact."
  (str/join "\n" ["\u273b Worked for 2s" "   450000 tokens" "\u276f "]))

(defn- draw
  "SCREEN as text, with TYPED drawn at its prompt row when there is any."
  [screen typed]
  (let [screen (vec screen)
        shown (if (str/blank? typed)
                screen
                (if-let [i (last (filter #(= ">" (nth screen %)) (range (count screen))))]
                  (assoc screen i (str "> " typed))
                  screen))]
    (str/join "\n" shown)))

(defn- stub
  "A host whose pane %3 runs agy and whose pane %9 runs Claude.

   SCREENS is a queue of screen captures for %3: each read takes the next one
   and the last repeats, so a pane can go idle -> busy -> back. Whatever is
   typed is drawn at the prompt and, on Enter, recorded in :sent.

   :sessions and :transcript are recorded when reached, so a test can prove an
   agy read never touches Claude's files."
  ([screens] (stub screens {}))
  ([screens {:keys [panes keys-fail] :or {panes [pane-line claude-line] keys-fail #{}}}]
   (let [queue (atom (if (sequential? (first screens)) (vec screens) [screens]))
         calls (atom [])
         st (atom {:screen (vec (first @queue)) :typed "" :sent [] :clock 0})]
     {:state st
      :calls calls
      :host
      {:tmux! (fn tmux!
                ([argv] (tmux! argv nil))
                ([argv _stdin]
                 (swap! calls conj argv)
                 (case (first argv)
                   "list-panes" {:exit 0 :err "" :out (str/join "\n" panes)}
                   "capture-pane" (if (some #{"%9"} argv)
                                    {:exit 0 :err "" :out claude-screen}
                                    (let [next-screen (let [[s & more] @queue]
                                                        (when (seq more) (reset! queue (vec more)))
                                                        (vec s))]
                                      (swap! st assoc :screen next-screen)
                                      {:exit 0 :err "" :out (draw next-screen (:typed @st))}))
                   "send-keys" (let [[_ _ _ & ks] argv
                                     which (if (= ["Enter"] ks) :enter :literal)]
                                 (if (keys-fail which)
                                   {:exit 1 :out "" :err "can't find pane: %3"}
                                   (do (cond (and (= :enter which) (keys-fail :enter-ignored)) nil
                                             (= :enter which)
                                             (do (swap! st assoc :sent (conj (:sent @st) (:typed @st)))
                                                 (swap! st assoc :typed ""))
                                             (= "-l" (first ks)) (swap! st update :typed str (second ks)))
                                       {:exit 0 :out "" :err ""})))
                   {:exit 0 :out "" :err ""})))
       :sessions (fn [] [{:pid 100 :sessionId "sid-claude" :name "peer one"
                          :cwd "/srv/peer" :status "idle" :updatedAt 1}])
       :transcript (fn [_ _] [])
       :sleep! (fn [ms] (swap! st update :clock + ms))
       :now-ms (fn [] (:clock @st))}})))

;; -------------------------------------------------------------- identity

(deftest only-an-agy-foreground-command-is-an-agy-pane
  (is (true? (panes/agy-pane? {:command "agy"})))
  (doseq [c [nil "" "bash" "claude" "codex" "antigravity" "agy-helper"]]
    (is (false? (panes/agy-pane? {:command c})) (pr-str c)))
  (is (true? (panes/agy-pane? {:command "agy" :title "codex"})) "the title is no evidence"))

;; -------------------------------------------------------------- inventory

(deftest agy-inventory-carries-screen-facts-and-no-session-join
  (let [{:keys [host calls]} (stub (fixture "agy-idle"))
        row (first (panes/panes host {:provider :agy}))]
    (is (= :agy (:provider row)))
    (is (= :idle (:status row)))
    (is (false? (:busy? row)))
    (is (nil? (:input row)))
    (is (nil? (:dialog row)))
    (is (= #{:read-screen :say} (:capabilities row)))
    (is (true? (:unjoined? row)))
    (is (= "201461" (:pane-pid row)))
    (is (= "cartan" (:title row)))
    (is (= "agy" (:command row)))
    (is (= 201461 (:pid row)) "its own pid, which the own-pane guard reads")
    (doseq [k [:name :session-id :ctx-tokens :goal-active? :tty]]
      (is (not (contains? row k)) (name k)))
    (is (not-any? #(= :sessions %) @calls) "no Claude session file was read")))

(deftest agy-inventory-reads-its-screen
  (let [{:keys [host calls]} (stub (fixture "agy-busy-working"))
        row (first (panes/panes host {:provider :agy :lines 7}))]
    (is (= :busy (:status row)))
    (is (= "\u28bd  Working..." (:activity row)))
    (is (= ["capture-pane" "-p" "-e" "-t" "%3" "-S" "-7"] (second @calls)))))

(deftest a-dialog-reaches-the-row
  (let [{:keys [host]} (stub (fixture "menu-dialog"))
        row (first (panes/panes host {:provider :agy}))]
    (is (= :waiting (:status row)))
    (is (= :menu (get-in row [:dialog :kind])))))

(deftest all-providers-are-listed-together-and-filter-independently
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (is (= [["%3" :agy] ["%9" :claude]]
           (mapv (juxt :pane :provider) (panes/panes host {:provider :all :lines 2}))))
    (is (= ["%3"] (mapv :pane (panes/panes host {:provider :agy}))))
    (is (= ["%9"] (mapv :pane (panes/panes host {:provider :claude}))))
    (is (= {"%9" :claude} (into {} (map (juxt :pane :provider) (panes/panes host))))
        "the internal default stays Claude only")))

(deftest an-unsupported-provider-is-refused
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (is (= {:provider :x} (ex-data (try (panes/panes host {:provider :x})
                                        (catch clojure.lang.ExceptionInfo e e)))))))

(deftest mcp-panes-accepts-agy-as-a-word
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (is (r/err? (registry/dispatch {:command "panes" :pane_provider "unknown"})))
      (is (str/includes? (get-in (registry/dispatch {:command "help"})
                                 [:ok :commands "panes" :doc])
                         "agy")
          "agy is a documented filter")
      (let [result (registry/dispatch {:command "panes" :pane_provider "agy"})]
        (is (not (r/err? result)))
        (is (= ["%3"] (mapv :pane (get-in result [:ok :panes]))))))))

;; -------------------------------------------------------------- read

(deftest read-of-an-agy-pane-strips-the-chrome
  (let [{:keys [host calls]} (stub (fixture "agy-busy-working"))]
    (binding [host/*host* host]
      (let [{:keys [ok]} (registry/dispatch {:command "read" :pane "%3" :lines 4})]
        (is (= :agy (:provider ok)))
        (is (= :busy (:status ok)))
        (is (= "\u28bd  Working..." (:activity ok)))
        (is (= :terminal (:screen-format ok)))
        (is (not-any? #(str/includes? % "Working...") (:screen ok)))
        (is (not-any? #(str/starts-with? % "\u2502") (:screen ok)))
        (is (not (contains? ok :last-assistant)))
        (is (not (contains? ok :name)))
        (is (not (contains? ok :goal-active?)))))
    (is (not-any? #(= :transcript %) @calls))))

(deftest read-of-an-agy-pane-without-strip-keeps-the-text
  (let [{:keys [host]} (stub (fixture "agy-draft"))]
    (binding [host/*host* host]
      (let [{:keys [ok]} (registry/dispatch {:command "read" :pane "%3" :lines 3 :strip_chrome false})]
        (is (= "don't push yet, wait for my review" (:input ok)))
        (is (some #(str/includes? % "wait for my review") (:screen ok)))))))

(deftest read-of-an-agy-dialog-shows-the-question
  (let [{:keys [host]} (stub (fixture "agy-confirm"))]
    (binding [host/*host* host]
      (let [{:keys [ok]} (registry/dispatch {:command "read" :pane "%3" :lines 40})]
        (is (= :waiting (:status ok)))
        (is (= :confirm (get-in ok [:dialog :kind])))))))

;; -------------------------------------------------------------- say guards

(def ^:private another "coordinator:999999")

(deftest say-refuses-text-standing-at-the-prompt
  (let [{:keys [host state]} (stub (fixture "agy-draft"))]
    (binding [host/*host* host]
      (let [result (registry/dispatch {:command "say" :pane "%3" :text "hello" :_caller_id another})]
        (is (= :tmux/human-typing (:error result)))
        (is (= "don't push yet, wait for my review" (:input result)))
        (is (string? (:hint result)))))
    (is (empty? (:sent @state)))
    (is (not-any? #(some #{"-l"} %) (:argv @state)) "not one key was sent")))

(deftest say-refuses-an-open-dialog
  (doseq [screen ["menu-dialog" "agy-confirm"]]
    (testing screen
      (let [{:keys [host state]} (stub (fixture screen))
            result (binding [host/*host* host]
                     (registry/dispatch {:command "say" :pane "%3" :text "hello" :_caller_id another}))]
        (is (= :tmux/open-dialog (:error result)))
        (is (some? (:dialog result)))
        (is (string? (:hint result)))
        (is (empty? (:sent @state)) "keys would answer the dialog")))))

(deftest say-refuses-the-callers-own-pane
  ;; Pane %3 is pid 201461: the coordinator whose session it is cannot type
  ;; into it, the same guard Claude panes get.
  (let [{:keys [host state]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (let [result (registry/dispatch {:command "say" :pane "%3" :text "hello"
                                       :_caller_id "coordinator:201461"})]
        (is (= :tmux/own-pane (:error result)))
        (is (= "%3" (:pane result)))
        (is (string? (:why result)))))
    (is (empty? (:sent @state)))))

(deftest say-refuses-an-unresolvable-caller
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (is (= :tmux/unresolvable-caller
             (:error (registry/dispatch {:command "say" :pane "%3" :text "hello"
                                         :_caller_id "coordinator:not-a-token"})))))))

(deftest say-needs-a-text-and-a-pane
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (is (= :tmux/no-text (:error (registry/dispatch {:command "say" :pane "%3"}))))
      (is (= :tmux/no-pane (:error (registry/dispatch {:command "say" :text "hi"}))))
      (is (= :tmux/no-such-pane (:error (registry/dispatch {:command "say" :pane "%404" :text "hi"})))))))

;; -------------------------------------------------------------- say works

(deftest say-types-the-text-and-confirms-the-turn-started
  ;; start! reads the row once, then say! observes: two idle screens precede
  ;; the busy one.
  (let [{:keys [host state]} (stub [(fixture "agy-idle") (fixture "agy-idle")
                                    (fixture "agy-busy-working")])
        ended (atom nil)
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "close the loop"
                                    :sync? true :on-end #(reset! ended %)}))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (true? (:delivered job)))
    (is (true? (:started? job)))
    (is (= ["close the loop"] (:sent @state)))
    (is (= :say (:kind job)))
    (is (= :done (:status @ended)) "on-end fired, so the tmux-job sense can fire")))

(deftest say-keeps-the-text-whole
  (let [{:keys [host state]} (stub [(fixture "agy-idle") (fixture "agy-idle")
                                    (fixture "agy-busy-working")])]
    (binding [host/*host* host]
      (let [job (compact/start! "%3" {:host host :kind :say :text "  spaced  text  " :sync? true})]
        (is (= :done (:status job)))
        (is (= ["spaced  text"] (:sent @state)))))))

(deftest a-failed-key-delivery-is-never-reported-delivered
  ;; tmux refuses the literal keys (pane gone, server error): the job ends
  ;; :failed :key-delivery-failed, and nothing claims the text arrived.
  (let [{:keys [host state calls]} (stub (fixture "agy-idle") {:keys-fail #{:literal}})
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "close the loop" :sync? true}))]
    (is (= :failed (:status job)) (pr-str (dissoc job :steps)))
    (is (= :key-delivery-failed (get-in job [:error :reason])))
    (is (= 1 (get-in job [:error :exit])))
    (is (not (:delivered job)) "a refused send is not a delivery")
    (is (not (contains? job :started?)))
    (is (not-any? #(= :say (:step %)) (:steps job)) "no :say step is recorded")
    (is (empty? (:sent @state)))
    (is (not-any? #(= ["send-keys" "-t" "%3" "Enter"] %) @calls) "Enter is not pressed after a failed type")))

(deftest a-failed-enter-is-never-reported-delivered
  (let [{:keys [host state]} (stub (fixture "agy-idle") {:keys-fail #{:enter}})
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "close the loop" :sync? true}))]
    (is (= :failed (:status job)) (pr-str (dissoc job :steps)))
    (is (= :enter-failed (get-in job [:error :reason])))
    (is (not (:delivered job)))
    (is (empty? (:sent @state)))))

(deftest text-left-in-the-composer-is-not-a-started-turn
  ;; Enter was sent but not taken: the text still stands in the box. The send
  ;; reached the composer, the turn did not start, and the job says so.
  (let [{:keys [host state]} (stub (fixture "agy-idle") {:keys-fail #{:enter-ignored}})
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "close the loop" :sync? true
                                    :start-timeout-ms 4000 :poll-ms 1000}))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (false? (:started? job)))
    (is (true? (:in-composer? job)))
    (is (string? (:hint job)))
    (is (empty? (:sent @state)))))

(deftest say-on-a-busy-pane-waits-for-the-composer
  (let [{:keys [host state]} (stub [(fixture "agy-busy-working") (fixture "agy-busy-working")
                                    (fixture "agy-idle") (fixture "agy-busy-working")])
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "go on" :sync? true}))]
    (is (= :done (:status job)) (pr-str (dissoc job :steps)))
    (is (= ["go on"] (:sent @state)))
    (is (= :wait-idle (:step (first (:steps job)))) "the wait is its own step")))

(deftest say-with-wait-idle-false-skips-a-busy-pane
  (let [{:keys [host state]} (stub (fixture "agy-busy-working"))
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "go on"
                                    :sync? true :wait-idle? false}))]
    (is (= [:skipped :busy] [(:status job) (:reason job)]))
    (is (empty? (:sent @state)))))

(deftest a-busy-pane-that-never-rests-times-out-without-typing
  (let [{:keys [host state]} (stub (fixture "agy-busy-working"))
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "go on" :sync? true
                                    :idle-timeout-ms 10000 :poll-ms 1000}))]
    (is (= [:skipped :busy] [(:status job) (:reason job)]))
    (is (str/includes? (get-in job [:error :last :activity]) "Working..."))
    (is (empty? (:sent @state)))))

(deftest a-dialog-opening-during-the-wait-stops-the-send
  (let [{:keys [host state]} (stub [(fixture "agy-busy-working") (fixture "menu-dialog")])
        job (binding [host/*host* host]
              (compact/start! "%3" {:host host :kind :say :text "go on" :sync? true}))]
    (is (= [:skipped :open-dialog] [(:status job) (:reason job)]))
    (is (= 1 (get-in job [:error :dialog :highlighted])) "the dialog is reported")
    (is (empty? (:sent @state)))))

(deftest compact-and-goal-are-unsupported-on-an-agy-pane
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (doseq [params [{:command "compact" :pane "%3" :force true}
                      {:command "goal" :pane "%3" :goal "work"}
                      {:command "answer" :pane "%3" :option "1" :_caller_id another}
                      {:command "compact" :pane "%3" :dry_run true}]]
        (testing (pr-str params)
          (let [result (registry/dispatch params)]
            (is (r/err? result) (pr-str result))
            (is (= :tmux/unsupported-provider (:error result)) (pr-str result))))))))

(deftest a-compact-sweep-leaves-agy-panes-alone
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (let [{:keys [ok]} (registry/dispatch {:command "compact" :dry_run true :threshold 1})]
        (is (= ["%9"] (mapv :pane (:would-compact ok))))))))

;; -------------------------------------------------------------- say! unit

(deftest verdict-refuses-rather-than-guesses
  (is (= {:send? true} (agy-say/verdict {:status :idle} {})))
  (is (= :open-dialog (:refuse (agy-say/verdict {:status :waiting :dialog {}} {}))))
  (is (= :human-typing (:refuse (agy-say/verdict {:status :idle :input "x"} {}))))
  (is (= :unreadable-screen (:refuse (agy-say/verdict {} {}))))
  (is (= :busy (:refuse (agy-say/verdict {:status :busy} {:wait-idle? false}))))
  (is (= :busy (:wait (agy-say/verdict {:status :busy} {}))))
  (testing "a dialog outranks a draft"
    (is (= :open-dialog (:refuse (agy-say/verdict {:status :waiting :dialog {} :input "x"} {}))))))

(deftest an-empty-text-is-refused
  (let [{:keys [host]} (stub (fixture "agy-idle"))]
    (binding [host/*host* host]
      (is (= :tmux/no-text (:error (registry/dispatch {:command "say" :pane "%3" :text "   "})))))))
