(ns hive-tmux.agy.say
  "Submit one prompt to an Antigravity CLI (`agy`) pane, under the same input
   contract a Claude pane gets: never type over someone's draft, never type
   into a dialog, never type into a working turn unless told to skip the wait.

   `agy` takes a prompt from its composer box and Enter submits it, so the
   send is literal text + Enter. Nothing is typed until the screen proves the
   box is free; the confirmation is the pane starting to work (or the text
   landing in its box), never a guess.

   Strata:
     Promote   verdict   pure: screen facts + opts -> what to do
     Pipeline  say!      wait, type, confirm, through the host port

   Every effect (tmux, clock, sleep) goes through the host port."
  (:require [clojure.string :as str]
            [hive-tmux.agy.screen :as agy]
            [hive-tmux.claude.panes :as panes]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def defaults
  {:poll-ms 2000
   ;; A busy agy pane is waited out this long for an idle composer.
   :idle-timeout-ms (* 5 60 1000)
   ;; Once typed, the pane is given this long to show it took the send.
   :start-timeout-ms (* 15 1000)})

(defn verdict
  "What a send to the pane of FACTS does now: {:send? true}, {:wait reason},
   or {:refuse reason ...}. A dialog is never waited out (keys would answer
   it); a draft is never typed over. An unreadable screen refuses rather than
   risk a blind key."
  [facts {:keys [wait-idle?]}]
  (cond
    (agy/dialog? facts) {:refuse :open-dialog :dialog (:dialog facts)}
    (:input facts) {:refuse :human-typing :input (:input facts)}
    (not (agy/readable? facts)) {:refuse :unreadable-screen}
    (= :idle (:status facts)) {:send? true}
    (false? wait-idle?) {:refuse :busy :activity (:activity facts)}
    :else {:wait :busy :activity (:activity facts)}))

(defn- observe
  "The row of REF through H, agy panes included."
  [h ref]
  (panes/pane h ref {:provider :all}))

(defn- facts-of [row]
  (select-keys row [:status :input :dialog :activity :busy?]))

(defn- stop!
  "End STATE :skipped for REASON with DATA. Nil."
  [state reason data]
  (swap! state assoc :status :skipped :reason reason :error data)
  nil)

(defn send!
  "Type TEXT into PANE-ID as literal keys, then Enter. True when tmux took
   both; false otherwise, with the job ended :failed and the reason under
   :error. Never truthy on a failure: the caller marks the job delivered on
   a truthy answer."
  [{:keys [tmux!] :as h} pane-id text]
  (let [{:keys [exit err]} (tmux! ["send-keys" "-t" pane-id "-l" text])]
    (if-not (zero? exit)
      (do (swap! (:state h) assoc :status :failed
                 :error {:reason :key-delivery-failed :pane pane-id :exit exit :stderr err})
          false)
      (do ((:sleep! h) 150)
          (let [{:keys [exit err]} (tmux! ["send-keys" "-t" pane-id "Enter"])]
            (if (zero? exit)
              true
              (do (swap! (:state h) assoc :status :failed
                         :error {:reason :enter-failed :pane pane-id :exit exit :stderr err
                                 :hint "the text is in the composer; press Enter by hand"})
                  false)))))))

(defn say!
  "Submit OPTS :text to the pane REF names. Done once the pane starts working
   on it, or once the text is read back in its composer (a pane that answers
   in under one poll looks idle again). STOP is the verdict that refused or
   timed out, if any."
  [h state ref opts]
  (let [{:keys [poll-ms idle-timeout-ms start-timeout-ms]} (merge defaults opts)
        text (some-> (:text opts) str/trim not-empty)
        {:keys [now-ms sleep!] :as h} (assoc h :state state)
        wait? (not (false? (:wait-idle? opts)))]
    (if-not text
      (do (swap! state assoc :status :failed :reason :no-text) @state)
      (let [row (observe h ref)
            v (verdict (facts-of row) {:wait-idle? wait?})]
        (cond
          (nil? row) (stop! state :no-such-pane {:ref ref})

          (:refuse v)
          (stop! state (:refuse v)
                 (cond-> {:pane (:pane row) :last (facts-of row)
                          :hint (case (:refuse v)
                                  :open-dialog (str "A dialog is open on " (:pane row)
                                                    "; answer it (or dismiss it) before sending.")
                                  :human-typing (str "Text stands at the prompt of " (:pane row)
                                                     " and was not typed over. Send or clear it, then retry.")
                                  :busy (str (:pane row) " is working and wait_idle=false.")
                                  :unreadable-screen (str (:pane row) " shows no agy composer box; nothing was typed."))}
                   (:dialog v) (assoc :dialog (:dialog v))
                   (:input v) (assoc :input (:input v))
                   (:activity v) (assoc :activity (:activity v))))

          :else
          (let [;; The wait is its own step, so a supervisor sees why it took time.
                _ (when (:wait v)
                    (swap! state update :steps conj {:step :wait-idle :activity (:activity v)}))
                ready (if-not (:wait v)
                        ;; Already a proven idle composer: the send goes now.
                        (facts-of row)
                        (loop [deadline (+ (now-ms) idle-timeout-ms)]
                          (sleep! poll-ms)
                          (let [f (facts-of (observe h ref))]
                            (cond (agy/idle? f) f
                                  (agy/dialog? f) {:dialog (:dialog f) :status :waiting}
                                  (>= (now-ms) deadline) nil
                                  :else (recur deadline)))))]
            (cond
              ;; The pane came to rest while waiting: fall through to the send.
              (= :idle (:status ready))
              (do (swap! state assoc :typed-step :say)
                  (when (send! h (:pane row) text)
                    (swap! state update :steps conj {:step :say :sent text})
                    (let [ack (loop [deadline (+ (now-ms) start-timeout-ms)]
                                (sleep! poll-ms)
                                (let [f (facts-of (observe h ref))]
                                  (cond (:busy? f) :started
                                        ;; The sent text still in the box: Enter was not taken.
                                        (= text (:input f)) :in-composer
                                        (:input f) nil
                                        (>= (now-ms) deadline) nil
                                        :else (recur deadline))))]
                      (swap! state merge
                             (cond-> {:status :done :delivered true :started? (= :started ack)}
                               (= :in-composer ack)
                               (assoc :in-composer? true
                                      :hint (str "The text stands in the composer of " (:pane row)
                                                 "; Enter was not taken. Press Enter there, or clear it.")))))))

              (:dialog (or ready v))
              (stop! state :open-dialog {:pane (:pane row) :dialog (:dialog ready)
                                         :hint (str "A dialog opened on " (:pane row) " while waiting; nothing was typed.")})

              ;; Timed out waiting for rest. A draft that appeared meanwhile is
              ;; reported as such: it is what a sender would type over.
              :else
              (let [f (facts-of (observe h ref))]
                (stop! state (if (:input f) :human-typing :busy)
                       (cond-> {:pane (:pane row) :waited-ms idle-timeout-ms :last f}
                         (:input f) (assoc :input (:input f))))))))
        @state))))
