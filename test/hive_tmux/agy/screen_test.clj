(ns hive-tmux.agy.screen-test
  "hive-tmux.agy.screen: the facts an Antigravity CLI (`agy`) pane proves.

   The fixtures under `hive_tmux/agy/fixtures` are captures of live agy 1.5.24
   panes on 2026-12-05 (menu-dialog and busy-spinner are literal captures); the
   small idle/busy/draft/queued/confirm ones keep the same measured anatomy so
   the shapes stay readable.

   Pure: no tmux, no clock, nothing typed."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-tmux.agy.screen :as agy]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn fixture
  [name]
  (str/split-lines (slurp (io/resource (str "hive_tmux/agy/fixtures/" name ".txt")))))

(def ^:private rule (apply str (repeat 40 "\u2500")))

(defn- screen
  "A screen of ROWS: content first, then a composer box with PROMPT and QUEUED
   messages, then the bottom HINT. A nil HINT draws no hint row."
  ([rows prompt] (screen rows prompt [] "? for shortcuts"))
  ([rows prompt queued hint]
   (concat rows
           [rule prompt]
           (map #(str "\u25b8 " % " (alt+m to send immediately)") queued)
           (cond-> [rule] hint (conj hint)))))

(defn- facts [lines] (agy/read-screen lines))

;; ------------------------------------------------------------------- ansi

(deftest escape-sequences-come-off
  (is (= "plain" (agy/strip-ansi "\u001b[38;5;111mplain\u001b[39m")))
  (is (= "plain" (agy/strip-ansi "\u001b[1m\u001b[38;2;249;171;0mplain\u001b[0m")))
  (is (= "x" (agy/strip-ansi "\u001b]0;title\u0007x")) "OSC by BEL")
  (is (= "x" (agy/strip-ansi "\u001b]0;title\u001b\\x")) "OSC by ST")
  (is (= "x" (agy/strip-ansi "\u001b(Bx")) "two-byte escape")
  (is (= "abc" (agy/strip-ansi "abc"))))

(deftest escapes-do-not-hide-the-facts
  ;; The real captures carry colour SGR on every row: stripped, the same
  ;; screen still reads the same.
  (let [raw (fixture "agy-idle")]
    (is (= (facts raw) (facts (mapv agy/strip-ansi raw))))))

(deftest no-break-space-is-whitespace
  (is (= "" (agy/utrim "\u00a0\u00a0")))
  (is (= "x" (agy/utrim "\u00a0x\u00a0")))
  (is (= "" (agy/utrim ""))))

;; ------------------------------------------------------------------- status

(deftest an-open-composer-is-idle
  (let [f (facts (screen ["\u2502 \u25cf hive/swarm({\"command\":\"ss wait\"})" "" "  Got it."] ">"))]
    (is (= :idle (:status f)))
    (is (false? (:busy? f)))
    (is (nil? (:input f)))
    (is (nil? (:dialog f)))
    (is (false? (:queued? f)))
    (is (agy/idle? f))
    (is (agy/readable? f))
    (is (not (agy/dialog? f)))))

(deftest a-spinner-is-busy
  (let [f (facts (screen ["\u2502 \u25cf hive/git({\"command\":\"log\"})" "" "\u28bd  Working..."]
                         ">" [] "esc to cancel"))]
    (is (= :busy (:status f)))
    (is (true? (:busy? f)))
    (is (= "\u28bd  Working..." (:activity f)))
    (is (agy/readable? f))
    (is (not (agy/idle? f)))))

(deftest every-status-text-is-busy
  (doseq [line ["\u28fb  Working..." "\u283d  Running command..." "\u28bd  Sending to agent..."
                "\u28bd  Called Read(...)" "\u25b8  Request mandates a slow count."
                "\u25b8 Thought for 12s, 169 tokens" "\u287f  Calling MCP tool... 6s"]]
    (testing line
      (let [f (facts (screen ["\u2502 \u25cf tool()" "" line] ">" [] "esc to cancel"))]
        (is (= :busy (:status f)))
        (is (some? (:activity f)))))))

(deftest a-streaming-reasoning-row-is-not-a-queued-message
  ;; Both are `\u25b8` rows in the same band; only the queued one carries the
  ;; marker, and reading a thought as a queued message lies to a supervisor.
  (let [f (facts (fixture "agy-busy-streaming"))]
    (is (= :busy (:status f)))
    (is (false? (:queued? f)))
    (is (str/starts-with? (:activity f) "Request mandates"))))

(deftest a-real-busy-capture-reads-busy
  (let [f (facts (fixture "agy-busy-working"))]
    (is (= :busy (:status f)))
    (is (= "\u28bd  Working..." (:activity f)))))

(deftest queued-messages-are-flagged-not-input
  (let [f (facts (fixture "agy-queued"))]
    (is (true? (:queued? f)))
    (is (= :busy (:status f)))
    (is (nil? (:input f)) "a queued message was submitted; it is no draft")))

(deftest a-screen-that-proves-nothing-is-unreadable
  (doseq [lines [[] ["" ""] ["$ ls -la" "-rw-r--r-- x" "$ "]]]
    (let [f (facts lines)]
      (is (nil? (:status f)) (pr-str lines))
      (is (not (agy/readable? f)))
      (is (not (agy/idle? f)) "unreadable is not idle: a sender must not guess")
      (is (nil? (:dialog f))))))

(deftest a-redraw-mid-frame-is-unreadable
  ;; A prompt with no rule under it is not a composer yet.
  (is (nil? (:status (facts ["\u2502 content" ">"]))))
  (is (nil? (:status (facts ["\u2502 content" rule ">"]))))
  (is (= :idle (:status (facts ["\u2502 content" rule ">" rule "? for shortcuts"])))))

;; ------------------------------------------------------------------- input

(deftest a-draft-is-input
  (let [f (facts (fixture "agy-draft"))]
    (is (= "don't push yet, wait for my review" (:input f)))
    (is (= :idle (:status f)))
    (is (not (agy/idle? f)) "a draft makes the composer un-free")))

(deftest a-draft-with-trimmed-edges-is-read-whole
  (is (= "hello there" (:input (facts (screen [] ">   hello there  "))))))

(deftest a-prompt-echo-in-scrollback-is-not-the-composer
  ;; `> hi` committed as content, then the live empty composer.
  (let [f (facts ["\u2502 > hi there" "\u2502 answer" "" rule ">" rule "? for shortcuts"])]
    (is (= :idle (:status f)))
    (is (nil? (:input f)))))

(deftest an-option-row-inside-a-composer-box-is-a-draft
  ;; In a live dialog agy removes the box, so a `> 1. ...` row WITH a rule
  ;; under it is a composer holding that text, not a dialog.
  (let [f (facts (screen [] "> 1. Yes, run command"))]
    (is (= :idle (:status f)))
    (is (= "1. Yes, run command" (:input f)))
    (is (nil? (:dialog f)))))

(deftest quoted-status-text-in-content-cannot-fake-a-turn
  (let [f (facts ["\u2502 \u28bd  Working..." "" rule ">" rule "? for shortcuts"])]
    (is (= :idle (:status f)) "guttered content above the box proves nothing")
    (is (nil? (:activity f)))))

;; ------------------------------------------------------------------- dialogs

(deftest a-permission-menu-is-a-dialog
  (let [f (facts (fixture "menu-dialog"))]
    (is (= :waiting (:status f)))
    (is (agy/dialog? f))
    (is (= :menu (get-in f [:dialog :kind])))
    (is (str/includes? (get-in f [:dialog :question]) "Run this command?"))
    (is (str/includes? (get-in f [:dialog :question]) "ls /home/klein | head -2")
        "the command the dialog asks about is in the question")
    (is (= 4 (count (get-in f [:dialog :options]))))
    (is (= "Yes, run command" (first (get-in f [:dialog :options]))))
    (is (= 1 (get-in f [:dialog :highlighted])))
    (is (str/includes? (get-in f [:dialog :evidence]) "Navigate"))
    (is (nil? (:input f)) "a dialog replaces the composer: no draft is read")
    (is (false? (:busy? f)))))

(deftest a-second-live-permission-capture-reads-the-same
  (let [f (facts (fixture "busy-spinner"))]
    (is (= :waiting (:status f)))
    (is (= :menu (get-in f [:dialog :kind])))
    (is (str/includes? (get-in f [:dialog :question]) "deps.edn"))))

(deftest a-yes-no-confirmation-is-a-dialog
  (let [f (facts (fixture "agy-confirm"))]
    (is (= :waiting (:status f)))
    (is (= :confirm (get-in f [:dialog :kind])))
    (is (= "Do you trust the contents of this project?" (get-in f [:dialog :question])))
    (is (= ["Yes, I trust this folder" "No, exit"] (get-in f [:dialog :options])))))

(deftest option-rows-above-an-open-composer-are-conversation
  ;; The reply text quotes a menu; the composer is open, so the marks in
  ;; scrollback are guttered content and cannot pass for a dialog.
  (let [f (facts ["\u2502 Run this command?"
                  "\u2502 > 1. Yes, run command"
                  "\u2502   2. No, cancel"
                  "\u2502   \u2191/\u2193 Navigate \u00b7 enter Confirm"
                  "" rule ">" rule "? for shortcuts"])]
    (is (= :idle (:status f)))
    (is (nil? (:dialog f)))
    (is (nil? (:input f)))))

(deftest a-numbered-list-without-a-navigate-footer-is-no-dialog
  (let [f (facts ["1. one" "2. two" "3. three" "esc to cancel"])]
    (is (nil? (:dialog f)))
    (is (nil? (:status f)))))

(deftest options-must-count-from-one
  (let [f (facts ["2. two" "3. three" "  \u2191/\u2193 Navigate" "esc to cancel"])]
    (is (nil? (:dialog f)))))

(deftest a-single-option-is-not-a-menu
  (let [f (facts ["1. only" "  \u2191/\u2193 Navigate" "esc to cancel"])]
    (is (nil? (:dialog f)))))

;; ------------------------------------------------------------------- body

(deftest body-drops-the-chrome-under-the-conversation
  (let [body (agy/body (fixture "agy-busy-working") 40)]
    (is (= ["\u25cf hive/swarm({\"command\":\"ss wait\"})"
            "  \u23bf  {\"timeout\":true,\"pulse\":[{\"agent\":\"ansatz-bigint-ling\"..."
            "\u25b8 Thought for 10s, 244 tokens"
            "  Targeting multiple open items through a single batched query."]
           body))
    (is (not-any? #(str/includes? % "Working...") body) "the spinner is chrome")
    (is (not-any? #(str/starts-with? % "Tip:") body))
    (is (not-any? #(str/includes? % "esc to cancel") body))
    (is (not-any? #(str/starts-with? % "\u2502") body) "gutters come off")))

(deftest body-keeps-the-last-n-lines
  (let [lines (concat (map #(str "\u2502 line " %) (range 20)) (screen [] ">"))]
    (is (= ["line 18" "line 19"] (agy/body lines 2)))))

(deftest body-of-a-dialog-is-the-dialog
  (let [body (agy/body (fixture "agy-confirm") 40)]
    (is (some #(= "Do you trust the contents of this project?" %) body))
    (is (some #(= "1. Yes, run command" %) (agy/body (fixture "menu-dialog") 40))
        "a dialog has no composer box, so its options are the body")
    (is (not-any? #(re-matches #"\u2500+" %) (agy/body (fixture "menu-dialog") 40))
        "the rules framing the dialog are chrome too")))

(deftest body-never-returns-more-than-asked
  (doseq [n [0 1 5]]
    (is (<= (count (agy/body (fixture "agy-idle") n)) n) (str n))))

;; ------------------------------------------------------------------- capture shapes

(deftest a-blank-or-empty-capture-is-unreadable
  (is (nil? (:status (agy/read-screen []))))
  (is (nil? (:status (agy/read-screen ["" "" ""])))))

(deftest a-vector-of-escaped-strings-reads-like-the-plain-one
  (let [raw (fixture "menu-dialog")
        ansi (mapv #(str "\u001b[38;5;189m" % "\u001b[39m") raw)]
    (is (= (facts raw) (facts ansi)))))
