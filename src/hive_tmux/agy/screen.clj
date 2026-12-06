(ns hive-tmux.agy.screen
  "Read an Antigravity CLI (`agy`) tmux pane: is it working, is there text at
   its prompt, is a dialog waiting on a human?

   `agy` is not Claude Code and shares none of its state files, so a pane is
   read from its screen alone. The anatomy below is measured, not guessed
   (agy 1.5.24, panes %3/%4/%5 on 2026-12-05):

     content        every committed line carries a `│ ` gutter
     live turn      a braille spinner row (`⣽  Working...`, `⣻  Calling MCP
                    tool... 6s`) or a streaming reasoning row (`▸  Request
                    mandates...`), unguttered, under the content
     chrome         a `└ Tip: ...` row
     composer box   rule / prompt row / rule, the prompt row being `>` alone
                    or `> typed draft`; queued messages sit in the box above
                    it as `▸ text (alt+m to send immediately)`
     hints          `? for shortcuts` (idle) or `esc to cancel` (busy)
     dialogs        a numbered menu with a `↑/↓ Navigate · tab Amend` footer,
                    or a confirmation such as the folder-trust prompt; a
                    dialog REPLACES the composer box

   Screening rules that keep a sender safe:

   * a prompt row is a `>` row with a rule directly under it, whose box opens
     on a rule within a few rows. A `> text` echo in scrollback has neither
     and is never read as a draft.
   * a dialog is only read when the composer box is GONE, so a `1. ...` option
     row cannot pass for conversation.
   * the composer's own draft is `:input`; queued messages are `:queued`,
     never `:input`. agy dims nothing at the prompt, so no ghost text is
     guessed.

   Stratum: Promote. Pure: strings in, facts out, no I/O, no clock."
  (:require [clojure.string :as str]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def gutter
  "The column agy draws down the left of committed content."
  "\u2502")

(def prompt-glyph
  "The prompt row marker. Unlike Claude Code's `❯`, agy uses a plain `>`."
  ">")

(def queued-marker
  "The suffix agy draws after a message queued while a turn runs."
  "(alt+m to send immediately)")

(def queued-hint
  "The hint agy draws under the composer box while messages are queued."
  "Press up to edit queued messages")

(def hint-lines
  "The bottom hint row agy draws: idle, then busy or in a dialog."
  ["? for shortcuts" "esc to cancel"])

(def ^:private rule-chars
  #{\u2500 \u2501 \u2550 \u254c})

(def ^:private ansi
  "CSI sequences, OSC sequences (BEL- or ST-terminated) and two-byte escapes."
  #"(?s)\u001b\[[0-9;?]*[ -/]*[@-~]|\u001b\][^\u0007\u001b]*(?:\u0007|\u001b\\)|\u001b[()#][0-9A-Za-z]|\u001b[@-Z\\-_]")

(defn strip-ansi
  "S without escape sequences."
  [s]
  (str/replace (str s) ansi ""))

(defn- space? [c]
  (or (Character/isWhitespace ^char c) (Character/isSpaceChar ^char c)))

(defn utrim
  "S without leading or trailing whitespace of any kind: agy pads its chrome
   with no-break spaces, which `str/trim` keeps."
  [s]
  (let [s (str s)
        from (count (take-while space? s))
        to (- (count s) (count (take-while space? (reverse s))))]
    (if (<= to from) "" (subs s from to))))

(defn- rows
  "LINES as read rows: escapes gone, no-break spaces as spaces, right-trimmed.
   Leading space and the gutter are kept, since both carry meaning."
  [lines]
  (mapv #(str/trimr (str/replace (str/replace (strip-ansi %) "\u00a0" " ") "\r" "")) lines))

(defn- rule?
  "Is LINE a horizontal rule?"
  [line]
  (let [t (str/trim line)]
    (and (< 2 (count t)) (every? rule-chars t))))

(defn- guttered?
  "Is LINE committed content?"
  [line]
  (str/starts-with? (str/triml line) gutter))

(defn- option-row?
  "Is LINE a numbered menu option (`> 1. Yes, run command`)?"
  [line]
  (boolean (re-matches #"\s*>?\s*\d{1,2}\. +\S.*" line)))

(defn- prompt-row?
  "Is LINE a prompt row? Only `composer-prompt-index` decides whether it is the
   LIVE one: a committed message is echoed the same way, ungullered, under a
   rule, so the row alone proves nothing."
  [line]
  (str/starts-with? (str/triml line) prompt-glyph))

(defn- box-top
  "Index of the rule opening the composer box whose prompt row is I, walking
   up over queued and blank rows. Nil when no rule opens it."
  [rows* i]
  (loop [j (dec i) seen 0]
    (cond
      (or (neg? j) (< 5 seen)) nil
      (rule? (nth rows* j)) j
      (str/blank? (nth rows* j)) (recur (dec j) (inc seen))
      (str/starts-with? (str/triml (nth rows* j)) "\u25b8") (recur (dec j) (inc seen))
      :else nil)))

(defn- composer-prompt-index
  "Index of the live prompt row, or nil. It is the LAST `>` row that a rule
   closes and whose box opens on a rule: a `>` echo in scrollback is followed
   by conversation, not by a rule."
  [rows*]
  (let [n (count rows*)]
    (last (filter (fn [i]
                    (and (prompt-row? (nth rows* i))
                         (< (inc i) n)
                         (rule? (nth rows* (inc i)))
                         (some? (box-top rows* i))))
                  (range n)))))

(defn- prompt-text
  "What stands after the prompt glyph on LINE, or nil when it is blank."
  [line]
  (not-empty (utrim (str/replace-first (str/triml line) #"^>\s*" ""))))

(defn- queued-of
  "The messages queued in the box BAND above the PROMPT row, oldest first.

   Only a `▸` row carrying `queued-marker` is a queued message: the streaming
   reasoning row is also a `▸` row and sits in the same band, and reading it
   as a queued message would report a message nobody submitted."
  [band]
  (into []
        (keep (fn [line]
                (let [t (str/triml line)]
                  (when (and (str/starts-with? t "\u25b8")
                             (str/includes? t queued-marker)
                             (not (option-row? line)))
                    (some-> (subs t 1)
                            (str/replace (str " " queued-marker) "")
                            utrim
                            not-empty)))))
        band))

(defn- band-above
  "The unguttered rows directly above the composer box at TOP, up to 8: the
   chrome band where agy draws the spinner and streaming reasoning. Stops at
   committed content or a rule."
  [rows* top]
  (loop [i (dec top) acc []]
    (if (or (neg? i) (<= 8 (count acc)))
      acc
      (let [line (nth rows* i)]
        (cond (guttered? line) acc
              (rule? line) acc
              (str/blank? line) (recur (dec i) acc)
              :else (recur (dec i) (conj acc line)))))))

(defn- tail-band
  "The last unguttered, non-rule rows of the screen: the reading when no
   composer box is drawn."
  [rows*]
  (->> (take-last 40 rows*)
       (remove guttered?)
       (remove rule?)
       (remove str/blank?)
       (take-last 40)))

(def ^:private status-words
  "The status texts agy writes while it works. A `▸` row with none of them is
   streaming reasoning, which is work all the same."
  #"(?i)^(working|running command|running|calling|sending to agent|sending|thinking|called|fetching|reading|writing|searching|thought for|planning|waiting)\b")

(defn- activity-of
  "The running-turn text of a chrome LINE, or nil: a braille spinner row, a
   `▸` streaming/thought row, or one of agy's status texts."
  [line]
  (let [t (utrim line)
        bare (utrim (str/replace t #"^[\u25b8\u2022\u25cf]\s*" ""))]
    (cond
      (str/blank? t) nil
      (re-find #"^[\u2800-\u28ff]" t) (not-empty t)
      (str/includes? t queued-marker) nil
      (str/starts-with? t "\u25b8") (not-empty bare)
      (re-find status-words t) (not-empty bare))))

(defn- activity-in
  "The newest activity text of BAND, or nil."
  [band]
  (some activity-of (reverse band)))

(def ^:private dialog-footer
  "The controls agy draws on a dialog's last line, never on a conversational
   sentence."
  #"(?i)navigate")

(defn- question-above
  "The question lines above START, at most 3, stopping at a rule or at
   committed content."
  [live start]
  (->> (subvec (vec live) 0 start)
       rseq
       (take-while #(not (or (rule? %) (guttered? %))))
       (remove str/blank?)
       (take 3)
       reverse
       (mapv utrim)))

(defn- menu-block
  "The numbered option rows of LIVE, as [{:index :number :label}], or nil when
   they are not a menu: at least two rows numbered from 1 upwards."
  [live]
  (let [opts (into [] (keep (fn [i]
                              (when-let [[_ _ n label] (re-matches #"\s*(> )?(\d{1,2})\. +(\S.*)" (nth live i))]
                                {:index i :number (parse-long n) :label (utrim label)})))
                   (range (count live)))]
    (when (and (<= 2 (count opts))
               (= (mapv :number opts) (vec (range 1 (inc (count opts))))))
      opts)))

(defn- dialog-of
  "The dialog ROWS* show, or nil: {:kind :menu|:confirm :question :options
   :highlighted :evidence}. Only read when no composer box is drawn, so
   conversation above an open composer cannot pass for a dialog."
  [rows*]
  (let [live (->> rows* (remove str/blank?) (remove guttered?) (take-last 60))
        footer (last (filter #(re-find dialog-footer %) live))]
    (when footer
      (if-let [opts (menu-block live)]
        {:kind :menu
         :question (str/join "\n" (question-above live (:index (first opts))))
         :options (mapv :label opts)
         :highlighted (some (fn [o] (when (str/starts-with? (str/triml (nth live (:index o))) ">")
                                      (:number o)))
                            opts)
         :evidence (utrim footer)}
        (let [flags (filterv #(re-matches #"\s*>?\s*(?:Yes|No)\b.*" %) live)
              question (last (filter #(str/ends-with? (utrim %) "?") live))]
          (when (and question (seq flags))
            {:kind :confirm
             :question (utrim question)
             :options (mapv #(utrim (str/replace % #"^\s*>?\s*" "")) flags)
             :evidence (utrim footer)}))))))

(defn read-screen
  "The facts of LINES, a pane capture top to bottom, escapes kept or not:
   {:busy? bool :status (:busy|:idle|:waiting|nil) :input (or nil string)
    :dialog (or nil map) :activity (or nil string) :queued? bool}.

   :status is `:idle` only when the composer box is proven on screen, `:busy`
   while a spinner, status text or streaming reasoning is live, `:waiting`
   while a dialog is open, and nil when the screen proves none of them (not an
   agy pane, or one mid-redraw) — which is different from idle, since a sender
   must not type into a screen it cannot read.

   :input is what someone typed at the prompt; a sender must not type over
   it. :dialog stops a sender outright, since keys would answer the dialog."
  [lines]
  (let [rows* (rows lines)
        prompt (composer-prompt-index rows*)
        top (when prompt (box-top rows* prompt))
        band (if top (band-above rows* top) (tail-band rows*))
        dialog (when (nil? prompt) (dialog-of rows*))
        activity (when (nil? dialog) (activity-in band))]
    {:busy? (boolean activity)
     :status (cond (some? dialog) :waiting
                   (some? activity) :busy
                   (some? prompt) :idle
                   :else nil)
     :input (when prompt (prompt-text (nth rows* prompt)))
     :dialog dialog
     :activity activity
     :queued? (boolean (seq (queued-of band)))}))

(defn readable?
  "Does the screen prove enough to act on it? A dialog counts: it says what is
   on the pane, and `say` refuses on it."
  [facts]
  (boolean (some? (:status facts))))

(defn idle?
  "Is the screen a proven idle composer with nothing in it?"
  [facts]
  (boolean (and (= :idle (:status facts)) (nil? (:input facts)))))

(defn dialog?
  "Is a dialog open?"
  [facts]
  (= :waiting (:status facts)))

(def ^:private chrome-pattern
  "Live chrome, dropped from a read body: spinner rows, status texts, the tip
   row and the bottom hints."
  #"(?i)^(?:[\u2800-\u28ff]|\u2514 Tip:|Tip:|esc to cancel|\? for shortcuts)")

(defn body
  "The conversation part of LINES: everything above the composer box, chrome
   (spinner, status, tip, hints) dropped, gutters removed, trailing blanks
   trimmed, at most N lines from the bottom. A screen with no composer box is
   returned whole, last N lines, so a dialog stays readable."
  [lines n]
  (->> (let [rows* (rows lines)
             prompt (composer-prompt-index rows*)
             top (when prompt (or (box-top rows* prompt) prompt))]
         (if top (subvec rows* 0 top) rows*))
       (remove str/blank?)
       (remove #(re-find chrome-pattern %))
       (remove rule?)
       (map #(str/replace % #"^\s*\u2502 ?" ""))
       ;; A dialog marks its highlighted option with `>`; the mark is chrome.
       (map #(if (option-row? %) (str/replace % #"^(\s*)>\s+" "$1") %))
       (remove str/blank?)
       (take-last (max 0 n))
       vec))
