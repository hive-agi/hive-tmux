(ns hive-tmux.claude.queue
  "Mid-turn delivery: a prompt typed into a BUSY Claude Code pane and
   submitted is queued by Claude Code and handed to the model at its next
   step, without interrupting the turn (card 20261120021807-1a6075cf,
   follow-up 2). The gentle alternative to an interrupt.

   Stratum: Promote. Pure functions over a recorded screen (the lines of
   `tmux capture-pane -p`, escapes kept or not), read through
   `screen/read-screen`; the typing is done by `hive-tmux.claude.compact/say!`
   through the host port."
  (:require [clojure.string :as str]
            [hive-tmux.claude.screen :as screen]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:private dialog-window
  "Lines read from the bottom of the screen for a dialog: a permission or
   choice dialog is drawn where the prompt box was."
  25)

(defn- plain [lines] (mapv screen/strip-ansi lines))

(defn dialog-line?
  "Does LINE (escapes stripped) belong to a dialog Claude Code is showing: the
   `Do you want to proceed?` question, or a numbered choice under the `❯`
   cursor (`❯ 1. Yes`). A second net under `screen/dialog-of`."
  [line]
  (boolean (or (str/includes? line "Do you want to proceed")
               (re-find #"^\s*❯\s*\d+\.\s" line))))

(defn- prompt-line? [line]
  (str/starts-with? (screen/utrim line) "❯"))

(defn queue-check
  "May TEXT be queued into the pane whose screen is LINES? {:ok? true
   :insert? bool}, :insert? true when the composer is in vim NORMAL mode, so
   `i` goes first, or {:refuse kw ...}:
     :multi-line        TEXT holds a newline; one line is queued, never a paste
     :slash-command     TEXT is a slash command; those are not queued blind
     :open-dialog       a dialog is on screen; nothing is ever typed into one
     :no-prompt         no prompt line could be found
     :human-typing      someone's text stands at the prompt (:input names it)
     :vim-mode-unknown  neither `-- INSERT --` nor `-- NORMAL --` shows, so
                        an `i` might land as a literal character
   A prompt line holding only the glyph and a no-break space is empty; dim
   ghost text (a suggestion, the queued-messages hint) is not anyone's input."
  [text lines]
  (let [ls (plain lines)
        facts (screen/read-screen lines)]
    (cond
      (str/includes? (str text) "\n") {:refuse :multi-line}
      (str/starts-with? (str/trim (str text)) "/") {:refuse :slash-command}
      (or (:dialog facts) (some dialog-line? (take-last dialog-window ls))) {:refuse :open-dialog}
      (not (some prompt-line? ls)) {:refuse :no-prompt}
      (:input facts) {:refuse :human-typing :input (:input facts)}
      (nil? (:vim-mode facts)) {:refuse :vim-mode-unknown}
      :else {:ok? true :insert? (= :normal (:vim-mode facts))})))

(defn tail
  "The last N (default 12) non-blank lines of LINES, escapes stripped: what a
   refusal or a :not-queued report shows of the screen."
  ([lines] (tail lines 12))
  ([lines n] (vec (take-last n (remove #(str/blank? (screen/utrim %)) (plain lines))))))

(defn- squash [s] (str/join " " (str/split (str/trim (str s)) #"\s+")))

(defn queue-outcome
  "After Enter, was TEXT queued? Read from LINES:
     {:delivery :queued}       the composer is empty and Claude Code's queued
                               marker (`⎿ Queued · ctrl+x ctrl+s`) stands under
                               TEXT (`screen/read-screen` :queued)
     {:delivery :unconfirmed}  the composer is empty but no queued TEXT shows:
                               the model may already have taken it, or the
                               screen redrew; not proven
     {:delivery :not-queued}   text is still at the prompt (:composer)
   Every answer but :queued carries the screen :tail."
  [text lines]
  (let [{:keys [input queued]} (screen/read-screen lines)]
    (cond
      input {:delivery :not-queued :composer input :tail (tail lines)}
      (some #(= (squash text) (squash %)) queued) {:delivery :queued}
      :else {:delivery :unconfirmed :tail (tail lines)})))
