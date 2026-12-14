(ns hive-tmux.claude.screen
  "Pure reading of a Claude Code pane: the captured screen lines of one tmux
   pane in, the facts a supervisor needs out.

   Stratum: Promote. Nothing here touches tmux, the filesystem or a clock; the
   lines come from `hive-tmux.claude.panes`, which is the Boundary.

   What the screen carries (Claude Code 2.1.x):

     * Working… (26m 48s · ↓ 29.8k tokens)      <- spinner line while a turn runs
         260803 tokens · ◎ /goal active (26m)   <- status line: context size, goal
     ──────────── caveman skill hydration ─       <- footer rule naming the session
     ❯                                            <- the prompt
       -- INSERT -- ⏵⏵ auto mode on               <- vim mode + permission mode

   The context count is the bare `NNN tokens` that opens the status line. The
   spinner line also says `29.8k tokens`, which is the turn's output, so only a
   first segment made of digits and ` tokens` counts.

   Matching is plain string work, no regex: every shape here is a fixed glyph
   or word at a fixed edge of a line."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def Screen
  "What one pane's screen says. A fact is nil when the screen does not say it,
   which is different from false: an unreadable pane is not an idle one.

   :input is text someone typed at the prompt; :suggestion is the dimmed
   (SGR 2) ghost text Claude Code predicts there, which no one typed."
  [:map
   [:claude? :boolean]
   [:ctx-tokens [:maybe nat-int?]]
   [:busy? [:maybe :boolean]]
   [:goal-active? :boolean]
   [:goal-ended? {:optional true} :boolean]
   [:goal-age [:maybe :string]]
   [:goal-status {:optional true} [:maybe [:map [:active? :boolean] [:age [:maybe :string]]]]]
   [:stop-hook-running? {:optional true} :boolean]
   [:goal-continuing? {:optional true} :boolean]
   [:footer-name [:maybe :string]]
   [:vim-mode [:maybe [:enum :insert :normal]]]
   [:activity [:maybe :string]]
   [:input [:maybe :string]]
   [:suggestion [:maybe :string]]
   [:queued {:optional true} [:maybe [:vector :string]]]
   [:dialog {:optional true} [:maybe :map]]
   [:agents-view {:optional true} [:maybe :map]]])

(def queued-marker
  "What Claude Code 2.1.330 draws under the last message submitted while a
   turn runs (`⎿  Queued · ctrl+x ctrl+s to send now`): the `❯ text` lines
   above it were SUBMITTED, they wait in Claude Code's queue, and C-x C-s
   sends them now. Measured on a live pane, 2026-11-21."
  "Queued · ctrl+x ctrl+s")

(def queue-hint
  "The text Claude Code draws in an EMPTY composer while messages are queued.
   No one typed it, so it is never :input."
  "Press up to edit queued messages")

(def ^:private segment-sep " · ")
(def ^:private goal-mark "◎ /goal active")
(def ^:private ellipsis "…")
(def ^:private rule-char \─)

(defn- cut
  "[before after] of S at the first SEP, or [s nil] when SEP is absent."
  [s sep]
  (if-let [i (str/index-of s sep)]
    [(subs s 0 i) (subs s (+ i (count sep)))]
    [s nil]))

(defn- digits? [s]
  (and (seq s) (every? #(Character/isDigit ^char %) s)))

(defn- word-char? [c]
  (Character/isLetterOrDigit ^char c))

(def ^:private new-task-prefix "new task? /clear to save ")

(defn- tokens-text
  "TEXT such as `274.4k`, `1.2m` or `260803` as a token count, or nil."
  [text]
  (when-let [[_ n unit] (re-matches #"(\d+(?:\.\d+)?)([kKmM]?)" (str text))]
    (let [x (parse-double n)
          scale (case (str/lower-case unit) "k" 1000 "m" 1000000 1)]
      (long (Math/round (* x scale))))))

(defn ctx-tokens-of
  "The context size a status LINE opens with (`260803 tokens · …`), or nil.
   Once a turn has ended Claude Code may draw `new task? /clear to save 274.4k
   tokens · current: …` in its place (friction 20261120230040-76b6b825: a pane
   that read as unreadable, so a say waited on it for good); the tokens it
   offers to save are the context."
  [line]
  (let [seg (str/trim (first (cut (str line) segment-sep)))
        n (when (str/ends-with? seg " tokens")
            (subs seg 0 (- (count seg) (count " tokens"))))]
    (cond (digits? n) (parse-long n)
          (and n (str/starts-with? n new-task-prefix))
          (tokens-text (subs n (count new-task-prefix))))))

(defn goal-of
  "{:age str-or-nil} when LINE shows an active /goal, else nil."
  [line]
  (let [[_ after] (cut (str line) goal-mark)]
    (when after
      (let [[gap inner] (cut after "(")
            [age closed] (when inner (cut inner ")"))]
        {:age (when (and (str/blank? gap) closed) age)}))))

(def stop-hook-mark
  "What Claude Code 2.1.330 writes inside the spinner while its Stop hooks run
   at a turn end (`✶ Pouncing… (running Stop hooks… 1/2 · 40s · ↓ 1.5k
   tokens)`). Measured on a scratch /goal pane, 2026-11-22: under a /goal the
   spinner never goes away between turns, its timer keeps counting, and this
   mark shows for about two seconds at every turn end."
  "running Stop hooks")

(def goal-continuing-mark
  "The line the /goal evaluator draws when it judges the goal unmet and starts
   the next turn (`◯ Goal not yet met… continuing`), 2.1.330."
  "Goal not yet met")

(defn stop-hook-line?
  "Does the spinner LINE say Stop hooks are running?"
  [line]
  (str/includes? (str line) (str "(" stop-hook-mark)))

(defn goal-continuing-line?
  "Is LINE the evaluator's `◯ Goal not yet met… continuing`: one glyph, a
   space, then the mark? Text that merely quotes it does not start that way."
  [line]
  (let [t (str/trim (str line))
        [glyph more] (cut t " ")]
    (boolean (and more (= 1 (count glyph)) (not (word-char? (first glyph)))
                  (str/starts-with? more goal-continuing-mark)))))

(defn activity-of
  "The running-turn text of a spinner LINE (`✶ Percolating… (23m 49s · …)`), or
   nil. The line opens with one non-word glyph, then a word ending in `…`."
  [line]
  (let [t (str/trim (str line))
        [glyph more] (cut t " ")
        [word tail] (when more (cut more " "))]
    (when (and word (= 1 (count glyph)) (not (word-char? (first glyph)))
               (str/ends-with? word ellipsis) (> (count word) 1))
      (let [tail (str/trim (or tail ""))
            inner (when (str/starts-with? tail "(")
                    (first (cut (subs tail 1) ")")))]
        (str word (when inner (str " (" (str/trim inner) ")")))))))

(defn footer-name-of
  "The session name on a footer rule LINE (`──── name ─`), or nil."
  [line]
  (let [t (str/trim (str line))]
    (when (and (> (count t) 2)
               (= rule-char (first t)) (= rule-char (last t)))
      (not-empty (str/trim (str/replace t (str rule-char) " "))))))

(def ^:private goal-achieved-mark "Goal achieved")

(defn- prompt? [line]
  (str/starts-with? (str/triml (str line)) "❯"))

(defn- queued-line?
  "Is the `❯` line at I of LINES a QUEUED message (Claude Code draws a
   submitted-while-busy message as `❯ text` over `⎿  Queued · ctrl+x ...`),
   not the composer? The marker shows under it before any rule or prompt."
  [lines i]
  (boolean
   (some (fn [l] (str/includes? l "Queued · ctrl+x ctrl+s"))
         (take-while (fn [l] (let [t (str/trim l)]
                               (not (or (str/starts-with? t "❯")
                                        (and (seq t) (every? #(= \─ %) t))))))
                     (subvec (vec lines) (min (count lines) (inc i)))))))

(defn- prompt-index
  "Index of the last prompt line, or nil. Facts are read only above it, so a
   prompt the user is typing cannot fake them. A queued message's `❯` line is
   not the prompt: read as one, its text would pass for a draft."
  [lines]
  (let [cands (filter #(and (prompt? (nth lines %)) (not (queued-line? lines %)))
                      (range (dec (count lines)) -1 -1))
        ;; The composer opens its box: the line over it is a rule. A `❯ text`
        ;; line with no rule over it is a message already SENT, echoed in the
        ;; conversation (job cc-a49d0119 read the sent `ct` back as the
        ;; composer). It is the prompt only when no boxed one is on screen.
        boxed? (fn [i] (let [prev (some #(let [t (str/trim (nth lines %))] (when (seq t) t))
                                        (range (dec i) -1 -1))]
                         (boolean (some-> prev (str/starts-with? "─")))))]
    (or (some #(when (boxed? %) %) cands) (first cands))))

(defn- last-some [f lines]
  (some f (rseq (vec lines))))

(defn- vim-mode [lines]
  (cond (some #(str/includes? % "-- INSERT --") lines) :insert
        (some #(str/includes? % "-- NORMAL --") lines) :normal
        :else nil))

(def ^:private unread
  {:claude? false :ctx-tokens nil :busy? nil :goal-active? false :goal-age nil :footer-name nil :vim-mode nil :activity nil :input nil :suggestion nil})

(defn- space? [c]
  (or (Character/isWhitespace ^char c) (Character/isSpaceChar ^char c)))

(defn utrim
  "S without leading and trailing space of any kind. `str/trim` keeps U+00A0,
   and Claude Code draws its empty prompt as `❯` + NO-BREAK SPACE, so a plain
   trim reads every idle prompt as pending input."
  [s]
  (let [s (str s)
        b (count (take-while space? s))
        e (- (count s) (count (take-while space? (reverse s))))]
    (if (< b e) (subs s b e) "")))

;;; Escapes. Lines come from `tmux capture-pane -e`, which keeps SGR runs:
;;; the only way to tell Claude Code's dimmed prompt suggestion from text a
;;; human typed is that the suggestion is drawn in SGR 2 (faint).

(def ^:private esc \u001b)

(defn- split-semi
  "S split at every `;`, keeping empty fields."
  [s]
  (loop [acc [] from 0]
    (if-let [i (str/index-of s ";" from)]
      (recur (conj acc (subs s from i)) (inc i))
      (conj acc (subs s from)))))

(defn- sgr-dim
  "DIM after applying the SGR parameter string PARAMS (`38;5;246;2`): 2 sets
   faint, 0 (or an empty list) and 22 clear it; the operands of an extended
   colour (38/48/58 ;5;n and ;2;r;g;b) are skipped, so the 2 of `38;5;2` is a
   colour, not faint."
  [dim params]
  (loop [ps (if (str/blank? params) ["0"] (split-semi params)) dim dim]
    (if-let [[p & more] (seq ps)]
      (case p
        ("" "0" "22") (recur more false)
        "2" (recur more true)
        ("38" "48" "58") (case (first more)
                           "5" (recur (drop 2 more) dim)
                           "2" (recur (drop 4 more) dim)
                           (recur more dim))
        (recur more dim))
      dim)))

(defn- skip-escape
  "Index just past the escape sequence starting at I in S, and its SGR params
   when it is an SGR (`ESC [ ... m`), as [end params-or-nil]. CSI, OSC (ended
   by BEL or ESC \\) and two-byte escapes are all consumed."
  [^String s i]
  (let [n (count s)
        nxt (when (< (inc i) n) (.charAt s (inc i)))]
    (case nxt
      \[ (let [end (loop [j (+ i 2)]
                     (cond (>= j n) n
                           (<= 0x40 (int (.charAt s j)) 0x7e) j
                           :else (recur (inc j))))]
           (if (< end n)
             [(inc end) (when (= \m (.charAt s end)) (subs s (+ i 2) end))]
             [n nil]))
      \] (loop [j (+ i 2)]
           (cond (>= j n) [n nil]
                 (= \u0007 (.charAt s j)) [(inc j) nil]
                 (and (= esc (.charAt s j)) (< (inc j) n) (= \\ (.charAt s (inc j)))) [(+ j 2) nil]
                 :else (recur (inc j))))
      nil [n nil]
      [(+ i 2) nil])))

(defn sgr-runs
  "LINE as [[text dim?] ...]: the visible text in order, split where SGR
   faint turns on or off, escapes removed. Adjacent runs never share dim?."
  [line]
  (let [s (str line) n (count s)]
    (loop [i 0 dim false buf (StringBuilder.) runs []]
      (let [flush (fn [runs] (if (pos? (.length buf))
                               (let [t (str buf)]
                                 (.setLength buf 0)
                                 (if (= dim (second (peek runs)))
                                   (conj (pop runs) [(str (first (peek runs)) t) dim])
                                   (conj runs [t dim])))
                               runs))]
        (cond
          (>= i n) (flush runs)
          (= esc (.charAt s i))
          (let [[end params] (skip-escape s i)
                dim' (if params (sgr-dim dim params) dim)]
            (if (= dim dim')
              (recur end dim buf runs)
              (let [runs (flush runs)] (recur end dim' buf runs))))
          :else (do (.append buf (.charAt s i)) (recur (inc i) dim buf runs)))))))

(defn strip-ansi
  "LINE without escape sequences."
  [line]
  (let [s (str line)]
    (if (str/includes? s (str esc))
      (apply str (map first (sgr-runs s)))
      s)))

(declare rule-line?)

(def voice-marks
  "What Claude Code 2.1.x draws under the prompt while voice dictation runs:
   recording (hold or tap mode), push-to-talk held, transcribing. Its interim
   transcript is drawn dim INSIDE the value the human is composing, so while
   any of these shows, dim text at the prompt is the human's own words."
  ["listening…" "keep holding…" "Voice: processing…" " REC"])

(defn- after-glyph
  "The [text dim?] runs of a prompt LINE (escapes kept) after `❯`."
  [line]
  (loop [[[t d :as run] & more] (sgr-runs line)]
    (cond (nil? run) nil
          (str/includes? t "❯") (cons [(subs t (inc (str/index-of t "❯"))) d] more)
          :else (recur more))))

(def background-pill-words
  "What Claude Code 2.1.337 counts in its background-work pills (`2 shells`,
   `1 monitor`, `3 background agents`, ...). The pill is chrome: friction
   20261120195844-769d373c saw `· 2 shells` beside an empty prompt and a say
   skipped as if someone had typed."
  #{"shell" "shells" "monitor" "monitors" "team" "teams" "background agent"
    "background agents" "cloud session" "cloud sessions"})

(defn- pill-segment? [seg]
  (let [t (utrim seg)
        [n word] (cut t " ")]
    (or (str/blank? t)
        (str/includes? t "to manage")
        (and (digits? n) (contains? background-pill-words (utrim word))))))

(defn pill-line?
  "Is LINE (escapes stripped) only background-work pills, `· 2 shells · 1
   monitor`? Every ` · `-separated segment is `<count> <pill word>` (or the
   `to manage` hint), and at least one carries a count."
  [line]
  (let [t (utrim line)
        t (if (str/starts-with? t "·") (utrim (subs t 1)) t)]
    (boolean (and (seq t) (re-find #"\d" t)
                  (every? pill-segment? (str/split t #" · "))))))

(defn- drop-pill-tail
  "VISIBLE (the text after `❯`) without a background pill drawn on the same
   row: either the pill is all there is, or it stands after a gap of two or
   more spaces (right-aligned)."
  [visible]
  (if (pill-line? visible)
    ""
    (let [tail (some-> (re-find #"^.*\S\s{2,}(\S.*)$" visible) second)]
      (if (and tail (pill-line? tail))
        (utrim (subs visible 0 (- (count visible) (count tail))))
        visible))))

(defn- prompt-split
  "{:input :suggestion} of the prompt at index P; RAW keeps escapes, LINES are
   the same lines stripped. A background pill (`2 shells`, `pill-line?`) on
   the prompt row or inside the box is chrome, never :input.

   Dim (SGR 2) text is :suggestion only when it is PROVEN to be Claude Code's
   ghost text, which needs all of:
     * every visible character after `❯` is dim. Claude Code draws the ghost
       only into an EMPTY value, so dim text beside typed text is part of what
       the human is composing (a voice interim range);
     * no voice mark (`voice-marks`) on any line under the prompt;
     * the prompt box is whole on screen: no text between `❯` and the rule
       that closes the box (a second input line), and a non-blank line after
       that rule, where a voice mark would show.
   Anything else is :input, every visible character in screen order (lines
   joined by newline). Unproven dim text blocks a sender: the fail-safe side."
  [raw lines p]
  (let [runs (after-glyph (nth raw p))
        visible (drop-pill-tail (utrim (apply str (map first runs))))
        below (subvec lines (inc p))
        [box tail] (split-with (complement rule-line?) below)
        closed? (boolean (seq tail))
        more (when closed? (not-empty (str/join "\n" (remove #(or (str/blank? %) (pill-line? %)) (map utrim box)))))
        text (not-empty (str/join "\n" (remove str/blank? [visible more])))
        all-dim? (every? (fn [[t d]] (or d (str/blank? (utrim t)))) runs)
        voice? (some (fn [l] (some #(str/includes? l %) voice-marks)) below)
        proven? (and (seq visible) all-dim? (nil? more) (not voice?)
                     (some (complement str/blank?) (map utrim (rest tail))))]
    (if proven?
      {:input nil :suggestion visible}
      {:input text :suggestion nil})))

(defn- queued-lines
  "The messages waiting in Claude Code's queue, read from LINES (stripped)
   above the prompt at P: the `❯ text` lines directly over the last
   `queued-marker` line, oldest first, a wrapped message joined back by a
   space. Nil when nothing is queued. These were SUBMITTED by someone; they
   are not text at the prompt."
  [lines p]
  (let [above (subvec lines (max 0 (- p 30)) p)
        m (some #(when (str/includes? (nth above %) queued-marker) %)
                (range (dec (count above)) -1 -1))]
    (when m
      (let [block (loop [i (dec m) acc ()]
                    (if (neg? i)
                      acc
                      (let [l (nth above i) t (utrim l)]
                        (if (or (str/starts-with? t "❯")
                                (and (seq t) (>= (count (take-while #{\space \u00a0} l)) 2)
                                     (not (str/starts-with? t "⎿")) (not (str/starts-with? t "●"))))
                          (recur (dec i) (cons l acc))
                          acc))))
            block (drop-while #(not (str/starts-with? (utrim %) "❯")) block)
            msgs (reduce (fn [acc l]
                           (let [t (utrim l)]
                             (if (str/starts-with? t "❯")
                               (conj acc (utrim (subs t 1)))
                               (if (seq acc) (conj (pop acc) (str (peek acc) " " t)) acc))))
                         [] block)]
        (not-empty (filterv seq msgs))))))

(declare rule-line?)

(def dialog-marks
  "Controls Claude Code draws at the bottom of the screen for a real choice,
   never for a conversational sentence such as `needs input: ...`. Matched
   lower-cased. 2.1.329 draws `Esc to cancel · Tab to amend` (permission),
   `Enter to select · ↑/↓ to navigate · Esc to cancel` (AskUserQuestion) and
   `Enter to confirm · Esc to cancel` (folder trust); see the recorded-*.ansi
   fixtures."
  ["esc to cancel" "enter to confirm" "enter to select" "to navigate"])

(defn composer-box?
  "Does LINES (escapes stripped) show Claude Code's open composer: a `❯` row
   whose next line is a rule? A dialog REPLACES the composer, and a `❯` in
   scrollback, a queued message or a menu row is never followed by a rule."
  [lines]
  (let [v (vec lines)]
    (boolean (some (fn [i] (and (prompt? (nth v i)) (rule-line? (nth v (inc i)))))
                   (range (max 0 (dec (count v))))))))

(defn dialog-of
  "The menu or permission dialog LINES (a capture, escapes kept or not)
   shows, or nil: {:kind :menu :evidence mark :lines [line]}. A dialog draws
   its controls on its last line, so only the last 3 non-blank lines are read,
   and never while the composer is open (`composer-box?`): reply text such as
   `Needs input: ... Press Esc to cancel` sits above an open composer and is
   conversation, not a dialog (friction 20261119234010-02a476db)."
  [lines]
  (let [lines (mapv strip-ansi lines)]
    (when-not (composer-box? lines)
      (some (fn [line]
              (let [l (str/lower-case line)]
                (when-let [mark (some #(when (str/includes? l %) %) dialog-marks)]
                  {:kind :menu :evidence mark :lines [(utrim line)]})))
            (take-last 3 (filter (comp seq utrim) lines))))))

(def exited-session-marks
  "What Claude Code 2.1.337 draws when the background session a pane was
   attached to is no longer running and the pane fell back to the `claude
   agents` list. Read from the 2.1.337 binary (`job_attach`)."
  ["That session exited. Press Enter to resume it" "That session ended"
   "That session was stopped" "That session was removed" "That session is blocked"])

(def agents-list-marks
  "What the `claude agents` list draws at its bottom and nothing else does:
   the new-session placeholder and the `N awaiting input · claude agents`
   footer (friction 20261120200909-5708ce91)."
  ["describe a task for a new session" "· claude agents"])

(defn agents-view-of
  "The `claude agents` list view LINES (escapes kept or not) shows, or nil:
   {:kind :agents-list :exited? bool :evidence mark}. Typing into it starts a
   NEW session, or is lost, so nothing may be typed. Only the last 8
   non-blank lines are read, where the list draws its chrome, so a reply that
   quotes a mark is conversation."
  [lines]
  (let [tail (take-last 8 (filter (comp seq utrim) (map strip-ansi lines)))
        find-mark (fn [marks] (some (fn [l] (some #(when (str/includes? l %) %) marks)) tail))
        exited (find-mark exited-session-marks)
        listed (find-mark agents-list-marks)]
    (when (or exited listed)
      {:kind :agents-list :exited? (boolean exited) :evidence (or exited listed)})))

(defn read-screen
  "The facts of LINES, a pane capture top to bottom, escapes kept (`tmux
   capture-pane -e`) or not. A screen with no prompt is `:claude? false` with
   every fact nil: not a Claude Code pane, or one mid-redraw, and either way
   nothing on it can be trusted.

   :input is what stands after `❯` on the prompt line and was typed by
   someone; a sender must not type over it. :suggestion is the dimmed (SGR 2)
   ghost text Claude Code predicts there, only when `prompt-split` can PROVE
   it is ghost text: no one typed it, a sender may type over it. Dim text it
   cannot prove (a voice-dictation interim range, dim beside typed text, a
   box cut off by the capture, a capture without escapes) reads as :input,
   the safe side.

   :goal-ended? is true when no goal is active and the screen still shows
   Claude Code's `Goal achieved` line: the pane finished its goal and waits
   for new work."
  [lines]
  (let [raw (vec lines)
        lines (mapv strip-ansi raw)]
    (if-let [p (prompt-index lines)]
      (let [above (subvec lines (max 0 (- p 12)) p)
            goal (last-some goal-of above)
            activity (last-some activity-of above)
            {:keys [input suggestion]} (prompt-split raw lines p)
            ;; The queue hint is Claude Code's, drawn into an empty composer;
            ;; a capture without escapes cannot prove it dim, so name it here.
            [input suggestion] (if (= queue-hint input) [nil queue-hint] [input suggestion])
            queued (queued-lines lines p)]
        {:claude? true
         :ctx-tokens (last-some ctx-tokens-of above)
         :busy? (boolean activity)
         :goal-active? (boolean goal)
         :goal-ended? (boolean (and (not goal) (some #(str/includes? % goal-achieved-mark) (subvec lines 0 p))))
         :goal-age (:age goal)
         :goal-status (when goal {:active? true :age (:age goal)})
         :stop-hook-running? (boolean (some stop-hook-line? above))
         ;; The evaluator's line is drawn into the conversation, above the
         ;; spinner, so it is looked for over the whole screen above the prompt.
         :goal-continuing? (boolean (and goal (some goal-continuing-line? (subvec lines 0 p))))
         :footer-name (last-some footer-name-of above)
         :vim-mode (vim-mode (subvec lines p))
         :activity activity
         :input input
         :suggestion suggestion
         :queued queued
         :dialog (dialog-of lines)
         :agents-view (agents-view-of lines)})
      (assoc unread :dialog (dialog-of lines) :agents-view (agents-view-of lines)))))

(m/=> read-screen [:=> [:cat [:sequential :string]] Screen])

(defn title-name
  "The session name in a tmux pane title such as \"✳ caveman skill load\": the
   title minus its leading status glyphs and effort badge. Nil for a blank title."
  [title]
  (let [t (-> (str/trim (str title))
              (str/replace #"^[^\p{L}\p{N}]+" "")
              (str/replace #"^[^\s]+\s+·\s+/effort(?:\s+|$)" "")
              str/trim)]
    (not-empty t)))

(defn- rule-line? [line]
  (let [t (utrim line)]
    (and (seq t) (every? #(= rule-char %) t))))

(defn- finished-turn?
  "`✻ Worked for 3m 12s` (any verb): one glyph, a word, `for`, a duration."
  [t]
  (let [[glyph more] (cut t " ")
        [_word tail] (when more (cut more " "))]
    (boolean (and tail (= 1 (count glyph)) (not (word-char? (first glyph)))
                  (str/starts-with? tail "for ")
                  (some-> (subs tail 4) first Character/isDigit)))))

(defn- chrome? [line]
  (let [t (utrim line)]
    (or (str/blank? t)
        (rule-line? line)
        (some? (ctx-tokens-of line))
        (some? (goal-of line))
        (some? (activity-of line))
        (some? (footer-name-of line))
        (finished-turn? t)
        (and (str/starts-with? t "⎿") (str/starts-with? (utrim (subs t 1)) "Tip:")))))

(defn body
  "The conversation part of LINES: everything above the prompt minus the
   chrome Claude Code draws under it (spinner, finished-turn line, status line,
   tip, footer rule), trailing blank lines dropped, at most N lines from the
   bottom. A screen with no prompt is returned whole, last N lines. No-break
   spaces, which Claude Code draws inside its chrome (`⎿` + U+00A0 + `Tip:`),
   read as plain spaces, and escapes (a `capture-pane -e` capture) are removed."
  [lines n]
  (let [lines (mapv #(str/replace (strip-ansi %) "\u00a0" " ") lines)
        above (if-let [p (prompt-index lines)] (subvec lines 0 p) lines)
        kept (->> (rseq above) (drop-while chrome?) reverse vec)]
    (vec (take-last n kept))))
