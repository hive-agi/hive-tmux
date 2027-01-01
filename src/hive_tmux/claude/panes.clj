(ns hive-tmux.claude.panes
  "Claude Code panes as data: which tmux pane runs which Claude session, how
   full its context is, and whether it is working.

   Strata:
     Collect   list-raw / capture        tmux reads through the host port
     Promote   parse-panes / join-session / goal-text / pane-row   pure
     Boundary  panes / pane              one call that does all of it

   Three sources are joined, because no single one is enough:
     tmux list-panes            pane id, target, cwd, title
     sessions/<pid>.json        session id, name, busy|idle (Claude Code's own word)
     the pane's screen          context tokens, /goal active, spinner

   A bg session's process is not a child of the pane that shows it, so the
   join is by name: the footer rule (or the pane title) names the session, the
   same name ListAgents prints. cwd breaks a tie between equal names."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-dsl.result :refer [guard]]
            [hive-tmux.agy.screen :as agy]
            [hive-tmux.claude.host :as host]
            [hive-tmux.claude.screen :as screen]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def ^:private fields
  [:pane :session :window :index :pid :command :cwd :title :tty])

(def ^:private list-format
  (str/join "\t" ["#{pane_id}" "#{session_name}" "#{window_index}" "#{pane_index}"
                  "#{pane_pid}" "#{pane_current_command}" "#{pane_current_path}"
                  "#{pane_title}" "#{pane_tty}"]))

(defn- split-on
  "S split at every SEP (a string), keeping empty fields."
  [s sep]
  (loop [acc [] from 0]
    (if-let [i (str/index-of s sep from)]
      (recur (conj acc (subs s from i)) (+ i (count sep)))
      (conj acc (subs s from)))))

;;; Promote

(defn parse-panes
  "Rows of `tmux list-panes -a -F list-format` OUT, one map per pane."
  [out]
  (->> (split-on (str out) "\n")
       (remove str/blank?)
       (map #(zipmap fields (split-on % "\t")))
       (map #(assoc % :target (str (:session %) ":" (:window %) "." (:index %))))
       vec))

(defn join-session
  "The session of SESSIONS that NAME names, preferring one whose cwd is CWD.
   {:session map :ambiguous? bool}, or nil when NAME matches none."
  [sessions name cwd]
  (let [named (filter #(= name (:name %)) sessions)
        here (filter #(= cwd (:cwd %)) named)
        pool (if (seq here) here named)]
    (when (seq pool)
      {:session (last (sort-by :updatedAt pool))
       :ambiguous? (> (count pool) 1)})))

(defn- command-args [text]
  (let [open "<command-args>" close "</command-args>"]
    (when-let [i (str/index-of text open)]
      (when-let [j (str/index-of text close i)]
        (subs text (+ i (count open)) j)))))

(defn- content-text [content]
  (if (string? content)
    content
    (str/join "\n" (keep :text content))))

(defn- goal-entry
  "What one transcript LINE says of the goal: {:args text} for a `/goal`
   command entry, {:condition text :met? bool} for Claude Code's own
   `goal_status` attachment, nil otherwise. A raw line is only a candidate;
   the marker is checked again on the decoded entry, because a JSON writer
   may spell `/` as `\\/`."
  [line]
  (let [mark "<command-name>/goal</command-name>"
        line (str line)]
    (when (or (str/includes? line mark)
              (str/includes? line "<command-name>\\/goal<\\/command-name>")
              (str/includes? line "goal_status"))
      (when-let [e (guard Exception nil (json/read-str line :key-fn keyword))]
        (let [att (:attachment e)
              text (some-> e :message :content content-text)]
          (cond
            (and (= "goal_status" (:type att)) (string? (:condition att)))
            {:condition (:condition att) :met? (true? (:met att))}

            (and text (str/includes? text mark))
            {:args (or (some-> text command-args str/trim) "")}))))))

(defn goal-text
  "The goal the latest goal entry of LINES (a transcript, oldest first) set,
   or nil when that entry cleared or met it, or there is none.

   Two entries say it. A `/goal <text>` command typed at the prompt, and the
   `goal_status` attachment Claude Code writes each time it checks the goal
   (`{\"type\":\"goal_status\",\"met\":false,\"condition\":<text>}`). A goal
   set some other way (pane %8, 2026-11-21: a /goal in a queued message, or
   one restored on resume) leaves no command entry, only the attachment, so
   the newest of either kind wins."
  [lines]
  (let [entry (some goal-entry (rseq (vec lines)))]
    (cond
      (nil? entry) nil
      (:condition entry) (when-not (:met? entry) (not-empty (str/trim (:condition entry))))
      :else (let [args (:args entry)]
              (when-not (or (str/blank? args) (#{"clear" "off" "stop"} (str/lower-case args)))
                args)))))

(defn last-assistant-text
  "The text of the newest assistant message in LINES (a transcript, oldest
   first) that says something: thinking and tool calls are skipped. Nil when
   there is none."
  [lines]
  (some (fn [line]
          (when (str/includes? line "\"assistant\"")
            (let [entry (guard Exception nil (json/read-str line :key-fn keyword))
                  content (get-in entry [:message :content])
                  text (when (= "assistant" (:type entry))
                         (if (string? content)
                           content
                           (->> content (filter #(= "text" (:type %))) (keep :text) (str/join "\n"))))]
              (not-empty (some-> text str/trim)))))
        (rseq (vec lines))))

(defn compact-boundaries
  "Every compaction LINES (a transcript, oldest first) records, oldest first:
   Claude Code writes one `{\"type\":\"system\",\"subtype\":\"compact_boundary\"}`
   line when a /compact (or an auto compaction) has finished, whatever the
   screen showed meanwhile. Each is {:pre-tokens :post-tokens :trigger}, a
   key nil when the line does not carry it."
  [lines]
  (into []
        (keep (fn [line]
                (when (str/includes? (str line) "compact_boundary")
                  (let [e (guard Exception nil (json/read-str line :key-fn keyword))]
                    (when (and (= "system" (:type e)) (= "compact_boundary" (:subtype e)))
                      (let [m (:compactMetadata e)]
                        {:pre-tokens (:preTokens m)
                         :post-tokens (:postTokens m)
                         :trigger (:trigger m)}))))))
        lines))

(defn pane-row
  "One pane's row from its tmux PANE map, its SCREEN facts and SESSIONS.
   TTY-SESSION, when given, is {:session :ambiguous?} of the live session whose
   process owns the pane's tty: the join of last resort, used when no name
   joins (a shell pane that hides a running session has no footer to name it)."
  ([pane facts sessions] (pane-row pane facts sessions nil))
  ([pane facts sessions tty-session]
   (let [title-name (screen/title-name (:title pane))
         names (distinct (remove nil? [(:footer-name facts) title-name]))
         [name* joined] (or (some (fn [name]
                                    (when-let [joined (join-session sessions name (:cwd pane))]
                                      [name joined]))
                                  names)
                            (when tty-session
                              [(or (first names) (get-in tty-session [:session :name]))
                               (assoc tty-session :via-tty? true)])
                            [(first names) nil])
         {:keys [session ambiguous? via-tty?]} joined
         status0 (some-> (:status session) keyword)
         ;; The session file and the screen disagree: a session that says it
         ;; waits while the spinner runs, or says it works while a dialog
         ;; stands. Neither is trusted: the status is :unknown (frictions
         ;; 20261122002259-5d49c2de), the dialog stays reported.
         conflict? (boolean (or (and (= :waiting status0) (:busy? facts) (not (:dialog facts)))
                                (and (= :busy status0) (:dialog facts))))
         status (if conflict? :unknown status0)]
     (cond-> {:pane (:pane pane)
              :target (:target pane)
              :name name*
              :cwd (or (:cwd session) (:cwd pane))
              :session-id (:sessionId session)
              :job-id (:jobId session)
              :pid (:pid session)
              :kind (:kind session)
              :status status
              :ctx-tokens (:ctx-tokens facts)
              :busy? (boolean (or (:busy? facts) (= :busy status)))
              :goal-active? (:goal-active? facts)
              :goal-ended? (boolean (:goal-ended? facts))
              :goal-age (:goal-age facts)
              :activity (:activity facts)
              :vim-mode (:vim-mode facts)
              :input (:input facts)
              :suggestion (:suggestion facts)
              :dialog (:dialog facts)
              :tty (not-empty (:tty pane))}
       ;; The /goal Stop-hook loop (card 20261122170735-7c6f5ad3). Only set
       ;; when the screen shows it; :goal is the goal TEXT (`panes`
       ;; :include-goal?), so the footer's goal state is :goal-status.
       (:goal-status facts) (assoc :goal-status (:goal-status facts))
       (:agents-view facts) (assoc :agents-view (:agents-view facts))
       (:stop-hook-running? facts) (assoc :stop-hook-running? true)
       (:goal-continuing? facts) (assoc :goal-continuing? true)
       via-tty? (assoc :joined-by :tty)
       ambiguous? (assoc :ambiguous? true)
       (nil? session) (assoc :unjoined? true)))))

;;; Collect

(defn list-raw
  "Every pane on the server, as `parse-panes` rows."
  [{:keys [tmux!]}]
  (let [{:keys [exit out err]} (tmux! ["list-panes" "-a" "-F" list-format])]
    (if (zero? exit)
      (parse-panes out)
      (throw (ex-info (str "tmux list-panes failed: " (str/trim (str err)))
                      {:type :tmux/list-failed :exit exit})))))

(defn capture
  "The last LINES screen lines of PANE-ID, trailing blanks trimmed. Escapes are
   kept (`-e`): the dimmed prompt suggestion differs from typed text only by
   its SGR 2, so `screen/read-screen` needs them. Strip with
   `screen/strip-ansi` before showing a line."
  [{:keys [tmux!]} pane-id lines]
  (let [{:keys [exit out]} (tmux! ["capture-pane" "-p" "-e" "-t" pane-id "-S" (str (- lines))])]
    (when (zero? exit)
      (mapv str/trimr (split-on (str out) "\n")))))

(defn claude-pane?
  "Is tmux PANE running Claude Code? Its foreground command names it, or its
   process title is the Claude Code version (`2.1.319`)."
  [{:keys [command]}]
  (let [c (str command)]
    (or (= "claude" c)
        (and (seq c) (every? #(or (Character/isDigit ^char %) (= \. %)) c)))))

(defn codex-pane?
  "Is the pane's foreground command Codex? Titles are not identity evidence."
  [{:keys [command]}]
  (= "codex" command))

(defn agy-pane?
  "Is the pane's foreground command the Antigravity CLI (`agy`)? Titles are
   not identity evidence."
  [{:keys [command]}]
  (= "agy" command))

(defn- codex-row
  "Read-only terminal identity. Codex state is not inferred from Claude files."
  [pane]
  (assoc (select-keys pane [:pane :target :cwd :title :command])
         :pane-pid (:pid pane)
         :provider :codex
         :status :unknown
         :capabilities #{:read-screen}
         :unjoined? true))

(defn- agy-row
  "Terminal identity AND the live screen facts of an agy pane.

   agy keeps no session files this addon reads, so the row is never joined to
   a Claude session: it is `:unjoined?` always. It carries only what its
   screen proves (`:status`, `:busy?`, `:input`, `:dialog`, `:activity`) and
   the two verbs that work on it."
  [pane facts]
  (assoc (select-keys pane [:pane :target :cwd :title :command])
         :pane-pid (:pid pane)
         ;; The pane's own pid IS the agy process, which is what a pid
         ;; caller id names: the own-pane guard reads it here.
         :pid (some-> (:pid pane) str parse-long)
         :provider :agy
         :status (:status facts)
         :busy? (boolean (:busy? facts))
         :input (:input facts)
         :dialog (:dialog facts)
         :activity (:activity facts)
         :capabilities #{:read-screen :say}
         :unjoined? true))

;;; Boundary

(defn- other-provider-pane? [p]
  (or (codex-pane? p) (agy-pane? p)))

(defn tty-sessions
  "The live Claude session of each tty, from SESSIONS and PROCS ({pid {:tty
   :command}}, the host's `:pid-procs`): {\"/dev/pts/9\" {:session s :ambiguous?
   bool}}. A session counts only when its pid is alive, runs Claude Code (its
   command is `claude` or the version title) and has a controlling tty, so a
   stale session file whose pid was reused by another program joins nothing.
   Several sessions on one tty: the newest, flagged ambiguous."
  [sessions procs]
  (->> sessions
       (keep (fn [s]
               (let [proc (get procs (:pid s))]
                 (when (and proc (claude-pane? {:command (:command proc)}))
                   [(:tty proc) s]))))
       (group-by first)
       (into {} (map (fn [[tty pairs]]
                       (let [ss (map second pairs)]
                         [tty {:session (last (sort-by :updatedAt ss))
                               :ambiguous? (> (count ss) 1)}]))))))

(defn- project-adder
  "A fn adding :project, the hive project id of a row's cwd, through the
   host's optional :project-of. It asks once per distinct cwd; an unknown
   project adds no key."
  [h]
  (let [project-of (memoize (or (:project-of h) (constantly nil)))]
    (fn [row]
      (if-let [project (project-of (:cwd row))]
        (assoc row :project project)
        row))))

(defn panes
  "Assistant panes as rows. OPTS:
     :provider       :claude (default), :codex, :agy or :all
     :include-goal?  read Claude goal-active transcripts for :goal
     :lines          screen lines to read (default 40).
   Automation callers retain the Claude-only default; the MCP verb passes
   :all. Codex inventory captures no screen and joins no Claude session file;
   agy inventory captures its screen (it has nothing else) and joins no
   Claude session file either.

   A row of any provider carries :project, the hive project id of its cwd,
   when the host's :project-of knows one.

   A Claude session running in the background of a shell pane (the pane's
   foreground command is `bash`) is still a Claude pane: its session file's
   pid owns the pane's tty. That join needs the host's `:pid-procs`; a host
   without it finds only panes whose foreground command is Claude."
  ([] (panes (host/host) {}))
  ([h] (panes h {}))
  ([h {:keys [include-goal? lines provider] :or {lines 40 provider :claude}}]
   (when-not (#{:claude :codex :agy :all} provider)
     (throw (ex-info "Unsupported pane provider" {:provider provider})))
   (let [claude? (#{:claude :all} provider)
         all-raw (list-raw h)
         shells (when claude?
                  (filterv #(and (not (claude-pane? %)) (not (other-provider-pane? %))
                                 (seq (:tty %)))
                           all-raw))
         sessions (when (and claude? (or (some claude-pane? all-raw) (seq shells)))
                    ((:sessions h)))
         by-tty (when (and (seq shells) (:pid-procs h) (seq sessions))
                  (tty-sessions sessions ((:pid-procs h) (keep :pid sessions))))
         raw (filterv (fn [p]
                        (or (and claude? (claude-pane? p))
                            (and claude? (contains? by-tty (:tty p)) (not (other-provider-pane? p)))
                            (and (#{:codex :all} provider) (codex-pane? p))
                            (and (#{:agy :all} provider) (agy-pane? p))))
                      all-raw)
         add-project (project-adder h)]
     (mapv (fn [p]
             (add-project
              (cond
                ;; agy is read from its screen alone: no session files exist.
                (agy-pane? p)
                (agy-row p (agy/read-screen (or (capture h (:pane p) lines) [])))

                (codex-pane? p)
                (codex-row p)

                :else
                (let [row (assoc (pane-row p (screen/read-screen (or (capture h (:pane p) lines) []))
                                           sessions (get by-tty (:tty p)))
                                 :provider :claude
                                 :capabilities #{:read-screen :say :compact :goal :answer})]
                  (if (and include-goal? (:goal-active? row) (:session-id row))
                    (assoc row :goal (goal-text (or ((:transcript h) (:cwd row) (:session-id row)) [])))
                    row)))))
           raw))))

(defn pane
  "The row of the pane REF names: a pane id (%3), a target (1:3.1), a session
   name or a session id. Nil when none matches."
  ([ref] (pane (host/host) ref {}))
  ([h ref] (pane h ref {}))
  ([h ref opts]
   (let [rows (panes h opts)]
     (or (some #(when (= ref (:pane %)) %) rows)
         (some #(when (= ref (:target %)) %) rows)
         (some #(when (= ref (:session-id %)) %) rows)
         (some #(when (= ref (:name %)) %) rows)))))
