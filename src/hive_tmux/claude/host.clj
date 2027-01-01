(ns hive-tmux.claude.host
  "The host port the Claude pane verbs read and write through, and its one
   real adapter.

   Stratum: Port + Boundary. Everything that touches the tmux server, the
   Claude Code state directory (~/.claude) or the clock is a key of the port
   map, so `panes` and `compact` are tested with a stub map and no tmux.

   The adapter shells out to the tmux CLI rather than libtmux: the panes a
   supervisor watches are on whatever server the operator runs, not only the
   `hive` session the python bridge owns."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-dsl.result :refer [guard]]
            [hive-tmux.resolve :refer [try-resolve]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(def Host
  "The port. Each value is a fn:
     :tmux!        (argv) or (argv stdin) -> {:exit int :out str :err str}
     :sessions     () -> [session-map ...]  (sessions/<pid>.json, parsed, keys keywordized)
     :transcript   (cwd session-id) -> [line ...] or nil
     :pid-procs    (pids) -> {pid {:tty \"/dev/pts/N\" :command \"claude\"}}; optional, a host without it
                   never finds a Claude session behind a shell pane
     :project-of   (cwd) -> hive project id or nil; optional, a host without it
                   adds no :project to a row
     :sleep!       (ms) -> nil
     :now-ms       () -> epoch ms"
  [:map
   [:tmux! fn?] [:sessions fn?] [:transcript fn?] [:sleep! fn?] [:now-ms fn?]
   [:project-of {:optional true} fn?]])

(defn claude-home
  "The Claude Code state directory: $CLAUDE_CONFIG_DIR, else user.home/.claude."
  []
  (or (not-empty (System/getenv "CLAUDE_CONFIG_DIR"))
      (str (System/getProperty "user.home") "/.claude")))

(defn project-slug
  "The projects/ directory name of CWD: every character that is not a letter
   or digit becomes `-` (\"/srv/a.b\" -> \"-srv-a-b\")."
  [cwd]
  (apply str (map #(if (Character/isLetterOrDigit ^char %) % \-) (str cwd))))

(def project-id-sym
  "The host's directory -> project id resolver, the one pane senses get their
   project from."
  'hive-mcp.tools.memory.scope/get-current-project-id)

(defn project-of
  "The hive project id of directory CWD, resolved by RESOLVER (a fn of cwd;
   default: `project-id-sym`, resolved softly), or nil when CWD is blank, no
   resolver is loaded, it throws, or it answers \"global\" (no project)."
  ([cwd] (project-of (try-resolve project-id-sym) cwd))
  ([resolver cwd]
   (when (and resolver (not (str/blank? (str cwd))))
     (let [id (guard Throwable nil (resolver cwd))]
       (when (and (string? id) (not (str/blank? id)) (not= "global" id))
         id)))))

(defn- read-json [f]
  (guard Exception nil (json/read-str (slurp f) :key-fn keyword)))

(defn- session-files
  "Only <pid>.json. The <pid>.<hash>.key files beside them are credentials and
   are never opened."
  [dir]
  (->> (.listFiles (io/file dir))
       (filter #(let [n (.getName ^java.io.File %)]
                  (and (str/ends-with? n ".json")
                       (every? (fn [c] (Character/isDigit ^char c))
                               (subs n 0 (- (count n) 5))))))))

(defn- tmux-argv [socket-name argv]
  (into (if socket-name ["tmux" "-L" socket-name] ["tmux"]) argv))

(defn parse-ps-procs
  "OUT of `ps -o pid=,tty=,comm= -p ...` as {pid {:tty \"/dev/<tty>\" :command c}}.
   A process with no controlling terminal (`?`, `-`, `??`) is left out."
  [out]
  (into {}
        (keep (fn [line]
                (let [[pid tty command] (str/split (str/trim (str line)) #"\s+" 3)]
                  (when (and pid tty
                             (re-matches #"\d+" pid)
                             (not (#{"?" "??" "-"} tty)))
                    [(parse-long pid) {:tty (str "/dev/" tty) :command command}]))))
        (str/split-lines (str out))))

(defn- ps-procs
  "The controlling terminal and command of each live pid in PIDS,
   {pid {:tty \"/dev/pts/N\" :command \"claude\"}}. One read-only `ps`; a dead pid
   is simply absent, a failed `ps` is {}."
  [pids]
  (let [pids (vec (distinct (filter integer? pids)))]
    (if (empty? pids)
      {}
      (guard Exception {}
             (parse-ps-procs
              (:out (shell/sh "ps" "-o" "pid=,tty=,comm=" "-p" (str/join "," pids))))))))

(defn cli-host
  "The real adapter. OPTS: :socket-name (tmux -L), :claude-home."
  ([] (cli-host {}))
  ([{:keys [socket-name] :as opts}]
   (let [home (or (:claude-home opts) (claude-home))]
     {:tmux! (fn tmux!
               ([argv] (tmux! argv nil))
               ([argv stdin]
                (let [cmd (tmux-argv socket-name argv)]
                  (apply shell/sh (cond-> cmd stdin (into [:in stdin]))))))
      :sessions (fn []
                  (vec (keep read-json (session-files (str home "/sessions")))))
      :transcript (fn [cwd session-id]
                    (let [f (io/file home "projects" (project-slug cwd)
                                     (str session-id ".jsonl"))]
                      (when (.isFile f)
                        (with-open [r (io/reader f)]
                          (vec (line-seq r))))))
      :pid-procs ps-procs
      :project-of (fn [cwd] (project-of cwd))
      :sleep! (fn [ms] (Thread/sleep (long ms)))
      :now-ms (fn [] (System/currentTimeMillis))})))

(def ^:dynamic *host*
  "The port the verbs use when the caller passes none. Read at call time, so a
   caller may rebind it; the default is the CLI adapter on the default server."
  nil)

(defn host
  "The bound port, or a fresh CLI adapter."
  []
  (or *host* (cli-host)))
