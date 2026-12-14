(ns hive-tmux.claude.panes-bg-test
  "A Claude session running in the background of a shell pane (foreground
   command `bash`) is found through its session pid's tty. Fake tmux output
   and fake process tables only: nothing here touches a real pane or `ps`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-tmux.claude.host :as host]
            [hive-tmux.claude.panes :as panes]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn- tsv [& cols] (str/join "\t" cols))

(def ^:private claude-line (tsv "%1" "s" "0" "1" "100" "claude" "/w" "" "/dev/pts/1"))
(def ^:private codex-line  (tsv "%2" "s" "0" "2" "200" "codex" "/c" "t" "/dev/pts/2"))
(def ^:private bash-line   (tsv "%3" "s" "0" "3" "300" "bash" "/z" "" "/dev/pts/3"))

(defn- fake-host
  [lines sessions]
  {:tmux!      (fn [argv]
                 (if (= "list-panes" (first argv))
                   {:exit 0 :out (str/join "\n" lines)}
                   {:exit 0 :out ""}))
   :sessions   (fn [] sessions)
   :transcript (constantly [])})

(deftest parse-ps-procs-reads-pid-tty-and-command
  (is (= {110819 {:tty "/dev/pts/8" :command "2.1.346"}
          47 {:tty "/dev/tty1" :command "claude"}}
         (host/parse-ps-procs
          " 110819 pts/8    2.1.346\n     2 ?        kthreadd\n    47 tty1     claude\n junk\n")))
  (is (= {} (host/parse-ps-procs ""))))

(deftest tty-sessions-keeps-only-live-claude-processes
  (let [s1 {:pid 10 :name "a" :updatedAt 1}
        s2 {:pid 11 :name "b" :updatedAt 2}
        s3 {:pid 12 :name "reused" :updatedAt 3}
        s4 {:pid 13 :name "dead" :updatedAt 4}
        procs {10 {:tty "/dev/pts/3" :command "claude"}
               11 {:tty "/dev/pts/3" :command "2.1.319"}
               12 {:tty "/dev/pts/4" :command "vim"}}]
    (is (= {"/dev/pts/3" {:session s2 :ambiguous? true}}
           (panes/tty-sessions [s1 s2 s3 s4] procs))
        "a reused pid, a dead pid: no join")))

(deftest a-bg-claude-session-behind-a-bash-pane-is-found-by-tty
  (let [session {:pid 777 :sessionId "sid-bg" :name "bg peer" :cwd "/z" :status "busy" :updatedAt 1}
        h (assoc (fake-host [bash-line claude-line] [session])
                 :pid-procs (fn [pids]
                              (is (= [777] (vec pids)))
                              {777 {:tty "/dev/pts/3" :command "claude"}}))
        rows (panes/panes h)
        row (first (filter #(= "%3" (:pane %)) rows))]
    (is (= ["%3" "%1"] (mapv :pane rows)) "tmux order")
    (is (= "sid-bg" (:session-id row)))
    (is (= "bg peer" (:name row)))
    (is (= 777 (:pid row)))
    (is (= :tty (:joined-by row)))
    (is (not (:unjoined? row)))
    (is (= :claude (:provider row)))
    (is (= "%3" (:pane (panes/pane h "sid-bg"))))))

(deftest a-shell-pane-with-no-claude-on-its-tty-stays-out
  (let [session {:pid 777 :sessionId "sid-bg" :name "bg peer" :cwd "/z" :updatedAt 1}
        h (assoc (fake-host [bash-line codex-line] [session])
                 :pid-procs (fn [_] {777 {:tty "/dev/pts/9" :command "claude"}}))]
    (is (= [] (panes/panes h)) "the session lives on another tty")
    (is (= ["%2"] (mapv :pane (panes/panes h {:provider :codex}))))
    (is (= ["%2"] (mapv :pane (panes/panes h {:provider :all}))) "codex stays codex")))

(deftest a-host-without-pid-procs-sees-only-foreground-claude
  (let [h (fake-host [bash-line claude-line] [{:pid 777 :name "x" :updatedAt 1}])]
    (is (= ["%1"] (mapv :pane (panes/panes h))))))

(deftest no-sessions-read-when-no-shell-and-no-claude-pane
  (let [read? (atom false)
        h (assoc (fake-host [codex-line] []) :sessions (fn [] (reset! read? true) []))]
    (panes/panes h {:provider :codex})
    (is (false? @read?))))
