(ns hive-tmux.resolve
  "Late-bound resolution of optional hive-mcp collaborators.

   Internal to hive-tmux: the one definition of `try-resolve` that terminal,
   vessel, init and swarm-bridge share."
  (:require [hive-dsl.result :refer [rescue]]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>
;;
;; SPDX-License-Identifier: MIT

(defn try-resolve
  "Fully-qualified symbol -> its Var, or nil. Never throws.

   `rescue` catches ANY Throwable, and that is load-bearing rather than
   defensive: `requiring-resolve` on a namespace whose transitive deps are
   absent throws `NoClassDefFoundError`, which is an Error, not an Exception.
   A guard written as `(guard Exception nil ...)` therefore lets exactly the
   optional-dependency case escape, the one case this helper exists to absorb."
  [sym]
  (rescue nil (requiring-resolve sym)))
