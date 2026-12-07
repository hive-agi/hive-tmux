(ns hive-tmux.resolve-fixture.throwing
  "Fixture: a namespace that throws an Error while loading, the way an
   optional collaborator does when its transitive deps are absent.")

(throw (NoClassDefFoundError. "absent optional dependency"))

(defn f [] :unreachable)
