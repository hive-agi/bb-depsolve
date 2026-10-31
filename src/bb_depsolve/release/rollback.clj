(ns bb-depsolve.release.rollback
  "Undo a release that was cut locally but never published.

   A killed cascade can leave a project with a local release tag and its
   release commits while nothing reached the remote. Undoing that is safe only
   while the remote has seen none of it, so the decision is pure: it reads a
   snapshot of the local and remote state and answers either a refusal with
   its reason or the git commands that restore the pre-bump sha.

   state {:tag            \"v0.4.3\"
          :pre-sha        sha HEAD had before the bump (from the checkpoint)
          :head-sha       current HEAD
          :local-tag-sha  sha the local tag points at, or nil
          :branch-ref     \"refs/heads/main\" the release pushes to, or nil
          :dirty?         working tree has uncommitted changes
          :remote-refs    {ref sha} the remote serves, or nil when unknown}

   decision {:decision :undo | :noop | :refuse
             :reason   keyword (refusals only)
             :commands [[git-arg ...] ...]}"
  (:require [hive-dsl.result :as r]))

(defn- tag-ref
  [tag]
  (str "refs/tags/" tag))

(defn- tag-published?
  "True when REMOTE-REFS serves TAG, as the tag object or its peeled commit."
  [remote-refs tag]
  (or (contains? remote-refs (tag-ref tag))
      (contains? remote-refs (str (tag-ref tag) "^{}"))))

(defn- commits-published?
  "True when HEAD moved past the pre-bump sha and the remote branch already
   serves HEAD, so the undo would discard published commits."
  [{:keys [branch-ref remote-refs head-sha pre-sha]}]
  (let [remote-sha (get remote-refs branch-ref)]
    (boolean (and branch-ref remote-sha
                  (not= head-sha pre-sha)
                  (= remote-sha head-sha)))))

(defn- refuse
  [reason]
  {:decision :refuse :reason reason :commands []})

(defn undo-decision
  "Decide whether STATE's local release can be undone. Pure.
   Refuses when the remote is unknown, the tag or the release commits are
   already on the remote, no pre-bump sha was recorded, or the tree is dirty.
   Answers :noop when HEAD is at the pre-bump sha and no local tag exists."
  [{:keys [tag pre-sha head-sha local-tag-sha dirty? remote-refs] :as state}]
  (cond
    (nil? remote-refs)               (refuse :remote-unknown)
    (tag-published? remote-refs tag) (refuse :tag-published)
    (commits-published? state)       (refuse :commits-published)
    (nil? pre-sha)                   (refuse :no-snapshot)
    dirty?                           (refuse :dirty-tree)
    :else
    (let [commands (cond-> []
                     local-tag-sha           (conj ["tag" "-d" tag])
                     (not= head-sha pre-sha) (conj ["reset" "--keep" pre-sha]))]
      (if (seq commands)
        {:decision :undo :commands commands}
        {:decision :noop :commands []}))))

(defn execute-undo!
  "Run DECISION's commands through RUN-GIT! (fn [args] => Result), stopping at
   the first failure. A refusal is answered as an err carrying its :reason.
   => Result of DECISION."
  [run-git! {:keys [decision reason commands] :as d}]
  (if (= :refuse decision)
    (r/err {:kind :rollback/refused :reason reason})
    (reduce (fn [acc args]
              (let [result (run-git! args)]
                (if (r/ok? result)
                  acc
                  (reduced (r/err {:kind :rollback/git-failed
                                   :args args
                                   :error (:error result)})))))
            (r/ok d)
            commands)))
