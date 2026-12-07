(ns bb-depsolve.rollback-test
  "Golden + property + mutation coverage for the local-release undo decision,
   and the executor driven through a stub git runner."
  (:require [bb-depsolve.release.rollback :as rb]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :as tri]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private stranded
  {:tag "v0.4.3" :pre-sha "aaa" :head-sha "ccc" :local-tag-sha "ccc"
   :branch-ref "refs/heads/main" :dirty? false
   :remote-refs {"refs/heads/main" "aaa"}})

(def ^:private cases
  {:stranded-tag-and-commits stranded
   :tag-only                 (assoc stranded :head-sha "aaa" :local-tag-sha "aaa")
   :commits-only             (assoc stranded :local-tag-sha nil)
   :already-clean            (assoc stranded :head-sha "aaa" :local-tag-sha nil)
   :tag-on-remote            (assoc-in stranded [:remote-refs "refs/tags/v0.4.3"] "ccc")
   :peeled-tag-on-remote     (assoc-in stranded [:remote-refs "refs/tags/v0.4.3^{}"] "ccc")
   :commits-on-remote        (assoc-in stranded [:remote-refs "refs/heads/main"] "ccc")
   :remote-unknown           (assoc stranded :remote-refs nil)
   :no-snapshot              (assoc stranded :pre-sha nil)
   :dirty                    (assoc stranded :dirty? true)
   :no-tracked-branch        (assoc stranded :branch-ref nil)})

;; =============================================================================
;; Generator + predicate
;; =============================================================================

(def ^:private gen-sha (gen/elements ["aaa" "bbb" "ccc" nil]))

(def ^:private gen-state
  (gen/let [pre gen-sha
            head (gen/elements ["aaa" "bbb" "ccc"])
            local-tag gen-sha
            branch (gen/elements ["refs/heads/main" nil])
            dirty? gen/boolean
            remote-branch gen-sha
            remote-tag (gen/elements [nil "refs/tags/v1" "refs/tags/v1^{}"])
            known? gen/boolean]
    {:tag "v1" :pre-sha pre :head-sha head :local-tag-sha local-tag
     :branch-ref branch :dirty? dirty?
     :remote-refs (when known?
                    (cond-> {}
                      remote-branch (assoc "refs/heads/main" remote-branch)
                      remote-tag    (assoc remote-tag "ccc")))}))

(defn- decision-valid?
  "A published tag is never undone; an undo never resets to anything but the
   pre-bump sha; a refusal carries a reason and no commands."
  [d]
  (and (#{:undo :noop :refuse} (:decision d))
       (vector? (:commands d))
       (case (:decision d)
         :refuse (and (keyword? (:reason d)) (empty? (:commands d)))
         :noop   (empty? (:commands d))
         :undo   (seq (:commands d)))))

(defn- safe-for?
  [state]
  (let [d (rb/undo-decision state)
        refs (:remote-refs state)]
    (and (decision-valid? d)
         (or (not= :undo (:decision d))
             (and (some? refs)
                  (not (contains? refs "refs/tags/v1"))
                  (not (contains? refs "refs/tags/v1^{}"))
                  (not (:dirty? state))
                  (every? (fn [[op & args]]
                            (or (not= "reset" op) (= [(:pre-sha state)] (rest args))))
                          (:commands d)))))))

;; =============================================================================
;; Mutations
;; =============================================================================

(defn- ignores-remote-tag
  "Broken: undoes even when the tag is already published."
  [state]
  (rb/undo-decision (update state :remote-refs
                            #(some-> % (dissoc "refs/tags/v0.4.3" "refs/tags/v0.4.3^{}")))))

(defn- hard-reset
  "Broken: discards the working tree with reset --hard."
  [state]
  (update (rb/undo-decision state) :commands
          (partial mapv #(if (= "reset" (first %)) ["reset" "--hard" (last %)] %))))

(defn- keeps-local-tag
  "Broken: never deletes the stranded tag."
  [state]
  (update (rb/undo-decision state) :commands
          (partial filterv #(not= "tag" (first %)))))

(defn- unknown-remote-is-empty
  "Broken: treats an unreachable remote as one that holds nothing."
  [state]
  (rb/undo-decision (update state :remote-refs #(or % {}))))

;; =============================================================================
;; Trifecta
;; =============================================================================

(tri/deftrifecta undo-decision-trifecta
  rb/undo-decision
  {:golden-path "test/golden/bb-depsolve/rollback-undo-decision.edn"
   :cases       cases
   :gen         gen-state
   :pred        decision-valid?
   :num-tests   300
   :mutations   [["ignores-remote-tag"      ignores-remote-tag]
                 ["hard-reset"              hard-reset]
                 ["keeps-local-tag"         keeps-local-tag]
                 ["unknown-remote-is-empty" unknown-remote-is-empty]]})

(deftest every-generated-undo-is-safe-test
  (doseq [state (gen/sample gen-state 500)]
    (is (safe-for? state) (pr-str state))))

;; =============================================================================
;; Executor
;; =============================================================================

(defn- recording-runner
  "A stub git runner: records each call, fails the command FAIL-ON."
  [calls fail-on]
  (fn [args]
    (swap! calls conj args)
    (if (= (first args) fail-on)
      (r/err {:message "boom"})
      (r/ok {:exit 0}))))

(deftest execute-undo-runs-the-decision-in-order-test
  (let [calls (atom [])
        d (rb/undo-decision stranded)
        result (rb/execute-undo! (recording-runner calls nil) d)]
    (is (r/ok? result))
    (is (= [["tag" "-d" "v0.4.3"] ["reset" "--keep" "aaa"]] @calls))))

(deftest execute-undo-stops-at-the-first-failure-test
  (let [calls (atom [])
        result (rb/execute-undo! (recording-runner calls "tag")
                                 (rb/undo-decision stranded))]
    (is (r/err? result))
    (is (= :rollback/git-failed (get-in result [:error :kind])))
    (is (= [["tag" "-d" "v0.4.3"]] @calls))))

(deftest execute-undo-never-runs-a-refusal-test
  (testing "a published tag is refused before any git command runs"
    (let [calls (atom [])
          d (rb/undo-decision (:tag-on-remote cases))
          result (rb/execute-undo! (recording-runner calls nil) d)]
      (is (r/err? result))
      (is (= :tag-published (get-in result [:error :reason])))
      (is (empty? @calls)))))
