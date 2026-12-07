(ns bb-depsolve.release.pr-body-trifecta-test
  "Golden, property and mutation checks for the M4.3 PR-body generator:
   conventional-commit theme grouping, internal dep ripples, configurable
   test plan, and section omission when there is nothing to say."
  (:require [bb-depsolve.release.pr-body :as pb]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :as tri]))

;; ---------------------------------------------------------------------------
;; Subject: a one-shot body build over an injected git log + config + released
;; ---------------------------------------------------------------------------

(defn- subject
  "Render the body for INPUT {:log :released :config :test-plan :base :head
   :tag}. Stays deterministic."
  [{:keys [log released config test-plan base head tag]}]
  (pb/build-body
    (cond-> {:base base :head head :tag tag :released released}
      test-plan (assoc :test-plan test-plan))
    (fn [_base _head] log)
    config))

(defn- sound?
  "The body is internally consistent with the input:
   - Summary always present and naming head/base/tag.
   - Themes section present iff at least one conventional-commit subject.
   - Internal dep ripples present iff released is non-empty.
   - Test plan always present, with the configured lines when given."
  [{:keys [log released config test-plan base head tag] :as input}]
  (let [b        (subject input)
        subjects (pb/parse-git-log log)
        themes?  (seq (pb/themes subjects))
        deps?    (seq released)
        plan     (pb/test-plan {:test-plan test-plan} config)]
    (and (str/includes? b "## Summary")
         (str/includes? b (str "Merges " head " into " base " and ships " tag "."))
         (= (boolean themes?) (str/includes? b "## Themes"))
         (= (boolean deps?)    (str/includes? b "## Internal dependency ripples"))
         (str/includes? b "## Test plan")
         (every? #(str/includes? b %) (map str/trim plan)))))

;; Mutants --------------------------------------------------------------------

(defn- always-themes
  "Broken: emits the Themes header even when no subjects parsed."
  [input]
  (str (subject input) "\n\n## Themes\n- chore: nothing"))

(defn- drop-test-plan
  "Broken: omits the test plan section entirely."
  [input]
  (let [b (subject input)]
    (str/replace b #"## Test plan[\s\S]*$" "")))

;; Trifecta -------------------------------------------------------------------

(def ^:private sample-log
  (str "feat(cli): add --dry-run flag\n"
       "fix(core): handle empty deps.edn\n"
       "feat(cli): add --verbose\n"
       "docs: update README\n"
       "refactor(graph): split topo walker\n"
       "test(release): cover resume\n"
       "chore: bump deps\n"
       "random subject without prefix\n"))

(def ^:private sample-released
  {"io.github.hive-agi/hive-dsl" "0.5.8"
   "io.github.hive-agi/hive-test" "v0.3.1"})

(def ^:private cases
  {:basic
   {:log sample-log
    :released sample-released
    :config nil
    :base "main" :head "minor-release" :tag "v1.2.0"}

   :no-log
   {:log ""
    :released sample-released
    :config nil
    :base "main" :head "minor-release" :tag "v1.2.0"}

   :no-deps
   {:log sample-log
    :released {}
    :config nil
    :base "main" :head "minor-release" :tag "v1.2.0"}

   :custom-test-plan
   {:log sample-log
    :released sample-released
    :config {:pr-template {:test-plan ["Run integration suite" "- [ ] Manual check"]}}
    :base "main" :head "minor-release" :tag "v1.2.0"}

   :override-beats-config
   {:log sample-log
    :released sample-released
    :config {:pr-template {:test-plan "config plan"}}
    :test-plan "opts plan"
    :base "main" :head "minor-release" :tag "v1.2.0"}

   :empty
   {:log ""
    :released {}
    :config nil
    :base "main" :head "minor-release" :tag "v1.2.0"}})

(tri/deftrifecta pr-body-trifecta
  subject
  {:golden-path "test/golden/bb-depsolve/pr-body.edn"
   :cases cases
   :gen (gen/let [log   (gen/one-of [(gen/return "")
                                     (gen/return sample-log)
                                     (gen/return "feat: a\nfeat: b\nfix: c\n")])
                  rel   (gen/one-of [(gen/return {})
                                     (gen/return sample-released)])
                  plan  (gen/one-of [(gen/return nil)
                                     (gen/return "Smoke test the build.")
                                     (gen/return ["- [ ] a" "- [ ] b"])])
                  cfg   (gen/one-of [(gen/return nil)
                                     (gen/return {:pr-template {:test-plan "cfg plan"}})])]
          {:log log :released rel :config cfg :test-plan plan
           :base "main" :head "minor-release" :tag "v1.2.0"})
   :pred sound?
   :num-tests 100
   :mutations [["always-themes" always-themes]
               ["drop-test-plan" drop-test-plan]]})

;; Focused assertions ---------------------------------------------------------

(deftest parse-subject-test
  (testing "parses conventional-commit prefixes"
    (is (= {:prefix "feat" :scope nil :text "add flag"}
           (pb/parse-subject "feat: add flag")))
    (is (= {:prefix "fix" :scope "core" :text "handle empty"}
           (pb/parse-subject "fix(core): handle empty")))
    (is (= {:prefix "feat" :scope "cli" :text "breaking"}
           (pb/parse-subject "feat(cli)!: breaking"))))
  (testing "ignores non-conventional lines and unknown prefixes"
    (is (nil? (pb/parse-subject "docs: ignore docs")))
    (is (nil? (pb/parse-subject "random subject")))
    (is (nil? (pb/parse-subject "")))
    (is (nil? (pb/parse-subject nil)))))

(deftest themes-test
  (testing "groups by prefix, top 2 subjects per group, prefix order"
    (let [subjects (pb/parse-git-log sample-log)
          ts       (pb/themes subjects)]
      (is (= ["feat" "fix" "refactor" "test" "chore"] (map :prefix ts)))
      (is (= ["add --dry-run flag" "add --verbose"]
             (:subjects (first ts)))))))

(deftest dep-ripples-test
  (testing "renders <lib> vX.Y.Z, adds v when missing, sorts"
    (is (= ["io.github.hive-agi/hive-dsl v0.5.8"
            "io.github.hive-agi/hive-test v0.3.1"]
           (pb/dep-ripples sample-released))))
  (testing "empty for nil and {}"
    (is (= [] (pb/dep-ripples nil)))
    (is (= [] (pb/dep-ripples {}))))
  (testing "keyword lib is rendered without colon"
    (is (= ["foo/bar v1.0.0"] (pb/dep-ripples {:foo/bar "1.0.0"})))))

(deftest test-plan-test
  (testing "default placeholder when nothing is configured"
    (is (seq (pb/test-plan {} nil))))
  (testing "opts wins over config"
    (is (= ["opts plan"] (pb/test-plan {:test-plan "opts plan"}
                                       {:pr-template {:test-plan "cfg plan"}}))))
  (testing "config fills in when opts is silent"
    (is (= ["cfg plan"] (pb/test-plan {} {:pr-template {:test-plan "cfg plan"}}))))
  (testing "vector form is preserved per line"
    (is (= ["- [ ] a" "- [ ] b"]
           (pb/test-plan {:test-plan ["- [ ] a" "- [ ] b"]} nil)))))

(deftest body-sections-test
  (testing "empty Themes section is omitted"
    (let [b (subject (assoc (:basic cases) :log ""))]
      (is (not (str/includes? b "## Themes")))
      (is (str/includes? b "## Summary"))))
  (testing "empty Internal dep ripples section is omitted"
    (let [b (subject (assoc (:basic cases) :released {}))]
      (is (not (str/includes? b "## Internal dependency ripples")))))
  (testing "all sections render when data is present"
    (let [b (subject (:basic cases))]
      (is (str/includes? b "## Summary"))
      (is (str/includes? b "## Themes"))
      (is (str/includes? b "## Internal dependency ripples"))
      (is (str/includes? b "## Test plan"))
      (is (str/includes? b "io.github.hive-agi/hive-dsl v0.5.8")))))

(deftest read-released-test
  (testing "reads :released from a cascade run record"
    (is (= {"a" "1.0.0"} (pb/read-released {:released {"a" "1.0.0"}}))))
  (testing "nil-safe"
    (is (= {} (pb/read-released nil)))
    (is (= {} (pb/read-released {})))))
