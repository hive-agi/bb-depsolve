(ns bb-depsolve.core.sync.only-test
  "`sync --only`: the lib filter over planned changes is a pure function.
   Unit cases pin the parsing shared with `upgrade --only`; the properties pin
   that the filtered plan is a subset of the plan, holds exactly the entries
   whose lib is named, and that an absent or blank --only changes nothing."
  (:require [bb-depsolve.core.sync.only :as only]
            [bb-depsolve.core.upgrade.guard :as guard]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(def ^:private schemas 'io.github.hive-agi/hive-schemas)
(def ^:private dsl 'io.github.hive-agi/hive-dsl)
(def ^:private spi 'io.github.hive-agi/hive-spi)

(def ^:private plan
  [{:coord :git :project "a" :lib schemas :path "/w/a/deps.edn" :old-tag "v1" :new-tag "v2"}
   {:coord :mvn :project "a" :lib dsl :path "/w/a/deps.edn" :old-version "1" :new-version "2"}
   {:coord :mvn :project "b" :lib schemas :path "/w/b/deps.edn" :old-version "1" :new-version "2"}
   {:coord :git :project "b" :lib spi :path "/w/b/bb.edn" :old-tag "v1" :new-tag "v2"}
   {:coord :mvn :project "b" :lib schemas :path "/w/b/deps.edn" :old-version "1" :new-version "2"}])

(deftest only-set-parses-like-upgrade-only-test
  (is (= #{schemas dsl} (only/only-set " io.github.hive-agi/hive-schemas , io.github.hive-agi/hive-dsl,")))
  (is (= #{'cheshire/cheshire} (only/only-set "cheshire")) "a bare name stands for group = artifact")
  (is (nil? (only/only-set nil)))
  (is (nil? (only/only-set "  ")))
  (is (nil? (only/only-set ",,")))
  (doseq [csv ["a/b" "a/b, c/d" "x" nil "" ",,"]]
    (is (= (guard/parse-libs csv) (only/only-set csv)) "the very parser upgrade uses")))

(deftest malformed-is-a-nonblank-value-naming-nothing-test
  (is (true? (only/malformed? ",")))
  (is (true? (only/malformed? " , ,")))
  (is (not (only/malformed? nil)))
  (is (not (only/malformed? "")))
  (is (not (only/malformed? "   ")))
  (is (not (only/malformed? "a/b"))))

(deftest select-keeps-only-the-named-libs-in-order-test
  (testing "one lib, duplicates and order kept"
    (is (= [(nth plan 0) (nth plan 2) (nth plan 4)]
           (only/select "io.github.hive-agi/hive-schemas" plan))))
  (testing "several libs"
    (is (= [(nth plan 0) (nth plan 1) (nth plan 2) (nth plan 4)]
           (only/select "io.github.hive-agi/hive-schemas,io.github.hive-agi/hive-dsl" plan))))
  (testing "a lib with no row yields an empty plan"
    (is (= [] (only/select "io.github.hive-agi/hive-weave" plan))))
  (testing "absent or blank is today's behaviour"
    (is (= plan (only/select nil plan)))
    (is (= plan (only/select "" plan)))
    (is (= plan (only/select "  " plan)))
    (is (= plan (only/select ",," plan)))))

(deftest select-libs-and-unmatched-test
  (let [libs {schemas {:dir-name "hive-schemas" :coords #{:mvn}}
              dsl     {:dir-name "hive-dsl" :coords #{:git}}}]
    (is (= {schemas (get libs schemas)} (only/select-libs "io.github.hive-agi/hive-schemas" libs)))
    (is (= libs (only/select-libs nil libs)))
    (is (= libs (only/select-libs "" libs)))
    (is (= {} (only/select-libs "io.github.hive-agi/hive-weave" libs)))
    (is (= ['io.github.hive-agi/hive-weave]
           (only/unmatched "io.github.hive-agi/hive-weave,io.github.hive-agi/hive-dsl" libs)))
    (is (= [] (only/unmatched nil libs)))))

(deftest scope-bang-reports-the-scope-and-names-the-stranger-test
  (let [libs {schemas {:dir-name "hive-schemas" :coords #{:mvn}}
              dsl     {:dir-name "hive-dsl" :coords #{:git}}}
        out (with-out-str
              (is (= {schemas (get libs schemas)}
                     (only/scope! "io.github.hive-agi/hive-schemas,io.github.hive-agi/nope" libs))))]
    (is (str/includes? out "1 of 2 internal lib(s) in scope"))
    (is (str/includes? out "io.github.hive-agi/nope"))
    (is (= "" (with-out-str (is (= libs (only/scope! nil libs))))) "no --only, no output")))

;; =============================================================================
;; Properties
;; =============================================================================

(def ^:private gen-lib
  (gen/elements [schemas dsl spi 'io.github.hive-agi/hive-weave 'cheshire/cheshire]))

(def ^:private gen-change
  (gen/let [lib gen-lib
            project (gen/elements ["a" "b" "c"])
            coord (gen/elements [:git :mvn])
            n gen/nat]
    {:coord coord :project project :lib lib :path (str "/w/" project "/deps.edn")
     :old-version (str n) :new-version (str (inc n))}))

(def ^:private gen-plan (gen/vector gen-change 0 25))

(def ^:private gen-csv
  (gen/fmap (fn [libs] (str/join "," (map str libs)))
            (gen/vector gen-lib 1 4)))

(defspec filtered-plan-is-a-subset-holding-exactly-the-named-libs 200
  (prop/for-all [rows gen-plan csv gen-csv]
    (let [libs (only/only-set csv)
          out (only/select csv rows)]
      (and (every? (set rows) out)
           (every? #(contains? libs (:lib %)) out)
           (= (count out) (count (filter #(contains? libs (:lib %)) rows)))
           (= out (filterv #(contains? libs (:lib %)) rows))))))

(defspec absent-or-blank-only-is-the-unfiltered-plan 100
  (prop/for-all [rows gen-plan
                 csv (gen/elements [nil "" " " ",," " , "])]
    (= rows (only/select csv rows))))

(defspec filtering-is-idempotent-and-monotone-in-the-set 100
  (prop/for-all [rows gen-plan csv gen-csv extra gen-csv]
    (let [once (only/select csv rows)
          wider (only/select (str csv "," extra) rows)]
      (and (= once (only/select csv once))
           (every? (set wider) once)))))
