(ns bb-depsolve.core.sync-pins-test
  "`sync` honours the workspace's depsolve-pins.edn: a held pin is never
   written, is reported HELD with its reason, and every other coordinate still
   moves. Runs the command over a throwaway workspace with the registry and tag
   lookups stubbed."
  (:require [babashka.fs :as fs]
            [bb-depsolve.core.parity :as parity]
            [bb-depsolve.core.pins :as pins]
            [bb-depsolve.core.resolve :as resolve]
            [bb-depsolve.core.resolve.registries :as registries]
            [bb-depsolve.core.sync :as sync]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]))

(def ^:private anvil 'io.github.acme/anvil)
(def ^:private rocket 'io.github.acme/rocket)
(def ^:private magnet 'io.github.acme/magnet)

(def ^:private deps-edn
  (str "{:deps {io.github.acme/anvil  {:mvn/version \"1.0.0\"}\n"
       "        io.github.acme/rocket {:mvn/version \"1.0.0\"}\n"
       "        io.github.acme/magnet {:git/tag \"v1.0.0\" :git/sha \"aaaaaaa\"}}}\n"))

(defn- run-sync
  "Run sync over a fresh workspace of the projects `shop` and `yard`, both
   declaring `deps-edn`. PINS is the :pins vector, or nil for no pins file;
   LATEST is the version every registry answers. Returns {:out :deps}, :deps
   being {project {lib coord}} as the files read afterwards."
  [{:keys [pins latest opts] :or {latest "1.2.0"}}]
  (fs/with-temp-dir [root {}]
    (doseq [project ["shop" "yard"]]
      (fs/create-dirs (fs/path root project))
      (spit (fs/file root project "deps.edn") deps-edn))
    (when pins
      (spit (fs/file root pins/default-file-name) (pr-str {:pins pins})))
    (let [out (with-redefs [registries/resolve-mvn-reads
                            (fn [& _] {:versions [{:id "clojars" :url "https://repo.clojars.org"
                                                   :public? true :version latest}]
                                       :unread []})
                            resolve/resolve-lib-tags
                            (fn [& _] (r/ok {:tag "v1.2.0" :sha "bbbbbbbbbb"
                                             :sha-short "bbbbbbb" :source :remote}))
                            parity/findings (constantly [])]
                (with-out-str
                  (sync/sync-cmd {:opts (merge {:root (str root) :org "acme"} opts)})))]
      {:out  (str/replace out #"\u001b\[[0-9;]*m" "")
       :deps (into {} (for [project ["shop" "yard"]]
                        [project (:deps (edn/read-string
                                         (slurp (fs/file root project "deps.edn"))))]))})))

(defn- held-lines
  "The lines of OUT that report a held pin."
  [out]
  (filterv #(str/includes? % "pinned in depsolve-pins.edn") (str/split-lines out)))

(deftest a-project-scoped-pin-is-the-only-coordinate-sync-leaves-alone-test
  (let [{:keys [out deps]} (run-sync {:pins [{:lib anvil :version "1.0.0" :project "shop"
                                              :reason "shop ships with anvil 1.0.0"}]
                                      :opts {:apply true}})
        moved {:git/tag "v1.2.0" :git/sha "bbbbbbb"}]
    (is (= {"shop" {anvil {:mvn/version "1.0.0"} rocket {:mvn/version "1.2.0"} magnet moved}
            "yard" {anvil {:mvn/version "1.2.0"} rocket {:mvn/version "1.2.0"} magnet moved}}
           deps)
        "only the pinned lib in the pinned project stays")
    (is (str/includes? out "1 pin(s) HELD, not applied:"))
    (is (= 1 (count (held-lines out))))
    (is (re-find #"shop\s+deps\.edn\s+io\.github\.acme/anvil\s+1\.0\.0 -> 1\.2\.0 \(mvn via clojars\)\s+pinned in depsolve-pins\.edn: shop ships with anvil 1\.0\.0"
                 (str (first (held-lines out)))))
    (is (str/includes? out "5 mismatches found") "a held row is not counted as a mismatch to write")))

(deftest without-a-pins-file-sync-moves-everything-test
  (let [{:keys [out deps]} (run-sync {:opts {:apply true}})]
    (is (= #{"1.2.0"} (set (for [project ["shop" "yard"] lib [anvil rocket]]
                             (get-in deps [project lib :mvn/version])))))
    (is (not (str/includes? out "HELD")))))

(deftest a-workspace-wide-pin-holds-a-git-coordinate-in-every-project-test
  (let [{:keys [out deps]} (run-sync {:pins [{:lib magnet}] :opts {:apply true}})]
    (is (= #{{:git/tag "v1.0.0" :git/sha "aaaaaaa"}}
           (set (map #(get % magnet) (vals deps)))))
    (is (= "1.2.0" (get-in deps ["shop" rocket :mvn/version])))
    (is (= 2 (count (held-lines out))) "one row per project, also without a :reason")))

(deftest a-plan-whose-every-row-is-held-does-not-claim-to-be-in-sync-test
  (testing "--only does not release a pin"
    (let [{:keys [out deps]} (run-sync {:pins [{:lib anvil :reason "kept"}]
                                        :opts {:apply true :only (str anvil)}})]
      (is (= #{"1.0.0"} (set (map #(get-in % [anvil :mvn/version]) (vals deps)))))
      (is (= 2 (count (held-lines out))))
      (is (not (str/includes? out "All internal deps are in sync")))
      (is (str/includes? out "every mismatch is held")))))

(deftest a-held-row-does-not-count-as-a-downgrade-test
  (let [{:keys [out]} (run-sync {:pins [{:lib anvil} {:lib rocket}] :latest "0.9.0"})]
    (is (= 4 (count (held-lines out))))
    (is (not (str/includes? out "move a pin DOWN"))
        "a row that will not be written cannot make --apply refuse the rest")))
