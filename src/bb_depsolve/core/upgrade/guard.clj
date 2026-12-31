(ns bb-depsolve.core.upgrade.guard
  "What `upgrade` may move, decided per consuming dep file. Pure.

   pinned-dep   {:path :project :lib :version :consumer-repos}
   upgrade-row  {:path :project :lib :old-version :new-version}
   held-row     upgrade-row plus
                  :reason    :major | :downgrade | :unreachable | :unread | :pinned
                  :registry  repo id (only for :unreachable)
                  :unread    the reachable failed registry reads (only for :unread)
                  :pin       the pin entry (only for :pinned)"
  (:require [bb-depsolve.version.api :as v]
            [bb-depsolve.version.repos :as repos]
            [bb-depsolve.version.semver :as semver]
            [clojure.string :as str]
            [bb-depsolve.core.pins :as pins]))

(def default-org
  "The internal org whose io.github.<org>/* libs `sync` owns."
  "hive-agi")

(def private-org
  "The org whose io.github.<org>/* artifacts the private Maven registry
   publishes. A manifest pinning one of them without declaring :mvn/repos
   gives the resolver no way to see the release."
  default-org)

;; =============================================================================
;; Lib selection
;; =============================================================================

(defn parse-libs
  "The lib symbols a comma-separated CSV names, or nil when CSV is nil or
   blank. Entries are trimmed; a bare `foo` names `foo/foo`."
  [csv]
  (when-not (str/blank? (some-> csv str))
    (let [libs (->> (str/split (str csv) #",")
                    (map str/trim)
                    (remove str/blank?)
                    (map #(symbol (if (str/includes? % "/") % (str % "/" %))))
                    (into #{}))]
      (not-empty libs))))

(defn internal-lib?
  "True when LIB is in ORG's io.github group (default `default-org`)."
  [org lib]
  (v/lib-matches-org? (or org default-org) lib))

(defn partition-libs
  "Split LIBS by OPTS :org, :only and :exclude (csv strings).
   => {:kept [lib] :internal [lib] :excluded [lib]}, each sorted. An internal
   lib is never kept, whatever :only names."
  [libs {:keys [org only exclude]}]
  (let [only-set (parse-libs only)
        excluded (or (parse-libs exclude) #{})
        bucket (fn [lib]
                 (cond
                   (internal-lib? org lib) :internal
                   (and only-set (not (contains? only-set lib))) :excluded
                   (contains? excluded lib) :excluded
                   :else :kept))
        groups (group-by bucket (sort-by str libs))]
    {:kept     (vec (:kept groups))
     :internal (vec (:internal groups))
     :excluded (vec (:excluded groups))}))

(defn only-unmatched
  "The libs a non-blank --only names that none of LIBS declares, sorted by
   name; [] when --only names no lib. A lib named here was never compared,
   which the up-to-date line would otherwise hide: `--only` would silently
   widen to nothing."
  [libs {:keys [only]}]
  (if-let [named (parse-libs only)]
    (let [present (set libs)]
      (vec (sort-by str (remove present named))))
    []))

(defn private-group?
  "True when LIB's group is the private registry's: io.github.<private-org>/*."
  [lib]
  (v/lib-matches-org? private-org lib))

(defn unresolved-hint
  "The likely cause an unresolved LIB is unresolved, or nil when the manifests
   point at none.

   Known when every manifest pinning LIB declares no :mvn/repos at all and
   LIB's group is the private registry's: the artifact IS published, on the
   private registry, and the manifest never told the resolver to look there.
   ROWS are the dep rows ({:path :project :lib :version :consumer-repos})."
  [lib rows]
  (when (and (private-group? lib)
             (seq rows)
             (every? (comp empty? :consumer-repos) rows))
    (format (str "likely cause: %s declares no :mvn/repos; io.github.%s/* is published "
                 "to the private registry — declare it under :mvn/repos")
            (str/join ", " (sort (distinct (map #(or (:project %) (:path %)) rows))))
            private-org)))

(defn tried-registries
  "The registry labels a failed resolution consulted, sorted, as strings: the
   unread rows the failure carries when it names them, else the public pair
   plus the private registry when PRIVATE? is true. Pure."
  [failure private?]
  (let [unread (:unread failure)]
    (if (seq unread)
      (vec (sort (distinct (map #(or (:id %) (:url %) "registry") unread))))
      (cond-> ["clojars" "central"] private? (conj "private")))))

(defn apply-mode
  "How --apply chooses upgrades: :explicit when OPTS carry --all or a
   non-blank --only, :interactive otherwise."
  [{:keys [all only]}]
  (if (or all (parse-libs only)) :explicit :interactive))

;; =============================================================================
;; Version policy
;; =============================================================================

(defn held-jump?
  "True when OLD -> NEW is an upgrade that crosses a major version, or a minor
   version while the major is 0 (0.2.x -> 0.4.x). Versions with fewer than two
   numeric segments (calendar builds such as 20240303) never qualify. Total:
   false for nil or unparseable input."
  [old new]
  (let [o (semver/parse-version-segments old)
        n (semver/parse-version-segments new)]
    (boolean
     (and (>= (count o) 2) (>= (count n) 2)
          (semver/version-newer? old new)
          (let [[omaj omin] o
                [nmaj nmin] n]
            (or (> nmaj omaj)
                (and (zero? omaj) (= nmaj omaj) (> nmin omin))))))))

(defn consumer-candidate
  "One consumer's view of RESOLUTION {:by-registry :unread}, projected through
   the same `repos/project-lib` path `sync` pins with. An unread registry the
   consumer reaches makes even an answered candidate uncertain; it must not
   move the pin. Returns {:version :unreachable :unread}, with :unread limited
   to the consumer's own reachable registry failures."
  [{:keys [by-registry unread]} consumer-repos]
  (let [rows (vec by-registry)
        uncertain (filterv #(repos/reachable? consumer-repos %) unread)
        projected (when (and (seq rows) (empty? uncertain))
                    (repos/project-lib {:mvn-by-registry rows
                                        :mvn-unread unread
                                        :mvn-version (:version (repos/newest rows))}
                                       (vec consumer-repos)))]
    (if projected
      {:version (:mvn-version projected)
       :unreachable (vec (:mvn-unreachable projected))
       :unread uncertain}
      {:version nil
       :unread uncertain
       :unreachable (if (seq uncertain)
                      []
                      (vec (sort-by :version semver/version-compare
                                    (remove #(repos/reachable? consumer-repos %) rows))))})))

(defn decide
  "The verdict on one pinned DEP ({:path :project :lib :version}) given the
   consumer's CANDIDATE (see `consumer-candidate`). => nil when nothing moves,
   an upgrade-row, or a held-row:
     :unread       a registry this consumer reaches did not answer
     :downgrade    the newest reachable version is OLDER than the pin
     :major        a `held-jump?` and OPTS :allow-major is not set
     :unreachable  a newer version exists only on a registry the consumer
                   does not declare"
  [{:keys [version] :as dep} {cand :version unreachable :unreachable unread :unread} {:keys [allow-major]}]
  (let [row (-> dep (dissoc :version :consumer-repos) (assoc :old-version version))
        beyond (repos/newest unreachable)]
    (cond
      (seq unread)
      (assoc row :new-version (or cand version) :reason :unread :unread unread)

      (and cand (v/downgrade-change? {:coord :mvn :old-version version :new-version cand}))
      (assoc row :new-version cand :reason :downgrade)

      (and cand (semver/version-newer? version cand))
      (cond-> (assoc row :new-version cand)
        (and (held-jump? version cand) (not allow-major)) (assoc :reason :major))

      (and beyond (semver/version-newer? version (:version beyond)))
      (assoc row :new-version (:version beyond) :reason :unreachable :registry (:id beyond)))))

(defn hold-pinned
  "ROW held at :pinned when PINS covers its lib in its project, carrying the
   pin under :pin. A pin overrides whatever reason the version policy reached:
   the operator's recorded decision is more specific than `held-jump?`, and it
   is the one a reader needs to see to know why the row will not move."
  [row pins]
  (if-let [p (and pins (pins/pin-for pins (:lib row) (:project row)))]
    (assoc row :reason :pinned :pin p)
    row))

(defn hold-disharmonious
  "Move the rows FINDINGS-BY-ROW covers out of :upgrades and into :held with
   reason :disharmony, carrying the finding under :harmony.

   Separate from `decide` on purpose: every other verdict is a judgement about
   VERSION NUMBERS and needs nothing but the row, while this one is a judgement
   about JAR BYTES that only a classpath read can reach. Keeping it a
   re-partition of an existing plan leaves `plan` pure and testable, and makes
   the expensive read run for the handful of rows that survived every cheaper
   check rather than for every candidate.

   FINDINGS-BY-ROW is keyed by the row itself, so a lib held in one project and
   clean in another is held in exactly the project whose classpath said so."
  [{:keys [upgrades held]} findings-by-row]
  (let [split (group-by #(contains? findings-by-row %) upgrades)]
    {:upgrades (vec (get split false))
     :held (into (vec held)
                 (map #(assoc % :reason :disharmony :harmony (get findings-by-row %)))
                 (get split true))}))

(defn plan
  "Split DEPS ([pinned-dep]) against LATEST
   ({lib {:by-registry [registry-version] :unread [registry-read-failure]}})
   into {:upgrades [upgrade-row] :held [held-row]}, both distinct and in DEPS
   order. A dep whose lib has no observation, or with nothing to move, is in
   neither. OPTS: :allow-major, :pins."
  [deps latest {:keys [pins] :as opts}]
  (let [rows (->> deps
                  (keep (fn [{:keys [lib consumer-repos] :as dep}]
                          (when-let [resolution (get latest lib)]
                            (some-> (decide dep (consumer-candidate resolution consumer-repos) opts)
                                    (hold-pinned pins)))))
                  (distinct))]
    {:upgrades (vec (remove :reason rows))
     :held     (vec (filter :reason rows))}))
