(ns bb-depsolve.core.upgrade
  "The upgrade command: mvn dependency upgrades."
  (:require [babashka.fs :as fs]
            [bb-depsolve.core.auth :as auth]
            [bb-depsolve.core.discovery :as discovery]
            [bb-depsolve.core.git :as git]
            [bb-depsolve.core.resolver :as resolver]
            [bb-depsolve.core.resolver.live :as live]
            [bb-depsolve.cli.ui :as ui]
            [bb-depsolve.version.api :as v]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-weave.parallel :as par]
            [bb-depsolve.core.upgrade.guard :as guard]
            [bb-depsolve.harmony.api :as harmony]
            [bb-depsolve.harmony.plan :as harmony-plan]
            [bb-depsolve.version.repos :as repos]
            [bb-depsolve.core.pins :as pins]))

(def ^:private resolve-concurrency
  "Simultaneous registry lookups. Each is one or more HTTP round-trips, so the
   ceiling is remote politeness, not local CPU. Matches core.sync."
  8)

(def ^:private resolve-timeout-ms 30000)

(def unknown-exit-code
  "Exit code of a check whose result is UNKNOWN rather than empty: a library
   no registry could resolve, or --only naming no library any manifest
   declares. Distinct from 0 (nothing to do) and from 1 (refused to write), so
   a caller can tell \"could not decide\" from \"all up to date\"."
  2)

(def ^:dynamic *exit!*
  "Called with an exit code when upgrade refuses to write or a check is
   inconclusive. Default: terminate the process."
  (fn [code] (System/exit code)))

(defn apply-mvn-change!
  "Apply a single mvn version change to file content, dispatching by file type.
   Returns updated content string."
  [content dep-file lib new-version]
  (if (discovery/shadow-deps-file? dep-file)
    (v/update-shadow-dep content lib new-version)
    (v/update-mvn-dep content lib new-version)))

(defn apply-mvn-upgrades!
  "Apply mvn version upgrades to files. Action: writes to disk.
   Dispatches to the correct update fn based on file type."
  [root-dir upgrades dep-file-index]
  (let [by-file (group-by :path upgrades)]
    (doseq [[path file-upgrades] by-file
            :let [content (atom (slurp path))
                  dep-file (get dep-file-index path)]]
      (doseq [{:keys [lib new-version]} file-upgrades]
        (swap! content apply-mvn-change! dep-file lib new-version))
      (spit path @content)
      (println (ui/c :green (str "  Updated " (str (fs/relativize root-dir path))))))
    (println)
    (println (ui/c :green (format "Applied %d upgrades across %d files."
                               (count upgrades) (count by-file))))))

(defn- print-held!
  "Print the upgrades the guard withheld, one line each, with the reason."
  [held]
  (when (seq held)
    (println (ui/c :yellow (format "%d upgrade(s) HELD, not applied:" (count held))))
    (doseq [{:keys [lib old-version new-version reason registry project pin unread] harm :harmony}
            (sort-by (juxt (comp str :lib) :project) held)]
      (printf "  %-40s %s -> %s  %s  (%s)\n"
              (str lib)
              (ui/c :dim old-version)
              (ui/c :dim new-version)
              (ui/c :yellow (case reason
                              :major       "major / pre-1.0 minor jump, pass --allow-major"
                              :downgrade   "refused: moves the pin DOWN"
                              :unreachable (str "only on registry " registry
                                                ", which this project does not declare")
                              :unread      (str "registry unread: " (str/join ", " (map :id unread)))
                              :pinned      (str "pinned in " pins/default-file-name
                                                (when-let [r (:reason pin)] (str ": " r)))
                              :disharmony  (harmony-plan/explain harm)
                              (str reason)))
              project))
    (println)))

(defn- project-clojure-versions
  "{project -> the org.clojure/clojure version it pins today}, from the same
   FILE-DEPS the plan was built from — the check must judge a row against the
   Clojure this project actually declares, not the workspace's most common one."
  [file-deps]
  (into {} (for [{:keys [project lib version]} file-deps
                 :when (= lib harmony/clojure-lib)]
             [project version])))

(defn- harmony-findings
  "{upgrade-row -> harmony finding} for the rows that could break AOT harmony.

   Action: resolves each candidate project's classpath and reads jar bytes.
   Runs only over rows `harmony/relevant-row?` admits, and prints what it is
   doing, because a classpath resolve is the one step here that can take
   seconds and a silent pause reads as a hang."
  [upgrades file-deps]
  (let [clj-by-project (project-clojure-versions file-deps)
        candidates (filterv harmony/relevant-row? upgrades)]
    (when (seq candidates)
      (println (ui/c :dim (format "  Checking AOT harmony for %d candidate row(s)..."
                                  (count candidates)))))
    (into {}
          (keep (fn [{:keys [path project] :as row}]
                  (when-let [f (harmony/check-row row
                                                 (str (fs/parent path))
                                                 (get clj-by-project project))]
                    [row f])))
          candidates)))

(defn- choice-line
  [{:keys [lib old-version new-version projects]}]
  (format "%-40s  %s -> %s  (%s)"
          (str lib) old-version new-version (str/join ", " projects)))

(defn- chosen-libs
  "The lib symbols named by the lines a selection returned."
  [selected]
  (->> selected
       (map #(-> % str/trim (str/split #"\s+" 2) first symbol))
       (set)))

(defn upgrade-cmd
  "Check for newer versions of all dependencies. --project <name> scopes the
   scan to one project; --root may also point directly at a project dir.

   RESOLVER is the IVersionResolver latest versions are read from (default
   `live/live-resolver`); each lib's per-registry rows are projected through
   the CONSUMING dep file's own `:mvn/repos`, the same projection `sync` pins
   with, so a project is never moved to a version its registries cannot serve.

   Libraries no registry could resolve are NAMED, not merely counted: an
   unresolved library is a coverage gap (it may have upgrades nobody will see),
   which a bare `Resolved N / M` line hides. Each is listed with the registries
   tried, and — when every manifest pinning it declares no :mvn/repos and its
   group is the private registry's — the likely cause.

   The summary is truthful about what was NOT compared: an unresolved library
   or an --only that named no library any manifest declares never prints the
   up-to-date line, and a run that concludes on such an inconclusive result
   exits 2 (`unknown-exit-code`) — distinct from 0 (nothing to do) and 1
   (--apply refused to write).

   Flags:
     --only <csv>     upgrade only these libs (qualified, e.g. cheshire/cheshire)
     --exclude <csv>  never upgrade these libs
     --allow-major    release the majors and pre-1.0 minor jumps held by default
     --all            apply every listed upgrade without an interactive pick
     --org <name>     the internal org `sync` owns (default hive-agi); its
                      io.github.<org>/* libs are left to `sync`
     --apply          write the changes; without a TTY it refuses unless --all
                      or --only names the selection
     --commit         auto-commit the changed dep files
     --no-harmony     skip the AOT-harmony check (see below)

   A lib named in the workspace's pins file is reported HELD with the reason
   recorded there, rather than offered again on every run. See `pins`.

   A row that would put a project's AOT-compiled jars out of step with its
   Clojure is held with reason :disharmony, naming the jar and a class the new
   version no longer ships. Version numbers cannot express that constraint —
   only the bytes can — so it is read from them. See `bb-depsolve.harmony.api`
   and the `harmony` command."
  ([ctx] (upgrade-cmd (live/live-resolver) ctx))
  ([resolver {:keys [opts]}]
   (let [{:keys [root apply commit skip-dirs depth pre-release project org only]
          :or {root "." depth discovery/default-depth}} opts
         root-dir (str (fs/canonicalize root))
         skip-set (if skip-dirs
                    (into #{} (str/split skip-dirs #","))
                    discovery/default-skip-dirs)
         dep-files (cond->> (discovery/find-dep-files {:root root :skip-dirs skip-set :depth depth})
                     project (filter #(= project (:project %))))
         dep-file-index (into {} (map (fn [df] [(:path df) df]) dep-files))]

     (println (ui/c :bold "Checking latest versions..."))
     (println)

     (let [file-deps (vec (for [{:keys [path project] :as dep-file} dep-files
                                :let [content (slurp path)
                                      consumer-repos (repos/declared-repos content)]
                                {:keys [lib version]} (discovery/extract-mvn-deps dep-file content)]
                            {:path path :project project :lib lib :version version
                             :consumer-repos consumer-repos}))
           {:keys [kept internal excluded]} (guard/partition-libs (distinct (map :lib file-deps)) opts)
           unmatched (guard/only-unmatched (distinct (map :lib file-deps)) opts)]

       (printf "  Checking %d unique libraries...\n" (count kept))
       (when (seq internal)
         (println (ui/c :dim (format "  %d internal library(ies) left to `sync` (io.github.%s/*)."
                                     (count internal) (or org guard/default-org)))))
       (when (seq excluded)
         (println (ui/c :dim (format "  %d library(ies) dropped by --only / --exclude."
                                     (count excluded)))))
       (when (seq unmatched)
         (doseq [lib unmatched]
           (println (ui/c :yellow (format "  %s: not found in %d manifests under %s at depth %d"
                                          lib (count dep-files) root-dir depth)))))

       ;; Resolution is one or more remote round-trips per lib and dominates
       ;; upgrade's wall clock, so the lookups run concurrently — the same
       ;; bounded fan-out core.sync uses. A lib that times out or throws
       ;; surfaces in :unresolved rather than vanishing from the report.
       (let [results (par/bounded-pmap
                      {:concurrency resolve-concurrency
                       :timeout-ms  resolve-timeout-ms
                       :fallback    nil}
                      (fn [lib] (resolver/latest-by-registry resolver lib (boolean pre-release)))
                      kept)
             rows-by-lib (group-by :lib file-deps)
             private? (boolean (auth/gitea-registry-url))
             {:keys [latest unresolved]}
             (reduce (fn [acc [i lib result]]
                       (when (zero? (mod i 10))
                         (printf "\r  [%d/%d] %s" (inc i) (count kept) (ui/c :dim (str lib)))
                         (flush))
                       (if (and result (r/ok? result))
                         (assoc-in acc [:latest lib] (:ok result))
                         (update acc :unresolved conj {:lib lib :failure result})))
                     {:latest {} :unresolved []}
                     (map vector (range) kept results))
             only-libs (guard/parse-libs only)
             unknown? (boolean (or (seq unresolved)
                                   (and (seq only-libs) (empty? kept))))
             refused? (volatile! false)]

         (println "\r  " (ui/c :green (format "Resolved %d / %d libraries" (count latest) (count kept))))
         (when (seq unresolved)
           (println)
           (println (ui/c :yellow (format "  %d library(ies) NO registry could resolve — the result is UNKNOWN for them, not up to date:"
                                          (count unresolved))))
           (doseq [{:keys [lib failure]} (sort-by (comp str :lib) unresolved)]
             (println (ui/c :dim (str "    " lib)))
             (println (ui/c :dim (str "      registries tried: "
                                      (str/join ", " (guard/tried-registries failure private?)))))
             (when-let [hint (guard/unresolved-hint lib (get rows-by-lib lib))]
               (println (ui/c :yellow (str "      " hint))))))
         (println)

         (let [planned (guard/plan file-deps latest
                                   (assoc opts :pins (pins/read-pins root-dir)))
               {:keys [upgrades held]}
               (if (:no-harmony opts)
                 planned
                 (guard/hold-disharmonious
                  planned (harmony-findings (:upgrades planned) file-deps)))]

           (print-held! held)

           (if (empty? upgrades)
             (cond
               (seq unresolved)
               (println (ui/c :yellow (format "Result UNKNOWN: %d library(ies) could not be resolved, so \"up to date\" cannot be claimed for them."
                                              (count unresolved))))

               (and (empty? held) unknown?)
               (println (ui/c :yellow (format "Nothing compared: --only named %s, none of which is a library this run compares."
                                              (str/join ", " (sort-by str only-libs)))))

               :else
               (println (ui/c :green (if (seq held)
                                       "No applicable upgrades: every candidate was held."
                                       "All mvn deps are up to date."))))
             (let [by-lib (->> upgrades
                               (group-by (juxt :lib :old-version :new-version))
                               (map (fn [[[lib old-version new-version] entries]]
                                      {:lib lib
                                       :old-version old-version
                                       :new-version new-version
                                       :projects (mapv :project entries)}))
                               (sort-by (juxt (comp str :lib) :new-version)))]

               (println (ui/c :yellow (format "%d upgrades available across %d libraries:"
                                              (count upgrades) (count by-lib))))
               (println)

               (doseq [{:keys [lib old-version new-version projects]} by-lib]
                 (printf "  %-40s %s -> %s  (%s)\n"
                         (str lib)
                         (ui/c :red old-version)
                         (ui/c :green new-version)
                         (ui/c :dim (str/join ", " projects))))
               (println)

               (if apply
                 (let [choices (mapv choice-line by-lib)
                       selected (if (= :explicit (guard/apply-mode opts))
                                  choices
                                  (ui/gum-filter choices
                                                 "Select upgrades (tab=toggle, enter=confirm)"))]
                   (cond
                     (nil? selected)
                     (do (println (ui/c :red "Refusing --apply: no upgrades were selected and there is no TTY to choose them."))
                         (println (ui/c :dim "  Pass --all to apply every upgrade listed above, or --only <lib,lib> to name them."))
                         (vreset! refused? true)
                         (*exit!* 1))

                     (empty? selected)
                     (println (ui/c :dim "No upgrades selected."))

                     :else
                     (let [picked (chosen-libs selected)
                           selected-upgrades (filterv #(contains? picked (:lib %)) upgrades)]
                       (apply-mvn-upgrades! root-dir selected-upgrades dep-file-index)
                       (when commit
                         (git/auto-commit-workspace! root-dir dep-files
                                                     "chore: upgrade deps to latest (bb-depsolve)")))))
                 (println (ui/c :dim "  Dry run. Pass --apply with --all or --only <libs> to write.")))))
           ;; A CHECK (dry run) whose result is unknown exits 2, distinct from
           ;; 0 (nothing to do) and 1 (refused to write). An --apply that did
           ;; its work is not failed by a lib nobody could resolve; the
           ;; warning above already says the result is unknown for it.
           (when (and unknown? (not @refused?) (not apply))
             (*exit!* unknown-exit-code))))))))
