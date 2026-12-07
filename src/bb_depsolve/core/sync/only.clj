(ns bb-depsolve.core.sync.only
  "The `--only <lib>[,<lib>...]` filter of `sync`. Pure.

   Parsing is `upgrade`'s own (`core.upgrade.guard/parse-libs`): entries are
   comma separated and trimmed, a bare `foo` names `foo/foo`, and a nil or
   blank csv names nothing, which means NO filter. A filter is applied to any
   seq of maps carrying a :lib (planned changes, withheld pins), and to the
   discovered internal-libs map, so the lookups of libs it excludes are never
   made."
  (:require [clojure.string :as str]
            [bb-depsolve.cli.ui :as ui]
            [bb-depsolve.core.upgrade.guard :as guard]))

(defn only-set
  "The set of lib symbols CSV names, or nil when it names none (nil, blank or
   only separators): nil means `sync` is not restricted."
  [csv]
  (guard/parse-libs csv))

(defn malformed?
  "True when CSV is not blank yet names no lib (`--only ,`). Such a value must
   not silently widen a write to every lib, so the command refuses it."
  [csv]
  (and (not (str/blank? (some-> csv str)))
       (nil? (only-set csv))))

(defn select
  "ROWS ([{:lib sym ...}]) restricted to the libs CSV names, order and
   duplicates kept. nil or blank CSV returns ROWS unchanged."
  [csv rows]
  (if-let [libs (only-set csv)]
    (filterv #(contains? libs (:lib %)) rows)
    rows))

(defn select-libs
  "INTERNAL-LIBS ({lib-sym discovery}) restricted to the libs CSV names. nil or
   blank CSV returns INTERNAL-LIBS unchanged."
  [csv internal-libs]
  (if-let [libs (only-set csv)]
    (into {} (filter (comp libs key)) internal-libs)
    internal-libs))

(defn unmatched
  "The libs CSV names that INTERNAL-LIBS does not hold, sorted; [] when CSV
   names none. `sync` only moves internal libs, so a name outside them would
   otherwise read as 'all in sync'."
  [csv internal-libs]
  (->> (only-set csv)
       (remove #(contains? internal-libs %))
       (sort-by str)
       (vec)))

(defn scope!
  "INTERNAL-LIBS restricted to CSV, for the command line. Refuses a malformed
   CSV (exit 1), says how many libs are in scope, and warns about a named lib
   that is not an internal lib of the workspace. Action: prints, may exit."
  [csv internal-libs]
  (when (malformed? csv)
    (println (ui/c :red (str "Error: --only names no lib: " (pr-str csv))))
    (System/exit 1))
  (let [kept (select-libs csv internal-libs)]
    (when (only-set csv)
      (println (ui/c :dim (format "  --only: %d of %d internal lib(s) in scope."
                                  (count kept) (count internal-libs))))
      (doseq [lib (unmatched csv internal-libs)]
        (println (ui/c :yellow (str "  --only names " lib ", which no dep file pins as an internal lib.")))))
    kept))
