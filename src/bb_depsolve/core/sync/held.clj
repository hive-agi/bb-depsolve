(ns bb-depsolve.core.sync.held
  "The mismatches `sync` finds but must not write, because the workspace's pins
   file (`core.pins`) holds the lib in that project."
  (:require [bb-depsolve.cli.ui :as ui]
            [bb-depsolve.core.pins :as pins]))

(defn split
  "CHANGES split by PINS (`pins/read-pins`, nil when there is no pins file)
   into {:changes [change] :held [change + :pin]}. A change is held when a pin
   covers its lib in its project, whatever its coordinate kind. Order kept.
   Pure."
  [pins changes]
  (let [rows (map (fn [{:keys [lib project] :as change}]
                    (if-let [pin (pins/pin-for pins lib project)]
                      (assoc change :pin pin)
                      change))
                  changes)]
    {:changes (vec (remove :pin rows))
     :held    (filterv :pin rows)}))

(defn print!
  "One line per distinct HELD change, with the reason the pins file records.
   ROW-FN turns a change into the plain row of the sync table. Action: prints."
  [row-fn held]
  (when (seq held)
    (let [changes (distinct held)]
      (println (ui/c :yellow (format "%d pin(s) HELD, not applied:" (count changes))))
      (doseq [{:keys [pin] :as change} changes
              :let [{:keys [project dep-file lib from to note]} (row-fn change)]]
        (printf "  %-25s %-14s %-35s %s -> %s %s  %s\n"
                (ui/c :cyan project) dep-file lib
                (ui/c :dim from) (ui/c :dim to) (ui/c :dim note)
                (ui/c :yellow (pins/held-note pin)))))
    (println)))
