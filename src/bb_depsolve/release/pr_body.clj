(ns bb-depsolve.release.pr-body
  "Default pull-request body generator (M4.3).

   Builds the body `bb-depsolve.release.pr/open-release-pr!` uses when the
   caller did not supply one. The structure mirrors the manual release PRs
   the cascade used to open by hand:

     ## Summary
     Merges <head> into <base> and ships <tag>.

     ## Themes
     - feat: ...
     - fix: ...

     ## Internal dependency ripples
     - <lib> vX.Y.Z

     ## Test plan
     <placeholder or configured lines>

   Sections whose data is empty (no conventional-commit subjects, no upstream
   bumps in the cascade checkpoint) are omitted rather than rendered blank,
   so the body shrinks to what this release actually carries.

   Pure core: `parse-git-log`, `themes`, `summary`, `dep-ripples`, `test-plan`
   and `body` fold plain data. `git-log` and the cascade checkpoint load are
   injected so the whole flow is testable without a repository.

   The test plan is configurable per-repo (or per-org, via the workspace
   root's `.bb-depsolve.edn`) at `:pr-template :test-plan` — a string or a
   vector of strings, one per line."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

;; =============================================================================
;; Conventional-commit themes (pure)
;; =============================================================================

(def theme-prefixes
  "Conventional-commit prefixes the Themes section groups by, in the order
   they appear in the body."
  ["feat" "fix" "refactor" "test" "chore"])

(def ^:private prefix-pattern
  "Matches `prefix:` or `prefix(scope):` at the start of a commit subject."
  #"^([a-z]+)(\([^)]*\))?!?:\s+(.+)$")

(defn parse-subject
  "One commit subject line -> {:prefix \"feat\" :scope \"cli\"|nil :text \"...\"},
   or nil when the line is not a conventional-commit subject. Pure."
  [line]
  (when-let [s (some-> line str str/trim not-empty)]
    (when-let [[_ prefix scope text] (re-matches prefix-pattern s)]
      (when (contains? (set theme-prefixes) prefix)
        {:prefix prefix
         :scope  (when scope (subs scope 1 (dec (count scope))))
         :text   (str/trim text)}))))

(defn parse-git-log
  "Lines of `git log --pretty=%s <base>..<head>` output -> a vector of parsed
   subjects in commit order, dropping non-conventional lines. Pure."
  [text]
  (->> (str/split-lines (or text ""))
       (keep parse-subject)
       (vec)))

(defn themes
  "Parsed subjects (from `parse-git-log`) -> one bullet per prefix group,
   in `theme-prefixes` order. Each bullet names the prefix and lists the top
   1-2 subject texts (commit order, no scope prefix on the bullet itself).
   Prefixes with no subjects are dropped. Pure."
  [subjects]
  (let [by-prefix (group-by :prefix subjects)]
    (->> theme-prefixes
         (keep (fn [p]
                 (when-let [group (seq (get by-prefix p))]
                   (let [texts (->> group (map :text) (take 2) (vec))]
                     {:prefix p :subjects texts}))))
         (vec))))

;; =============================================================================
;; Internal dep ripples (pure)
;; =============================================================================

(defn dep-ripples
  "Cascade checkpoint release map {lib version} -> a sorted vector of
   `<lib> vX.Y.Z` strings. Empty when RELEASED is nil or empty. Pure.

   LIB may be a string, symbol or keyword; it is rendered as written (symbol
   and keyword without the leading colon). VERSION is rendered as-is. The
   `v` prefix is added only when VERSION does not already start with one."
  [released]
  (->> (or released {})
       (map (fn [[lib version]]
              (let [lib-str (if (keyword? lib) (str (symbol lib)) (str lib))
                    v-str   (str version)
                    v-str   (if (str/starts-with? v-str "v") v-str (str "v" v-str))]
                (str lib-str " " v-str))))
       (sort)
       (vec)))

;; =============================================================================
;; Test plan (pure)
;; =============================================================================

(def default-test-plan
  "Placeholder used when neither the repo nor the workspace configures one."
  "- [ ] Manual smoke test of the release.\n- [ ] Cascade run book updated.")

(defn- as-lines
  "String or vector-of-strings -> a vector of lines. Nil -> []."
  [x]
  (cond
    (nil? x)        []
    (string? x)     [(str/trim x)]
    (sequential? x) (into [] (comp (map str) (map str/trim) (remove str/blank?)) x)
    :else           []))

(defn test-plan
  "The configured test plan lines from OPTS (:test-plan) falling back to the
   workspace config (CONFIG, the parsed `.bb-depsolve.edn` map) at
   `:pr-template :test-plan`, then to `default-test-plan`. Pure."
  [{:keys [test-plan]} config]
  (let [lines (or (seq (as-lines test-plan))
                  (seq (as-lines (get-in config [:pr-template :test-plan]))))]
    (if lines
      (vec lines)
      (str/split-lines default-test-plan))))

;; =============================================================================
;; Section renderers (pure)
;; =============================================================================

(defn summary
  "The Summary line: `Merges <head> into <base> and ships <tag>.`"
  [{:keys [base head tag]}]
  (str "Merges " (or head "(unknown)") " into " (or base "(unknown)")
       " and ships " (or tag "(untagged)") "."))

(defn- section
  "Render `## TITLE` followed by LINES (each trimmed), or nil when LINES is
   empty so the section is omitted."
  [title lines]
  (when (seq lines)
    (str "## " title "\n" (str/join "\n" lines))))

(defn- theme-bullets
  "The Themes section's `- prefix: a; b` bullets."
  [themes]
  (map (fn [{:keys [prefix subjects]}]
         (str "- " prefix ": " (str/join "; " subjects)))
       themes))

(defn- dep-bullets [ripples] (map #(str "- " %) ripples))

(defn- plan-bullets
  "Test-plan lines as bullets; lines that already begin with `-` are kept
   as-is so a configured `- [ ] ...` checkbox survives."
  [lines]
  (map (fn [l] (if (str/starts-with? l "-") l (str "- " l))) lines))

;; =============================================================================
;; Body assembly (pure)
;; =============================================================================

(defn body
  "The full pull-request body.

   INPUT:
     :base :head :tag       branch and tag facts
     :subjects              parsed commit subjects (`parse-git-log`)
     :released              {lib version} from the cascade checkpoint
     :test-plan             optional override (string or vector of strings)
     :config                parsed `.bb-depsolve.edn` map, or nil

   Empty Themes / Internal dependency ripples sections are omitted; the
   Test plan section always renders (configurable, with a placeholder)."
  [{:keys [subjects released config] :as input}]
  (let [themes-v   (themes (or subjects []))
        ripples    (dep-ripples released)
        plan       (test-plan input config)
        sections   [(section "Summary" [(summary input)])
                    (section "Themes" (theme-bullets themes-v))
                    (section "Internal dependency ripples" (dep-bullets ripples))
                    (section "Test plan" (plan-bullets plan))]]
    (->> sections (remove nil?) (str/join "\n\n"))))

;; =============================================================================
;; Boundary: config and cascade-checkpoint readers
;; =============================================================================

(defn read-config
  "The parsed `.bb-depsolve.edn` under ROOT, or {} when absent or unreadable.
   Boundary: disk only."
  [root]
  (let [p (str (fs/path root ".bb-depsolve.edn"))]
    (if (fs/exists? p)
      (try (edn/read-string (slurp p)) (catch Exception _ {}))
      {})))

(defn read-released
  "The {lib version} map from a cascade checkpoint RUN record (M1.3), or {}
   when RUN is nil. Pure on the input."
  [run]
  (or (:released run) {}))

;; =============================================================================
;; Boundary: git log
;; =============================================================================

(defn build-body
  "Build the PR body for OPTS, reading git log through LOG-FN and the config
   through CONFIG.

   OPTS:    :base :head :tag :test-plan
   LOG-FN:  (fn [base head]) -> raw `git log --pretty=%s base..head` text.
            Injected so the caller (release.pr) picks the git invocation and
            tests can script it.
   CONFIG:  parsed `.bb-depsolve.edn` map, or nil.

   Never throws: a nil LOG-FN or nil output simply yields no Themes section."
  ([opts log-fn] (build-body opts log-fn nil))
  ([{:keys [base head] :as opts} log-fn config]
   (let [log-text (when log-fn
                    (try (log-fn base head) (catch Exception _ nil)))
         subjects (parse-git-log log-text)]
     (body (assoc opts :subjects subjects :config config)))))
