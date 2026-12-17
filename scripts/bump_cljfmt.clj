(ns bump-cljfmt
  (:require
   [clojure.string :as string]))

(set! *warn-on-reflection* true)

(def ^:private deps-file "lib/deps.edn")
(def ^:private changelog-file "CHANGELOG.md")
(def ^:private clojars-url "https://repo.clojars.org/dev/weavejester/cljfmt")

(defn ^:private current-version [deps-content]
  (second (re-find #"dev.weavejester/cljfmt \{:mvn/version \"([^\"]+)\"" deps-content)))

(defn ^:private latest-release-version
  "Returns the latest release version from cljfmt's Clojars metadata."
  []
  (second (re-find #"<release>([^<]+)</release>"
                   (slurp (str clojars-url "/maven-metadata.xml")))))

(defn ^:private update-deps [deps-content old-version new-version]
  (string/replace deps-content
                  (str "dev.weavejester/cljfmt {:mvn/version \"" old-version "\"")
                  (str "dev.weavejester/cljfmt {:mvn/version \"" new-version "\"")))

(defn ^:private update-changelog
  "Updates the cljfmt bump bullet in the Unreleased section, adding one
  if not present. Returns the content unchanged if there is no Unreleased section."
  [changelog-content new-version]
  (if-let [unreleased-start (string/index-of changelog-content "## Unreleased")]
    (let [new-bullet (str "- Bump cljfmt to `" new-version "`.")
          section-end (or (string/index-of changelog-content "\n## " (inc unreleased-start))
                          (count changelog-content))
          unreleased (subs changelog-content 0 section-end)
          remaining (subs changelog-content section-end)]
      (if (re-find #"- Bump cljfmt to `[^`]+`\." unreleased)
        (str (string/replace unreleased #"- Bump cljfmt to `[^`]+`\." new-bullet) remaining)
        (str (string/replace-first unreleased #"## Unreleased\n\n?" (str "## Unreleased\n\n" new-bullet "\n")) remaining)))
    changelog-content))

(defn ^:private write-github-output! [changed? old-version new-version]
  (when-let [github-output (System/getenv "GITHUB_OUTPUT")]
    (spit github-output
          (str "changed=" changed? "\n"
               "old-version=" old-version "\n"
               "new-version=" new-version "\n")
          :append true)))

(defn bump-cljfmt
  "Bump cljfmt in lib/deps.edn and CHANGELOG.md to the latest release
  published on Clojars. Pass --dry-run to only check for a new version."
  [& args]
  (let [dry-run? (boolean (some #{"--dry-run"} args))
        deps-content (slurp deps-file)
        old-version (current-version deps-content)
        new-version (latest-release-version)]
    (cond
      (not old-version)
      (do (println "Could not find current cljfmt version in" deps-file)
          (System/exit 1))

      (not new-version)
      (do (println "Could not resolve the latest cljfmt release from Clojars.")
          (System/exit 1))

      (not (re-matches #"\d+\.\d+\.\d+" new-version))
      (do (println "Skipping cljfmt" new-version "since it is not a plain X.Y.Z release.")
          (write-github-output! false old-version new-version))

      (= old-version new-version)
      (do (println "cljfmt already at the latest release:" old-version)
          (write-github-output! false old-version new-version))

      :else
      (do (println (str "Bumping cljfmt " old-version " -> " new-version (when dry-run? " (dry run)")))
          (when-not dry-run?
            (spit deps-file (update-deps deps-content old-version new-version))
            (spit changelog-file (update-changelog (slurp changelog-file) new-version)))
          (write-github-output! (not dry-run?) old-version new-version)))))
