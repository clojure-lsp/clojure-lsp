(ns clojure-lsp.startup
  (:require
   [clojure-lsp.classpath :as classpath]
   [clojure-lsp.clj-depend :as lsp.depend]
   [clojure-lsp.config :as config]
   [clojure-lsp.db :as db]
   [clojure-lsp.dep-graph :as dep-graph]
   [clojure-lsp.feature.diagnostics.built-in :as f.diagnostics.built-in]
   [clojure-lsp.feature.diagnostics.custom :as f.diagnostics.custom]
   [clojure-lsp.kondo :as lsp.kondo]
   [clojure-lsp.logger :as logger]
   [clojure-lsp.producer :as producer]
   [clojure-lsp.shared :as shared]
   [clojure-lsp.source-paths :as source-paths]
   [clojure.core.async :as async]
   [clojure.java.io :as io]
   [clojure.string :as string]
   [medley.core :as medley])
  (:import
   [java.io File]
   (java.net URI)))

(set! *warn-on-reflection* true)

(def logger-tag "[startup]")

(defn lerp "Linear interpolation" [a b t] (+ a (* (- b a) t)))

(defn init-tasks [tasks]
  (->> tasks
       (partition-all 2 1)
       (map (fn [[task next-task]]
              (assoc task :task/end-percent (if next-task
                                              (dec (:task/start-percent next-task))
                                              100))))
       (medley/index-by :task/id)))

(def fast-tasks
  (init-tasks
    [{:task/start-percent 0, :task/title "clojure-lsp", :task/id :start}
     {:task/start-percent 5, :task/title "Finding kondo config", :task/id :finding-kondo}
     {:task/start-percent 10, :task/title "Finding cache", :task/id :finding-cache}
     {:task/start-percent 15, :task/title "Copying kondo configs", :task/id :copying-kondo}
     {:task/start-percent 15, :task/title "Resolving config paths", :task/id :resolving-config}
     {:task/start-percent 20, :task/title "Analyzing project files", :task/id :analyzing-project}
     {:task/start-percent 99, :task/title "Project analyzed", :task/id :done}]))

(def slow-tasks
  (init-tasks
    [{:task/start-percent 0, :task/title "clojure-lsp", :task/id :start}
     {:task/start-percent 5, :task/title "Finding kondo config", :task/id :finding-kondo}
     {:task/start-percent 10, :task/title "Finding cache", :task/id :finding-cache}
     {:task/start-percent 15, :task/title "Discovering classpath", :task/id :discovering-classpath}
     {:task/start-percent 20, :task/title "Copying kondo configs", :task/id :copying-kondo}
     {:task/start-percent 25, :task/title "Analyzing external classpath", :task/id :analyzing-deps}
     {:task/start-percent 45, :task/title "Resolving config paths", :task/id :resolving-config}
     {:task/start-percent 50, :task/title "Analyzing project files", :task/id :analyzing-project}
     {:task/start-percent 99, :task/title "Project analyzed", :task/id :done}]))

(defn batched-task [{:task/keys [start-percent end-percent] :as task} batch-idx batch-count]
  (assoc task
         :task/start-percent (lerp start-percent end-percent (/ (dec batch-idx) batch-count))
         :task/end-percent (lerp start-percent end-percent (/ batch-idx batch-count))))

(defn partial-task [{:task/keys [start-percent end-percent] :as task} subtask-idx subtask-count]
  (assoc task :task/current-percent (lerp start-percent end-percent (/ subtask-idx subtask-count))))

(defn publish-task-progress [producer {:task/keys [title current-percent start-percent]} progress-token]
  (when progress-token
    (producer/publish-progress producer (or current-percent start-percent) title progress-token)))

(def ^:private analyzable-source-file-regex
  ;; clojure files plus java sources, which clj-kondo analyzes to provide local
  ;; java class/member definitions.
  (re-pattern (str "(?:" shared/clj-extensions-regex ")|.+\\.java$")))

(defn ^:private enumerate-source-files
  "Canonical paths of every source file under the given source `paths` that
  clj-kondo analyzes, including java sources used for java class/member
  definitions."
  [paths]
  (shared/logging-task
    :startup/enumerate-source-files   ;; accessing the filesystem
    (into #{}
          (comp
            (mapcat #(file-seq (io/file %)))
            (filter (fn [^File f] (.isFile f)))
            (map (fn [^File f] (.getCanonicalPath f)))
            (filter #(re-matches analyzable-source-file-regex %)))
          paths)))

(defn ^:private analyze-source-paths!
  "Analyze source `paths` with clj-kondo and the project linters.

  When `force-all?` is false (warm startup) only source files whose checksum
  changed since the cached run are re-analyzed with clj-kondo, files no longer
  on disk are evicted, and the cached analysis is reused for everything else.
  The linters always run over the whole `paths`. Returns whether anything
  changed, so the caller can decide whether to rewrite the cache."
  [paths db* file-analyzed-fn force-all?]
  (let [current-files (enumerate-source-files paths)
        new-checksums (shared/paths->checksums current-files)
        cached-checksums (:source-paths-checksums @db*)
        files-to-analyze (if force-all?
                           (vec current-files)
                           (into [] (remove #(= (get cached-checksums %) (get new-checksums %))) current-files))
        deleted-uris (into [] (comp (remove current-files)
                                    (map #(shared/filename->uri % @db*)))
                           (keys cached-checksums))
        kondo-result* (future
                        (shared/logging-task
                          :internal/project-paths-analyzed-by-clj-kondo
                          (if (seq files-to-analyze)
                            (lsp.kondo/run-kondo-on-paths! files-to-analyze db* {:external? false} file-analyzed-fn)
                            {})))
        depend-result* (future
                         (shared/logging-task
                           :internal/project-paths-analyzed-by-clj-depend
                           (lsp.depend/analyze-paths! paths @db*)))
        custom-lint-fn #(shared/logging-task
                          :internal/project-paths-analyzed-by-custom-linters
                          (f.diagnostics.custom/analyze-paths! paths %))
        analyze-built-in-fn #(f.diagnostics.built-in/analyze-paths! paths %)
        kondo-result @kondo-result*
        depend-result @depend-result*]
    (swap! db* (fn [state-db]
                 (-> state-db
                     (lsp.kondo/db-without-uris deleted-uris)
                     (lsp.kondo/db-with-results kondo-result)
                     (lsp.depend/db-with-results depend-result)
                     (f.diagnostics.built-in/db-with-results analyze-built-in-fn)
                     (f.diagnostics.custom/db-with-results custom-lint-fn)
                     (assoc :source-paths-checksums new-checksums))))
    (boolean (or (seq files-to-analyze) (seq deleted-uris)))))

(defn ^:private analyze-source-paths-namespaces-only! [paths db* _file-analyzed-fn]
  (let [db @db*
        namespace-definitions-result
        {:external? false
         :analysis
         (into {}
               (comp
                 (mapcat #(file-seq (io/file %)))
                 (map (fn [^File f]
                        (when (and (shared/file-exists? f)
                                   (not (shared/directory? f)))
                          (let [uri (shared/filename->uri (.getCanonicalPath f) db)]
                            (when-let [ns (shared/uri->namespace uri db)]
                              [uri ns])))))
                 (remove nil?)
                 (map (fn [[uri ns]]
                        {uri {:namespace-definitions [{:uri uri
                                                       :row 1
                                                       :col 1
                                                       :end-row 1
                                                       :end-col 1
                                                       :bucket :namespace-definitions
                                                       :name (symbol ns)}]}})))
               paths)}]
    (swap! db* (fn [state-db]
                 (lsp.kondo/db-with-results state-db namespace-definitions-result)))))

(defn ^:private analyze-external-classpath! [root-path source-paths classpath progress-token {:keys [db* producer]}]
  (logger/info logger-tag "Analyzing classpath for project root" (str root-path))
  (when classpath
    (let [source-paths-abs (set (map #(shared/relativize-filepath % (str root-path)) source-paths))
          external-paths (->> classpath
                              (remove (set source-paths-abs))
                              (remove (set source-paths)))
          {:keys [new-checksums paths-not-on-checksum]} (shared/generate-and-update-analysis-checksums external-paths nil @db*)
          batch-update-callback (fn [batch-index batch-count {:keys [total-files files-done]}]
                                  (let [task (-> (:analyzing-deps slow-tasks)
                                                 (batched-task batch-index batch-count)
                                                 (partial-task files-done total-files))]
                                    (publish-task-progress producer task progress-token)))
          normalization-config {:external? true
                                :filter-analysis (fn [analysis]
                                                   (update analysis :var-definitions #(remove :private %)))}
          kondo-result (shared/logging-task
                         :internal/external-classpath-analysis
                         (lsp.kondo/run-kondo-on-paths-batch! paths-not-on-checksum normalization-config batch-update-callback db*))]
      (swap! db* #(-> %
                      (update :analysis-checksums merge new-checksums)
                      (lsp.kondo/db-with-results kondo-result)))
      (shared/logging-task
        :internal/manual-gc-after-classpath-scan
        (System/gc))
      (swap! db* assoc :full-scan-analysis-startup true))))

(defn ^:private classpath-entry-uri-prefix
  "Prefix of the uris of the files analyzed from the classpath `entry`, a jar or
  a directory, matching the canonical filenames returned by clj-kondo."
  [entry db]
  (let [canonical-path (.getCanonicalPath (io/file entry))]
    (if (string/ends-with? canonical-path ".jar")
      (shared/filename->uri (str canonical-path ":") db)
      (-> (shared/filename->uri canonical-path db)
          (string/replace #"/$" "")
          (str "/")))))

(defn ^:private db-without-stale-classpath-analysis
  "Removes the analysis and checksums of the external `old-classpath` entries
  not present on `new-classpath` anymore, e.g. the previous version of a
  dependency, otherwise they would linger in the analysis.

  Also removes the checksums of the entries still on the classpath that define
  namespaces of the removed ones, e.g. the current version of that dependency,
  so they get re-analyzed, rewriting the clj-kondo cache of those namespaces,
  which may have been last written by a removed entry."
  [db old-classpath new-classpath]
  (let [checksums (:analysis-checksums db)
        removed-entries (->> old-classpath
                             (remove (set new-classpath))
                             (filterv #(contains? checksums %)))]
    (if (empty? removed-entries)
      db
      (let [removed-prefixes (mapv #(classpath-entry-uri-prefix % db) removed-entries)
            stale-uris (filterv (fn [uri] (some #(string/starts-with? uri %) removed-prefixes))
                                (keys (:analysis db)))
            stale-namespaces (into #{}
                                   (comp (mapcat #(get-in db [:analysis % :namespace-definitions]))
                                         (map :name))
                                   stale-uris)
            db (lsp.kondo/db-without-uris db stale-uris)
            uris-defining-stale-namespaces (into #{} (mapcat #(dep-graph/ns-uris db %)) stale-namespaces)
            entries-to-reanalyze (when (seq uris-defining-stale-namespaces)
                                   (filterv (fn [entry]
                                              (let [prefix (classpath-entry-uri-prefix entry db)]
                                                (some #(string/starts-with? % prefix) uris-defining-stale-namespaces)))
                                            (filter #(contains? checksums %) new-classpath)))]
        (logger/info logger-tag (format "Removing analysis of %s classpath paths not present anymore: %s"
                                        (count removed-entries) removed-entries))
        (when (seq entries-to-reanalyze)
          (logger/info logger-tag (format "Re-analyzing %s classpath paths defining namespaces of removed paths: %s"
                                          (count entries-to-reanalyze) entries-to-reanalyze)))
        (update db :analysis-checksums #(apply dissoc % (concat removed-entries entries-to-reanalyze)))))))

(defn ^:private copy-configs-from-classpath! [classpath settings db*]
  (when (and (get settings :copy-kondo-configs? true)
             (not (= :project-namespaces-only (:project-analysis-type @db*)))
             classpath)
    (when-let [{:keys [config]} (shared/logging-task
                                  :internal/copy-kondo-configs
                                  (lsp.kondo/run-kondo-copy-configs! classpath @db*))]
      (swap! db* shared/assoc-some :kondo-config config))))

(defn ^:private create-kondo-folder! [^java.io.File clj-kondo-folder]
  (try
    (.mkdir clj-kondo-folder)
    (catch Exception e
      (logger/error logger-tag "Error when creating '.clj-kondo' dir on project-root" e))))

(defn ^:private ensure-kondo-config-dir-exists!
  [project-root-uri db]
  (let [project-root-filename (shared/uri->filename project-root-uri)
        clj-kondo-folder (io/file project-root-filename ".clj-kondo")]
    (when-not (shared/file-exists? clj-kondo-folder)
      (logger/info logger-tag (format "Folder %s not found, creating for necessary clj-kondo analysis..."
                                      (.getCanonicalPath clj-kondo-folder)))
      (create-kondo-folder! clj-kondo-folder)
      (when (db/db-exists? db)
        (logger/info logger-tag "Removing outdated cached lsp db...")
        (db/remove-db! db)))))

(defn ^:private consider-local-db-cache? [db db-cache]
  (or (= :project-and-full-dependencies (:project-analysis-type db-cache))
      (and (= :project-and-shallow-analysis (:project-analysis-type db-cache))
           (or (= :project-and-shallow-analysis (:project-analysis-type db))
               (= :project-only (:project-analysis-type db))))
      (= :project-only (:project-analysis-type db))))

(defn ^:private load-db-cache! [root-path db*]
  (let [db @db*]
    (when-let [db-cache (db/read-local-cache root-path db)]
      (when (consider-local-db-cache? db db-cache)
        (let [analysis (lsp.kondo/canonicalize-java-analysis (:analysis db-cache))]
          (swap! db* (fn [state-db]
                       (let [state-db (merge state-db
                                             (select-keys db-cache [:classpath
                                                                    :analysis-checksums
                                                                    :source-paths-checksums
                                                                    :project-hash
                                                                    :settings-hash
                                                                    :kondo-config-hash
                                                                    :dependency-scheme
                                                                    :stubs-generation-namespaces]))
                             state-db (cond-> state-db
                                        (:kondo-findings db-cache)
                                        (assoc-in [:diagnostics :clj-kondo] (:kondo-findings db-cache)))]
                         (if-let [cached-dep-graph (:dep-graph db-cache)]
                           ;; The cache already has the dep-graph and documents built from
                           ;; this analysis, reuse them instead of replaying refresh-analysis.
                           (-> state-db
                               (update :analysis merge analysis)
                               (assoc :dep-graph cached-dep-graph)
                               (update :documents merge (:documents db-cache)))
                           (lsp.kondo/db-with-analysis state-db {:analysis analysis
                                                                 :external? true}))))))))))

(defn ^:private cache-safe-value?
  "Whether x contains only plain data that transit can serialize. clj-kondo
  hooks can attach arbitrary data to findings, e.g. copying node metadata
  holding rewrite-clj nodes whose fields are functions."
  [x]
  (cond
    (or (nil? x) (string? x) (keyword? x) (symbol? x) (number? x) (boolean? x)) true
    (coll? x) (every? cache-safe-value? (seq x))
    :else false))

(defn ^:private cache-safe-findings [findings]
  (when findings
    (update-vals findings
                 (fn [file-findings]
                   (mapv (fn [finding]
                           (into {} (filter (comp cache-safe-value? val)) finding))
                         file-findings)))))

(defn ^:private build-db-cache [db]
  (shared/logging-task
    :startup/build-db-cache                ;; sanitizing kondo findings
    (-> db
        (select-keys [:project-hash
                      :settings-hash
                      :kondo-config-hash
                      :dependency-scheme
                      :project-analysis-type
                      :classpath
                      :analysis
                      :analysis-checksums
                      :source-paths-checksums
                      :dep-graph
                      :documents])
        (merge {:stubs-generation-namespaces (->> db :settings :stubs :generation :namespaces (map str) set)
                :version db/version
                :project-root (str (shared/uri->path (:project-root-uri db)))
              ;; clj-kondo findings are consumed by clean-ns/diagnostics and are
              ;; only produced by analysis, so persist them to survive a warm
              ;; startup that skips re-analyzing unchanged files.
                :kondo-findings (cache-safe-findings (get-in db [:diagnostics :clj-kondo]))}))))

(defn ^:private upsert-db-cache! [db]
  (if (:api? db)
    (db/upsert-local-cache! (build-db-cache db) db)
    (async/thread
      (db/upsert-local-cache! (build-db-cache db) db))))

(defn ^:private project-paths-to-analyze [db]
  (concat
    (-> db :settings :source-paths)
    (let [local-config (config/local-project-config-file (:project-root-uri db))]
      (when (shared/file-exists? local-config)
        [(.getCanonicalPath local-config)]))))

(defn initialize-project
  [project-root-uri
   client-capabilities
   client-settings
   force-settings
   progress-token
   {:keys [db* logger producer] :as components}]
  (publish-task-progress producer (:start fast-tasks) progress-token)
  (let [task-list fast-tasks
        project-settings (config/resolve-for-root project-root-uri)
        root-path (shared/uri->path project-root-uri)
        encoding-settings {:uri-format {:upper-case-drive-letter? (->> project-root-uri URI. .getPath
                                                                       (re-find #"^/[A-Z]:/")
                                                                       boolean)
                                        :encode-colons-in-path? (string/includes? project-root-uri "%3A")}}
        settings (medley/deep-merge encoding-settings
                                    client-settings
                                    project-settings
                                    force-settings)
        _ (when-let [log-path (:log-path settings)]
            (logger/set-log-path logger log-path)
            (swap! db* assoc :log-path log-path))
        settings (update settings :source-aliases #(or % source-paths/default-source-aliases))
        settings (update settings :project-specs #(or % (classpath/default-project-specs (:source-aliases settings))))]
    (swap! db* assoc
           :project-root-uri project-root-uri
           :client-settings client-settings
           :project-settings project-settings
           :force-settings force-settings
           :settings settings
           :client-capabilities client-capabilities)
    (publish-task-progress producer (:finding-kondo task-list) progress-token)
    (ensure-kondo-config-dir-exists! project-root-uri @db*)
    (publish-task-progress producer (:finding-cache task-list) progress-token)
    (load-db-cache! root-path db*)
    (let [project-hash (classpath/project-specs->hash root-path settings)
          settings-hash (config/settings-hash project-settings)
          kondo-config-hash (lsp.kondo/config-hash (str root-path))
          dependency-scheme (:dependency-scheme settings)
          dependency-scheme-changed? (not= dependency-scheme (:dependency-scheme @db*))
          use-db-analysis? (and (= (:project-hash @db*) project-hash)
                                (= (:settings-hash @db*) settings-hash)
                                (= (:kondo-config-hash @db*) kondo-config-hash)
                                (not dependency-scheme-changed?))
          fast-startup? (or use-db-analysis?
                            (#{:project-only :project-namespaces-only} (:project-analysis-type @db*)))
          task-list (if fast-startup? fast-tasks slow-tasks)]
      (if use-db-analysis?
        (let [classpath (:classpath @db*)]
          (logger/debug logger-tag (format "Using cached classpath %s" classpath))
          (swap! db* assoc
                 :settings (update settings :source-paths (partial source-paths/process-source-paths settings root-path classpath)))
          (publish-task-progress producer (:copying-kondo fast-tasks) progress-token)
          (copy-configs-from-classpath! classpath settings db*))
        (do
          (publish-task-progress producer (:discovering-classpath slow-tasks) progress-token)
          (when-let [classpath (classpath/scan-classpath! components)]
            (let [settings-with-source-paths (update settings :source-paths (partial source-paths/process-source-paths settings root-path classpath))]
              (swap! db* (fn [db]
                           (-> db
                               (assoc :project-hash project-hash
                                      :settings-hash settings-hash
                                      :kondo-config-hash kondo-config-hash
                                      :analysis-checksums (if dependency-scheme-changed? nil (:analysis-checksums db))
                                      :analysis (if dependency-scheme-changed? nil (:analysis db))
                                      :dependency-scheme dependency-scheme
                                      :classpath classpath
                                      :settings settings-with-source-paths)
                               ;; the previous classpath, from the db cache
                               (db-without-stale-classpath-analysis (:classpath db) classpath)))))

            (publish-task-progress producer (:copying-kondo slow-tasks) progress-token)
            (copy-configs-from-classpath! classpath settings db*)
            (when (contains? #{:project-and-full-dependencies
                               :project-and-shallow-analysis} (:project-analysis-type @db*))
              (publish-task-progress producer (:analyzing-deps slow-tasks) progress-token)
              (analyze-external-classpath! root-path (project-paths-to-analyze @db*) classpath progress-token components)))))
      (publish-task-progress producer (:resolving-config task-list) progress-token)
      (when-let [classpath-settings (and (config/classpath-config-paths? settings)
                                         (some-> (:classpath @db*)
                                                 (config/resolve-from-classpath-config-paths settings)))]
        (swap! db* assoc
               :settings (medley/deep-merge (:settings @db*)
                                            classpath-settings
                                            project-settings
                                            force-settings)
               :classpath-settings classpath-settings))
      (when-let [otlp-config (and (-> @db* :settings :otlp :enabled)
                                  (-> @db* :settings :otlp :config))]
        (logger/configure-otlp logger otlp-config)
        (logger/info logger-tag "OTLP configured sucessfully."))
      (publish-task-progress producer (:analyzing-project task-list) progress-token)
      (logger/info logger-tag "Analyzing source paths for project root" (str root-path))
      (let [progress-fn (fn [{:keys [total-files files-done]}]
                          (let [task (-> (:analyzing-project task-list)
                                         (partial-task files-done total-files))]
                            (publish-task-progress producer task progress-token)))
            source-changed? (if (= :project-namespaces-only (:project-analysis-type @db*))
                              (do (analyze-source-paths-namespaces-only! (project-paths-to-analyze @db*) db* progress-fn)
                                  (not use-db-analysis?))
                              (analyze-source-paths! (project-paths-to-analyze @db*) db* progress-fn (not use-db-analysis?)))]
        (when (or (not use-db-analysis?) source-changed?)
          (logger/info logger-tag "Caching db for next startup...")
          (upsert-db-cache! @db*)))
      (swap! db* assoc :settings-auto-refresh? true)
      (publish-task-progress producer (:done task-list) progress-token))))
