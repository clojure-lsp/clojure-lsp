(ns clojure-lsp.classpath
  (:require
   [babashka.fs :as fs]
   [clojure-lsp.logger :as logger]
   [clojure-lsp.producer :as producer]
   [clojure-lsp.settings :as settings]
   [clojure-lsp.shared :as shared]
   [clojure-lsp.source-paths :as source-paths]
   [clojure.java.io :as io]
   [clojure.java.shell :as shell]
   [clojure.string :as string]
   [medley.core :as medley])
  (:import
   (java.io ByteArrayOutputStream)))

(set! *warn-on-reflection* true)

(def logger-tag "[classpath]")

(defn ^:private md5 [^java.io.File file]
  (let [bytes'
        (with-open [xin (io/input-stream file)
                    xout (ByteArrayOutputStream.)]
          (io/copy xin xout)
          (.toByteArray xout))]
    (shared/md5 bytes')))

(defn ^:private valid-project-spec? [root-path {:keys [project-path]}]
  (let [project-file (shared/to-file root-path project-path)]
    (shared/file-exists? project-file)))

(defn ^:private project-root->project-dep-files [project-root dep-file-path settings]
  (let [project-dep-file (io/file project-root dep-file-path)]
    (if (string/ends-with? (str project-dep-file) "deps.edn")
      (if-let [local-roots (seq (source-paths/deps-file->local-roots project-dep-file settings))]
        (concat [project-dep-file]
                (->> local-roots
                     (map #(shared/relativize-filepath % project-root))
                     (map #(io/file project-root % "deps.edn"))
                     (filter shared/file-exists?)))
        [project-dep-file])
      [project-dep-file])))

(defn project-specs->hash [root-path settings]
  (shared/logging-task
    :classpath/project-specs->hash   ; every project file open and md5 computed
    (->> (:project-specs settings)
         (filter (partial valid-project-spec? root-path))
         (map (fn [{:keys [project-path]}]
                (map md5 (project-root->project-dep-files (str root-path) project-path settings))))
         flatten
         (reduce str))))

(defn ^:private psh-cmd
  "Return the command vector that uses the PowerShell executable PSH to
  invoke CMD-AND-ARGS."
  ([psh & cmd-and-args]
   (into [psh "-NoProfile" "-Command"] cmd-and-args)))

(defn ^:private locate-executable
  "Locate and return the full path to the EXECUTABLE."
  [executable]
  (some-> ^java.nio.file.Path (fs/which executable) .toString))

(defn ^:private shell
  "Execute CMD-AND-ARGS with `clojure.java.shell/sh`, of which see."
  [& cmd-and-args]
  (apply shell/sh cmd-and-args))

(defn ^:private classpath-cmd->normalize
  "Return CLASSPATH-CMD, but with the EXEC expanded to its full path (if found).

  If the EXEC cannot be found, is one of clojure or lein and the
  program is running on MS-Windows, then, if possible, it tries to
  replace it with a PowerShell cmd invocation sequence in the
  following manner, while keeping ARGS the same.

  There could be two PowerShell executable available in the system
  path: powershell.exe (up to version 5.1, comes with windows) and/or
  pwsh.exe (versions 6 and beyond, can be installed on demand).

  If powershell.exe is available, it checks if the EXEC is installed
  in it as a module, and creates an invocation sequence as such to
  replace the EXEC. If not, it tries the same with pwsh.exe."
  [[exec & args :as classpath-cmd]]

  (if (and shared/windows-os?
           (#{"clojure" "lein"} exec)
           (not (locate-executable exec)))
    (if-let [up (some #(when-let [ps (locate-executable %)]
                         (when (= 0 (:exit (apply shell (psh-cmd ps "Get-Command" exec))))
                           (psh-cmd ps exec)))
                      ["powershell" "pwsh"])]
      (into up args)

      classpath-cmd)

    (or (some->> (locate-executable exec)
                 (assoc classpath-cmd 0))
        classpath-cmd)))

(defn ^:private lookup-classpath! [root-path {:keys [classpath-cmd env]}]
  (let [command (string/join " " classpath-cmd)
        env-with-default (merge {} (System/getenv) env)]
    (logger/info logger-tag (format "Finding classpath via `%s`" command))
    (shared/logging-task
      :classpath/lookup-classpath    ;; time to find classpath
      (try
        (let [sep (re-pattern (System/getProperty "path.separator"))
              {:keys [exit out err]} (apply shell (into classpath-cmd
                                                        (cond-> [:dir (str root-path)]
                                                          env (conj :env env-with-default))))]
          (if (= 0 exit)
            (let [paths (-> out
                            string/split-lines
                            last
                            string/trim-newline
                            (string/split sep))]
              (logger/debug logger-tag "Classpath found, paths: " paths)
              {:command command
               ;; classpath order matters, e.g. to know which version of a
               ;; library takes precedence, see `merge-classpaths`.
               :paths (into [] (distinct) paths)})
            {:command command
             :env env-with-default
             :error err}))
        (catch Exception e
          {:command command
           :env env-with-default
           :error (.getMessage e)})))))

(defn ^:private lookup-classpath-handling-error! [project-spec root-path producer]
  (let [{:keys [command error env paths]} (lookup-classpath! root-path project-spec)
        retry-action "Retry"
        ignore-action "Ignore"]
    (if error
      (do
        (logger/error logger-tag (format "Error while looking up classpath info in %s. Error: %s" (str root-path) error))
        (logger/debug logger-tag (format "Env used for classpath lookup:\nSHELL: %s\nPATH: %s" (get env "SHELL") (get env "PATH")))
        (if-let [chosen-action (producer/show-message-request
                                 producer
                                 (format (str "LSP classpath lookup failed when running `%s`. Some features may not work properly if ignored.\n\n"
                                              "Error: %s\n\nChoose an option:") command error)
                                 :warning
                                 [{:title retry-action}
                                  {:title ignore-action}])]
          (if (= retry-action chosen-action)
            (recur project-spec root-path producer)
            (do
              (logger/warn logger-tag "Classpath lookup retry skipped by user")
              paths))
          (producer/show-message producer (format "Classpath lookup failed when running `%s`. Some features may not work properly." command) :error error)))
      paths)))

(def ^:private gitlib-path-regex
  ;; <gitlibs>/libs/<lib-group>/<lib-name>/<sha>[/<sub-path>]
  #"^(.*[/\\]libs[/\\][^/\\]+[/\\][^/\\]+)[/\\]([0-9a-f]{40})(?:[/\\].*)?$")

(defn ^:private library
  "Returns the version-agnostic `:id` and the `:version` of the library the
  classpath `path` belongs to, when it follows the maven local repository
  layout (`<group-path>/<artifact>/<version>/<artifact>-<version>*.jar`) or the
  gitlibs layout (`<gitlibs>/libs/<lib-group>/<lib-name>/<sha>/...`), nil
  otherwise."
  [^String path]
  (if-let [[_ lib-dir sha] (re-matches gitlib-path-regex path)]
    {:id lib-dir :version sha}
    (when (string/ends-with? path ".jar")
      (let [file (io/file path)
            version-dir (.getParentFile file)
            artifact-dir (some-> version-dir .getParentFile)]
        (when artifact-dir
          (let [version (.getName version-dir)
                ;; timestamped snapshot jars live in the `<version>-SNAPSHOT` dir
                jar-prefix (str (.getName artifact-dir) "-" (string/replace version #"-SNAPSHOT$" ""))]
            (when (string/starts-with? (.getName file) jar-prefix)
              {:id (.getPath artifact-dir) :version version})))))))

(defn ^:private merge-classpaths
  "Merge the `classpaths` found for each project spec into a single classpath,
  preserving their order and removing duplicated paths.

  When the same library is found with different versions, e.g. a `deps.edn`
  using a newer Clojure than the one built into babashka for a `bb.edn`, only
  the version from the first classpath is kept, the same way the JVM uses the
  first occurrence on its classpath. Otherwise, both versions would be
  analyzed and which one prevails in the clj-kondo cache and in the analysis
  would be non-deterministic."
  [classpaths]
  (let [entries (for [{:keys [project-path paths]} classpaths
                      path paths]
                  {:path path
                   :project-path project-path
                   :library (library path)})
        chosen (reduce (fn [chosen {:keys [library] :as entry}]
                         (if (and library (not (contains? chosen (:id library))))
                           (assoc chosen (:id library) entry)
                           chosen))
                       {}
                       entries)
        other-version? (fn [{:keys [library]}]
                         (and library
                              (not= (:version library)
                                    (get-in chosen [(:id library) :library :version]))))]
    (doseq [{:keys [path project-path library]} (medley/distinct-by :path (filter other-version? entries))]
      (let [chosen-entry (get chosen (:id library))]
        (logger/info logger-tag (format "Multiple versions of the same library found, using '%s' from %s and ignoring '%s' from %s"
                                        (:path chosen-entry) (:project-path chosen-entry) path project-path))))
    (into [] (comp (remove other-version?) (map :path) (distinct)) entries)))

(defn scan-classpath!
  "Find the classpath of every project spec matching the project and merge
  them in `:project-specs` order, see `merge-classpaths`. Returns nil if every
  classpath lookup failed."
  [{:keys [db* producer]}]
  (let [db @db*
        root-path (shared/uri->path (:project-root-uri db))
        classpaths (->> (settings/get db [:project-specs])
                        (filter (partial valid-project-spec? root-path))
                        (mapv (fn [{:keys [project-path] :as project-spec}]
                                {:project-path project-path
                                 :paths (lookup-classpath-handling-error! project-spec root-path producer)})))]
    (when (or (empty? classpaths)
              (some :paths classpaths))
      (merge-classpaths classpaths))))

(defn ^:private lein-source-aliases [source-aliases]
  (some->> source-aliases
           (map #(str "+" (name %)))
           seq
           (string/join ",")
           (conj ["with-profile"])))

(defn ^:private kw->str
  "Given a keyword, returns a string with the ':' omitted, nil if `kw` is not a keyword."
  [kw]
  (cond
    (qualified-keyword? kw)
    (str (namespace kw) "/" (name kw))
    (keyword? kw)
    (name kw)
    :else
    nil))

(defn ^:private deps-source-aliases [source-aliases]
  (some->> source-aliases
           (map kw->str)
           seq
           (string/join ":")
           (str "-A:")
           vector))

(defn default-project-specs
  "A col of project-specs, clojure-lsp will use each matched project-spec and
   merge their classpaths in order removing duplicates. When the same library
   is found with different versions, the one from the first project-spec wins.

  `project-path`: file name which will be used to determine if project spec
   matches and should run `classpath-cmd`.

  `classpath-cmd`: shell command to run that should return a claspath string
  like some/path:/other/path:/path/etc

  `env` optional map of strings which will inject env variables to
  the `classpath-cmd`. E.g `{\"PATH\": \"/some/path\"}`"
  [source-aliases]
  (->> [{:project-path "project.clj"
         :env nil
         :classpath-cmd (->> ["lein" (lein-source-aliases source-aliases) "classpath"]
                             flatten
                             (remove nil?)
                             vec)}
        {:project-path "deps.edn"
         :env nil
         :classpath-cmd (->> ["clojure" (deps-source-aliases source-aliases) "-Spath"]
                             flatten
                             (remove nil?)
                             vec)}
        {:project-path "build.boot"
         :env nil
         :classpath-cmd ["boot" "show" "--fake-classpath"]}
        {:project-path "shadow-cljs.edn"
         :env nil
         :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
        {:project-path "bb.edn"
         :env nil
         :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}
        {:project-path "squint.edn"
         :env nil
         :classpath-cmd (->> ["clojure" "-Sdeps" "squint.edn" "-Spath" (deps-source-aliases source-aliases)]
                             flatten
                             (remove nil?)
                             vec)}]
       (map #(update % :classpath-cmd classpath-cmd->normalize))))
