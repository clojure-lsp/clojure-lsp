(ns clojure-lsp.classpath-test
  (:require
   [babashka.fs :as fs]
   [clojure-lsp.classpath :as classpath]
   [clojure-lsp.shared :as shared]
   [clojure-lsp.test-helper.internal :as h]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(h/reset-components-before-test)

(deftest default-project-specs-test
  (with-redefs [classpath/locate-executable identity]

    (testing "empty source-aliases"
      (is (h/assert-contains-submaps
            [{:project-path "project.clj"
              :classpath-cmd ["lein" "classpath"]}
             {:project-path "deps.edn"
              :classpath-cmd ["clojure" "-Spath"]}
             {:project-path "build.boot"
              :classpath-cmd ["boot" "show" "--fake-classpath"]}
             {:project-path "shadow-cljs.edn"
              :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
             {:project-path "bb.edn"
              :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}]
            (classpath/default-project-specs #{}))))
    (testing "single source-alias"
      (is (h/assert-contains-submaps
            [{:project-path "project.clj"
              :classpath-cmd ["lein" "with-profile" "+something" "classpath"]}
             {:project-path "deps.edn"
              :classpath-cmd ["clojure" "-A:something" "-Spath"]}
             {:project-path "build.boot"
              :classpath-cmd ["boot" "show" "--fake-classpath"]}
             {:project-path "shadow-cljs.edn"
              :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
             {:project-path "bb.edn"
              :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}]
            (classpath/default-project-specs #{:something}))))
    (testing "single source-alias (namespaced)"
      (is (h/assert-contains-submaps
            [{:project-path "project.clj"
              :classpath-cmd ["lein" "with-profile" "+something" "classpath"]}
             {:project-path "deps.edn"
              :classpath-cmd ["clojure" "-A:ns/something" "-Spath"]}
             {:project-path "build.boot"
              :classpath-cmd ["boot" "show" "--fake-classpath"]}
             {:project-path "shadow-cljs.edn"
              :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
             {:project-path "bb.edn"
              :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}]
            (classpath/default-project-specs #{:ns/something}))))
    (testing "multiple source-aliases"
      (is (h/assert-contains-submaps
            [{:project-path "project.clj"
              :classpath-cmd ["lein" "with-profile" "+otherthing,+something" "classpath"]}
             {:project-path "deps.edn"
              :classpath-cmd ["clojure" "-A:otherthing:something" "-Spath"]}
             {:project-path "build.boot"
              :classpath-cmd ["boot" "show" "--fake-classpath"]}
             {:project-path "shadow-cljs.edn"
              :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
             {:project-path "bb.edn"
              :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}]
            (classpath/default-project-specs #{:something :otherthing}))))
    (testing "multiple source-aliases (namespaced)"
      (is (h/assert-contains-submaps
            [{:project-path "project.clj"
              :classpath-cmd ["lein" "with-profile" "+something,+otherthing" "classpath"]}
             {:project-path "deps.edn"
              :classpath-cmd ["clojure" "-A:ns/something:ns/otherthing" "-Spath"]}
             {:project-path "build.boot"
              :classpath-cmd ["boot" "show" "--fake-classpath"]}
             {:project-path "shadow-cljs.edn"
              :classpath-cmd ["npx" "shadow-cljs" "classpath"]}
             {:project-path "bb.edn"
              :classpath-cmd ["bb" "print-deps" "--format" "classpath"]}]
            (classpath/default-project-specs #{:ns/something :ns/otherthing}))))))

(defn make-components
  "Create a PROJECT-FILENAME file at DIR and return a clojure-lsp
components reference to it."
  [dir project-filename]
  (let [project (.toString (fs/path dir project-filename))
        db {:project-root-uri (-> dir .toUri .toString)
            :settings {:project-specs
                       (classpath/default-project-specs #{})}}]
    (spit project "")
    {:db* (atom db)}))

(defn locate-executable-mock
  "Return a fn that mocks `clojure-lsp.classpath/locate-executable` by
  returning EXECUTABLE paths as found in the static RESPONSES map."
  [responses]
  (fn [executable]
    (some (fn [[exec response]]
            (when (= executable exec)
              response))
          responses)))

(defn shell-mock
  "Return a fn that mocks `clojure-lsp.classpath/shell` by returning a
  succesfull exit code with a corresponding value from RESPONSES when
  the CMD-AND-ARGS match a RESPONSES key or returns a failed exit code
  if not."
  [responses]
  (fn [& cmd-and-args]
    (if-let [out (some (fn [[response-key response]]
                         (when (= response-key cmd-and-args)
                           response))
                       responses)]
      {:exit 0 :out out}

      {:exit 1})))

(deftest classpath
  (testing "squint"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [classpath/locate-executable (locate-executable-mock {"clojure" "pathto/clojure.xyz"})
                    classpath/shell
                    (shell-mock {["pathto/clojure.xyz" "-Sdeps" "squint.edn" "-Spath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "b"])})]

        (let [components (make-components temp-dir "squint.edn")]
          (is (= ["a" "b"] (classpath/scan-classpath! components)))))))
  (testing "babashka"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [classpath/locate-executable (locate-executable-mock {"bb" "pathto/bb.xyz"})

                    classpath/shell
                    (shell-mock {["pathto/bb.xyz" "print-deps" "--format" "classpath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "b"])})]

        (let [components (make-components temp-dir "bb.edn")]
          (is (= ["a" "b"] (classpath/scan-classpath! components)))))))

  (testing "boot"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [classpath/locate-executable (locate-executable-mock {"boot" "pathto/boot.xyz"})

                    classpath/shell
                    (shell-mock {["pathto/boot.xyz" "show" "--fake-classpath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "b"])})]
        (let [components (make-components temp-dir "build.boot")]
          (is (= ["a" "b"] (classpath/scan-classpath! components)))))))

  (testing "clojure"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? false

                    classpath/locate-executable (locate-executable-mock {"clojure" "pathto/clojure.xyz"})

                    classpath/shell
                    (shell-mock {["pathto/clojure.xyz" "-Spath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  ;; exhaustive testing of powershell invocation on windows

  (testing "clojure win [powershell clojure]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"powershell" "pathto/powershell.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/powershell.exe" "Get-Command" "clojure")
                                 "clojure command exists"

                                 (#'classpath/psh-cmd "pathto/powershell.exe" "clojure" "-Spath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  (testing "clojure win [pwsh clojure]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"pwsh" "pathto/pwsh.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/pwsh.exe" "Get-Command" "clojure")
                                 "clojure command exists"

                                 (#'classpath/psh-cmd "pathto/pwsh.exe" "clojure" "-Spath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  (testing "clojure win [powershell clojure] & [pwsh clojure]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"powershell" "pathto/powershell.exe"
                                                                         "pwsh" "pathto/pwsh.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/powershell.exe" "Get-Command" "clojure")
                                 "clojure command exists"
                                 (#'classpath/psh-cmd "pathto/pwsh.exe" "Get-Command" "clojure")
                                 "clojure command exists"

                                 (#'classpath/psh-cmd "pathto/powershell.exe" "clojure" "-Spath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  (testing "clojure win [powershell clojure] & [pwsh]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"powershell" "pathto/powershell.exe"
                                                                         "pwsh" "pathto/pwsh.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/powershell.exe" "Get-Command" "clojure")
                                 "clojure command exists"

                                 (#'classpath/psh-cmd "pathto/powershell.exe" "clojure" "-Spath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  (testing "clojure win [powershell] & [pwsh clojure]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"powershell" "pathto/powershell.exe"
                                                                         "pwsh" "pathto/pwsh.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/pwsh.exe" "Get-Command" "clojure")
                                 "clojure command exists"

                                 (#'classpath/psh-cmd "pathto/pwsh.exe" "clojure" "-Spath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

;; test with multiple project files present
  (testing "clojure & bb"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? false

                    classpath/locate-executable (locate-executable-mock {"bb" "pathto/bb.xyz"
                                                                         "clojure" "pathto/clojure.xyz"})

                    classpath/shell
                    (shell-mock {["pathto/bb.xyz" "print-deps" "--format" "classpath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "b"])

                                 ["pathto/clojure.xyz" "-Spath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "deps.edn")
              bb (.toString (fs/path temp-dir "bb.edn"))]
          (spit bb "")
          ;; deps.edn comes before bb.edn in the default project specs
          (is (= ["a" "c" "b"] (classpath/scan-classpath! components)))))))

  (testing "lein"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? false
                    classpath/locate-executable (locate-executable-mock {"lein" "pathto/lein.xyz"})
                    classpath/shell (shell-mock {["pathto/lein.xyz" "classpath" :dir (.toString temp-dir)]
                                                 (str/join fs/path-separator ["a" "b"])})]
        (let [components (make-components temp-dir "project.clj")]
          (is (= ["a" "b"] (classpath/scan-classpath! components)))))))

  ;; lein can be either a standalone script or invoked via powershell.
  (testing "lein win"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true
                    classpath/locate-executable (locate-executable-mock {"lein" "pathto/lein.xyz"})
                    classpath/shell (shell-mock {["pathto/lein.xyz" "classpath" :dir (.toString temp-dir)]
                                                 (str/join fs/path-separator ["a" "b"])})]
        (let [components (make-components temp-dir "project.clj")]
          (is (= ["a" "b"] (classpath/scan-classpath! components)))))))

  ;; just run a sample of powershell invocation tests, exhaustive testing is done via clojure
  (testing "lein win [pwsh clojure]"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [shared/windows-os? true

                    classpath/locate-executable (locate-executable-mock {"pwsh" "pathto/pwsh.exe"})

                    classpath/shell
                    (shell-mock {(#'classpath/psh-cmd "pathto/pwsh.exe" "Get-Command" "lein")
                                 "lein command exists"

                                 (#'classpath/psh-cmd "pathto/pwsh.exe" "lein" "classpath" :dir (.toString temp-dir))
                                 (str/join fs/path-separator ["a" "c"])})]

        (let [components (make-components temp-dir "project.clj")]
          (is (= ["a" "c"] (classpath/scan-classpath! components)))))))

  (testing "shadow-cljs"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [classpath/locate-executable (locate-executable-mock {"npx" "pathto/npx.xyz"})

                    classpath/shell
                    (shell-mock {["pathto/npx.xyz" "shadow-cljs" "classpath" :dir (.toString temp-dir)]
                                 (str/join fs/path-separator ["a" "b"])})]

        (let [components (make-components temp-dir "shadow-cljs.edn")]
          (is (= ["a" "b"] (classpath/scan-classpath! components))))))))

(defn ^:private scan-deps-and-bb-classpath
  "Scan the classpath of a project with both deps.edn and bb.edn, mocking their
  classpath commands to return DEPS-PATHS and BB-PATHS, or to fail when nil."
  [deps-paths bb-paths]
  (fs/with-temp-dir
    [temp-dir {}]
    (with-redefs [shared/windows-os? false
                  classpath/locate-executable (locate-executable-mock {"bb" "pathto/bb.xyz"
                                                                       "clojure" "pathto/clojure.xyz"})
                  classpath/shell
                  (shell-mock (cond-> {}
                                deps-paths
                                (assoc ["pathto/clojure.xyz" "-Spath" :dir (.toString temp-dir)]
                                       (str/join fs/path-separator deps-paths))

                                bb-paths
                                (assoc ["pathto/bb.xyz" "print-deps" "--format" "classpath" :dir (.toString temp-dir)]
                                       (str/join fs/path-separator bb-paths))))]
      (let [components (make-components temp-dir "deps.edn")]
        (spit (.toString (fs/path temp-dir "bb.edn")) "")
        (classpath/scan-classpath! components)))))

(defn ^:private m2-jar
  ([group-path artifact version]
   (m2-jar group-path artifact version (str artifact "-" version ".jar")))
  ([group-path artifact version jar-name]
   (h/file-path (str "/home/user/.m2/repository/" group-path "/" artifact "/" version "/" jar-name))))

(defn ^:private gitlib [sha sub-path]
  (h/file-path (str "/home/user/.gitlibs/libs/babashka/fs/" sha sub-path)))

(deftest merge-classpaths-test
  (testing "keeps each classpath order, following the project specs order and removing duplicates"
    (is (= ["src" "a" "c" "bb" "b"]
           (scan-deps-and-bb-classpath ["src" "a" "c" "a"] ["bb" "a" "b"]))))

  (testing "keeps only the version from the first project spec of a maven library with multiple versions"
    (let [clojure-1-13 (m2-jar "org/clojure" "clojure" "1.13.0-alpha12")
          clojure-1-12 (m2-jar "org/clojure" "clojure" "1.12.8")
          spec-alpha (m2-jar "org/clojure" "spec.alpha" "0.5.238")
          cheshire (m2-jar "cheshire" "cheshire" "6.2.0")]
      (is (= ["src" clojure-1-13 spec-alpha "bb" cheshire]
             (scan-deps-and-bb-classpath ["src" clojure-1-13 spec-alpha]
                                         ["bb" clojure-1-12 spec-alpha cheshire])))))

  (testing "keeps all jars of the chosen version of a library, e.g. classifiers"
    (let [foo-1 (m2-jar "org/foo" "foo" "1.0")
          foo-1-linux (m2-jar "org/foo" "foo" "1.0" "foo-1.0-linux.jar")
          foo-2 (m2-jar "org/foo" "foo" "2.0")
          foo-2-linux (m2-jar "org/foo" "foo" "2.0" "foo-2.0-linux.jar")]
      (is (= [foo-2 foo-2-linux]
             (scan-deps-and-bb-classpath [foo-2 foo-2-linux] [foo-1 foo-1-linux])))))

  (testing "snapshot versions"
    (let [snapshot (m2-jar "clj-kondo" "clj-kondo" "2026.12.08-SNAPSHOT" "clj-kondo-2026.12.08-20261211.200024-6.jar")
          release (m2-jar "clj-kondo" "clj-kondo" "2026.12.07")]
      (is (= [snapshot] (scan-deps-and-bb-classpath [snapshot] [release])))
      (is (= [release] (scan-deps-and-bb-classpath [release] [snapshot])))))

  (testing "keeps only the sha from the first project spec of a gitlib with multiple shas"
    (let [sha-1 (apply str (repeat 40 "a"))
          sha-2 (apply str (repeat 40 "b"))]
      (is (= [(gitlib sha-1 "/src") (gitlib sha-1 "/resources")]
             (scan-deps-and-bb-classpath [(gitlib sha-1 "/src") (gitlib sha-1 "/resources")]
                                         [(gitlib sha-2 "/src")])))
      (is (= [(gitlib sha-2 "/src")]
             (scan-deps-and-bb-classpath [(gitlib sha-2 "/src")]
                                         [(gitlib sha-1 "/src") (gitlib sha-1 "/resources")])))))

  (testing "keeps jars not following the maven layout"
    (let [foo-1 (h/file-path "/project/lib/foo-1.0.jar")
          foo-2 (h/file-path "/other/lib/foo-2.0.jar")]
      (is (= [foo-1 foo-2] (scan-deps-and-bb-classpath [foo-1] [foo-2])))))

  (testing "ignores failed classpath lookups"
    (is (= ["bb" "b"] (scan-deps-and-bb-classpath nil ["bb" "b"])))
    (is (= ["src" "a"] (scan-deps-and-bb-classpath ["src" "a"] nil))))

  (testing "nil when every classpath lookup fails"
    (is (nil? (scan-deps-and-bb-classpath nil nil))))

  (testing "empty when no project spec matches"
    (fs/with-temp-dir
      [temp-dir {}]
      (with-redefs [classpath/locate-executable identity]
        (is (= [] (classpath/scan-classpath!
                    {:db* (atom {:project-root-uri (-> temp-dir .toUri .toString)
                                 :settings {:project-specs (classpath/default-project-specs #{})}})})))))))
