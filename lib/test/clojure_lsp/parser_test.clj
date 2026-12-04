(ns clojure-lsp.parser-test
  (:require
   [clojure-lsp.feature.file-management :as f.file-management]
   [clojure-lsp.parser :as parser]
   [clojure-lsp.shared :as shared]
   [clojure-lsp.test-helper.internal :as h]
   [clojure.test :refer [are deftest is testing]]
   [rewrite-clj.zip :as z]))

(h/reset-components-before-test)

(deftest safe-zloc-of-string
  (are [s] (= s (z/root-string (parser/safe-zloc-of-string s)))
    "(ns foo) foo/bar"
    "(ns foo) foo/ (+ 1 2)"
    "(ns foo) foo/\n(+ 1 2)"
    "(ns foo) (foo/)"
    "(ns foo) :\n"
    "(ns foo) : "
    "(ns foo) (:)"
    "(ns foo)\n:\n"
    "(ns foo) :foo/ (+ 1 2)"
    "(ns foo) (:foo/) (+ 1 2)"
    "(ns foo)\n:foo/\n"
    "(ns foo) ::foo/ (+ 1 2)"
    "(ns foo) (::foo/) (+ 1 2)"
    "(ns foo)\n::foo/\n"))

(defn to-pos [s row col]
  (-> s parser/safe-zloc-of-string (parser/to-pos row col) z/string))

(deftest to-pos-test
  (testing "complete code"
    (let [zloc (parser/safe-zloc-of-string "  foo  ")]
      (is (= "  " (z/string (parser/to-pos zloc 1 1))))
      (is (= 'foo (z/sexpr (parser/to-pos zloc 1 3))))
      (is (= 'foo (z/sexpr (parser/to-pos zloc 1 5))))
      (is (= "  " (z/string (parser/to-pos zloc 1 6))))))
  (testing "incomplete code"
    (testing "entire line"
      (are [col expected] (= expected (to-pos "(ns foo) foo/ (+ 1 2)" 1 col))
        1  "(ns foo)"
        2  "ns"
        3  "ns"
        4  " "
        5  "foo"
        6  "foo"
        7  "foo"
        8  "foo"
        9  " "
        10 "foo/"
        11 "foo/"
        12 "foo/"
        13 "foo/"
        14 " "
        15 "(+ 1 2)"
        16 "+"
        17 " "
        18 "1"
        19 " "
        20 "2"
        21 "2"))
    (is (= "foo/" (to-pos "foo/ " 1 1)))
    (is (= "foo/" (to-pos "foo/\n" 1 1)))
    (is (= "foo/" (to-pos "(foo/)" 1 2)))
    (is (= ":" (to-pos ": " 1 1)))
    (is (= ":" (to-pos ":\n" 1 1)))
    (is (= ":" (to-pos "(:)" 1 2)))
    (is (= ":" (to-pos "[:]" 1 2)))
    (is (= ":" (to-pos "{:}" 1 2)))
    (is (= ":" (to-pos ";; TODO: foo\n{:}" 2 2)))
    (is (= ":" (to-pos ";; TODO: foo\n: " 2 1)))
    (is (= ":" (to-pos "\n:\n" 2 1)))
    (is (= ":foo/" (to-pos ":foo/ " 1 1)))
    (is (= ":foo/" (to-pos ":foo/\n" 1 1)))
    (is (= ":foo/" (to-pos "(:foo/)" 1 2)))
    (is (= ":foo/" (to-pos "\n:foo/\n" 2 1)))
    (is (= "::foo/" (to-pos "::foo/ " 1 1)))
    (is (= "::foo/" (to-pos "::foo/\n" 1 1)))
    (is (= "::foo/" (to-pos "(::foo/)" 1 2)))
    (is (= "::foo/" (to-pos "\n::foo/\n" 2 1)))
    (testing "doesn't impact later nodes' positions"
      (is (= "a" (to-pos "foo/ a" 1 6)))
      (is (= "a" (to-pos ": a" 1 3)))
      (is (= "a" (to-pos ":foo/ a" 1 7)))
      (is (= "a" (to-pos "::foo/ a" 1 8))))
    (testing "on closing brackets we return previous element"
      (is (= "[2 3]" (to-pos "[1 [2 3] 4]" 1 4)))
      (is (= "3" (to-pos "[1 [2 3] 4]" 1 8))))))

(deftest lein-file->edn
  (testing "simple defproject on root"
    (is (= {:foo 1
            :bar 2}
           (parser/lein-zloc->edn (z/of-string "(defproject my-project \"0.1.2\" :foo 1 :bar 2)")))))
  (testing "simple defproject with multiple code before"
    (is (= {:foo 1
            :bar 2}
           (parser/lein-zloc->edn (z/of-string (str "(def otherthing 2)\n"
                                                    "(defproject my-project \"0.1.2\" :foo 1 :bar 2)\n"
                                                    "(def something 1)")))))))

(deftest zloc-of-file-cache-test
  (let [uri (h/file-uri "file:///a.clj")
        orig-zloc-of-string @#'parser/zloc-of-string]
    (testing "caches parsed zloc for the same document version and text"
      (let [parse-count (atom 0)
            db {:documents {uri {:v 1 :text "(ns a) (def x 1)"}}}]
        (with-redefs [parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (let [z1 (parser/safe-zloc-of-file db uri)
                z2 (parser/safe-zloc-of-file db uri)
                z3 (parser/zloc-of-file db uri)]
            (is (= 1 @parse-count))
            (is (identical? z1 z2))
            (is (identical? z1 z3))
            (is (= "(ns a) (def x 1)" (z/root-string z1)))))))

    (testing "invalidates when document version changes"
      (let [parse-count (atom 0)
            db-v1 {:documents {uri {:v 1 :text "(ns a) (def x 1)"}}}
            db-v2 {:documents {uri {:v 2 :text "(ns a) (def x 2)"}}}]
        (parser/clear-zloc-cache!)
        (with-redefs [parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (is (= "(ns a) (def x 1)" (z/root-string (parser/safe-zloc-of-file db-v1 uri))))
          (is (= "(ns a) (def x 2)" (z/root-string (parser/safe-zloc-of-file db-v2 uri))))
          (is (= "(ns a) (def x 2)" (z/root-string (parser/safe-zloc-of-file db-v2 uri))))
          (is (= 2 @parse-count)))))

    (testing "invalidates when text changes without version bump"
      (let [parse-count (atom 0)
            db-a {:documents {uri {:v 0 :text (String. "(ns a) (def x 1)")}}}
            db-b {:documents {uri {:v 0 :text (String. "(ns a) (def x 2)")}}}]
        (parser/clear-zloc-cache!)
        (with-redefs [parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (is (= "(ns a) (def x 1)" (z/root-string (parser/safe-zloc-of-file db-a uri))))
          (is (= "(ns a) (def x 2)" (z/root-string (parser/safe-zloc-of-file db-b uri))))
          (is (= 2 @parse-count)))))

    (testing "caches parse errors and recovers on next valid version"
      (let [parse-count (atom 0)
            db-invalid {:documents {uri {:v 1 :text "(ns a) (defn broken ["}}}
            db-valid {:documents {uri {:v 2 :text "(ns a) (defn ok [])"}}}]
        (parser/clear-zloc-cache!)
        (with-redefs [parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (is (nil? (parser/safe-zloc-of-file db-invalid uri)))
          (is (nil? (parser/safe-zloc-of-file db-invalid uri)))
          (is (thrown? Exception (parser/zloc-of-file db-invalid uri)))
          (is (= 1 @parse-count))
          (is (= "(ns a) (defn ok [])" (z/root-string (parser/safe-zloc-of-file db-valid uri))))
          (is (= 2 @parse-count)))))

    (testing "does not cache closed files read from disk"
      (let [parse-count (atom 0)
            disk-text (atom "(ns disk) 1")
            db {:documents {uri {:internal? true}}}]
        (parser/clear-zloc-cache!)
        (with-redefs [shared/slurp-uri (fn [_] @disk-text)
                      parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (is (= "(ns disk) 1" (z/root-string (parser/zloc-of-file db uri))))
          (reset! disk-text "(ns disk) 2")
          (is (= "(ns disk) 2" (z/root-string (parser/zloc-of-file db uri))))
          (is (= 2 @parse-count)))))

    (testing "evicts entry on did-close"
      (let [parse-count (atom 0)]
        (h/reset-components!)
        (h/load-code-and-locs "(ns a) (def x 1)" uri)
        (with-redefs [shared/file-exists? (constantly true)
                      parser/zloc-of-string (fn [text]
                                              (swap! parse-count inc)
                                              (orig-zloc-of-string text))]
          (is (some? (parser/safe-zloc-of-file (h/db) uri)))
          (is (= 1 @parse-count))
          (f.file-management/did-close uri (h/components))
          (is (some? (parser/safe-zloc-of-file (h/db) uri)))
          (is (= 2 @parse-count)))))

    (testing "does not restore an evicted in-flight parse"
      (let [started (promise)
            resume (promise)
            db {:documents {uri {:v 1 :text "(ns a)"}}}]
        (parser/clear-zloc-cache!)
        (with-redefs [parser/zloc-of-string (fn [text]
                                              (deliver started true)
                                              (deref resume 5000 nil)
                                              (orig-zloc-of-string text))]
          (let [result (future (parser/zloc-of-file db uri))]
            (is (true? (deref started 5000 nil)))
            (parser/evict-zloc-cache! uri)
            (deliver resume true)
            (is (= "(ns a)" (some-> (deref result 5000 nil) z/root-string)))
            (is (nil? (locking @#'parser/zloc-cache
                        (.get ^java.util.LinkedHashMap @#'parser/zloc-cache uri))))))))

    (testing "bounds cache size with LRU eviction"
      (parser/clear-zloc-cache!)
      (let [max-entries @#'parser/zloc-cache-max-entries
            uris (mapv #(h/file-uri (str "file:///f" % ".clj")) (range (+ max-entries 5)))
            db {:documents (into {} (map (fn [u] [u {:v 0 :text "(ns f)"}]) uris))}]
        (doseq [u uris]
          (parser/safe-zloc-of-file db u))
        (is (= max-entries (locking @#'parser/zloc-cache
                             (.size ^java.util.LinkedHashMap @#'parser/zloc-cache))))
        (is (nil? (locking @#'parser/zloc-cache
                    (.get ^java.util.LinkedHashMap @#'parser/zloc-cache (first uris)))))
        (is (some? (locking @#'parser/zloc-cache
                     (.get ^java.util.LinkedHashMap @#'parser/zloc-cache (last uris)))))))))
