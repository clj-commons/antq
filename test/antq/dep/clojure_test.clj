(ns antq.dep.clojure-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.clojure :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [babashka.fs :as fs]
   [clojure.test :as t]
   [clojure.tools.deps.edn :as deps-edn]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path
  ;; "path/to/deps.edn"
  "test/resources/dep/test_deps.edn")

(defn- java-dependency
  [m]
  (r/map->Dependency (merge {:project :clojure
                             :type :java
                             :file (h/os-path file-path)
                             :repositories {"antq-test" {:url "s3://antq-repo/"}}}
                            m)))
(defn- git-sha-dependency
  [m]
  (r/map->Dependency (merge {:project :clojure
                             :type :git-sha
                             :file (h/os-path file-path)
                             :repositories {"antq-test" {:url "s3://antq-repo/"}}}
                            m)))

(defn- git-tag-dependency
  [m]
  (r/map->Dependency (merge {:project :clojure
                             :type :git-tag-and-sha
                             :file (h/os-path file-path)
                             :repositories {"antq-test" {:url "s3://antq-repo/"}}}
                            m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/clojure-cli "test_deps.edn"]
    (t/is (match? (m/nested-equals [{:project-type :clojure-cli
                                     :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (with-redefs [const.project-file/clojure-cli "test_deps.edn"] ; redef only for referenced :local/root deps
    (let [test-dir "test/resources/dep"
          deps (sut/load-deps (str (fs/file test-dir "test_deps.edn")))
          visited-files (-> deps meta :_antq/visited-files)]
      (t/is (match? (m/nested-equals
                     (reduce-kv
                      (fn [m k v]
                        (assoc m (if (fs/absolute? k)
                                   (fs/path k)
                                   (-> (fs/path test-dir k) fs/canonicalize))
                               v))
                      {}
                      {"test_deps.edn" 2 ; 2nd visit is from self
                       "/path/to/non-existing-local/repo/test_deps.edn" 1 ; visited but does not exist
                       "local/test_deps.edn" 2 ; 2nd visit is from nested
                       "local/nested/test_deps.edn" 1}))
                    visited-files)
            "internal metadata tracks expected visited files")
      (t/is (sequential? deps))
      (t/is (every? #(instance? antq.record.Dependency %) deps))
      (t/is (match?
             (m/nested-equals
              [(git-sha-dependency {:name "com.github.liquidz/dummy"
                                    :version "dummy-inferring-url"
                                    :extra {:url "https://github.com/liquidz/dummy.git"}})
               (git-sha-dependency {:name "git-sha/git-sha" :version "dummy-git-sha"
                                    :extra {:url "https://github.com/example/git-sha.git"}})
               (git-sha-dependency {:name "namespaced/sha" :version "1234567890abcdefghijklmnopqrstuvwxyz1234"
                                    :extra {:url "https://github.com/example/git-sha.git"}})
               (git-sha-dependency {:name "sha/sha" :version "dummy-sha"
                                    :extra {:url "https://github.com/example/sha.git"}})
               (git-tag-dependency {:name "git-tag-long-sha/git-tag-long-sha" :version "v2.3.4"
                                    :extra {:url "https://github.com/example/git-tag-long.git"
                                            :sha "1234567890abcdefghijklmnopqrstuvwxyz1234"}})
               (git-tag-dependency {:name "namespaced/tag-and-sha" :version "v1.2.3"
                                    :extra {:url "https://github.com/example/tag-short.git"
                                            :sha "123abcd"}})
               (git-tag-dependency {:name "tag-short-sha/tag-short-sha" :version "v1.2.3"
                                    :extra {:url "https://github.com/example/tag-short.git"
                                            :sha "123abcd"}})
               (java-dependency {:name "bar/bar" :version "2.0.0"})
               (java-dependency {:name "baz/baz" :version "3.0.0"})
               (java-dependency {:name "dft/dft" :version "6.0.0"})
               (java-dependency {:name "foo/core" :version "1.0.0"})
               (java-dependency {:name "foo/core" :version "1.1.0"})
               (java-dependency {:name "full-meta/full-meta" :version "2.6.9"})
               (java-dependency {:name "local/core" :version "9.9.9"
                                 :file (h/os-path "test/resources/dep/local/test_deps.edn")
                                 :repositories nil})
               (java-dependency {:name "local/nested-core" :version "8.8.8"
                                 :file (h/os-path "test/resources/dep/local/nested/test_deps.edn")
                                 :repositories nil})
               (java-dependency {:name "meta/range-ignore1" :version "4.6.9"
                                 :exclude-versions ["5.x"]})
               (java-dependency {:name "meta/range-ignore2" :version "4.6.9"
                                 :exclude-versions ["6.x" "7.x"]})
               (java-dependency {:name "namespaced/mvn" :version "1.0.0"})
               (java-dependency {:name "ovr/ovr" :version "5.0.0"})
               (java-dependency {:name "rep/rep" :version "4.0.0"})
               (java-dependency {:name "short-meta/short-meta" :version "2.5.8"})])
             (sort-by (juxt :type :name :version) deps))))))

(t/deftest extract-deps-cross-project-configuration-test
  (let [test-dir "target/test/cross-project"
        deps-edn-file (str (fs/file test-dir "deps.edn"))
        cross-project-path (fs/file (fs/absolutize "test/resources/dep/cross-project/test_deps.edn"))
        content (pr-str '{:deps {foo/bar {:mvn/version "0.0.1"}}})]
    (fs/delete-tree test-dir)
    (fs/create-dirs test-dir)
    (fs/spit deps-edn-file content)
    (with-redefs [deps-edn/user-deps-path (constantly cross-project-path)]
      (t/is (match?
             (m/nested-equals
              [(java-dependency
                {:name "foo/bar"
                 :version "0.0.1"
                 :file (h/os-path deps-edn-file)
                 :repositories {"cross-project" {:url "https://cross-project.example.com"}}})])
             (sut/load-deps deps-edn-file))))))

(t/deftest extract-deps-invalid-file-syntax-test
  (t/is (empty? (sut/extract-deps file-path "[:deps \"foo\"]")))
  (t/is (empty? (sut/extract-deps file-path "{:deps \"foo\"}")))
  (t/is (empty? (sut/extract-deps file-path "{:deps {foo/core \"bar\"}}"))))
