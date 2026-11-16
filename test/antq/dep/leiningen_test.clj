(ns antq.dep.leiningen-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.leiningen :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.util.leiningen :as u.lein]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path
  "test/resources/dep/test_project_clj")

(defn- dependency
  [m]
  (r/map->Dependency (merge {:project :leiningen
                             :type :java
                             :file (h/os-path file-path)
                             :repositories {"antq-test" {:url "s3://antq-repo/"}
                                            "str-test" {:url "https://example.com"}}}
                            m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/leiningen "test_project_clj"]
    (t/is (match? (m/nested-equals [{:project-type :leiningen :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (with-redefs [u.lein/lein-home (constantly "path/to/dummy/")]
    (let [deps (sut/load-deps file-path)]
      (t/is (sequential? deps))
      (t/is (every? #(instance? antq.record.Dependency %) deps))
      (t/is (match?
             (m/nested-equals
              (->> [(dependency {:name "foo/core" :version "1.0.0"})
                    (dependency {:name "foo/core" :version "1.1.0"})
                    (dependency {:name "bar/bar" :version "2.0.0"})
                    (dependency {:name "baz/baz" :version "3.0.0"})
                    (dependency {:name "plug/plug" :version "4.0.0"})
                    (dependency {:name "managed/dependency" :version "5.0.0"})
                    (dependency {:name "meta/range-ignore1" :version "6.0.0" :exclude-versions ["7.x"]})
                    (dependency {:name "meta/range-ignore2" :version "7.0.0" :exclude-versions ["8.x" "9.x"]})]
                   (sort-by (juxt :name :version))))
             (sort-by :name deps))))))
