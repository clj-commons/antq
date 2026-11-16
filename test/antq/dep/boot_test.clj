(ns antq.dep.boot-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.boot :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(defn- dependency
  [m]
  (r/map->Dependency (merge {:project :boot
                             :type :java
                             :file (h/os-path "test/resources/dep/test_build.boot")
                             :repositories {"antq-test" {:url "s3://antq-repo/"}}}
                            m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/boot "test_build.boot"]
    (t/is (match? (m/nested-equals [{:project-type :boot :file (h/os-path "test/resources/dep/test_build.boot")}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps "test/resources/dep/test_build.boot")]
    (t/is (sequential? deps))
    (t/is (every? #(instance? antq.record.Dependency %) deps))
    (t/is (match? (->> [(dependency {:name "foo/core" :version "1.0.0"})
                        (dependency {:name "bar/bar" :version "2.0.0"})
                        (dependency {:name "baz/baz" :version "3.0.0"})
                        (dependency {:name "with/meta" :version "4.0.0"})
                        (dependency {:name "meta/range-ignore1" :version "6.0.0" :exclude-versions ["7.x"]})
                        (dependency {:name "meta/range-ignore2" :version "7.0.0" :exclude-versions ["8.x" "9.x"]})]
                       (sort-by :name))
                  (sort-by :name deps)))))
