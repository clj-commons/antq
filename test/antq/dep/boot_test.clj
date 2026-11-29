(ns antq.dep.boot-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.boot :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path "test/resources/dep/test_build.boot")

(def ^:private boot-dep
  (h/dep-fn {:project :boot
             :type :java
             :file file-path
             :repositories {"antq-test" {:url "s3://antq-repo/"}}}))

(t/deftest discover-files-test
  (with-redefs [const.project-file/boot "test_build.boot"]
    (t/is (match? (m/nested-equals [{:project-type :boot :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps file-path)]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match? (m/nested-equals
                   (->> [(boot-dep {:name "foo/core" :version "1.0.0"})
                         (boot-dep {:name "bar/bar" :version "2.0.0"})
                         (boot-dep {:name "baz/baz" :version "3.0.0"})
                         (boot-dep {:name "with/meta" :version "4.0.0"})
                         (boot-dep {:name "meta/range-ignore1" :version "6.0.0" :exclude-versions ["7.x"]})
                         (boot-dep {:name "meta/range-ignore2" :version "7.0.0" :exclude-versions ["8.x" "9.x"]})]
                        (sort-by :name)))
                  (sort-by :name deps)))))
