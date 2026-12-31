(ns antq.dep.babashka-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.babashka :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path "test/resources/dep/test_bb.edn")

(def ^:private bb-dep
  (h/dep-fn {:type :java
             :project :clojure
             :file file-path}))

(t/deftest discover-files-test
  (with-redefs [const.project-file/babashka "test_bb.edn"]
    (t/is (match? (m/nested-equals [{:project-type :babashka :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [file "test/resources/dep/test_bb.edn"]
    (t/is (match?
           (m/nested-equals
            (->> [(bb-dep {:name "bb/core" :version "1.0.0"})
                  (bb-dep {:name "bb/version-pod" :version "1.2.3" :type :babashka-pod})
                  (bb-dep {:name "with/meta" :version "2.0.0"})
                  (bb-dep {:name "meta/range-ignore1" :version "4.0.0" :exclude-versions ["5.x"]})
                  (bb-dep {:name "meta/range-ignore2" :version "5.0.0" :exclude-versions ["6.x" "7.x"]})]
                 (sort-by :name)))
           (->> (sut/load-deps file)
                (sort-by :name))))))
