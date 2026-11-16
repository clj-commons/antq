(ns antq.dep.babashka-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.babashka :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(t/deftest discover-files-test
  (with-redefs [const.project-file/babashka "test_bb.edn"]
    (t/is (match? (m/nested-equals [{:project-type :babashka :file (h/os-path "test/resources/dep/test_bb.edn")}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [file "test/resources/dep/test_bb.edn"]
    (t/is (match?
           (m/nested-equals
            (->> [(r/map->Dependency {:type :java
                                      :file (h/os-path file)
                                      :name "bb/core"
                                      :version "1.0.0"
                                      :project :clojure})
                  (r/map->Dependency {:type :java
                                      :file (h/os-path file)
                                      :name "with/meta"
                                      :version "2.0.0"
                                      :project :clojure})
                  (r/map->Dependency {:type :java
                                      :file (h/os-path file)
                                      :name "meta/range-ignore1"
                                      :version "4.0.0"
                                      :project :clojure
                                      :exclude-versions ["5.x"]})
                  (r/map->Dependency {:type :java
                                      :file (h/os-path file)
                                      :name "meta/range-ignore2"
                                      :version "5.0.0"
                                      :project :clojure
                                      :exclude-versions ["6.x" "7.x"]})]
                 (sort-by :name)))
           (->> (sut/load-deps file)
                (sort-by :name))))))
