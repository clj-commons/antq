(ns antq.dep.circle-ci-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.circle-ci :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(defn- circle-ci-orb-dependency
  [m]
  (r/map->Dependency (merge {:project :circle-ci
                             :type :circle-ci-orb
                             :file (h/os-path "test/resources/dep/test_circle_ci.yml")} m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/circle-ci "test_circle_ci.yml"]
    (t/is (match? (m/nested-equals [{:project-type :circle-ci :file (h/os-path "test/resources/dep/test_circle_ci.yml")}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps (h/os-path "test/resources/dep/test_circle_ci.yml"))]
    (t/is (sequential? deps))
    (t/is (every? #(instance? antq.record.Dependency %) deps))
    (t/is (match?
           (m/nested-equals
            #{(circle-ci-orb-dependency {:name "circleci/node" :version "6.3.0"})
              (circle-ci-orb-dependency {:name "circleci/docker" :version "2.8.0"})})
           (set deps)))))
