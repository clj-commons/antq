(ns antq.dep.circle-ci-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.circle-ci :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path "test/resources/dep/test_circle_ci.yml")

(def ^:private circle-ci-orb-dep
  (h/dep-fn {:project :circle-ci
             :type :circle-ci-orb
             :file file-path}))

(t/deftest discover-files-test
  (with-redefs [const.project-file/circle-ci "test_circle_ci.yml"]
    (t/is (match? (m/nested-equals [{:project-type :circle-ci :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps file-path)]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match?
           (m/nested-equals
            #{(circle-ci-orb-dep {:name "circleci/node" :version "6.3.0"})
              (circle-ci-orb-dep {:name "circleci/docker" :version "2.8.0"})})
           (set deps)))))
