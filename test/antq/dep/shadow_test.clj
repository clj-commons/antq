(ns antq.dep.shadow-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.shadow :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path "test/resources/dep/test_shadow-cljs.edn")

(def ^:private shadow-dep
  (h/dep-fn {:project :shadow-cljs
             :type :java
             :file file-path}))

(t/deftest discover-files-test
  (with-redefs [const.project-file/shadow-cljs "test_shadow-cljs.edn"]
    (t/is (match? (m/nested-equals [{:project-type :shadow-cljs :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps file-path)]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match?
           (m/nested-equals
            (->> [(shadow-dep {:name "foo/core" :version "1.0.0"})
                  (shadow-dep {:name "bar" :version "2.0.0"})
                  (shadow-dep {:name "baz" :version "3.0.0"})
                  (shadow-dep {:name "with/meta" :version "4.0.0"})
                  (shadow-dep {:name "meta/range-ignore1" :version "6.0.0" :exclude-versions ["7.x"]})
                  (shadow-dep {:name "meta/range-ignore2" :version "7.0.0" :exclude-versions ["8.x" "9.x"]})]
                 (sort-by :name)))
           (sort-by :name deps)))))

(t/deftest load-deps-with-env-tag-test
  (h/with-env {"ENV1" "1.0.0"
               "ENV2" "2.0.0"
               "ENV5" "5.0.0"}
    (let [file "test/resources/dep/test_shadow-cljs-env.edn"
          deps (sut/load-deps file)
          cust {:file file}]
      (t/is (match? (m/seq-of h/dep?) deps))
      (t/is (match?
             (m/nested-equals
              (->> [(shadow-dep cust {:name "foo1" :version "1.0.0"})
                    (shadow-dep cust {:name "foo2" :version "2.0.0"})
                    (shadow-dep cust {:name "foo3" :version "default3"})
                    (shadow-dep cust {:name "foo4" :version "default4"})
                    (shadow-dep cust {:name "foo5" :version "5.0.0"})]
                   (sort-by :name)))
             (sort-by :name deps))))))
