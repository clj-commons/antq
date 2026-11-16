(ns antq.dep.shadow-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.shadow :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(defn- dependency
  [m]
  (r/map->Dependency (merge {:project :shadow-cljs
                             :type :java}
                            m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/shadow-cljs "test_shadow-cljs.edn"]
    (t/is (match? (m/nested-equals [{:project-type :shadow-cljs :file (h/os-path "test/resources/dep/test_shadow-cljs.edn")}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [file "test/resources/dep/test_shadow-cljs.edn"
        deps (sut/load-deps file)]
    (t/is (sequential? deps))
    (t/is (every? #(instance? antq.record.Dependency %) deps))
    (t/is (match?
           (m/nested-equals
            (->> [(dependency {:name "foo/core" :version "1.0.0" :file (h/os-path file)})
                  (dependency {:name "bar" :version "2.0.0" :file (h/os-path file)})
                  (dependency {:name "baz" :version "3.0.0" :file (h/os-path file)})
                  (dependency {:name "with/meta" :version "4.0.0" :file (h/os-path file)})
                  (dependency {:name "meta/range-ignore1" :version "6.0.0" :exclude-versions ["7.x"] :file (h/os-path file)})
                  (dependency {:name "meta/range-ignore2" :version "7.0.0" :exclude-versions ["8.x" "9.x"] :file (h/os-path file)})]
                 (sort-by :name)))
           (sort-by :name deps)))))

(t/deftest load-deps-with-env-tag-test
  (h/with-env {"ENV1" "1.0.0"
               "ENV2" "2.0.0"
               "ENV5" "5.0.0"}
    (let [file "test/resources/dep/test_shadow-cljs-env.edn"
          deps (sut/load-deps file)]
      (t/is (sequential? deps))
      (t/is (every? #(instance? antq.record.Dependency %) deps))
      (t/is (match?
             (m/nested-equals
              (->> [(dependency {:name "foo1" :version "1.0.0" :file (h/os-path file)})
                    (dependency {:name "foo2" :version "2.0.0" :file (h/os-path file)})
                    (dependency {:name "foo3" :version "default3" :file (h/os-path file)})
                    (dependency {:name "foo4" :version "default4" :file (h/os-path file)})
                    (dependency {:name "foo5" :version "5.0.0" :file (h/os-path file)})]
                   (sort-by :name)))
             (sort-by :name deps))))))
