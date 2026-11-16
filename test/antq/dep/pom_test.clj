(ns antq.dep.pom-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.pom :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path
  "test/resources/dep/test_pom.xml")

(defn- dependency
  [m]
  (r/map->Dependency (merge {:project :pom
                             :type :java
                             :file (h/os-path file-path)
                             :repositories {"antq-test" {:url "s3://antq-repo/"}}}
                            m)))

(t/deftest discover-files-test
  (with-redefs [const.project-file/maven "test_pom.xml"]
    (t/is (match? (m/nested-equals [{:project-type :pom :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps "test/resources/dep/test_pom.xml")]
    (t/is (sequential? deps))
    (t/is (every? #(instance? antq.record.Dependency %) deps))
    (t/is (match?
           (m/nested-equals
            [(dependency {:name "bar/bar" :version "2.0.0"})
             (dependency {:name "baz/baz" :version "3.0.0"})
             (dependency {:name "foo/core" :version "1.0.0"})
             (dependency {:name "foo/core" :version "1.1.0"})])
           (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-with-properties-test
  (let [file "test/resources/dep/test_pom_properties.xml"
        deps (sut/load-deps file)
        dependency' (fn [m]
                      (assoc-in (dependency m)
                                [:repositories "central"]
                                {:url "https://repo.maven.apache.org/maven2"}))]
    (t/is (sequential? deps))
    (t/is (match?
           (m/nested-equals
            [(dependency' {:name "org.clojure/clojure" :version "1.4.0" :file (h/os-path file)})
             (dependency' {:name "org.tcrawley/dynapath" :version "1.0.0" :file (h/os-path file)})])
           (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-with-parent-child-pom-test
  (let [file "test/resources/dep/child_pom/child/pom.xml"
        deps (sut/load-deps file)]
    (t/is (match?
           (m/nested-equals
            [(assoc (dependency {:name "org.clojure/clojure" :version "1.5.0" :file (h/os-path file)})
                    :repositories {"central" {:url "https://repo.maven.apache.org/maven2"}})])
           deps))))
