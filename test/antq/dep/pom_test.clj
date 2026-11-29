(ns antq.dep.pom-test
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.pom :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private file-path "test/resources/dep/test_pom.xml")

(def ^:private pom-dep
  (h/dep-fn {:project :pom
             :type :java
             :file file-path}))

(t/deftest discover-files-test
  (with-redefs [const.project-file/maven "test_pom.xml"]
    (t/is (match? (m/nested-equals [{:project-type :pom :file (h/os-path file-path)}])
                  (sut/discover-files {:dirs ["test/resources/dep"]})))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps "test/resources/dep/test_pom.xml")
        cust {:repositories {"antq-test" {:url "s3://antq-repo/"}}}]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match?
           (m/nested-equals
            [(pom-dep cust {:name "bar/bar" :version "2.0.0"})
             (pom-dep cust {:name "baz/baz" :version "3.0.0"})
             (pom-dep cust {:name "foo/core" :version "1.0.0"})
             (pom-dep cust {:name "foo/core" :version "1.1.0"})])
           (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-with-properties-test
  (let [file "test/resources/dep/test_pom_properties.xml"
        deps (sut/load-deps file)
        cust {:file file
              :repositories {"central" {:url "https://repo.maven.apache.org/maven2"}
                             "antq-test" {:url "s3://antq-repo/"}}}]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match?
           (m/nested-equals
            [(pom-dep cust {:name "org.clojure/clojure" :version "1.4.0"})
             (pom-dep cust {:name "org.tcrawley/dynapath" :version "1.0.0"})])
           (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-with-parent-child-pom-test
  (let [file "test/resources/dep/child_pom/child/pom.xml"
        deps (sut/load-deps file)
        cust {:file file
              :repositories {"central" {:url "https://repo.maven.apache.org/maven2"}}}]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match?
           (m/nested-equals
            [(pom-dep cust {:name "org.clojure/clojure" :version "1.5.0" :file file})])
           deps))))
