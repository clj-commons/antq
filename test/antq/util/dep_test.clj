(ns antq.util.dep-test
  (:require
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.util.dep :as sut]
   [antq.util.maven :as u.mvn]
   [babashka.fs :as fs]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(t/deftest compare-deps-test
  (t/testing "positive"
    (let [aaa (h/test-dep {:file "aa" :name "bb"})
          bbb (h/test-dep {:file "aa" :name "xx"})
          ccc (h/test-dep {:file "xx" :name "bb"})
          ddd (h/test-dep {:file "xx" :name "xx"})]
      (t/are [expected-fn x y] (expected-fn (sut/compare-deps x y))
        zero? aaa aaa
        neg?  aaa bbb
        neg?  aaa ccc
        neg?  aaa ddd

        pos?  bbb aaa
        zero? bbb bbb
        neg?  bbb ccc
        neg?  bbb ddd

        pos?  ccc aaa
        pos?  ccc bbb
        zero? ccc ccc
        neg?  ccc ddd

        pos?  ddd aaa
        pos?  ddd bbb
        pos?  ddd ccc
        zero? ddd ddd)))

  (t/testing "negative"
    (t/is (zero? (sut/compare-deps {} {})))
    (t/is (zero? (sut/compare-deps nil nil)))))

(t/deftest name-candidates-test
  (t/is (= #{'foo/core}
           (sut/name-candidates "foo/core")))
  (t/is (= #{'foo/foo 'foo}
           (sut/name-candidates "foo/foo")))
  (t/is (= #{}
           (sut/name-candidates ""))))

(t/deftest repository-opts-test
  (t/is (match?
         (m/nested-equals
          {:repositories u.mvn/default-repos
           :snapshots? false})
         (sut/repository-opts (r/map->Dependency {:version "1.0.0"}))))
  (t/is (match?
         (m/nested-equals
          {:repositories (assoc u.mvn/default-repos
                                "foo" {:url "s3://foo"})
           :snapshots? true})
         (sut/repository-opts (r/map->Dependency {:repositories {"foo" {:url "s3p://foo"}}
                                                  :version "1.0.0-SNAPSHOT"}))))
  (t/is (match?
         (m/nested-equals
          {:repositories u.mvn/default-repos
           :snapshots? true})
         (sut/repository-opts (r/map->Dependency {:version "1.0.0-20240101.120000-1"})))))

(t/deftest project-files-test
  (t/is (match? (m/nested-equals [{:project-type :t1 :file (h/os-path "test/resources/dep/gradle_multi_module/gradle/libs.versions.toml")}
                                  {:project-type :t1 :file (h/os-path "test/resources/dep/gradle_multi_module/lib/build.gradle.kts")}
                                  {:project-type :t1 :file (h/os-path "test/resources/dep/gradle_multi_module/settings.gradle.kts")}
                                  {:project-type :t1 :file (h/os-path "test/resources/dep/test_bb.edn")}])
                (sut/project-files {:dirs ["missing-dir1"
                                           "test/resources/dep"
                                           "missing-dir2"
                                           "test/resources/dep"]}
                                   {:project-type :t1
                                    :default-files ["missing1.edn"
                                                    "test_bb.edn"
                                                    "missing2.edn"
                                                    {:root-dir "gradle_multi_module" :file-pat #".*\.(toml|kts)"}
                                                    {:root-dir "missing/dir/here" :file-pat #".*\.(edn|gradle)"}]}))
        "several discovered files")
  (t/is (match? []
                (sut/project-files {:dirs []}
                                   {:project-type :t1 :default-files ["test_bb.edn"]}))
        "no dirs means no discovered files")
  (t/is (match? (m/nested-equals [{:project-type :t1 :file (h/os-path "test/resources/dep/test_bb.edn")}])
                (sut/project-files {:dirs ["test/resources/dep"]}
                                   {:project-type :t1 :default-files ["test_bb.edn"]}))
        "one discovered file")
  (t/is (match? []
                (sut/project-files {:dirs ["test/resources/dep"]}
                                   {:project-type :t1 :default-files ["nope_bb.edn"]}))
        "no matches"))

(t/deftest project-files-only-files-test
  (let [test-dir "target/test/dep-test/project-files-excludes-dirs"
        some-file (str (fs/file test-dir "." "some-file"))]
    (fs/create-dirs (fs/file test-dir "test.edn"))
    (spit some-file "boop")
    (t/is (match? []
                  (sut/project-files {:dirs [test-dir]}
                                     {:project-type :t1 :default-files ["test.edn"]})))
    (t/is (match? [{:project-type :t1 :file some-file}]
                  (sut/project-files {:dirs [test-dir]}
                                     {:project-type :t1 :default-files [{:root-dir "." :file-pat #".*"}]})))))
