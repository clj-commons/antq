(ns antq.dep.clojure.tool-test
  (:require
   [antq.dep.clojure.tool :as sut]
   [antq.record :as r]
   [antq.test-report]
   [babashka.fs :as fs]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private test-dir
  (fs/file "test" "resources" "dep" "clojure-cli-tool"))

(def ^:private file-path
  (str (fs/file test-dir "dummy.edn")))

(defn- git-tag-dependency
  [m]
  (r/map->Dependency (merge {:project :clojure-tool
                             :type :git-tag-and-sha
                             :file file-path}
                            m)))

(t/deftest discover-files-test
  (with-redefs [sut/tools-dir (fn [] test-dir)]
    (t/is (match? (m/nested-equals [{:project-type :clojure-tool :file file-path}])
                  (sut/discover-files {})))))

(t/deftest load-deps-test
  (t/is (match?
         (m/nested-equals
          [(git-tag-dependency {:name "com.github.liquidz/antq"
                                :version "1.5.1"
                                :extra {:url "https://github.com/clj-commons/antq.git"
                                        :sha "bc28de64fb36b395da4267e8d7916d1a9e167bcd"}})])
         (sut/load-deps file-path))))

(t/deftest extract-deps-local-root-test
  (let [content (pr-str '{:lib foo/bar
                          :coord {:local/root "/path/to/local"}})]
    (t/is (match? [] (sut/extract-deps file-path content)))))
