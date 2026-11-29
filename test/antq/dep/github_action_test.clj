(ns antq.dep.github-action-test
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action :as sut]
   [antq.test-helper :as h]
   [antq.test-report]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private git-tag-dep
  (h/dep-fn {:project :github-action
             :type :github-tag
             :file "test/resources/dep/test_github_action.yml"}))

(def ^:private git-sha-dep
  (h/dep-fn {:project :github-action
             :type :git-sha
             :file "test/resources/dep/test_github_action.yml"}))

(def ^:private git-tag-and-sha-dep
  (h/dep-fn {:project :github-action
             :type :git-tag-and-sha
             :file (h/os-path "test/resources/dep/test_github_action.yml")}))

(t/deftest discover-files-test
  ;; antq's actual github action files are a convenient test set
  (t/is (match? (m/nested-equals
                 [{:project-type :github-action :file (h/os-path "./.github/actions/shared-setup/action.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/coverage.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/dependencies.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/lint.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/publish.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/reviewdog.yml")}
                  {:project-type :github-action :file (h/os-path "./.github/workflows/test.yml")}])
                (sut/discover-files {:dirs ["."]}))))

(t/deftest load-deps-test
  (let [deps (sut/load-deps "test/resources/dep/test_github_action.yml")]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match? (m/nested-equals
                   [(git-sha-dep {:name "git/sha" :version "8be09192b01d78912b03852f5d6141e8c48f4179"
                                  :extra {:url "https://github.com/git/sha.git"
                                          const.gh-action/type-key "uses"}})
                    (git-sha-dep {:name "git/sha-short" :version "8be0919"
                                  :extra {:url "https://github.com/git/sha-short.git"
                                          const.gh-action/type-key "uses"}})
                    (git-tag-and-sha-dep {:name "git/sha-with-version" :version "v1.2.3"
                                          :extra {:url "https://github.com/git/sha-with-version.git"
                                                  :sha "8be09192b01d78912b03852f5d6141e8c48f4179"
                                                  const.gh-action/type-key "uses"}})
                    (git-tag-dep {:name "bar/baz" :version "master"
                                  :extra {const.gh-action/type-key "uses"}})
                    (git-tag-dep {:name "foo/bar" :version "v1.0.0"
                                  :extra {const.gh-action/type-key "uses"}})
                    (git-tag-dep {:name "foo/bar" :version "v2.0.0"
                                  :extra {const.gh-action/type-key "uses"}})])
                  (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-composite-test
  (let [file-path "test/resources/dep/test_github_action_composite.yml"
        deps (sut/load-deps file-path)
        git-tag-dependency #(git-tag-dep (merge {:file (h/os-path file-path)} %))
        git-sha-dependency #(git-sha-dep (merge {:file (h/os-path file-path)} %))]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match? (m/nested-equals
                   [(git-sha-dependency {:name "git/sha" :version "8be09192b01d78912b03852f5d6141e8c48f4179"
                                         :extra {:url "https://github.com/git/sha.git"
                                                 const.gh-action/type-key "uses"}})
                    (git-sha-dependency {:name "git/sha-short" :version "8be0919"
                                         :extra {:url "https://github.com/git/sha-short.git"
                                                 const.gh-action/type-key "uses"}})
                    (git-tag-dependency {:name "bar/baz" :version "master"
                                         :extra {const.gh-action/type-key "uses"}})
                    (git-tag-dependency {:name "foo/bar" :version "v1.0.0"
                                         :extra {const.gh-action/type-key "uses"}})
                    (git-tag-dependency {:name "foo/bar" :version "v2.0.0"
                                         :extra {const.gh-action/type-key "uses"}})])
                  (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-deps-matrix-test
  (let [file-path "test/resources/dep/test_github_action_matrix.yml"
        deps (sut/load-deps file-path)
        git-tag-dependency #(git-tag-dep (merge {:file (h/os-path file-path)} %))]
    (t/is (match? (m/seq-of h/dep?) deps))
    (t/is (match? (m/nested-equals
                   [(git-tag-dependency {:name "DeLaGuardo/setup-graalvm" :version "master" :only-newest-version? nil
                                         :extra {const.gh-action/type-key "uses"}})
                    (git-tag-dependency {:name "graalvm/graalvm-ce-builds" :version "v2.0.0" :only-newest-version? true
                                         :extra {const.gh-action/type-key "DeLaGuardo/setup-graalvm"}})
                    (git-tag-dependency {:name "graalvm/graalvm-ce-builds" :version "v3.0.0" :only-newest-version? true
                                         :extra {const.gh-action/type-key "DeLaGuardo/setup-graalvm"}})])
                  (sort-by (juxt :type :name :version) deps)))))

(t/deftest load-antq-files-test
  ;; preserve previous sanity test that antq deps load fine
  (t/is (match? (set (map h/os-path
                          [".github/workflows/coverage.yml"
                           ".github/workflows/dependencies.yml"
                           ".github/workflows/publish.yml"
                           ".github/workflows/lint.yml"
                           ".github/workflows/reviewdog.yml"
                           ".github/workflows/test.yml"
                           ".github/actions/shared-setup/action.yml"]))
                (->> (sut/discover-files {:dirs ["."]})
                     (mapcat #(sut/load-deps (:file %)))
                     (mapv :file)
                     set))))
