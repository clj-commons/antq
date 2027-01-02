(ns antq.upgrade.clojure-test
  (:require
   [antq.dep.babashka :as dep.bb]
   [antq.dep.clojure :as dep.clj]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.upgrade :as upgrade]
   [antq.upgrade.clojure]
   [antq.util.git :as u.git]
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private dep
  (h/dep-fn {:project :clojure
             :file (io/resource "dep/test_deps.edn")}))

(defn- select-deps
  [name-pred file]
  (->> (slurp file)
       (dep.clj/extract-deps "")
       (filter #(name-pred (:name %)))
       (map #(assoc % :file file))))

(defn- orig-clj-deps
  [dep]
  (->> dep
       :file
       (slurp)
       (dep.clj/extract-deps "")))

(defn- upgraded-clj-deps
  [dep]
  (->> dep
       (upgrade/upgrader)
       (dep.clj/extract-deps "")))

(defn- diff-upgraded-clj-deps
  [dep]
  (h/diff-deps (orig-clj-deps dep) (upgraded-clj-deps dep)))

(t/deftest upgrade-dep-test
  (t/testing "java"
    (let [dummy-java-dep (dep {:type :java
                               :name "foo/core"
                               :latest-version "9.0.0"})
          from-deps (orig-clj-deps dummy-java-dep)
          upgraded (upgrade/upgrader dummy-java-dep)
          upgraded-edn (edn/read-string upgraded)
          to-deps (dep.clj/extract-deps "" upgraded)]
      (t/is (match?
             (m/nested-equals
              #{{:name "foo/core" :version {:- "1.0.0" :+ "9.0.0"}}
                {:name "foo/core" :version {:- "1.1.0" :+ "9.0.0"}}})
             (h/diff-deps from-deps to-deps)))

      (t/testing "deps with same name should all be upgraded"
        (t/is (match?
               (m/nested-equals '{foo/core {:mvn/version "9.0.0"}})
               (get-in upgraded-edn [:aliases :same-name :extra-deps]))))

      (t/testing "excluded deps should not be upgraded"
        (t/is (match?
               (m/nested-equals '{foo/core {:mvn/version "0.0.1"}})
               (get-in upgraded-edn [:aliases :same-name-but-excluded :extra-deps]))))))

  (t/testing "git :sha"
    (t/is (match?
           (m/nested-equals
            #{{:name "sha/sha"
               :version {:- "dummy-sha" :+ "new-sha"}
               :url "https://github.com/example/sha.git"}})
           (diff-upgraded-clj-deps (dep {:type :git-sha
                                         :name "sha/sha"
                                         :latest-version "new-sha"})))))

  (t/testing "git :git/sha"
    (t/is (match?
           (m/nested-equals
            #{{:name "git-sha/git-sha"
               :version {:- "dummy-git-sha" :+ "new-sha"}
               :url "https://github.com/example/git-sha.git"}})
           (diff-upgraded-clj-deps (dep {:type :git-sha
                                         :name "git-sha/git-sha"
                                         :latest-version "new-sha"})))))

  (t/testing "git :tag (short sha)"
    (with-redefs [u.git/tag-sha-by-ls-remote (constantly "9876543210abcdefghijklmnopqrstuvwxyz1234")]
      (t/is (match?
             (m/nested-equals
              #{{:name "tag-short-sha/tag-short-sha"
                 :version {:- "v1.2.3" :+ "v9.9.9"}
                 :url "https://github.com/example/tag-short.git"
                 :sha {:- "123abcd" :+ "9876543"}}})
             (diff-upgraded-clj-deps (dep {:type :git-tag-and-sha
                                           :name "tag-short-sha/tag-short-sha"
                                           :latest-version "v9.9.9"
                                           :extra {:sha "1234567"}}))))))

  (t/testing "git :git/tag (long sha)"
    (with-redefs [u.git/tag-sha-by-ls-remote (constantly "9876543210abcdefghijklmnopqrstuvwxyz1234")]
      (t/is (match?
             (m/nested-equals
              #{{:name "git-tag-long-sha/git-tag-long-sha"
                 :version {:- "v2.3.4" :+ "v9.9.9"}
                 :url "https://github.com/example/git-tag-long.git"
                 :sha {:- "1234567890abcdefghijklmnopqrstuvwxyz1234"
                       :+ "9876543210abcdefghijklmnopqrstuvwxyz1234"}}})
             (diff-upgraded-clj-deps (dep {:type :git-tag-and-sha
                                           :name "git-tag-long-sha/git-tag-long-sha"
                                           :latest-version "v9.9.9"
                                           :extra {:sha "123456789x123456789x123456789x123456789x"}}))))))

  (t/testing "short meta"
    (t/is (match?
           (m/nested-equals #{{:name "short-meta/short-meta" :version {:- "2.5.8" :+ "9.0.0"}}})
           (diff-upgraded-clj-deps (dep {:type :java
                                         :name "short-meta"
                                         :latest-version "9.0.0"})))))

  (t/testing "full meta"
    (t/is (match?
           (m/nested-equals #{{:name "full-meta/full-meta" :version {:- "2.6.9" :+ "9.0.0"}}})
           (diff-upgraded-clj-deps (dep {:type :java
                                         :name "full-meta"
                                         :latest-version "9.0.0"})))))

  (t/testing "namespaced mvn"
    (t/is (match?
           (m/nested-equals #{{:name "namespaced/mvn" :version {:- "1.0.0" :+ "9.0.0"}}})
           (diff-upgraded-clj-deps (dep {:type :java
                                         :name "namespaced/mvn"
                                         :latest-version "9.0.0"})))))

  (t/testing "namespaced git-sha"
    (t/is (match?
           (m/nested-equals
            #{{:name "namespaced/sha"
               :url "https://github.com/example/git-sha.git"
               :version {:- "1234567890abcdefghijklmnopqrstuvwxyz1234"
                         :+ "new-sha"}}})
           (diff-upgraded-clj-deps (dep {:type :git-sha
                                         :name "namespaced/sha"
                                         :latest-version "new-sha"})))))

  (t/testing "namespaced git-tag-and-sha"
    (with-redefs [u.git/tag-sha-by-ls-remote (constantly "9876543210abcdefghijklmnopqrstuvwxyz1234")]
      (t/is (match?
             (m/nested-equals
              #{{:name "namespaced/tag-and-sha"
                 :url "https://github.com/example/tag-short.git"
                 :version {:- "v1.2.3" :+ "v9.9.9"}
                 :sha {:- "123abcd" :+ "9876543"}}})
             (diff-upgraded-clj-deps (dep {:type :git-tag-and-sha
                                           :name "namespaced/tag-and-sha"
                                           :latest-version "v9.9.9"
                                           :extra {:sha "123abcd"}}))))))

  (t/testing "no corresponding value"
    (t/is (empty? (diff-upgraded-clj-deps (dep {:type :java
                                                :name "no-version"
                                                :latest-version "9.9.9"}))))))

(t/deftest upgrade-dep-replace-deps-test
  (t/is (match?
         (m/nested-equals #{{:name "rep/rep" :version {:- "4.0.0" :+ "9.0.0"}}})
         (diff-upgraded-clj-deps (dep {:type :java
                                       :name "rep"
                                       :latest-version "9.0.0"})))))

(t/deftest upgrade-dep-override-deps-test
  (t/is (match?
         (m/nested-equals #{{:name "ovr/ovr" :version {:- "5.0.0" :+ "9.0.0"}}})
         (diff-upgraded-clj-deps (dep {:type :java
                                       :name "ovr"
                                       :latest-version "9.0.0"})))))

(t/deftest upgrade-dep-default-deps-test
  (t/is (match?
         (m/nested-equals #{{:name "dft/dft" :version {:- "6.0.0" :+ "9.0.0"}}})
         (diff-upgraded-clj-deps (dep {:type :java
                                       :name "dft"
                                       :latest-version "9.0.0"})))))

(t/deftest upgrade-dep-namespaced-java-deps-test
  (let [from-deps (->> (io/resource "dep/test_deps_namespaced_map.edn")
                       (select-deps #{"foo/bar"}))
        to-deps (->> (assoc (first from-deps) :latest-version "9.0.0")
                     (upgrade/upgrader)
                     (dep.clj/extract-deps ""))]
    (t/is (match?
           (m/nested-equals #{{:name "foo/bar" :version {:- "1.0.0" :+ "9.0.0"}}})
           (h/diff-deps from-deps to-deps)))))

(t/deftest upgrade-babashka-pod-dep-test
  (t/is (match?
         (m/nested-equals #{{:name "bb/version-pod" :version {:- "1.2.3" :+ "4.5.6"}}})
         (let [pod-dep (dep {:type :babashka-pod
                             :name "bb/version-pod"
                             :file (io/resource "dep/test_bb.edn")
                             :latest-version "4.5.6"})]
           (h/diff-deps (->> pod-dep :file slurp (dep.bb/extract-deps ""))
                        (->> pod-dep upgrade/upgrader (dep.bb/extract-deps "")))))))
