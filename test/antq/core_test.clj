(ns antq.core-test
  (:require
   [antq.changelog :as changelog]
   [antq.core :as sut]
   [antq.dep.clojure.tool :as dep.clj.tool]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.upgrade :as upgrade]
   [antq.util.dep :as u.dep]
   [antq.util.exception :as u.ex]
   [antq.util.file :as u.file]
   [antq.util.git :as u.git]
   [antq.util.maven :as u.maven]
   [antq.util.os :as os]
   [antq.ver :as ver]
   [babashka.fs :as fs]
   [clojure.string :as str]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test])
  (:import
   (java.time
    Duration
    Instant)))

(defmethod ver/get-sorted-versions :test
  [_ _]
  ["3.0.0" "2.0.0" "1.0.0"])

(t/deftest skip-artifacts?-test
  (t/testing "default"
    (t/are [expected in] (= expected (sut/skip-artifacts? (r/map->Dependency {:name in})
                                                          {}))
      false "org.clojure/clojure"
      false "org.clojure/foo"
      false "foo/clojure"
      false "foo"
      false "foo/bar"))

  (t/testing "custom: exclude"
    (t/are [expected in] (= expected (sut/skip-artifacts? (r/map->Dependency {:name in})
                                                          {:exclude ["org.clojure/clojure" "org.clojure/foo" "foo"]}))
      true "org.clojure/clojure"
      true "org.clojure/foo"
      false "foo/clojure"
      true "foo"
      false "foo/bar"))

  (t/testing "custom: focus"
    (t/are [expected in] (= expected (sut/skip-artifacts? (r/map->Dependency {:name in})
                                                          {:focus ["org.clojure/clojure" "foo"]}))
      false "org.clojure/clojure"
      true "org.clojure/foo"
      true "foo/clojure"
      false "foo"
      true "foo/bar"))

  (t/testing "focus works with specified version `@`"
    (t/are [expected in] (= expected (sut/skip-artifacts? (r/map->Dependency {:name in})
                                                          {:focus ["org.clojure/clojure" "foo@2.0.0"]}))
      false "org.clojure/clojure"
      true "org.clojure/foo"
      true "foo/clojure"
      false "foo"
      true "foo/bar"))
  (t/testing "`focus` should be preferred over `exclude`"
    (t/is (false? (sut/skip-artifacts? (r/map->Dependency {:name "org.clojure/clojure"})
                                       {:exclude ["org.clojure/clojure"]
                                        :focus ["org.clojure/clojure"]})))))

(t/deftest remove-skipping-versions-test
  (let [dep (r/map->Dependency {:name "foo"})]
    (t/testing "there are no target to remove"
      (t/is (match? ["1" "2" "3"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {})))
      (t/is (match? ["1" "2" "3"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["foo@4"]}))))

    (t/testing "only dep's name is matched"
      (t/is (match? ["1" "2" "3"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["foo"]}))))

    (t/testing "only version number is matched"
      (t/is (match? ["1" "2" "3"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["bar@2"]}))))

    (t/testing "dep's name and version number are matched"
      (t/is (match? ["1" "3"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["foo@2"]})))
      (t/is (match? ["1"]
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["foo@2"
                                                                               "foo@3"]})))
      (t/is (match? []
                    (sut/remove-skipping-versions ["1" "2" "3"] dep {:exclude ["foo@1"
                                                                               "foo@2"
                                                                               "foo@3"]}))))

    (t/testing "version range"
      (let [vers ["1.0.0" "1.0.1" "1.1.0" "1.1.1" "1.2.0" "2.0.0"]]
        (t/is (match? ["2.0.0"]
                      (sut/remove-skipping-versions vers dep {:exclude ["foo@1.x"]})))
        (t/is (match? ["1.1.0" "1.1.1" "1.2.0" "2.0.0"]
                      (sut/remove-skipping-versions vers dep {:exclude ["foo@1.0.x"]})))
        (t/is (match? ["1.0.0" "1.0.1" "1.1.0" "1.1.1"]
                      (sut/remove-skipping-versions vers dep {:exclude ["foo@1.2.x"
                                                                        "foo@2.x"]})))
        (t/is (match? ["1.0.0" "1.0.1" "1.1.0" "1.1.1" "1.2.0"]
                      (sut/remove-skipping-versions vers dep {:exclude ["foo@2.x"]})))
        (t/is (match? ["1.0.0" "1.0.1" "1.1.0" "1.1.1" "1.2.0" "2.0.0"]
                      (sut/remove-skipping-versions vers dep {:exclude ["foo@9.x"]})))))))

(t/deftest using-release-version?-test
  (t/are [expected in] (= expected (sut/using-release-version?
                                    (r/map->Dependency {:version in})))
    true "RELEASE"
    true "master"
    true "main"
    true "latest"
    false "1.0.0"
    false ""))

(defn- test-dep
  [m]
  (r/map->Dependency (merge {:type :test} m)))

(t/deftest outdated-deps-test
  (let [deps [(test-dep {:name "alice" :version "1.0.0"})
              (test-dep {:name "bob" :version "2.0.0"})
              (test-dep {:name "charlie" :version "3.0.0"})]]

    (t/is (match?
           (m/nested-equals
            [(test-dep {:name "alice" :version "1.0.0" :latest-version "3.0.0"})
             (test-dep {:name "bob" :version "2.0.0" :latest-version "3.0.0"})])
           (sut/outdated-deps deps {})))

    (t/testing "alice@3.0.0 should be excluded"
      (t/is (match?
             (m/nested-equals
              [(test-dep {:name "alice" :version "1.0.0" :latest-version "2.0.0"})
               (test-dep {:name "bob" :version "2.0.0" :latest-version "3.0.0"})])
             (sut/outdated-deps deps {:exclude ["alice@3.0.0"]}))))
    (t/testing "alice is focused so only this dep should be kept"
      (t/is (match?
             (m/nested-equals
              [(test-dep {:name "alice" :version "1.0.0" :latest-version "3.0.0"})])
             (sut/outdated-deps deps {:focus ["alice"]}))))
    (t/testing "focus containing specific version, should force it (0.5.0) even when newer exists (3.0.0)"
      (t/is (match?
             (m/nested-equals
              [(test-dep {:name "alice" :version "1.0.0" :latest-version "0.5.0" :forced-version "0.5.0"})])
             (sut/outdated-deps deps {:focus ["alice@0.5.0"]}))))))

(defn- days-ago
  [n]
  (.minus (Instant/now) (Duration/ofMinutes (long (* n 24 60)))))

(t/deftest outdated-deps-cooldown-test
  (let [dates {"4.0.0" (days-ago 1) "3.0.0" (days-ago 5) "2.0.0" (days-ago 30) "1.0.0" (days-ago 100)}
        looked-up (atom [])
        dep (r/map->Dependency {:type :java :name "foo/bar" :version "1.0.0"})
        outdated (fn [options & {:keys [deps dates versions]
                                 :or {deps [dep] dates dates versions ["4.0.0" "3.0.0" "2.0.0" "1.0.0"]}}]
                   (reset! looked-up [])
                   (with-redefs [ver/get-sorted-versions (fn [d _] (if (map? versions) (versions (:name d)) versions))
                                 u.maven/release-date (fn [_ _ v] (swap! looked-up conj v) (get dates v))]
                     (sut/outdated-deps deps options)))]

    (t/testing "release dates are added without cooldown"
      (t/is (match?
             [{:latest-version "4.0.0"
               :released-at (str (dates "1.0.0"))
               :latest-released-at (str (dates "4.0.0"))
               :cooldown m/absent
               :cooldown-version m/absent
               :cooldown-released-at m/absent}]
             (outdated {})))
      (t/is (match? [{:cooldown m/absent}] (outdated {:cooldown "0d"}))))

    (t/testing "an invalid cooldown throws"
      (t/are [cooldown] (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid value for option :cooldown: .* e\.g\. 7d"
                          (outdated {:cooldown cooldown}))
        "7" 7 "7days" ""))

    (t/testing "the newest version outside the cooldown is picked"
      (t/is (match? [{:latest-version "4.0.0" :cooldown "7d" :cooldown-version "2.0.0"
                      :cooldown-released-at (str (dates "2.0.0"))}]
                    (outdated {:cooldown "7d"})))
      (t/is (match? [{:cooldown-version "3.0.0"}] (outdated {:cooldown "3d"})))
      (t/testing "and older versions are not looked up"
        (t/is (not-any? #{"2.0.0"} @looked-up))))

    (t/testing "all newer versions are inside the cooldown; the current version is not picked"
      (t/is (match? [{:latest-version "4.0.0" :cooldown-version nil :cooldown-released-at nil}]
                    (outdated {:cooldown "50d"}))))

    (t/testing "a version released exactly cooldown days ago passes"
      (t/is (match? [{:cooldown-version "4.0.0"}]
                    (outdated {:cooldown "7d"} :dates (assoc dates "4.0.0" (days-ago 7)))))
      (t/is (match? [{:cooldown-version "3.0.0"}]
                    (outdated {:cooldown "7d"} :dates (assoc dates
                                                             "4.0.0" (.plusSeconds ^Instant (days-ago 7) 60)
                                                             "3.0.0" (days-ago 8))))))

    (t/testing "a version without release date counts as too new"
      (t/is (match? [{:cooldown-version "2.0.0" :latest-released-at nil}]
                    (outdated {:cooldown "3d"} :dates (dissoc dates "4.0.0" "3.0.0")))))

    (t/testing "excluded versions are not picked"
      (t/is (match? [{:cooldown-version nil}] (outdated {:cooldown "7d" :exclude ["foo/bar@2.0.0"]}))))

    (t/testing "pre-releases are picked only for a pre-release, like the latest version"
      (let [versions ["3.0.0-alpha1" "2.0.0" "2.0.0-rc1" "1.1.0" "1.0.0"]
            dates {"3.0.0-alpha1" (days-ago 1) "2.0.0" (days-ago 2) "2.0.0-rc1" (days-ago 20) "1.1.0" (days-ago 40)}]
        (t/is (match? [{:latest-version "2.0.0" :cooldown-version "1.1.0"}]
                      (outdated {:cooldown "7d"} :versions versions :dates dates)))
        (t/is (match? [{:latest-version "3.0.0-alpha1" :cooldown-version "2.0.0-rc1"}]
                      (outdated {:cooldown "7d"} :versions versions :dates dates
                                :deps [(assoc dep :version "2.0.0-beta1")])))))

    (t/testing "a SNAPSHOT is never picked, even with a release date"
      (let [versions ["3.0.0-SNAPSHOT" "2.1.0" "2.0.0-SNAPSHOT"]
            dates {"3.0.0-SNAPSHOT" (days-ago 20) "2.1.0" (days-ago 30)}]
        (t/are [current] (match? [{:latest-version "3.0.0-SNAPSHOT" :cooldown-version "2.1.0"}]
                                 (outdated {:cooldown "7d"} :versions versions :dates dates
                                           :deps [(assoc dep :version current)]))
          "2.0.0-SNAPSHOT"
          "2.0.0-20240101.120000-1")
        (t/is (match? [{:cooldown-version nil}]
                      (outdated {:cooldown "7d"} :versions versions :dates (dissoc dates "2.1.0")
                                :deps [(assoc dep :version "2.0.0-SNAPSHOT")])))))

    (t/testing "a timed-out version lookup gets no dates"
      (t/is (match? [{:latest-version u.ex/ex-timeout? :released-at m/absent :cooldown m/absent}]
                    (outdated {:cooldown "7d"} :versions [(u.ex/ex-timeout "test")])))
      (t/is (empty? @looked-up)))

    (t/testing "dates come from the dep's own repositories"
      (let [repos (atom nil)]
        (with-redefs [ver/get-sorted-versions (constantly ["2.0.0" "1.0.0"])
                      u.maven/release-date (fn [r _ _] (reset! repos r) nil)]
          (sut/outdated-deps [(assoc dep :repositories {"private" {:url "https://repo.example.com"}})] {}))
        (t/is (match? {"private" {:url "https://repo.example.com"} "central" map?} @repos))))

    (t/testing "a version forced with --focus ignores the cooldown"
      (t/is (match? [{:latest-version "4.0.0" :cooldown m/absent}]
                    (outdated {:cooldown "7d" :focus ["foo/bar@4.0.0"]}))))

    (t/testing "up-to-date deps are not looked up"
      (t/is (empty? (outdated {:cooldown "7d"} :deps [(assoc dep :version "4.0.0")])))
      (t/is (empty? @looked-up)))

    (t/testing "non-Maven deps get no dates and no cooldown"
      (t/is (match? [{:released-at m/absent :cooldown m/absent}]
                    (outdated {:cooldown "7d"} :deps [(assoc dep :type :test)])))
      (t/is (empty? @looked-up)))

    (t/testing "--transitive: a held dep listed with its parent gives exit code 0"
      (let [deps [(assoc dep :name "foo/parent")
                  (assoc dep :name "foo/child" :parent "foo/parent")]
            versions {"foo/parent" ["1.0.0"] "foo/child" ["4.0.0" "1.0.0"]}
            exit-code #(with-redefs [sut/system-exit identity] (sut/exit %))]
        (t/is (match? [{:name "foo/parent"} {:name "foo/child" :cooldown-version nil}]
                      (outdated {:cooldown "7d"} :deps deps :versions versions)))
        (t/is (= 0 (exit-code (outdated {:cooldown "7d"} :deps deps :versions versions))))
        (t/is (= 1 (exit-code (outdated {} :deps deps :versions versions))))))))

(t/deftest exit-test
  (let [held {:latest-version "2" :cooldown "7d" :cooldown-version nil}
        picked {:latest-version "2" :cooldown "7d" :cooldown-version "2"}
        exit-code #(with-redefs [sut/system-exit identity] (sut/exit %))]
    (t/is (= 0 (exit-code [])))
    (t/is (= 0 (exit-code [held held])))
    (t/is (= 1 (exit-code [held picked])))
    (t/is (= 1 (exit-code [{:latest-version "2"}])))
    (t/testing "a version forced with --focus counts even when it is not newer"
      (t/is (= 1 (exit-code [{:type :java :version "2" :latest-version "1" :forced-version "1"}]))))
    (t/testing "failed version lookup"
      (t/is (= 1 (exit-code [{:latest-version nil}]))))))

(defmethod upgrade/upgrader ::cooldown
  [dep]
  (:latest-version dep))

(t/deftest main*-cooldown-test
  (let [test-dir (fs/file "target" "test" "core-test" "main-cooldown")
        _ (fs/create-dirs test-dir)
        dep-file (str (fs/file test-dir "dummy-dep"))
        dep (r/map->Dependency {:type :java :project ::cooldown :file dep-file :version "1.0.0"})
        deps [(assoc dep :name "main/picked") (assoc dep :name "main/held")]
        versions {"main/picked" ["3.0.0" "2.0.0" "1.0.0"] "main/held" ["3.0.0" "1.0.0"]}
        dates {"3.0.0" (days-ago 1) "2.0.0" (days-ago 30)}
        run (fn [opts]
              (spit dep-file "")
              (with-redefs [u.maven/initialize-proxy-setting! (constantly nil)
                            sut/fetch-deps (constantly deps)
                            ver/get-sorted-versions (fn [d _] (versions (:name d)))
                            u.maven/release-date (fn [_ _ v] (get dates v))
                            sut/system-exit identity]
                (assoc (h/with-log-capture
                        (:ret ; exit code
                         ;; swallow stdout/stderr
                         (h/with-output-captured
                          (sut/main* {:opts (assoc opts :no-changes true :reporter "edn")}))))
                       :file-after (slurp dep-file))))]
    (t/testing "report only: the picked dep is outdated"
      (t/is (match? {:ret 1
                     :file-after ""
                     :logged []}
                    (run {:cooldown "7d"}))))
    (t/testing "upgrade writes the cooldown version; a held dep gives exit code 0"
      (t/is (match? {:ret 0
                     :file-after "2.0.0"
                     :logged [{:level :info :msg "Skipped main/picked 3.0.0 (1d old, cooldown 7d)"}
                              {:level :info :msg "Skipped main/held 3.0.0 (1d old, cooldown 7d)"}
                              {:level :info :msg (str "Upgraded main/picked '1.0.0' to '2.0.0' in " dep-file ".")}]}
                    (run {:cooldown "7d" :upgrade true :force true}))))
    (t/testing "without cooldown both deps go to the latest version"
      (t/is (match? {:ret 0
                     :file-after "3.0.0"
                     :logged [{:level :info :msg (str "Upgraded main/picked '1.0.0' to '3.0.0' in " dep-file ".")}
                              {:level :info :msg (str "Upgraded main/held '1.0.0' to '3.0.0' in " dep-file ".")}]}
                    (run {:upgrade true :force true}))))))

(defmethod ver/get-sorted-versions :test-pre-release
  [dep _]
  (get {"flow" ["4.0.0-pre5" "4.0.0-pre1" "3.0.0" "2.0.0"]
        "spock" ["2.4-M7-groovy-5.0" "2.4-M7-groovy-4.0" "2.3-groovy-4.0" "2.2-groovy-4.0"]}
       (:name dep)))

(t/deftest outdated-deps-pre-release-test
  (let [dep #(r/map->Dependency {:type :test-pre-release :name %1 :version %2})
        outdated #(sut/outdated-deps [(dep %1 %2)] {})]
    (t/testing "a pre-release is not suggested for a release"
      (t/is (match? [] (outdated "flow" "3.0.0")))
      (t/is (match?
             (m/nested-equals [(assoc (dep "flow" "2.0.0") :latest-version "3.0.0")])
             (outdated "flow" "2.0.0")))
      (t/is (match? [] (outdated "spock" "2.3-groovy-4.0")))
      (t/is (match?
             (m/nested-equals [(assoc (dep "spock" "2.2-groovy-4.0") :latest-version "2.3-groovy-4.0")])
             (outdated "spock" "2.2-groovy-4.0"))))

    (t/testing "a newer pre-release is suggested for a pre-release"
      (t/is (match?
             (m/nested-equals [(assoc (dep "flow" "4.0.0-pre1") :latest-version "4.0.0-pre5")])
             (outdated "flow" "4.0.0-pre1"))))))

(t/deftest assoc-changes-url-test
  (let [dummy-dep {:type :java :name "foo/bar" :version "1" :latest-version "2"}]
    (t/testing "changelog"
      (with-redefs [u.dep/get-scm-url (constantly "https://github.com/foo/bar")
                    u.git/tags-by-ls-remote (constantly ["v1" "v2"])
                    changelog/get-root-file-names (constantly ["CHANGELOG.md"])]
        (t/is (match?
               (m/nested-equals (assoc dummy-dep :changes-url "https://github.com/foo/bar/blob/v2/CHANGELOG.md"))
               (sut/assoc-changes-url dummy-dep)))

        (t/is (match?
               (m/nested-equals (assoc dummy-dep :type :test))
               (sut/assoc-changes-url (assoc dummy-dep :type :test))))))

    (t/testing "diff"
      (with-redefs [u.dep/get-scm-url (constantly "https://github.com/foo/bar")
                    u.git/tags-by-ls-remote (constantly ["v1" "v2"])
                    changelog/get-root-file-names (constantly [])]
        (t/is (match?
               (m/nested-equals (assoc dummy-dep :changes-url "https://github.com/foo/bar/compare/v1...v2"))
               (sut/assoc-changes-url dummy-dep)))

        (t/is (match?
               (m/nested-equals (assoc dummy-dep :type :test))
               (sut/assoc-changes-url (assoc dummy-dep :type :test)))))))

  (t/testing "timed out to fetch diffs"
    (let [dummy-dep {:type :java :name "foo/bar" :version "1" :latest-version "2"}]
      (with-redefs [u.dep/get-scm-url (fn [& _] (throw (u.ex/ex-timeout "test")))]
        (t/is (match?
               (m/nested-equals dummy-dep)
               (sut/assoc-changes-url dummy-dep))))))

  (t/testing "timed out dependencies"
    (let [timed-out-dep {:type :java
                         :name "foo/bar"
                         :version "1"
                         :latest-version (u.ex/ex-timeout "test")}]
      (with-redefs [u.dep/get-scm-url (fn [& _] (throw (Exception. "must not be called")))]
        (t/is (match?
               (m/nested-equals  timed-out-dep)
               (sut/assoc-changes-url timed-out-dep)))))))

(t/deftest unverified-deps-test
  (let [dummy-deps [{:type :java :name "antq/antq"}
                    {:type :java :name "seancorfield/next.jdbc"}
                    {:type :java :name "dummy/dummy"}
                    {:type :UNKNOWN :name "antq/antq"}]]
    (t/is (match?
           (m/nested-equals
            [{:type :java
              :name "antq/antq"
              :version "antq/antq"
              :latest-version nil
              :latest-name "com.github.liquidz/antq"}
             {:type :java
              :name "seancorfield/next.jdbc"
              :version "seancorfield/next.jdbc"
              :latest-version nil
              :latest-name "com.github.seancorfield/next.jdbc"}])
           (sut/unverified-deps dummy-deps)))))

(defn- dep-files
  [project-dir deps]
  (->> deps
       (mapv :file)
       distinct
       (mapv #(if (fs/absolute? %)
                %
                (fs/relativize project-dir %)))
       (mapv str)
       (mapv h/os-path)
       set))

(defn- setup-deps-scenario
  [target-project-dir]
  (h/setup-deps-scenario
   target-project-dir
   [["build.gradle"]
    ["test_bb.edn"            "bb.edn"]
    ["test_build.boot"        "build.boot"]
    ["test_circle_ci.yml"     ".circleci/config.yml"]
    ["test_deps.edn"          "deps.edn"]
    ["test_github_action.yml" ".github/workflows/test.yml"]
    ["test_pom.xml"           "pom.xml"]
    ["test_project_clj"       "project.clj"]
    ["test_shadow-cljs.edn"   "shadow-cljs.edn"]]))

(t/deftest fetch-deps-test
  (let [project-dir "target/test/fetch-deps-test"
        all-files (setup-deps-scenario project-dir)
        dep-files #(dep-files project-dir %)
        skip-gradle-log [{:level :warn :msg #"Skipping Gradle"}]]

    (t/testing "antq project deps"
      (t/is (match? (m/embeds ["bb.edn"
                               "deps.edn"
                               (if (os/windows?)
                                 #".github\\workflows\\.*"
                                 #".github/workflows/.*")])
                    (->> (sut/fetch-deps {:dirs ["."]})
                         (mapv :file)
                         distinct))))

    (t/testing "files"
      (t/is (match? {:ret []
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:files []})))
            "none")
      (t/is (match? {:ret (m/via dep-files #{"deps.edn"})
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:files [{:project-type :clojure-cli
                                               :file (str (fs/file project-dir "deps.edn"))}]})))
            "one")
      (t/is (match? {:ret (m/via dep-files #{"deps.edn" "pom.xml"})
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:files [{:project-type :clojure-cli
                                               :file (str (fs/file project-dir "deps.edn"))}
                                              {:project-type :pom
                                               :file (str (fs/file project-dir "pom.xml"))}]})))
            "multiple")
      (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                     :logged [{:level :warn,
                               :msg (format "user specified file clojure-cli=%s already auto-discovered"
                                            (fs/file project-dir "deps.edn"))}]}
                    (h/with-log-capture
                     (sut/fetch-deps {:dirs [project-dir]
                                      :skip #{:gradle}
                                      :files [{:project-type :clojure-cli
                                               :file (str (fs/file project-dir "deps.edn"))}]})))
            "file overlaps with discovered file of same project type")
      (t/is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"Unexpected: Duplicates for project file specified: clojure-cli=./target/test/fetch-deps-test/deps.edn, babashka=target/test/fetch-deps-test/deps.edn, clojure-cli=target/test/fetch-deps-test/deps.edn"
              ;; these should have been rejected at CLI interface
              (sut/fetch-deps {:files [{:project-type :clojure-cli :file "target/test/fetch-deps-test/deps.edn"}
                                       {:project-type :clojure-cli :file "./target/test/fetch-deps-test/deps.edn"}
                                       {:project-type :babashka :file "target/test/fetch-deps-test/deps.edn"}]}))
            "throws on dupe specified files"))

    (t/testing "skip"
      (doseq [[skips expected-excluded-files]
              [[#{}               ["build.gradle"]]
               [#{:boot}          ["build.gradle" "build.boot"]]
               [#{:clojure-cli}   ["build.gradle" "deps.edn"]]
               [#{:github-action} ["build.gradle" (h/os-path ".github/workflows/test.yml")]]
               [#{:pom}           ["build.gradle" "pom.xml"]]
               [#{:shadow-cljs}   ["build.gradle" "shadow-cljs.edn"]]
               [#{:leiningen}     ["build.gradle" "project.clj"]]
               [#{:babashka}      ["build.gradle" "bb.edn"]]]]
        (t/testing (str "skip " skips)
          (t/is (match? {:ret (m/via dep-files (apply disj all-files expected-excluded-files))
                         :logged skip-gradle-log}
                        (h/with-log-capture
                         (sut/fetch-deps {:dirs [project-dir]
                                          :skip skips})))))))))

(t/deftest fetch-deps-clojure-tools-test
  (let [project-dir "target/test/fetch-deps-clojure-tools"
        all-files (setup-deps-scenario project-dir)
        dep-files #(dep-files project-dir %)
        empty-dir (fs/file project-dir "empty-dir")]
    (fs/create-dirs empty-dir)
    (t/testing "tools don't exist"
      (let [tools-dir (fs/file (fs/absolutize empty-dir))]
        (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                       :logged []}
                      (with-redefs [dep.clj.tool/tools-dir (constantly tools-dir)]
                        (h/with-log-capture
                         (sut/fetch-deps {:dirs [project-dir]
                                          :skip #{:gradle}
                                          :check-clojure-tools true})))))))
    (t/testing "tool exists"
      (let [tools-dir (fs/file (fs/absolutize "test/resources/dep/clojure-cli-tool"))
            tool-file (str (fs/file tools-dir "dummy.edn"))]
        (t/is (match? {:ret (m/via dep-files (-> all-files
                                                 (disj "build.gradle")
                                                 (conj tool-file)))
                       :logged []}
                      (h/with-log-capture
                       (with-redefs [dep.clj.tool/tools-dir (constantly tools-dir)]
                         (sut/fetch-deps {:dirs [project-dir]
                                          :skip #{:gradle}
                                          :check-clojure-tools true})))))
        (t/testing "no dirs"
          (t/is (match? {:ret (m/via dep-files (set [tool-file]))
                         :logged []}
                        (h/with-log-capture
                         (with-redefs [dep.clj.tool/tools-dir (constantly tools-dir)]
                           (sut/fetch-deps {:check-clojure-tools true}))))))))))

(t/deftest ^:gradle fetch-deps-gradle-test
  ;; gradle does not run on the entire broader set of of supported antq JDKs, hence this tagged
  ;; isolated test to allow for explicit inclusion and exclusion
  (let [project-dir "target/test/fetch-deps-gradle-test"
        all-files (setup-deps-scenario project-dir)
        dep-files #(dep-files project-dir %)]
    (t/testing "hint is logged when not checking gradle"
      (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                     :logged [{:level :warn
                               :msg (str "Skipping Gradle project discovered via "
                                         (h/os-path (fs/file project-dir "build.gradle"))
                                         ", use:\n"
                                         " --check-gradle to check it\n"
                                         " --skip=gradle to suppress this message")}]}
                    (h/with-log-capture
                     (sut/fetch-deps {:dirs [project-dir]})))))
    (t/testing "hint is suppressed with --skip=gradle"
      (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:dirs [project-dir]
                                      :skip #{:gradle}})))))
    (t/testing "--skip=gradle takes precedence over --check-gradle"
      (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:dirs [project-dir]
                                      :skip #{:gradle}
                                      :check-gradle true})))))
    (t/testing "check all"
      (t/is (match? {:ret (m/via dep-files all-files)
                     :logged []}
                    (h/with-log-capture
                     (sut/fetch-deps {:dirs [project-dir]
                                      :check-gradle true})))))
    (t/testing "hint is not presented if no gradle project detected"
      ;; NB: altering test scenario
      (fs/delete (fs/path project-dir "build.gradle"))
      (t/testing "check all"
        (t/is (match? {:ret (m/via dep-files (disj all-files "build.gradle"))
                       :logged []}
                      (h/with-log-capture
                       (sut/fetch-deps {:dirs [project-dir]}))))))))

(t/deftest dupe-deps-deduped-test
  (let [project-dir "target/test/dupe-deps-deduped-test"
        bb-edn (str (fs/file project-dir "bb.edn"))
        deps-edn (str (fs/file project-dir "deps.edn"))
        dep (h/dep-fn {:project :clojure :type :java})]
    (fs/delete-tree project-dir)
    (fs/create-dirs project-dir)
    (binding [*print-namespace-maps* false]
      (spit bb-edn (pr-str {:deps {'foo/bar {:mvn/version "0.0.1"}
                                   ;; because we also load local/root this will pick up deps.edn
                                   'foo/baz {:local/root "."}}}))
      ;; and deps.edn will also be loaded independent of the bb.edn local/root reference
      (spit deps-edn (pr-str {:deps {'foo/boop {:mvn/version "1.2.3"}}})))
    (t/is (match? (m/nested-equals
                   [(dep {:name "foo/bar" :version "0.0.1" :file bb-edn})
                    (dep {:name "foo/boop" :version "1.2.3" :file deps-edn})])
                  (sut/fetch-deps {:dirs [project-dir]})))))

(t/deftest no-deps-found-test
  (let [test-dir "target/test/no-deps-found-test"]
    (fs/delete-tree test-dir)
    (fs/create-dirs (fs/path test-dir "dir-empty"))
    (fs/create-dirs (fs/path test-dir "no-deps"))
    (fs/spit (fs/path test-dir "no-deps" "deps.edn") "{}")
    (doseq [test ["dir-empty"
                  "no-deps"]]
      (t/testing test
        (let [exit (atom nil)]
          (t/is (match? {:logged [{:level :error :msg #"No dependencies found"}]}
                        (h/with-log-capture
                         (with-redefs [sut/system-exit (fn [x] (reset! exit x))]
                           (sut/main* {:opts {:dirs [(str (fs/path test-dir test))]}})))))
          (t/is (= 1 @exit)))))))

(t/deftest directory-expansion-&-dedupe-test
  (let [test-dir "target/test/directory-expansion-dedupe-test"
        fetch-deps-opts (atom [])]
    (fs/delete-tree test-dir)
    (fs/create-dirs (fs/path test-dir "dira" "dirb" "dirc"))
    (fs/create-dirs (fs/path test-dir "fake-home" "dirfa" "dirfb" "dirfc"))
    (with-redefs [u.file/home (constantly (fs/file test-dir "fake-home"))
                  sut/system-exit (fn [_x])
                  sut/fetch-deps (fn [opts]
                                   (swap! fetch-deps-opts conj opts)
                                   [])]
      (t/is (match?
             {:logged [{:level :error :msg #"No dependencies found"}]}
             (h/with-log-capture
              (sut/main* {:opts {:dirs ["~"
                                        "~/"
                                        "~/dirfa"
                                        "~/dirfa/dirfb/../dirfb/./dirfc/../.."
                                        (str (fs/path test-dir "dira" "dirb"))
                                        (str (fs/absolutize (fs/path test-dir "dira" "dirb")))
                                        (str (fs/path test-dir "./dira/./dirb/dirc/.."))]}}))))
      (t/is (match? [{:dirs [(m/via h/os-path (str (fs/path test-dir "fake-home")))
                             (m/via h/os-path (str (fs/path test-dir "fake-home" "dirfa")))
                             (m/via h/os-path (str (fs/path test-dir "dira" "dirb")))]}]
                    @fetch-deps-opts)))))

(t/deftest mark-only-newest-version-flag-test
  (let [deps [(r/map->Dependency {:name "org.clojure/clojure" :version "1"})
              (r/map->Dependency {:name "org.clojure/clojure" :version "2"})
              (r/map->Dependency {:name "dummy" :version "3"})]
        res (sut/mark-only-newest-version-flag deps)]
    (t/is (= 3 (count res)))
    (t/is (match?
           (m/nested-equals
            #{(r/map->Dependency {:name "org.clojure/clojure" :version "1" :only-newest-version? true})
              (r/map->Dependency {:name "org.clojure/clojure" :version "2" :only-newest-version? true})
              (r/map->Dependency {:name "dummy" :version "3" :only-newest-version? nil})})
           (set res)))))

(t/deftest unify-deps-having-only-newest-version-flag-test
  (let [deps [(r/map->Dependency {:name "foo" :version "1.8.0" :file "deps.edn" :only-newest-version? true})
              (r/map->Dependency {:name "foo" :version "1.9.0" :file "deps.edn" :only-newest-version? true})
              (r/map->Dependency {:name "foo" :version "1.10.2" :file "deps.edn" :only-newest-version? true})

              (r/map->Dependency {:name "foo" :version "1.8.0" :file "project.clj" :only-newest-version? true})
              (r/map->Dependency {:name "foo" :version "1.9.0" :file "project.clj" :only-newest-version? true})

              (r/map->Dependency {:name "bar" :version "1.8.0" :file "project.clj" :only-newest-version? false})
              (r/map->Dependency {:name "bar" :version "1.9.0" :file "project.clj" :only-newest-version? false})]
        res (sut/unify-deps-having-only-newest-version-flag deps)]
    (t/is (= 4 (count res)))
    (t/is (match?
           (m/nested-equals
            #{(r/map->Dependency {:name "foo" :version "1.10.2" :file "deps.edn" :only-newest-version? true})
              (r/map->Dependency {:name "foo" :version "1.9.0" :file "project.clj" :only-newest-version? true})
              (r/map->Dependency {:name "bar" :version "1.8.0" :file "project.clj" :only-newest-version? false})
              (r/map->Dependency {:name "bar" :version "1.9.0" :file "project.clj" :only-newest-version? false})})
           (set res)))))

(t/deftest latest-test
  (t/is (= "3.0.0"
           (str/trim
            (with-out-str
              (sut/latest {:type :test :name 'foo/bar}))))))

(t/deftest forced-artifacts-test
  (t/testing "default"
    (t/is (= {} (sut/forced-artifact-version-map {:focus ["foo"]})))
    (t/is (match?
           (m/equals {"foo" "2.0.0"})
           (sut/forced-artifact-version-map {:focus ["foo@2.0.0"]})))
    (t/is (match?
           (m/equals {"foo" "2.0.0"
                      "foo/zbar2" "2"})
           (sut/forced-artifact-version-map {:focus ["foo@2.0.0" "foo" "foo/bar" "foo/zbar2@2"]})))))
