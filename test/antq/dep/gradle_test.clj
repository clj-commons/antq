(ns antq.dep.gradle-test
  (:require
   [antq.dep.gradle :as sut]
   [antq.record :as r]
   [antq.test-helper :as h]
   [antq.test-report]
   [antq.util.os :as os]
   [babashka.fs :as fs]
   [clojure.string :as str]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(def ^:private expected-repos
  {"MavenRepo" {:url "https://repo.maven.apache.org/maven2/"}
   "clojars" {:url "https://repo.clojars.org"}})

(defn- java-dependency
  [m]
  (r/map->Dependency (merge {:project :gradle
                             :type :java
                             :file :overridden-in-tests
                             :repositories expected-repos}
                            m)))

(defn ^:private defined-deps
  [m]
  (mapv #(merge % m)
        [(java-dependency {:name "org.ajoberstar/jovial" :version "0.3.0"})
         (java-dependency {:name "org.clojure/tools.namespace" :version "1.0.0"})
         (java-dependency {:name "org.clojure/clojure" :version "1.10.0"})]))

(defn- tdir
  [test-name]
  (str (fs/file "target/test/gradle" test-name)))

(t/deftest ^:gradle discover-files-test
  ;; unlike other tests, our gradle test resources have natural filenames, so no need for redefs
  (t/is (match? (m/nested-equals [{:project-type :gradle :file (h/os-path "test/resources/dep/build.gradle")}])
                (sut/discover-files {:dirs ["test/resources/dep"]})))
  (t/is (match? (m/nested-equals [{:project-type :gradle :file (h/os-path "test/resources/dep/gradle_multi_module/settings.gradle.kts")}])
                (sut/discover-files {:dirs ["test/resources/dep/gradle_multi_module"]})))
  (t/is (match? (m/nested-equals [{:project-type :gradle :file (h/os-path "test/resources/dep/build.gradle")}
                                  {:project-type :gradle :file (h/os-path "test/resources/dep/gradle_multi_module/settings.gradle.kts")}])
                (sut/discover-files {:dirs ["test/resources/dep"
                                            "test/resources/dep/gradle_multi_module"]}))))


(t/deftest ^:gradle load-deps-test
  (let [test-dir (tdir "load-deps-test")
        file (str (fs/path test-dir "build.gradle"))
        _ (h/setup-deps-scenario test-dir [["build.gradle"]])
        deps (sut/load-deps file)
        defined-deps (set (defined-deps {:file (h/os-path file)}))
        actual-deps (set deps)]
    (t/is (match? (m/equals defined-deps) actual-deps))))

(t/deftest ^:gradle load-deps-without-repository-task-test
  (let [test-dir (tdir "load-deps-without-repository-task-test")
        file (str (fs/path test-dir "no_repo_gradle" "build.gradle"))
        _ (h/setup-deps-scenario test-dir [["no_repo_gradle"]])
        deps (sut/load-deps file)
        actual-deps (set deps)]
    (t/testing "the repositories are found without the antq_list_repositories task"
      (t/is (every? #(contains? actual-deps %) (defined-deps {:file (h/os-path file)}))))
    (t/testing "the dependency that the clojurephant plugin declares is listed too"
      (t/is (contains? actual-deps (java-dependency {:name "nrepl/nrepl" :version "0.9.0" :file (h/os-path file)}))))))

;; The fixture's comments say which dependencies are listed and which are not
(t/deftest ^:gradle load-deps-multi-module-test
  (let [test-dir (tdir "load-deps-multi-module-test")
        _ (h/setup-deps-scenario test-dir [["gradle_multi_module"]])
        root-dir (str (fs/path test-dir "gradle_multi_module"))
        p #(str (apply fs/path root-dir %&))
        settings-file (p "settings.gradle.kts")
        clojars {"clojars" {:url "https://repo.clojars.org"}}
        dep (fn [file dep-name version]
              (r/map->Dependency {:project :gradle
                                  :type :java
                                  :file (h/os-path file)
                                  :name dep-name
                                  :version version
                                  :repositories clojars}))
        app-repos (assoc clojars "app-repo" {:url "https://example.com/maven/"})
        app-deps [(assoc (dep (p "app" "build.gradle") "org.clojure/tools.namespace" "1.0.0") :repositories app-repos)
                  (assoc (dep (p "app" "build.gradle") "org.clojure/data.json" "2.4.0") :repositories app-repos)]]
    (t/testing "all projects of the build, each dependency with its own project's file and repositories"
      (t/is (match? (m/nested-equals
                     (set (concat [(dep (p "lib" "build.gradle.kts") "org.clojure/clojure" "1.10.0")
                                   (dep (p "lib" "build.gradle.kts") "com.fasterxml.jackson/jackson-bom" "2.12.0")
                                   (dep (p "groovy-lib" "build.gradle") "org.apache.groovy/groovy" "4.0.0")
                                   (dep (p "scala-lib" "build.gradle") "org.scala-lang/scala3-library_3" "3.3.0")]
                                  app-deps)))
                    (set (sut/load-deps settings-file)))))
    (t/testing "a subproject"
      (t/is (match? (m/nested-equals
                     (set (map #(assoc % :file (p "app" "build.gradle")) app-deps)))
                    (set (sut/load-deps (p "app" "build.gradle"))))))))

(t/deftest ^:gradle find-gradle-wrapper-test
  (let [test-dir (tdir "find-gradle-wrapper-test")
        _ (h/setup-deps-scenario test-dir [["gradle_wrapper"]])
        wrapper-path? #(and % (str/ends-with? % (str (h/os-path "/gradle_wrapper/gradlew")
                                                     (when (os/windows?) ".bat"))))]
    (t/testing "the wrapper in the project directory"
      (t/is (wrapper-path? (sut/find-gradle-wrapper (fs/path test-dir "gradle_wrapper")))))
    (t/testing "the wrapper in the root project of a subproject"
      (t/is (wrapper-path? (sut/find-gradle-wrapper (fs/path test-dir "gradle_wrapper" "sub")))))
    (t/testing "no wrapper"
      (t/is (nil? (sut/find-gradle-wrapper test-dir))))))

(t/deftest ^:gradle load-deps-with-gradle-wrapper-test
  (let [test-dir (tdir "extract-deps-with-gradle-wrapper-test")]
    (h/setup-deps-scenario test-dir [["gradle_wrapper"]])
    (with-redefs [sut/gradle-command "__non-existing-command__"]
      (doseq [path ["build.gradle"
                    "sub/build.gradle"]]
        (let [file (str (fs/path test-dir "gradle_wrapper" path))]
          (t/is (match?
                 (m/nested-equals
                  [(r/map->Dependency {:project :gradle
                                       :type :java
                                       :file (h/os-path file)
                                       :name "org.example/from-wrapper"
                                       :version "1.0.0"
                                       :repositories {"wrapper-repo" {:url "https://example.com/maven/"}}})])
                 (sut/load-deps file))
                (str "path: " path)))))))

(when-not (os/windows?)
  ;; .bat files, I think, are always executable, so skip for Windows
  (t/deftest ^:gradle non-executable-gradle-wrapper-test
    ;; git does not reliably keep a file non-executable, so the project is created here
    (let [test-dir (tdir "non-executable-gradle-wrapper-test")]
      (h/setup-deps-scenario test-dir [["gradle_wrapper"]])
      (fs/set-posix-file-permissions (fs/file test-dir "gradle_wrapper" "gradlew") "rw-rw-rw-")
      (t/is (thrown-with-msg? clojure.lang.ExceptionInfo #"Gradle wrapper is not executable"
              (sut/find-gradle-wrapper (fs/path test-dir "gradle_wrapper")))))))

(t/deftest ^:gradle extract-deps-gradle-failure-test
  (let [test-dir (tdir "load-deps-gradle-failure-test")
        _ (h/setup-deps-scenario test-dir [["gradle_failure"]])
        file (str (fs/path test-dir "gradle_failure" "build.gradle"))
        ex (try
             (sut/load-deps file)
             nil
             (catch clojure.lang.ExceptionInfo ex ex))]
    (t/is (some? ex))
    (t/testing "the message includes Gradle's output"
      (t/is (str/includes? (ex-message ex) (str "Failed to read " (h/os-path file)
                                                ": Gradle task antqDependencies failed with exit code 1")))
      (t/is (str/includes? (ex-message ex) "FAILURE: Build failed with an exception.")))
    (t/is (= {:exit 1 :file file} (ex-data ex)))))

(t/deftest ^:gradle load-deps-gradle-output-test
  (let [test-dir (tdir "load-deps-gradle-output-test")
        _ (h/setup-deps-scenario test-dir [["gradle_output"]])
        build-gradle (str (fs/path test-dir "gradle_output" "build.gradle"))
        dep (fn [file dep-name version repos]
              (r/map->Dependency {:project :gradle
                                  :type :java
                                  :file (h/os-path file)
                                  :name dep-name
                                  :version version
                                  :repositories repos}))]
    (t/testing "lines that the build prints itself are ignored, a dependency declared twice is listed once"
      (t/is (match?
             (m/nested-equals
              [(dep build-gradle "org.example/root" "1.0.0"
                    {"settings-repo" {:url "https://settings.example.com/maven/"}
                     "root-repo" {:url "https://example.com/maven;jsessionid=1"}})
               ;; a project's own repository replaces a settings repository with the same name
               (dep (str (fs/path test-dir "gradle_output" "tools" "cli" "build.gradle")) "org.example/cli" "2.0.0"
                    {"settings-repo" {:url "https://override.example.com/maven/"}})])
             (sut/load-deps (fs/path test-dir "gradle_output" "build.gradle")))))))

(t/deftest ^:gradle load-deps-without-init-script-output-test
  (t/testing "no dependencies are reported when the init script did not work"
    (let [test-dir (tdir "extract-deps-without-init-script-output-test")
          _ (h/setup-deps-scenario test-dir [["gradle_no_output"]])
          file (str (fs/path test-dir "gradle_no_output" "build.gradle"))
          ex (try
               (sut/load-deps (fs/path test-dir "gradle_no_output" "build.gradle"))
               nil
               (catch clojure.lang.ExceptionInfo ex ex))]
      (t/is (some? ex))
      (t/is (str/includes? (ex-message ex)
                           (str "Failed to read " (h/os-path file)
                                ": Gradle did not print the output of antq's init script"))))))

(t/deftest ^:gradle init-script-file-deleted-test
  (let [test-dir (tdir "init-script-file-deleted-test")
        _ (h/setup-deps-scenario test-dir [["gradle_wrapper"]])
        init-script-files #(->> (fs/list-dir (fs/temp-dir))
                                (filter (fn [f]
                                          (re-matches #"antq-init.*\.gradle" (fs/file-name f))))
                                (set))
        before (init-script-files)]
    (sut/load-deps (fs/path test-dir  "gradle_wrapper" "build.gradle"))
    (t/is (thrown? clojure.lang.ExceptionInfo
            (sut/load-deps (fs/path test-dir "build.gradle"))))
    (t/testing "the temporary init script is deleted, also when Gradle fails"
      (t/is (match? before (init-script-files))))))

(t/deftest ^:gradle load-deps-command-error-test
  (with-redefs [sut/gradle-command "__non-existing-command__"]
    (t/is (thrown-with-msg? clojure.lang.ExceptionInfo #"Failed to read build\.gradle"
            (sut/load-deps "build.gradle")))))
