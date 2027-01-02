;; Fail if using Clojure version before 1.11.4
;; (qualifying vars to appease Eastwood linter which will outright fail otherwise)
(clojure.core/let [v clojure.core/*clojure-version*]
  (clojure.core/when (clojure.core/neg? (clojure.core/compare
                                         [(:major v) (:minor v) (:incremental v)]
                                         [1 11 4]))
    (.println ^java.io.PrintWriter clojure.core/*err* "antq requires Clojure 1.11.4 or later.")
    (System/exit 1)))

(ns antq.core
  (:gen-class)
  (:require
   [antq.changelog :as changelog]
   [antq.cli]
   [antq.dep.babashka :as dep.bb]
   [antq.dep.boot :as dep.boot]
   [antq.dep.circle-ci :as dep.circle-ci]
   [antq.dep.clojure :as dep.clj]
   [antq.dep.clojure.tool :as dep.clj.tool]
   [antq.dep.github-action :as dep.gh-action]
   [antq.dep.gradle :as dep.gradle]
   [antq.dep.leiningen :as dep.lein]
   [antq.dep.pom :as dep.pom]
   [antq.dep.shadow :as dep.shadow]
   [antq.dep.transitive :as dep.transitive]
   [antq.diff :as diff]
   [antq.diff.git-sha]
   [antq.diff.github-tag]
   [antq.diff.java]
   [antq.log :as log]
   [antq.record :as r]
   [antq.report :as report]
   [antq.report.edn]
   [antq.report.format]
   [antq.report.json]
   [antq.report.table]
   [antq.upgrade :as upgrade]
   [antq.upgrade.boot]
   [antq.upgrade.circle-ci]
   [antq.upgrade.clojure]
   [antq.upgrade.clojure.tool]
   [antq.upgrade.github-action]
   [antq.upgrade.leiningen]
   [antq.upgrade.pom]
   [antq.upgrade.shadow]
   [antq.util.ansi :as ansi]
   [antq.util.dep :as u.dep]
   [antq.util.exception :as u.ex]
   [antq.util.file :as u.file]
   [antq.util.maven :as u.maven]
   [antq.util.report :as u.report]
   [antq.util.ver :as u.ver]
   [antq.ver :as ver]
   [antq.ver.babashka-pod]
   [antq.ver.circle-ci-orb]
   [antq.ver.git-sha]
   [antq.ver.git-tag-and-sha]
   [antq.ver.github-tag]
   [antq.ver.java]
   [babashka.fs :as fs]
   [clojure.string :as str]
   [version-clj.core :as version])
  (:import
   clojure.lang.ExceptionInfo
   (java.io
    PrintWriter)
   (java.time
    Duration
    Instant)))

(def ^:private disallowed-unverified-deps-map
  {"antq/antq" "com.github.liquidz/antq"
   "seancorfield/depstar" "com.github.seancorfield/depstar"
   "seancorfield/next.jdbc" "com.github.seancorfield/next.jdbc"})

(def ^:private only-newest-version-dep-names
  #{"org.clojure/clojure"})

(defn- parse-artifact
  "Retrieve artifact name and version from artifact string"
  [artifact]
  (zipmap [:name :version]
          (str/split (str artifact) #"@" 2)))

(defn ^:no-doc forced-artifact-version-map
  "Forced artifacts are coming from focus param and contain specific version targeted with @"
  [options]
  (->> (:focus options)
       (map parse-artifact)
       (filter :version)
       (map (juxt :name :version))
       (into {})))

(defn ^:no-doc skip-artifacts?
  [dep options]
  (let [exclude-artifacts (set (:exclude options []))
        focus-artifacts (->> []
                             (:focus options)
                             (map (comp :name parse-artifact))
                             set)]
    (cond
      ;; `focus` is prefer than `exclude`
      (seq focus-artifacts)
      (not (contains? focus-artifacts (:name dep)))

      :else
      (contains? exclude-artifacts (:name dep)))))

(defn ^:no-doc remove-skipping-versions
  [versions dep options]
  (let [dep-name (:name dep)
        skip-vers (->> (:exclude options)
                       (map parse-artifact)
                       (filter #(= dep-name (:name %)))
                       (keep :version)
                       (concat (or (:exclude-versions dep) []))
                       (distinct))]
    (remove (fn [target-version]
              (some #(u.ver/in-range? % target-version) skip-vers))
            versions)))

(defn ^:no-doc using-release-version?
  [dep]
  (contains? #{"RELEASE" "master" "main" "latest"} (:version dep)))

(defn- mark-forced-version
  "If dependency is in focused artifacts, sets `:forced-version` information"
  [dep forced-artifacts]
  (if-let [forced-version (get forced-artifacts (:name dep))]
    (assoc dep :forced-version forced-version)
    dep))

(defn- assoc-versions
  [dep options]
  (let [res (if-let [forced-version (:forced-version dep)]
              (assoc dep :_versions [forced-version])
              (assoc dep :_versions (ver/get-sorted-versions dep options)))]
    (report/run-progress dep options)
    res))

(defn- old-enough?
  "True if `date` is at least `days` days ago; false if `date` is nil."
  [^Instant date days]
  (and date
       (not (.isAfter date (.minus (Instant/now) (Duration/ofDays days))))))

(defn- assoc-release-dates
  "For outdated Maven deps, adds the release dates of the current and latest versions.
  With `:cooldown` (e.g. `7d`), also adds the newest version released at least that long ago and
  its release date (nil if there is none; versions without a release date are treated as too new).
  A SNAPSHOT is never picked, even if a repository reports a date for it: it can be replaced at any time."
  [{:as dep :keys [version latest-version]} vers {:keys [cooldown]}]
  (if (and (= :java (:type dep))
           (string? latest-version)
           (not (ver/latest? dep)))
    (let [repos (:repositories (u.dep/repository-opts dep))
          date #(u.maven/release-date repos (:name dep) %)
          days (u.report/cooldown-days cooldown)
          cooldown? (and (pos-int? days) (not (:forced-version dep)))
          pick (when cooldown?
                 (->> vers
                      (take-while #(pos? (version/version-compare % version)))
                      (remove ver/snapshot?)
                      (some #(when (old-enough? (date %) days) %))))]
      (cond-> (assoc dep
                     :released-at (some-> (date version) str)
                     :latest-released-at (some-> (date latest-version) str))
        cooldown?
        (assoc :cooldown (str days "d")
               :cooldown-version pick
               :cooldown-released-at (some-> pick date str))))
    dep))

(defn- assoc-latest-version
  "Adds `:latest-version`, the newest version not skipped by the options, then the release dates
  and the cooldown version. Pre-releases count only when the current version is a pre-release,
  for the latest version and for the cooldown version alike."
  [dep options]
  (let [vers (cond->> (:_versions dep)
               (not (ver/under-development? (:version dep)))
               (remove ver/under-development?))
        vers (remove-skipping-versions vers dep options)]
    (-> (assoc dep :latest-version (first vers))
        (assoc-release-dates vers options))))

(defn- dissoc-no-longer-used-keys
  [dep]
  (dissoc dep :_versions))

(defn- distinct-deps
  [deps]
  (->> deps
       (map #(select-keys % [:type :name :version :repositories :extra :forced-version]))
       (map #(if (ver/snapshot? (:version %))
               %
               (dissoc % :version)))
       distinct))

(defn- complete-versions-by
  [dep deps-with-vers]
  (if-let [dep-with-vers (some #(and (= (:type dep) (:type %))
                                     (= (:name dep) (:name %))
                                     %)
                               deps-with-vers)]
    (assoc dep :_versions (:_versions dep-with-vers))
    dep))

(defn- validate-cooldown!
  "Throws for a `:cooldown` that isn't like `7d`. The CLI checks it earlier; this covers
  `antq.api` and the Lein plugin."
  [{:keys [cooldown]}]
  (when (and (some? cooldown)
             (not (u.report/cooldown-days cooldown)))
    (throw (ex-info (u.report/invalid-cooldown-message ":cooldown" (pr-str cooldown))
                    {:cooldown cooldown}))))

(defn ^:no-doc outdated-deps
  [deps options]
  (validate-cooldown! options)
  (let [forced-artifacts (forced-artifact-version-map options)
        org-deps (cond->> deps
                   (:transitive options)
                   (concat (dep.transitive/resolve-transitive-deps deps))

                   :always
                   (remove #(or (skip-artifacts? % options)
                                (using-release-version? %)))
                   (seq forced-artifacts)
                   (mapv #(mark-forced-version % forced-artifacts)))
        uniq-deps (distinct-deps org-deps)
        _ (report/init-progress uniq-deps options)
        uniq-deps-with-vers (doall (pmap #(assoc-versions % options) uniq-deps))
        _ (report/deinit-progress uniq-deps options)
        assoc-latest-version* #(assoc-latest-version % options)
        version-checked-deps (->> org-deps
                                  (pmap (comp dissoc-no-longer-used-keys
                                              assoc-latest-version*
                                              #(complete-versions-by % uniq-deps-with-vers))))
        parent-dep-names (->> version-checked-deps
                              (remove ver/latest?)
                              (keep :parent)
                              (set))]
    (->> version-checked-deps
         (remove #(and (not (:forced-version %))
                       (ver/latest? %)
                       (not (contains? parent-dep-names (:name %))))))))

(defn ^:no-doc assoc-changes-url
  [{:as version-checked-dep :keys [version latest-version]}]
  (if-let [url (try
                 (when (and version latest-version
                            (not (u.ex/ex-timeout? latest-version))
                            (not= version latest-version))
                   (or (changelog/get-changelog-url version-checked-dep)
                       (diff/get-diff-url version-checked-dep)))
                 (catch ExceptionInfo ex
                   (when-not (u.ex/ex-timeout? ex)
                     (throw ex))))]
    (assoc version-checked-dep :changes-url url)
    version-checked-dep))

(defn ^:no-doc unverified-deps
  [deps]
  (keep #(when-let [verified-name (and (= :java (:type %))
                                       (get disallowed-unverified-deps-map (:name %)))]
           (assoc %
                  :version (:name %)
                  :latest-version nil
                  :latest-name verified-name))
        deps))

(defn- system-exit
  [n]
  (System/exit n))

(defn- up-to-date?
  "True for a dep in the `outdated-deps` result that has nothing to upgrade: held by the cooldown
  (no version old enough), or at its latest version and only listed as the parent of an outdated
  dep (`--transitive`)."
  [dep]
  (or (and (:cooldown dep)
           (nil? (:cooldown-version dep)))
      (and (not (:forced-version dep))
           (ver/latest? dep))))

(defn ^:no-doc exit-code
  "Returns the exit code for the result of `antq`: 1 if a dep can be upgraded, else 0.
  Used by the CLI and the Leiningen plugin, so both report the same."
  [outdated-deps]
  (if (every? up-to-date? outdated-deps) 0 1))

(defn ^:no-doc exit
  [outdated-deps]
  (system-exit (exit-code outdated-deps)))

(defn- discover-files
  [{:keys [skip check-gradle check-clojure-tools] :as options}]
  (let [skip (set skip)]
    (reduce (fn [acc [project-type discover-fn]]
              (cond
                ;; `gradle` is a special case because it requires `check-gradle` and we want to
                ;; log discovered projects unless gradle has been explicitly skipped
                (and (= :gradle project-type) (not (:gradle skip)))
                (let [items (discover-fn options)]
                  (if check-gradle
                    (apply conj acc items)
                    (do (doseq [i items]
                          (log/warn (format (str "Skipping Gradle project discovered via %s, use:\n"
                                                 " --check-gradle to check it\n"
                                                 " --skip=gradle to suppress this message")
                                            (:file i))))
                        acc)))

                ;; `clojure-tool` is a special case because it requires `check-clojure-tools`
                (or (project-type skip)
                    (and (= :clojure-tool project-type) (not check-clojure-tools)))
                acc

                :else
                (apply conj acc (discover-fn options))))
            []
            [[:boot dep.boot/discover-files]
             [:circle-ci dep.circle-ci/discover-files]
             [:clojure-cli dep.clj/discover-files]
             [:github-action dep.gh-action/discover-files]
             [:pom dep.pom/discover-files]
             [:shadow-cljs dep.shadow/discover-files]
             [:leiningen dep.lein/discover-files]
             [:babashka dep.bb/discover-files]
             [:gradle dep.gradle/discover-files]
             [:clojure-tool dep.clj.tool/discover-files]])))

(defn- index-by-unique-file
  [files desc]
  (->> files
       (mapv #(assoc % :unique-file (fs/real-path (:file %))))
       (group-by :unique-file)
       (reduce-kv (fn [m k v]
                    (when (> (count v) 1)
                      ;; sanity check, this should not be the case, but throw now if it is
                      (throw (ex-info
                              (format "Unexpected: Duplicates for project file %s: %s"
                                      desc
                                      (->> v
                                           (sort-by (juxt :file :project-type))
                                           (mapv #(format "%s=%s" (-> % :project-type name) (:file %)))
                                           (str/join ", ")))
                              {})))
                    (assoc m k (-> v first (dissoc :unique-file))))
                  (sorted-map))))

(defn- add-user-files
  [{user-files :files} discovered-files]
  (let [discovered-files (index-by-unique-file discovered-files "discovered")
        user-files (index-by-unique-file user-files "specified")]
    (->> user-files
         (reduce (fn [acc [user-unique-file {user-project-type :project-type user-file :file :as user-entry}]]
                   (if-let [{discovered-project-type :project-type discovered-file :file}
                            (get discovered-files user-unique-file)]
                     (if (= discovered-project-type user-project-type)
                       (do
                         (log/warn (format "user specified file %s=%s already auto-discovered"
                                           (name user-project-type) user-file))
                         acc)
                       (do
                         (log/warn (format "user specified %s=%s overrides auto-discovered %s=%s"
                                           (name user-project-type) user-file
                                           (name discovered-project-type) discovered-file))
                         (assoc acc user-unique-file user-entry)))
                     (assoc acc user-unique-file user-entry)))
                 discovered-files)
         vals
         (sort-by :file))))

(defn ^:no-doc fetch-deps
  [options]
  (->> (discover-files options)
       (add-user-files options)
       (reduce (fn [acc {:keys [project-type file]}]
                 (let [deps (case project-type
                              :boot (dep.boot/load-deps file)
                              :circle-ci (dep.circle-ci/load-deps file)
                              :clojure-cli (dep.clj/load-deps file)
                              :github-action (dep.gh-action/load-deps file)
                              :pom (dep.pom/load-deps file)
                              :shadow-cljs (dep.shadow/load-deps file)
                              :leiningen (dep.lein/load-deps file)
                              :babashka (dep.bb/load-deps file)
                              :gradle (dep.gradle/load-deps file)
                              :clojure-tool (dep.clj.tool/load-deps file))]
                   (into acc deps)))
               [])
       (distinct)
       (into [])))

(defn ^:no-doc mark-only-newest-version-flag
  [deps]
  (map #(cond-> %
          (contains? only-newest-version-dep-names (:name %))
          (assoc :only-newest-version? true))
       deps))

(defn- unmark-only-newest-version-flag
  [deps]
  (map #(dissoc % :only-newest-version?)
       deps))

(defn ^:no-doc unify-deps-having-only-newest-version-flag
  "Keep only the newest version in the same file if `:only-newest-version?` flag is marked."
  [deps]
  (let [other-deps (remove :only-newest-version? deps)]
    (->> deps
         (filter :only-newest-version?)
         (group-by :file)
         (map (fn [[_ deps]]
                (->> deps
                     (sort (fn [a b] (version/version-compare (:version b) (:version a))))
                     first)))
         (concat other-deps))))

(defn ^:no-doc antq
  [options deps]
  (let [deps (->> deps
                  (mark-only-newest-version-flag)
                  (unify-deps-having-only-newest-version-flag))]
    (cond->> (outdated-deps deps options)
      (and (not (:no-diff options))
           (not (:no-changes options)))
      (map assoc-changes-url)

      :always
      (concat (unverified-deps deps))

      :always
      (unmark-only-newest-version-flag))))

(defn ^:no-doc main*
  [{:keys [opts warnings errors info]}]
  (binding [log/*verbose* (boolean (:verbose opts))
            ansi/*no-color* (boolean (:no-color opts))]
    (doseq [w warnings]
      ;; a bit weird to log/info but log/warning only shows if verbose is enabled
      (log/warn (:msg w)))
    (cond
      (seq errors)
      (do (doseq [e errors]
            (log/error (:msg e)))
          (.println ^PrintWriter *err* (str "\n" info)) ; usage tip
          (system-exit 1))

      ;; usage help or version
      info
      (do
        (println info)
        (system-exit 0))

      :else
      (do
        (u.maven/initialize-proxy-setting!)
        (let [opts (cond-> opts
                     ;; cli allows dupe :dirs for historical compatibility, we dedupe here and expand home
                     :always (update :dirs #(mapv u.file/tilde->home %))
                     :always (update :dirs u.file/distinct-files)
                     ;; cli has already erred on dupes for :files, we just need to expand home
                     :always (update :files #(mapv (fn [f] (update f :file u.file/tilde->home)) %))
                     ;; Force "format" reporter when :error-format is specified
                     (some? (:error-format opts)) (assoc :reporter "format"))
              deps (fetch-deps opts)]
          (if-not (seq deps)
            (do (log/error "No dependencies found to analyze")
                (system-exit 1))
            (let [outdated (antq opts deps)]
              (report/reporter outdated opts)
              (cond-> outdated
                (:upgrade opts)
                (-> (upgrade/upgrade! opts)
                    ;; get non-upgraded deps
                    (get false))
                :always
                (exit)))))))))

(defn latest
  "Entrypoint for finding latest version of a library via -X cli usage.

  See [docs](/doc/latest-version-of-a-specific-library.adoc)."
  [arg-map]
  (let [dep-name (case (:type arg-map)
                   :java (let [[group-id artifact-id] (str/split (str (:name arg-map "")) #"/" 2)]
                           (str group-id "/" (or artifact-id group-id)))
                   (str (:name arg-map)))
        dep-type (:type arg-map :java)]
    (-> (r/map->Dependency
         {:type dep-type
          :name dep-name})
        (ver/get-sorted-versions {})
        (first)
        (println))))

(defn -main
  "Entrypoint for clojure -M cli usage.

  See [docs](/README.adoc#usage-clojure-cli)."
  [& args]
  (if (antq.cli/completions-args? args)
    (antq.cli/completions args)
    (let [opts-res (antq.cli/parse-args args)]
      (main* opts-res))))
