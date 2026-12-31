(ns ^:no-doc antq.dep.clojure
  "Clojure CLI"
  (:require
   [antq.constant :as const]
   [antq.constant.project-file :as const.project-file]
   [antq.record :as r]
   [antq.util.dep :as u.dep]
   [antq.util.file :as u.file]
   [babashka.fs :as fs]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.tools.deps.edn :as deps-edn]
   [clojure.tools.deps.extensions.git :as git]
   [clojure.walk :as walk]))

(defn user-deps-repository
  []
  (let [file (deps-edn/user-deps-path)]
    (when (fs/exists? file)
      (-> file fs/slurp edn/read-string :mvn/repos))))

(defn extract-type-and-version
  [deps-key opt]
  (if-not (map? opt)
    {}
    (if (= deps-key :pods)
      (if-let [version (:version opt)]
        {:type :babashka-pod
         :version version}
        {})
      (cond
        (contains? opt :mvn/version)
        {:type :java
         :version (:mvn/version opt)}

        (and (contains? opt :git/url)
             (some #(contains? opt %) [:tag :git/tag])
             (some #(contains? opt %) [:sha :git/sha]))
        {:type :git-tag-and-sha
         :version (:tag opt (:git/tag opt))
         :extra {:url (:git/url opt)
                 :sha (:sha opt (:git/sha opt))}}

        (and (contains? opt :git/url)
             (some #(contains? opt %) [:sha :git/sha]))
        {:type :git-sha
         :version (:sha opt (:git/sha opt))
         :extra {:url (:git/url opt)}}

        :else
        {}))))

(defn- deduce-git-url
  [dep-name opt]
  (if (and (map? opt)
           (some #{:tag :sha :git/tag :git/sha} (keys opt))
           (not (:git/url opt)))
    (if-let [git-dep (git/auto-git-url dep-name)]
      (assoc opt :git/url git-dep)
      opt)
    opt))

(defn- get-relative-path-by-current-working-directory
  [current-working-directory relative-path]
  (let [file (fs/file current-working-directory)
        dir (if (fs/directory? file)
              file
              (fs/parent file))]
    (if dir
      (str (fs/file dir relative-path))
      relative-path)))

(defn- get-local-root-relative-path
  [current-file-path opt]
  (let [local-root (:local/root opt)]
    (if (str/starts-with? local-root "/")
      local-root
      (get-relative-path-by-current-working-directory
       current-file-path local-root))))

(defn- exclude?
  [dep]
  (-> (second dep)
      (meta)
      (get const/deps-exclude-key)
      (true?)))

(defn- exclude-version-range
  [dep]
  (-> (second dep)
      (meta)
      (get const/deps-exclude-key)
      (u.dep/ensure-version-list)))

(defn- unique-file-path
  [file]
  ;; cannot use real-path because file might not exist
  (fs/canonicalize file))

(defn- discover-deps
  "Returns seq of none to many `{:deps-key :dep [dep-name opt]}` for all deps found in deps.edn `edn`"
  [edn {:keys [deps-keys]}]
  (let [all-deps (atom [])]
    (walk/postwalk (fn [form]
                     (when (and (sequential? form)
                                (deps-keys (first form))
                                (map? (second form)))
                       (let [deps-key (first form)
                             deps (->> form
                                       (second)
                                       (seq)
                                       (remove exclude?))]
                         (swap! all-deps into
                                (mapv (fn [dep]
                                        {:deps-key deps-key :dep dep})
                                      deps))))
                     form)
                   edn)
    @all-deps))

(defn- extract-deps-recursively
  [file-path deps-edn-content-str visited-file-set opts]
  (let [edn (edn/read-string deps-edn-content-str)
        cross-project-repositories (user-deps-repository)]
    (->> (discover-deps edn opts)
         (mapcat (fn [{:keys [deps-key dep]}]
                   (let [[dep-name opt] dep
                         opt (deduce-git-url dep-name opt)
                         type-and-version (extract-type-and-version deps-key opt)]
                     (cond
                       (not (map? opt))
                       [nil]

                       (contains? opt :local/root)
                       (let [path (get-local-root-relative-path file-path opt)
                             file (fs/file path const.project-file/clojure-cli)
                             unique-file (unique-file-path file)]
                         ;; avoid infinite loop, load from each file only once
                         (when (= 1 (-> (swap! visited-file-set update unique-file (fnil inc 0))
                                        (get unique-file)))
                           (when (fs/exists? file)
                             (extract-deps-recursively (u.file/data-friendly-path file)
                                                       (fs/slurp file)
                                                       visited-file-set
                                                       ;; local/root always hits deps.edn (never bb.edn)
                                                       (assoc opts :deps-keys const/clojure-deps-keys)))))
                       (and (string? (:version type-and-version))
                            (seq (:version type-and-version)))
                       (-> {:project :clojure
                            :file file-path
                            :name  (if (qualified-symbol? dep-name)
                                     (str dep-name)
                                     (str dep-name "/" dep-name))
                            :repositories (merge cross-project-repositories
                                                 (:mvn/repos edn))
                            :exclude-versions (seq (exclude-version-range dep))}
                           (merge type-and-version)
                           (r/map->Dependency)
                           (vector))

                       :else
                       [nil]))))
         (remove nil?))))

(defn extract-deps*
  [file-path deps-edn-content-str opts]
  (let [visited-files (atom {(unique-file-path file-path) 1})
        deps (extract-deps-recursively file-path
                                       deps-edn-content-str
                                       visited-files
                                       opts)]
    ;; add internal metadata for test verification purposes only
    (with-meta (into [] deps) {:_antq/visited-files @visited-files})))

(defn extract-deps
  [file-path deps-edn-content-str]
  (extract-deps* file-path deps-edn-content-str {:deps-keys const/clojure-deps-keys}))

(defn discover-files
  [options]
  (u.dep/project-files options {:project-type :clojure-cli
                                :default-files [const.project-file/clojure-cli]}))

(defn load-deps
  [file]
  (extract-deps (u.file/data-friendly-path file)
                (fs/slurp file)))
