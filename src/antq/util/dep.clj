(ns ^:no-doc antq.util.dep
  (:require
   [antq.constant :as const]
   [antq.log :as log]
   [antq.util.async :as u.async]
   [antq.util.file :as u.file]
   [antq.util.function :as u.fn]
   [antq.util.maven :as u.mvn]
   [antq.util.url :as u.url]
   [babashka.fs :as fs]
   [clojure.string :as str]
   [clojure.tools.deps :as deps]
   [clojure.tools.deps.extensions :as ext])
  (:import
   java.io.File))

(defn compare-deps
  [x y]
  (if (and (string? (:file x))
           (string? (:file y)))
    (let [prj (.compareTo ^String (:file x) ^String (:file y))]
      (if (zero? prj)
        (.compareTo ^String (:name x) ^String (:name y))
        prj))
    0))

(defn name-candidates
  [^String dep-name]
  (let [[group-id artifact-id] (str/split dep-name #"/" 2)
        candidates (cond-> #{}
                     (seq dep-name) (conj (symbol dep-name)))]
    (cond-> candidates
      (= group-id artifact-id) (conj (symbol group-id)))))

(defn repository-opts
  [dep]
  {:repositories (-> u.mvn/default-repos
                     (merge (:repositories dep))
                     (u.mvn/normalize-repos))
   :snapshots? (u.mvn/snapshot? (:version dep))})

(defmulti normalize-version-by-name
  (fn [dep] (:name dep)))

(defmethod normalize-version-by-name :default
  [dep]
  dep)

(defn- pom-file*
  "Returns the POM of dep in the local repository, or nil when it cannot be
  read. Reading a Maven coordinate's dependencies caches its POM there, which
  is the only route tools.deps offers to the POM itself."
  ^File
  [dep]
  (let [lib (symbol (:name dep))
        version (:version dep)
        coord {:mvn/version version}
        config {:mvn/repos (:repositories (repository-opts dep))}
        {:keys [base path]} (deps/lib-location lib coord config)
        artifact-id (first (str/split (name lib) #"\$"))
        file (fs/file base path (str artifact-id "-" version ".pom"))]
    (when-not (fs/exists? file)
      (try
        (ext/coord-deps lib coord :mvn config)
        (catch Exception ex
          (log/debug (str "Failed to read the POM of " lib " " version ": "
                          (->> ex (iterate ex-cause) (take-while some?) last ex-message))))))
    (when (fs/exists? file)
      file)))

(def ^:private pom-file-with-timeout
  (u.async/fn-with-timeout
   pom-file*
   const/pom-timeout-msec))

(defn- get-scm-url*
  [dep]
  (try
    (let [{:keys [url scm-url]} (some-> (pom-file-with-timeout dep) (u.mvn/read-pom))]
      (some-> (or scm-url url)
              (u.url/ensure-https)
              (u.url/ensure-git-https-url)))
    ;; Skip showing the diff URL when the POM cannot be read
    (catch Exception _ nil)))

(def get-scm-url (u.fn/memoize get-scm-url* #(-> % first :name)))

(defn ensure-version-list
  [x]
  (cond
    (string? x)
    [x]

    (and (sequential? x)
         (every? string? x))
    x

    :else
    []))

(defn- matching-files
  [d search-files]
  (reduce (fn [acc n]
            (let [{:keys [file-pat root-dir] :as f} n]
              (if file-pat
                (let [dir (fs/file d root-dir)]
                  (if (fs/directory? dir)
                    (into acc (->> (file-seq dir)
                                   (filterv (fn [f]
                                              (and (re-matches file-pat (fs/file-name f))
                                                   (fs/regular-file? f))))))
                    acc))
                (let [f (fs/file d f)]
                  (if (and (fs/exists? f) (fs/regular-file? f))
                    (conj acc f)
                    acc)))))
          []
          search-files))

(defn project-files
  "Returns vector of map of `:project-type` `:file` for files found
   in `_opts` `dirs` for `_project-spec` `:project-type` with `:default-files`.

  `default-files` is a vector that supports mixed entries:
   - string - literal file match
   - map of `:root-dir` `:file-pat` for more complex matches, `:file-pat` is a regular
   expression that matches filenames under `:root-dir` tree"
  [{:keys [dirs] :as _opts}
   {:keys [project-type default-files] :as _project-spec}]
  (->> (reduce (fn [acc d]
                 (apply conj acc (matching-files d default-files)))
               []
               dirs)
       u.file/distinct-files
       (mapv (fn [f] {:project-type project-type :file (str f)}))
       (sort-by :file)))
