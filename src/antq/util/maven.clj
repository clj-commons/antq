(ns ^:no-doc antq.util.maven
  (:require
   [antq.constant :as const]
   [antq.impl.antq-meta :as antq-meta]
   [antq.log :as log]
   [antq.util.bb :refer [if-bb]]
   [antq.util.file :as u.file]
   [antq.util.function :as u.fn]
   [antq.util.leiningen :as u.lein]
   [antq.util.ver :as u.ver]
   [antq.util.xml :as u.xml]
   [babashka.http-client :as http]
   [clojure.data.xml :as xml]
   [clojure.java.io :as io]
   [clojure.string :as str])
  (:import
   (java.net
    Authenticator
    PasswordAuthentication)
   (java.time
    ZonedDateTime)
   (java.time.format
    DateTimeFormatter)))

(if-bb (require '[babashka.deps.maven :as deps.maven]) nil)

(def default-repos
  {"central" {:url "https://repo1.maven.org/maven2/"}
   "clojars" {:url "https://repo.clojars.org/"}})

(defn normalize-repo-url
  "c.f. https://clojure.org/reference/deps_and_cli#_maven_s3_repos"
  [url]
  (str/replace url #"^s3p://" "s3://"))

(defn normalize-repos
  [repos]
  (reduce-kv
   (fn [acc k v]
     (assoc acc k (if (contains? v :url)
                    (update v :url normalize-repo-url)
                    v)))
   {} repos))

(defn snapshot?
  [s]
  (if s
    (or (str/includes? (str/lower-case s) "snapshot")
        (u.ver/timestamped-snapshot? s))
    false))

;; XXX: this doesn't handle (yet) config like this:
;; {"something" {:url "https://some.thing"
;;               :username [:env/user :gpg]
;;               :password [:env/pass :gpg]}}
(defn ensure-username-or-password
  [x]
  (cond
    (string? x) x
    (sequential? x) (or (some #(if (string? %) % (u.lein/env %)) x)
                        (str x))
    :else (or (u.lein/env x)
              (str x))))

(defn- get-auth-info
  [repository]
  (let [[id {:keys [url username password creds]}] repository]
    (cond
      (and username password)
      {:id id
       :username username
       :password password}

      (= :gpg creds)
      (let [credential-info (u.lein/get-credential url)]
        {:id id
         :username (:username credential-info)
         :password (:password credential-info)}))))

(defn credentials
  "Returns repository id to :url, :username and :password for the
  repositories with credentials."
  [repositories]
  (into {}
        (keep (fn [[id {:keys [url]} :as repository]]
                (let [{:keys [username password]} (get-auth-info repository)]
                  (when (and username password)
                    [id {:url url
                         :username (ensure-username-or-password username)
                         :password (ensure-username-or-password password)}]))))
        repositories))

(defn read-pom
  "Returns the url and scm url of a POM file as a map."
  [^java.io.File file]
  (let [content (:content (xml/parse-str (slurp file)))
        scm (first (u.xml/get-tags :scm content))]
    {:url (some-> (u.xml/get-value :url content) str/trim not-empty)
     :scm-url (some-> (when scm (u.xml/get-value :url (:content scm))) str/trim not-empty)}))

(defn- get-local-versions*
  [name]
  (let [sep (System/getProperty "file.separator")
        path (-> (str name)
                 (str/replace "/" sep)
                 (str/replace "." sep))
        file (io/file (u.file/home) ".m2" "repository" path "maven-metadata-local.xml")]
    (when (.exists file)
      (try
        (->> (slurp file)
             (xml/parse-str)
             (xml-seq)
             (u.xml/get-tags :version)
             (map (comp first :content)))
        (catch Exception ex
          (log/debug (str "Failed to get local versions for "
                          name
                          " from "
                          (.getAbsolutePath file)
                          " because: "
                          (.getMessage ex)))
          nil)))))

(def get-local-versions
  (u.fn/memoize get-local-versions*))

(defn pom-url
  "Returns the URL of the POM of `version` in the repository at `repo-url`.
  A classifier in `dep-name` (`lib$natives-linux`) is dropped: all classifiers share one POM."
  [repo-url dep-name version]
  (let [[group-id artifact-id] (-> (str/replace dep-name #"\$.*" "")
                                   (str/split #"/" 2))
        artifact-id (or artifact-id group-id)]
    (str (str/replace repo-url #"/+$" "") "/"
         (str/replace group-id "." "/") "/" artifact-id "/" version "/"
         artifact-id "-" version ".pom")))

(def ^:private http-client
  (http/client (-> http/default-client-opts
                   (assoc :connect-timeout const/maven-timeout-msec))))

(defn- header
  "Case-insensitive lookup of response header `keyname`."
  [resp ^String keyname]
  (some (fn [[k v]] (when (.equalsIgnoreCase keyname k) v))
        (:headers resp)))

(defn last-modified
  "Returns the `Last-Modified` header of `url` as an Instant, or nil if it can't be read."
  [url {:keys [username password]}]
  (try
    (let [resp (http/head url
                          (cond-> {:client http-client
                                   :timeout const/maven-timeout-msec
                                   ;; we aren't technically calling from aether libs here, but we are still
                                   ;; hitting maven repos, so apply aether sys prop if set
                                   :headers {:user-agent (or (System/getProperty "aether.transport.http.userAgent") ; v2.x
                                                             (System/getProperty "aether.connector.userAgent") ; v1.x and v2.x fallback
                                                             antq-meta/user-agent)}
                                   :throw false}
                            (and username password)
                            (assoc :basic-auth [username password])))]
      (when (= 200 (:status resp))
        (when-let [lm (header resp "last-modified")]
          (-> (ZonedDateTime/parse lm DateTimeFormatter/RFC_1123_DATE_TIME)
              .toInstant))))
    (catch Exception _ nil)))

(defn- resolved-repositories
  "Returns maps with `:id`, `:url`, `:username` and `:password` to look up `dep-name` in.
  babashka has no Maven resolver, so it keeps the credentials from `repositories` only."
  [repositories dep-name version]
  (if-bb
   (let [creds (credentials repositories)]
     (map (fn [[id {:keys [url]}]]
            (assoc (get creds id) :id id :url url))
          repositories))
   ((requiring-resolve 'antq.util.aether/resolved-repositories)
    dep-name version {:repositories (into {} (filter (comp :url val)) repositories)})))

(defn- release-date*
  [repositories dep-name version]
  (or (some (fn [{:keys [url] :as repo}]
              (when url
                (last-modified (pom-url url dep-name version) repo)))
            (resolved-repositories repositories dep-name version))
      (do (log/debug (str "Failed to get the release date of " dep-name " " version
                          " from the repositories " (str/join ", " (keys repositories))))
          nil)))

(def release-date
  "Returns the release date of a version as an Instant, or nil.
  It is the `Last-Modified` header of the version's POM in the first repository that has one.
  Without one, logs a warning (shown with `--verbose`).
  On the JVM, the repositories are taken as tools.deps resolves them: central and clojars first,
  mirrors and credentials from settings.xml applied."
  (u.fn/memoize release-date*))

(defn authenticator
  ^Authenticator
  [^String username ^String password]
  (proxy [Authenticator] []
    (getPasswordAuthentication []
      (PasswordAuthentication. username (char-array password)))))

(defn- active-proxy
  []
  (if-bb
   (deps.maven/active-proxy)
   (let [^org.apache.maven.settings.Settings settings ((requiring-resolve 'antq.util.aether/get-maven-settings) {})]
     (when-let [^org.apache.maven.settings.Proxy prxy
                (some-> settings (.getActiveProxy))]
       {:host (.getHost prxy)
        :port (.getPort prxy)
        :username (.getUsername prxy)
        :password (.getPassword prxy)}))))

(defn initialize-proxy-setting!
  []
  (when-let [{:keys [host port username password]} (active-proxy)]
    (System/setProperty "http.proxyHost" host)
    (System/setProperty "http.proxyPort" (str port))
    (System/setProperty "https.proxyHost" host)
    (System/setProperty "https.proxyPort" (str port))
    (when (and username password)
      (System/setProperty "jdk.http.auth.tunneling.disabledSchemes" "")
      (System/setProperty "jdk.http.auth.proxying.disabledSchemes" "")
      (Authenticator/setDefault (authenticator username password)))))
