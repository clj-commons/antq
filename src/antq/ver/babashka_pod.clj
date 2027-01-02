(ns ^:no-doc antq.ver.babashka-pod
  (:require
   [antq.util.exception :as u.ex]
   [antq.util.git :as u.git]
   [antq.ver :as ver]
   [babashka.fs :as fs]
   [clojure.string :as str]
   [clojure.tools.gitlibs :as gitlibs]
   [version-clj.core :as v])
  (:import
   clojure.lang.ExceptionInfo))

(def pod-registry
  (delay
   (let [registry-url "https://github.com/babashka/pod-registry.git"]
     (when-let [head-sha (u.git/head-sha-by-ls-remote registry-url)]
       (gitlibs/procure registry-url 'babashka/pod-registry head-sha)))))

(defmethod ver/get-sorted-versions :babashka-pod
  [{lib :name} _options]
  (try
    (when-let [registry-dir @pod-registry]
      (let [[group-id artifact-id] (str/split lib #"/")
            manifest-dir (fs/file registry-dir "manifests" group-id artifact-id)]
        (when (fs/exists? manifest-dir)
          (->> (fs/list-dir manifest-dir)
               (map fs/file-name)
               (v/version-sort)
               reverse))))
    (catch ExceptionInfo ex
      (if (u.ex/ex-timeout? ex)
        [ex]
        (throw ex)))))
