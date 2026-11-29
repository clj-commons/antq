(ns ^:no-doc antq.dep.clojure.tool
  (:require
   [antq.record :as r]
   [antq.util.file :as u.file]
   [babashka.fs :as fs]
   [clojure.edn :as edn]
   [clojure.tools.deps.edn :as deps-edn])
  (:import
   java.io.File))

(defn- tools-dir
  ^File []
  (-> (deps-edn/user-deps-path)
      (fs/parent)
      (fs/absolutize) ; it probably should be absolute but let's make it so in case not
      (fs/file "tools")))

(defn extract-deps
  [file-path tool-edn-content-str]
  (let [edn (edn/read-string tool-edn-content-str)
        {:git/keys [sha tag url]} (:coord edn)]
    (if (and sha tag url)
      [(r/map->Dependency {:type :git-tag-and-sha
                           :file file-path
                           :name (str (:lib edn))
                           :project :clojure-tool
                           :version tag
                           :extra {:url url :sha sha}})]
      [])))

(defn discover-files
  ;; We don't search for clojure tools dir in --directory
  [_options]
  (some->> (tools-dir)
           (file-seq)
           (filterv #(and (fs/regular-file? %) (= "edn" (fs/extension %))))
           (mapv (fn [f] {:project-type :clojure-tool :file (str f)}))
           (sort-by :file)))

(defn load-deps
  [file]
  (extract-deps (u.file/data-friendly-path file)
                (slurp file)))
