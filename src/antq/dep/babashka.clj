(ns ^:no-doc antq.dep.babashka
  (:require
   [antq.constant :as const]
   [antq.constant.project-file :as const.project-file]
   [antq.dep.clojure :as dep.clj]
   [antq.util.dep :as u.dep]
   [antq.util.file :as u.file]
   [babashka.fs :as fs]))

(defn discover-files
  [options]
  (u.dep/project-files options
                       {:project-type :babashka
                        :default-files [const.project-file/babashka]}))

(defn extract-deps
  [file-path deps-edn-content-str]
  (dep.clj/extract-deps* file-path deps-edn-content-str {:deps-keys const/babashka-deps-keys}))


(defn load-deps
  [file]
  (extract-deps (u.file/data-friendly-path file)
                (fs/slurp file)))
