(ns ^:no-doc antq.dep.babashka
  (:require
   [antq.constant.project-file :as const.project-file]
   [antq.dep.clojure :as dep.clj]
   [antq.util.dep :as u.dep]
   [antq.util.file :as u.file]))

(defn discover-files
  [options]
  (u.dep/project-files options
                       {:project-type :babashka
                        :default-files [const.project-file/babashka]}))

(defn load-deps
  [file]
  (dep.clj/extract-deps (u.file/data-friendly-path file)
                        (slurp file)))
