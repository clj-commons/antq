(ns ^:no-doc antq.dep.github-action
  (:require
   [antq.constant.github-action :as const.gh-action]
   [antq.dep.github-action.matrix :as d.gha.matrix]
   [antq.dep.github-action.third-party :as d.gha.third-party]
   [antq.dep.github-action.uses :as d.gha.uses]
   [antq.util.dep :as u.dep]
   [antq.util.file :as u.file]
   [clj-yaml.core :as yaml]
   [clojure.walk :as walk]))

(def ^:private detect-functions
  [d.gha.uses/detect
   d.gha.third-party/detect])

(defn- detect-deps
  [form]
  (reduce
   (fn [accm f]
     (concat accm (f form)))
   []
   detect-functions))

(defn- complete-dep
  [dep file-path file-content-str]
  (-> dep
      (d.gha.uses/with-version-comment file-content-str)
      (assoc :project :github-action
             :file file-path)))

(defn get-type
  [dep]
  (get-in dep [:extra const.gh-action/type-key]))

(defn extract-deps
  [file-path file-content-str]
  (let [deps (atom [])
        parsed (yaml/parse-string file-content-str)]
    ;; workflow
    (doseq [[job-name job-body] (:jobs parsed)]
      (walk/prewalk (fn [form]
                      (when-let [deps* (seq (detect-deps form))]
                        (->> deps*
                             (d.gha.matrix/expand-matrix-value parsed job-name)
                             (swap! deps concat)))
                      form)
                    job-body))
    ;; composite action
    (walk/prewalk (fn [form]
                    (when-let [deps* (seq (detect-deps form))]
                      (swap! deps concat deps*))
                    form)
                  (:runs parsed))
    (map #(complete-dep % file-path file-content-str)
         @deps)))

(defn discover-files
  [options]
  (u.dep/project-files
   options {:project-type :github-action
            :default-files [{:root-dir ".github/workflows" :file-pat #".*\.ya?ml"}
                            {:root-dir ".github/actions"   :file-pat #"action\.ya?ml"}]}))

(defn load-deps
  [file]
  (extract-deps (u.file/data-friendly-path file)
                (slurp file)))
