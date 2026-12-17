(ns ^:no-doc antq.util.function
  (:refer-clojure :exclude [memoize]))

(defn memoize
  "Like clojure's memoize, but with a clearable cache and customizable `key-fn` (applied to args of `f`)."
  ([f key-fn]
   (let [cache (atom {})]
     (with-meta
       (fn [& args]
         (let [key (key-fn args)]
           (if-let [hit (get @cache key)]
             hit
             (let [ret (apply f args)]
               (swap! cache assoc key ret)
               ret))))
       {::cache cache})))
  ([f]
   (memoize f identity)))

(defn memoized-cache-clear!
  "Clear cache for `memoized-fn`."
  [memoized-fn]
  (reset! (::cache (meta memoized-fn)) {}))
