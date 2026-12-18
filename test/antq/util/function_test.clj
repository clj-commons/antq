(ns antq.util.function-test
  (:require
   [antq.test-report]
   [antq.util.function :as sut]
   [clojure.test :as t]
   [matcher-combinators.matchers :as m]
   [matcher-combinators.test]))

(t/deftest memoize-test
  (let [state (atom "")
        real-fn (fn [& args] (apply swap! state str "." args))
        memoed-fn (sut/memoize real-fn)]
    (t/is (= ".123" (memoed-fn 1 2 3)))
    (t/is (= ".123" (memoed-fn 1 2 3)))
    (t/is (= ".123.12" (memoed-fn 1 2)))
    (t/is (= ".123.12" (memoed-fn 1 2)))
    (sut/memoized-cache-clear! memoed-fn)
    (t/is (= ".123.12.123" (memoed-fn 1 2 3)))
    (t/is (= ".123.12.123" (memoed-fn 1 2 3)))
    (t/is (= ".123.12.123.12" (memoed-fn 1 2)))
    (t/is (= ".123.12.123.12" (memoed-fn 1 2)))))

(t/deftest memoize-with-key-fn-test
  (let [real-fn (fn [m counter-atom] (assoc m :count (swap! counter-atom inc)))
        memoed-fn (sut/memoize real-fn #(-> % first :name))
        counter (atom 0)]
    (t/testing "Should be counted because the alice is not cached"
      (t/is (match?
             (m/nested-equals {:name "alice" :count 1})
             (memoed-fn {:name "alice"} counter))))

    (t/testing "Should not be counted because alice is cached"
      (t/is (match?
             (m/nested-equals {:name "alice" :count 1})
             (memoed-fn {:name "alice"} counter))))

    (t/testing "Should be counted because bob is not cached"
      (t/is (match?
             (m/nested-equals {:name "bob" :count 2})
             (memoed-fn {:name "bob"} counter))))

    (sut/memoized-cache-clear! memoed-fn)
    (t/testing "Should be counted because alice was clear!ed"
      (t/is (match?
             (m/nested-equals {:name "alice" :count 3})
             (memoed-fn {:name "alice"} counter))))

    (t/testing "Should be counted because bob was clear!ed"
      (t/is (match?
             (m/nested-equals {:name "bob" :count 4})
             (memoed-fn {:name "bob"} counter))))))
