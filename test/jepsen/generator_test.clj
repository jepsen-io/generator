(ns jepsen.generator-test
  (:require [hegel-clj [core :as hc]
                       [generator :as hg]
                       [clojure-test :refer [with]]]
            [jepsen.generator [context :as ctx]
                              [test :as gen.test
                               :refer [default-context
                                       default-test
                                       n+nemesis-context]]]
            [jepsen [generator :as gen]
                    [history :as h]
                    [random :as rand]]
            [clojure [pprint :refer [pprint]]
                     [test :refer :all]]
            [slingshot.slingshot :refer [try+ throw+]])
  (:import (io.lacuna.bifurcan IMap
                               Map
                               Set)))

(defn nanos->secs
  [n]
  (/ n 1e9))

(gen/init!)

(deftest nil-test
  (is (= [] (gen.test/perfect nil))))

(deftest map-test
  (testing "nil passthrough"
    (is (nil? (gen/map inc nil))))

  (testing "just the op"
    (is (= [{:time 0
             :process 0
             :type :invoke
             :f :write
             :value 2}]
           (->> {:f :write :value 1}
                (gen/map #(update % :value inc))
                (gen.test/perfect)))))

  (testing "op, test, context"
    (is (= [{:time 0
             :process 0
             :type :invoke
             :f :write
             :value [{:nodes ["n1" "n2"]}
                     {:time 0}]}]
           (->> {:f :write :value 1}
                (gen/map (fn [op test ctx]
                           (assoc op :value [test ctx])))
                (gen.test/perfect))))))

(deftest clojure-map-test
  (testing "once"
    (is (= [{:time 0
             :process 0
             :type :invoke
             :f :write
             :value nil}]
           (gen.test/perfect {:f :write}))))

  (testing "concurrent"
    (is (= [{:type :invoke, :process 0, :f :write, :time 0, :value nil}
            {:type :invoke, :process 1, :f :write, :time 0, :value nil}
            {:type :invoke, :process :nemesis, :f :write, :time 0, :value nil}
            {:type :invoke, :process :nemesis, :f :write, :time 10, :value nil}
            {:type :invoke, :process 1, :f :write, :time 10, :value nil}
            {:type :invoke, :process 0, :f :write, :time 10, :value nil}]
           (gen.test/perfect (repeat 6 {:f :write})))))

  (testing "all threads busy"
    (let [c gen.test/default-context
          c (reduce (fn [c thread] (ctx/busy-thread c 0 thread))
                    c
                    (ctx/all-threads c))]
    (is (= [:pending {:f :write}]
           (gen/op {:f :write} {} c)))))

  (testing "don't duplicate extmap keys"
    (let [[op _] (gen/op {:f :write, :foo :bar} {} gen.test/default-context)]
      (is (instance? jepsen.history.Op op))
      (is (= {:foo :bar} (.__extmap op))))))

(deftest limit-test
  (testing "nil passthrough"
    (is (nil? (gen/limit 5 nil))))

  (is (= [{:type :invoke, :process 0, :time 0, :f :write, :value 1}
          {:type :invoke, :process 1, :time 0, :f :write, :value 1}]
         (->> (repeat {:f :write :value 1})
              (gen/limit 2)
              gen.test/quick))))

(deftest repeat-test
  (testing "nil passthrough"
    (is (nil? (gen/repeat 3 nil))))

  (is (= [0 0 0]
         (->> (range)
              (map (partial hash-map :value))
              (gen/repeat 3)
              (gen.test/perfect)
              (map :value)))))

(deftest delay-test
  (testing "nil passthrough"
    ; We may want to intentionally delay a nil!
    (is (not (nil? (gen/delay 1 nil)))))

  (is (= [{:type :invoke, :process 0, :time 0, :f :write, :value nil}
          {:type :invoke, :process 1, :time 3, :f :write, :value nil}
          {:type :invoke, :process :nemesis, :time 6, :f :write, :value nil}
          ; This would normally execute at 9 and 12, but every thread was busy
          ; for 10 nanos: they start as soon as they can.
          {:type :invoke, :process 0, :time 10, :f :write, :value nil}
          {:type :invoke, :process 1, :time 13, :f :write, :value nil}]
          (->> {:f :write}
               repeat
               (gen/delay 3e-9)
               (gen/limit 5)
               gen.test/perfect))))

(deftest seq-test
  (testing "vectors"
    (is (= [1 2 3]
           (->> [{:value 1}
                 {:value 2}
                 {:value 3}]
                gen.test/quick
                (map :value)))))

  (testing "seqs"
    (is (= [1 2 3]
           (->> [{:value 1}
                 {:value 2}
                 {:value 3}]
                gen.test/quick
                (map :value)))))

  (testing "nested"
    (is (= [1 2 3 4 5]
           (->> [[{:value 1}
                  {:value 2}]
                 [[{:value 3}]
                  {:value 4}]
                 {:value 5}]
                gen.test/quick
                (map :value)))))

  (testing "updates propagate to first generator"
    (let [gen (->> [(gen/until-ok (gen/repeat {:f :read}))
                    {:f :done}]
                   (gen/clients))
          types (atom (concat [nil :fail :fail :ok :ok] (repeat :info)))]
      (is (= [[0 :read :invoke]
              [0 :read :invoke]
              ; Everyone fails and retries
              [10 :read :fail]
              [10 :read :invoke]
              [10 :read :fail]
              [10 :read :invoke]
              ; One succeeds and goes on to execute :done
              [20 :read :ok]
              [20 :done :invoke]
              ; The other succeeds and is finished
              [20 :read :ok]
              [30 :done :info]]
             (->> (gen.test/simulate gen.test/default-context gen
                            (fn [ctx op]
                              (-> op (update :time + 10)
                                  (assoc :type (first (swap! types next))))))
                  (map (juxt :time :f :type))))))))

(deftest fn-test
  (testing "returning nil"
    (is (= [] (gen.test/quick (fn [])))))

  (testing "returning a literal map"
    (let [ops (->> (fn [] {:f :write, :value (rand-int 10)})
                   (gen/limit 5)
                   gen.test/perfect)]
      (is (= 5 (count ops)))                      ; limit
      (is (every? #(<= 0 % 10) (map :value ops))) ; legal vals
      (is (< 1 (count (set (map :value ops)))))   ; random vals
      (is (= #{0 1 :nemesis} (set (map :process ops)))))) ; processes assigned

  (testing "returning repeat maps"
    (let [ops (->> #(gen/repeat {:f :write, :value (rand-int 10)})
                   (gen/limit 5)
                   gen.test/perfect)]
      (is (= 5 (count ops)))                      ; limit
      (is (every? #(<= 0 % 10) (map :value ops))) ; legal vals
      (is (= 1 (count (set (map :value ops)))))   ; same vals
      (is (= #{0 1 :nemesis} (set (map :process ops))))))) ; processes assigned

(deftest on-update+promise-test
  ; We only fulfill p once the write has taken place.
  (let [p (promise)]
    (is (= [{:type :invoke, :time 0, :process 0, :f :read, :value nil}
            {:type :invoke, :time 0, :process 1, :f :write,   :value :x}
            {:type :invoke, :time 0, :process 1, :f :confirm, :value :x}
            {:type :invoke, :time 0, :process 1, :f :hold, :value nil}
            {:type :invoke, :time 0, :process 1, :f :hold, :value nil}]
           (->> (gen/any p
                         [{:f :read}
                          {:f :write, :value :x}
                          ; We'll do p at this point, then return to hold.
                          (repeat {:f :hold})])
                ; We don't deliver p until after the write is complete.
                (gen/on-update (fn [this test ctx event]
                                 (when (and (h/ok? event)
                                            (= :write (:f event)))
                                   (deliver p {:f      :confirm
                                               :value  (:value event)}))
                                 this))
                (gen/limit 5)
                (gen/on #{0 1})
                gen.test/quick)))))


(deftest clojure-delay-test
  (let [eval-ctx (promise)
        d (delay (gen/limit 3
                   (fn [test ctx]
                     ; This is a side effect so we can verify the context is
                     ; being passed in properly.
                     (deliver eval-ctx ctx)
                     {:f :delayed})))
        h (->> (gen/phases {:f :write}
                           {:f :read}
                           d)
               gen/clients
               gen.test/perfect)]
    (is (= [{:f :write, :time 0, :process 0, :type :invoke, :value nil}
            {:f :read, :time 10, :process 1, :type :invoke, :value nil}
            {:f :delayed, :time 20, :process 0, :type :invoke, :value nil}
            {:f :delayed, :time 20, :process 1, :type :invoke, :value nil}
            {:f :delayed, :time 30, :process 1, :type :invoke, :value nil}]
           h))
    (is (realized? d))
    (is (= 20 (:time @eval-ctx)))
    (is (= (Set/from [0 1]) (ctx/free-threads @eval-ctx)))))

(deftest synchronize-test
  (testing "nil passthrough"
    ; We may want to intentioanlly sync and do nothing.
    (is (not (nil? (gen/synchronize nil)))))

  (is (= [{:f :a, :process 0, :time 2, :type :invoke, :value nil}
          {:f :a, :process 1, :time 3, :type :invoke, :value nil}
          {:f :a, :process :nemesis, :time 5, :type :invoke, :value nil}
          {:f :b, :process 0, :time 15, :type :invoke, :value nil}
          {:f :b, :process 1, :time 15, :type :invoke, :value nil}]
         (->> [(->> (fn [test ctx]
                      (let [p (ctx/some-free-process ctx)
                            ; This is technically illegal: we should return the
                            ; NEXT event by time. We're relying on the specific
                            ; order we get called here to do this. Fragile hack!
                            delay (case p
                                    0        2
                                    1        1
                                    :nemesis 2)]
                        {:f :a
                         :process p
                         :time (+ (:time ctx) delay)}))
                    (gen/limit 3))
               ; The latest process, the nemesis, should start at time 5 and
               ; finish at 15.
               (gen/synchronize (repeat 2 {:f :b}))]
              gen.test/perfect))))

(deftest on-test
  (testing "nil passthrough"
    (is (nil? (gen/on true nil)))))

(deftest clients-test
  (testing "nil passthrough"
    (is (nil? (gen/clients nil))))

  (is (= #{0 1}
         (->> {}
              gen/repeat
              (gen/clients)
              (gen/limit 5)
              gen.test/perfect
              (map :process)
              set))))

(deftest phases-test
  (testing "nil passthrough"
    (is (nil? (gen/phases)))
    (is (nil? (gen/phases nil)))
    (is (nil? (gen/phases nil nil))))

  (is (= [[:a 0 0]
          [:a 1 0]
          [:b 0 10]
          [:c 0 20]
          [:c 1 20]
          [:c 1 30]]
         (->> (gen/phases (repeat 2 {:f :a})
                          (repeat 1 {:f :b})
                          (repeat 3 {:f :c}))
              gen/clients
              gen.test/perfect
              (map (juxt :f :process :time))))))

(deftest then-test
  (testing "nil passthrough"
    (is (= {:f :r} (gen/then nil {:f :r})))
    (is (= {:f :r} (gen/then {:f :r} nil)))
    (is (nil? (gen/then nil nil)))))

(deftest any-test
  ; We take two generators, each of which is restricted to a single process,
  ; and each of which takes time to schedule. When we bind them together with
  ; Any, they can interleave.
  (is (= [[:a 0 0]
          [:b 1 0]
          [:a 0 20]
          [:b 1 20]]
         (->> (gen/any (gen/on #{0} (gen/delay 20e-9 (repeat {:f :a})))
                       (gen/on #{1} (gen/delay 20e-9 (repeat {:f :b}))))
              (gen/limit 4)
              gen.test/perfect
              (map (juxt :f :process :time))))))

(deftest shortest-any-test
  ; We take two generators, each of which is restricted to a single process,
  ; and each of which takes time to schedule. When we bind them together with
  ; Any, they can interleave--and end as soon as one does.
  (is (= [[:a 0 0]
          [:b 1 0]
          [:a 0 20]]
         (->> (gen/shortest-any
                (gen/limit 2 (gen/on #{0} (gen/delay 20e-9 (repeat {:f :a}))))
                (gen/on #{1} (gen/delay 20e-9 (repeat {:f :b}))))
              gen.test/perfect
              (map (juxt :f :process :time))))))

(deftest each-thread-test
  (testing "nil passthrough"
    (is (nil? (gen/each-thread nil))))

  (is (= [[0 :nemesis :a]
          [0 1 :a]
          [0 0 :a]
          [10 0 :b]
          [10 1 :b]
          [10 :nemesis :b]]
         ; Each thread now gets to evaluate [a b] independently.
         (->> (gen/each-thread [{:f :a} {:f :b}])
              gen.test/perfect
              (map (juxt :time :process :f)))))

  (testing "collapses when exhausted"
    (is (= nil
           (gen/op (gen/each-thread (gen/limit 0 {:f :read}))
               {}
               gen.test/default-context)))))

(deftest each-process-test
  (testing "nil passthrough"
    (is (nil? (gen/each-process nil)))))

(deftest each-node-test
  (testing "nil passthrough"
    (is (nil? (gen/each-node nil))))

  (testing "basic"
    (let [test  gen.test/default-test
          nodes (:nodes test)
          n     (count nodes)]
      (is (= [; Node n1 gets 0, 2, 4
              ; Node n2 gets 1, 3
              ; First burst: n1 does a,b,c, n2 does a,b
              [0 0 :a]
              [0 2 :b]
              [0 3 :a]
              [0 4 :c]
              [0 1 :b]
              ; Second burst: n1 does d, n2 does c,d
              [10 1 :c]
              [10 4 :d]
              [10 3 :d]]
             ; Each node now gets to evaluate [a b c d] independently.
             (->> (gen/each-node [{:f :a} {:f :b} {:f :c} {:f :d}])
                  gen/clients
                  ; We're going to do 2n+1 threads, so they can actually
                  ; evaluate a and b simultaneously on each node--maybe c too.
                  (gen.test/perfect test (gen.test/n+nemesis-context (inc (* 2 n))))
                  (map (juxt :time :process :f)))))))

  (testing "updates pass through to correct generators"
    (let [; Takes a set of active processes, and ensures that updates are always for one of those processes.
          tracker (fn tracker [in-flight]
                    (reify gen/Generator
                      (op [this test ctx]
                        (let [op (gen/fill-in-op {:f :hi} ctx)]
                          (if (= op :pending)
                            [op this]
                            [op (tracker (conj in-flight (:process op)))])))

                      (update [this test ctx op]
                        (let [p (:process op)]
                          (is (contains? in-flight p))
                          (if (= :invoke (:type op))
                            this
                            (tracker (disj in-flight p)))))))
          h (->> (gen/each-node (tracker #{}))
                 gen/clients
                 (gen/limit 150)
                 (gen.test/perfect default-test (n+nemesis-context 5)))])))

(deftest stagger-test
  (testing "nil passthrough"
    (is (nil? (gen/stagger 1 nil))))

  (let [n           1000
        dt          20
        concurrency (ctx/all-thread-count gen.test/default-context)
        ops         (->> (range n)
                         (map (fn [x] {:f :write, :value x}))
                         (gen/stagger (nanos->secs dt))
                         gen.test/perfect)
        times       (mapv :time ops)
        max-time    (peek times)
        rate        (float (/ n max-time))
        expected-rate (float (/ dt))]
    (is (<= 0.9 (/ rate expected-rate) 1.1))))

(deftest f-map-test
  (is (= [{:type :invoke, :process 0, :time 0, :f :b, :value 2}]
         (->> {:f :a, :value 2}
              (gen/f-map {:a :b})
              gen.test/perfect)))
  (testing "nil passthrough"
    (is (= nil (gen/f-map {:a :b} nil)))))

(deftest filter-test
  (testing "nil passthrough"
    (is (nil? (gen/filter odd? nil))))

  (is (= [0 2 4 6 8]
         (->> (range)
              (map (fn [x] {:value x}))
              (gen/limit 10)
              (gen/filter (comp even? :value))
              gen.test/perfect
              (map :value)))))

(deftest ^:logging log-test
  (is (->> (gen/phases (gen/log :first)
                       {:f :a}
                       (gen/log :second)
                       {:f :b})
           gen.test/perfect
           (map :f)
           (= [:a :b]))))

(deftest sleep-test
  (let [ctx (n+nemesis-context 1)]
    (testing "sleep's duration is in seconds"
      (is (= [[:a 0] [:b 3000000010]]
             (->> (gen/clients [{:f :a} (gen/sleep 3) {:f :b}])
                  (gen.test/perfect ctx)
                  (map (juxt :f :time))))))

    (testing "a sleeping thread takes no other op until the sleep ends"
      (is (= [[:slow :invoke 1000000000]
              [:slow :ok     6000000000]
              [:next :invoke 6000000000]
              [:next :ok     6000000010]]
             (->> (gen.test/simulate
                    ctx
                    (gen/clients [(gen/sleep 1) {:f :slow} {:f :next}])
                    (fn [_ invoke]
                      (-> invoke
                          (assoc :type :ok)
                          (update :time + (if (= :slow (:f invoke))
                                            5000000000
                                            10)))))
                  (map (juxt :f :type :time))))))))

(deftest mix-test
  (testing "nil passthrough"
    (is (nil? (gen/mix [nil nil]))))

  (let [fs (->> (gen/mix [(repeat 5  {:f :a})
                          (repeat 10 {:f :b})])
                gen.test/perfect
                (map :f))]
    (is (= {:a 5
            :b 10}
           (frequencies fs)))
    (is (not= (concat (repeat 5 :a) (repeat 5 :b)) fs))))

(deftest process-limit-test
  (testing "nil passthrough"
    (is (nil? (gen/process-limit 2 nil)))
    (is (nil? (gen/process-limit 0 [:x]))))

  (is (= [[0 0]
          [1 1]
          [3 2]
          [2 3]
          [4 4]]
         (->> (range)
              (map (fn [x] {:value x}))
              (gen/process-limit 5)
              gen/clients
              gen.test/perfect-info
              (map (juxt :process :value)))))

  (testing "should still work when the context starts with more threads than the limit"
    (is (= [[0 0]]
           (->> (range)
                (map (fn [x] {:value x}))
                (gen/process-limit 1)
                gen/clients
                gen.test/perfect-info
                (map (juxt :process :value)))))))

(deftest concurrency-limit-test
  (testing "nil passthrough"
    (is (nil? (gen/concurrency-limit 2 nil)))
    (is (nil? (gen/concurrency-limit 0 [:x])))))

(deftest time-limit-test
  (testing "nil passthrough"
    (is (nil? (gen/time-limit 2 nil)))
    (is (nil? (gen/time-limit 0 [:x]))))

  (is (= [[0  :a] [0  :a] [0 :a]
          [10 :a] [10 :a] [10 :a]
          [20 :b] [20 :b] [20 :b]]
         ; We use two time limits in succession to make sure they initialize
         ; their limits appropriately.
         (->> [(gen/time-limit (nanos->secs 20) (gen/repeat {:value :a}))
               (gen/time-limit (nanos->secs 10) (gen/repeat {:value :b}))]
              gen.test/perfect
              (map (juxt :time :value))))))

(defn integers
  "A sequence of maps with :value 0, 1, 2, ..., and any other kv pairs."
  [& kv-pairs]
  (->> (range)
       (map (fn [x] (apply hash-map :value x kv-pairs)))))

(deftest reserve-test
  ; TODO: can you nest reserves properly? I suspect no.
  (let [as (integers :f :a)
        bs (integers :f :b)
        cs (integers :f :c)]
    (testing "only a default"
      (is (= [{:f :a, :process 0,        :time 0, :type :invoke, :value 0}
              {:f :a, :process 1,        :time 0, :type :invoke, :value 1}
              {:f :a, :process :nemesis, :time 0, :type :invoke, :value 2}]
             (->> (gen/reserve as)
                  (gen/limit 3)
                  gen.test/perfect))))

    (testing "three ranges"
      (is (= [[0 2 :b 0]
              [0 3 :b 1]
              [0 4 :b 2]
              [0 0 :a 0]
              [0 1 :a 1]
              [0 :nemesis :c 0]
              [10 :nemesis :c 1]
              [10 1 :a 2]
              [10 0 :a 3]
              [10 4 :b 3]
              [10 3 :b 4]
              [10 2 :b 5]
              [20 2 :b 6]
              [20 3 :b 7]
              [20 4 :b 8]]
             ; Relying on the fact that the nemesis comes after numeric
             ; threads, and will route to cs.
             (->> (gen/reserve 2 as, 3 bs, cs)
                  (gen/limit 15)
                  (gen.test/perfect (gen.test/n+nemesis-context 5))
                  (map (juxt :time :process :f :value))))))))

(deftest until-ok-test
  (testing "nil passthrough"
    (is (nil? (gen/until-ok nil))))

  (testing "at least one ok op"
    ; Our goal here is to ensure that at least one OK operation happens.
    (is (= [[0   0 :invoke]
            [0   1 :invoke]
            [10  1 :fail]
            [10  1 :invoke]
            [10  0 :fail]
            [10  0 :invoke]
            [20  0 :info]
            [20  2 :invoke]
            [20  1 :info]
            [20  3 :invoke]
            [30  3 :ok]
            [30  2 :ok]] ; They complete concurrently, so we get two oks
           (->> {:f :read}
                repeat
                gen/until-ok
                (gen/limit 10)
                gen/clients
                gen.test/imperfect
                (map (juxt :time :process :type)))))))

(deftest until-test
  (testing "nil passthrough"
    (is (nil? (gen/until even? nil))))

  (testing "an info"
    ; Our goal here is to ensure that at least one gives us an info.
    (is (= [[0   0 :invoke]
            [0   1 :invoke]
            [10  1 :fail]
            [10  1 :invoke]
            [10  0 :fail]
            [10  0 :invoke]
            [20  0 :info]  ; Our first info
            [20  1 :info]] ; Concurrent
           (->> {:f :read}
                repeat
                (gen/until (comp #{:info} :type))
                (gen/limit 10)
                gen/clients
                gen.test/imperfect
                (map (juxt :time :process :type)))))))

(deftest flip-flop-test
  (is (= [[0 :write 0]
          [1 :read nil]
          [1 :write 1]
          [0 :finalize nil]
          [0 :write 2]]
         (->> (gen/flip-flop (map (fn [x] {:f :write, :value x}) (range))
                             [{:f :read}
                              {:f :finalize}])
              (gen/limit 10)
              gen/clients
              gen.test/perfect
              (map (juxt :process :f :value))))))

(deftest pretty-print-test
  (is (= "(jepsen.generator.Synchronize{\n   :gen {:f :start}}\n jepsen.generator.Synchronize{\n   :gen [1 2 3]}\n jepsen.generator.Synchronize{\n   :gen jepsen.generator.Limit{\n     :remaining 3, :gen {:f :read}}})\n"
         (with-out-str
           (pprint (gen/phases
                     {:f :start}
                     [1 2 3]
                     (->> {:f :read}
                          (gen/limit 3))))))))

(deftest concat-test
  (testing "nil passthrough"
    (is (= nil (gen/concat nil nil))))

  (is (= [:a :b :c :d]
         (->> (gen/concat [{:value :a}
                           {:value :b}]
                          (gen/limit 1 {:value :c})
                          {:value :d})
              gen.test/perfect
              (map :value)))))

(deftest any-stagger-test
  ; We want to make sure that when mixing two different staggers together using
  ; any, no stagger gets starved.
  (let [n 1000
        h (->> (gen/any (gen/stagger 0.3 (repeat {:f :a}))
                        (gen/stagger 0.5 (repeat {:f :b})))
               (gen/limit n)
               gen/clients
               gen.test/perfect)
        as (filter (comp #{:a} :f) h)
        bs (filter (comp #{:b} :f) h)
        mean (fn [xs] (/ (reduce + xs) (count xs)))
        mean-interval (fn [ops]
                        (->> ops
                             (map :time)
                             (partition 2 1)
                             (map (partial apply -))
                             (map -)
                             mean
                             nanos->secs))
        ]
    (is (= n (count h)))
    (is (= 0.3147475223489499 (mean-interval as)))
    (is (= 0.5105991289287599 (mean-interval bs)))))

(deftest cycle-test
  (testing "nil passthrough"
    (is (nil? (gen/cycle nil)))
    (is (nil? (gen/cycle 3 nil)))
    (is (nil? (gen/cycle 0 [:x]))))

  (is (= [; With two concurrent clients, we can process 2 of the 3 a's
          ;concurrently, then the third, and when that's done, we can move on
          ;to the b. We repeat that twice.
          [0 :a]  [0 :a] [10 :a] [20 :b]
          [30 :a] [30 :a] [40 :a] [50 :b]]
         (->> (gen/cycle 2
                         (gen/phases (gen/limit 3 (repeat {:f :a}))
                                     {:f :b}))
              gen/clients
              gen.test/perfect
              (map (juxt :time :f))))))

(deftest cycle-times-test
   (is (= [; We start with five seconds of as
           [0  :a 0]
           [1  :a 1]
           [2  :a 2]
           [3  :a 3]
           [4  :a 4]
           ; At time 5, we switch to bs, which begin immediately
           [5  :b 0]
           [8  :b 1]
           [11 :b 2]
           [14 :b 3]
           ; At time 15, we go back to as
           [15 :a 5]
           [16 :a 6]
           [17 :a 7]
           [18 :a 8]
           [19 :a 9]
           ; And at time 20, we return to bs
           [20 :b 4]
           ; But now the b generator is exhausted, and we complete
           ]
          (->> (gen/cycle-times 5 (->> (range)
                                       (map (fn [i] {:f :a, :value i}))
                                       (gen/delay 1))
                                10 (->> (range)
                                        (map (fn [i] {:f :b, :value i}))
                                        (gen/delay 3)
                                        (gen/limit 5)))
               gen/clients
               gen.test/perfect
               (map (juxt (comp long nanos->secs :time) :f :value))))))

(deftest single-threaded-test
  (is (= [[:w :invoke]
          [:w :ok]
          [:w :invoke]
          [:w :ok]
          [:r :invoke]
          [:r :ok]]
         (->> (gen/any (gen/repeat {:f :w})
                       (gen/repeat {:f :r}))
              gen/clients
              (gen/concurrency-limit 1)
              (gen/limit 3)
              gen.test/perfect*
              (map (juxt :f :type))))))

(deftest cache-test
  (let [log (atom [])
        ; This generator produces operations whose value is the current time.
        ; We're going to pretend this function is expensive and we want to
        ; cache it.
        slow (reify gen/Generator
               (op [this test ctx]
                 (let [time (:time ctx)]
                   (swap! log conj time)
                   [(gen/fill-in-op {:f :write, :value time} ctx)
                    this]))
               (update [this test ctx op]
                 this))
        ; This is a fast generator, just so we sometimes pick an operation
        ; *not* generated by slow.
        fast (gen/repeat {:f :read})]
    (testing "without cache"
      (let [h (->> (gen/flip-flop slow fast)
                   (gen/delay 1/100000000)
                   (gen/clients)
                   (gen/limit 10)
                   (gen.test/perfect))]
        ; We interleaved writes and reads, and the writes have, er...
        ; somewhat close times. Not totally sure why the times here aren't the
        ; same as the context times. Maybe a bug in the test interpreter?
        (is (= [[0 0 :write 0]
                [10 1 :read nil]
                [20 0 :write 10]
                [30 1 :read nil]
                [40 0 :write 30]
                [50 1 :read nil]
                [60 0 :write 50]
                [70 1 :read nil]
                [80 0 :write 70]
                [90 1 :read nil]
                ]
               (map (juxt :time :process :f :value) h)))
        ; Anyway, point is, to do this we made a LOT of calls to `(op slow)`
        ; with times we threw away.
        (is (= [0 10 10 30 30 50 50 70 70] @log))))

    (reset! log [])
    (testing "with cache"
      (let [h (->> (gen/flip-flop (gen/cache 1 slow) fast)
                   (gen/delay 1/100000000)
                   (gen/clients)
                   (gen/limit 10)
                   (gen.test/perfect))]
        ; Same effects
        (is (= [[0 0 :write 0]
                [10 1 :read nil]
                [20 0 :write 10]
                [30 1 :read nil]
                [40 0 :write 30]
                [50 1 :read nil]
                [60 0 :write 50]
                [70 1 :read nil]
                [80 0 :write 70]
                [90 1 :read nil]
                ]
               (map (juxt :time :process :f :value) h)))
        ; But we skipped all the duplicate calls!
        (is (= [0 10 30 50 70] @log))))
    ))

(deftest track-test
  (is (= [[:invoke 6 -1]
           [:invoke 6 6]
           [:ok 6 6]
           [:invoke 7 6]
           [:ok 6 -1]
           [:invoke 6 7]
           [:ok 6 7]
           [:invoke 3 7]
           [:ok 7 6]
           [:invoke 6 7]
           [:ok 6 7]
           [:ok 3 7]]
         (->> (fn [test ctx]
                {:f :write, :value (rand/long 8), :max (:max ctx)})
              gen/clients
              (gen/limit 6)
              (gen/track :max -1 (fn [m op] (max m (:value op))))
              gen.test/perfect*
              (map (juxt :type :value :max))))))

(deftest with-node-test
  (is (= [
          {:time 0, :process :nemesis, :type :info, :f :fault, :value 0}
          {:time 0, :process 1, :type :invoke, :f :write, :value :x, :node "n2"}
          {:time 0, :process 2, :type :invoke, :f :write, :value :y, :node "n1"}
          {:time 0, :process 0, :type :invoke, :f :write, :value :z, :node "n1"}
          ]
         (->> [:x :y :z]
              (map (fn [x] {:f :write, :value x}))
              (gen/nemesis [{:type :info, :f :fault, :value 0}])
              (gen/with-node)
              ; Run with one extra node, to force wraparound
              (gen.test/perfect* gen.test/default-test (gen.test/n+nemesis-context 3))
              (take 4)))))

(deftest with-node-until-ok-test
  ; A simple composite example of a repeating read on each node
  (is (= [
          {:time 10, :type :fail, :process 0, :f :read, :value nil}
          {:time 30, :type :fail, :process 1, :f :read, :value nil}
          {:time 50, :type :fail, :process 3, :f :read, :value nil}
          {:time 70, :type :info, :process 3, :f :read, :value nil}
          {:time 90, :type :info, :process 1, :f :read, :value nil}
          {:time 110, :type :info, :process 0, :f :read, :value nil}
          ; Success on process 6, which is thread 1, which is node n2
          {:time 130, :type :ok, :process 6, :f :read, :value nil}
          {:time 150, :type :fail, :process 2, :f :read, :value nil}
          {:time 170, :type :info, :process 2, :f :read, :value nil}
          {:time 190, :type :fail, :process 4, :f :read, :value nil}
          {:time 210, :type :info, :process 4, :f :read, :value nil}
          ; Success on process 5, which is thread 0, which is node n1
          {:time 230, :type :ok, :process 5, :f :read, :value nil}
          ]
         (->> {:f :read}
              (gen/repeat)
              (gen/until-ok)
              (gen/each-node)
              (gen/delay 20/1000000000)
              ; Run with extra processes
              (gen.test/imperfect (n+nemesis-context 5))
              (remove h/invoke?)))))

(deftest each-node-mod-test
  ; Trying to find a bug where each-node produces ops with a process different
  ; than the node we expected
  (with {:test-cases 100}
    [concurrency (hg/integer 1 5)
     limit       (hg/integer 1 128)]
    (hc/fprn)
    (hc/fprn :concurrency concurrency :limit limit)
    (is (sequential?
          (->> {:f :read}
               (gen/repeat)
               (gen/each-node)
               (gen/clients)
               (gen/limit limit)
               (gen.test/imperfect (n+nemesis-context concurrency)))))))
