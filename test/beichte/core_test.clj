(ns beichte.core-test
  (:require [clojure.test :refer [deftest testing is are]]
            [beichte.core :as b]
            [beichte.effect :as effect]
            [beichte.registry :as registry]
            [beichte.analyze :as ana]))

;; ================================================================
;; Effect lattice
;; ================================================================

(deftest effect-lattice-ordering
  (testing "level indices are ordered"
    (is (< (effect/level-index :pure) (effect/level-index :local)))
    (is (< (effect/level-index :local) (effect/level-index :mutation)))
    (is (< (effect/level-index :mutation) (effect/level-index :io))))

  (testing "join returns maximum"
    (is (= :pure (effect/join :pure :pure)))
    (is (= :local (effect/join :pure :local)))
    (is (= :local (effect/join :local :pure)))
    (is (= :mutation (effect/join :local :mutation)))
    (is (= :io (effect/join :mutation :io)))
    (is (= :io (effect/join :pure :io))))

  (testing "join-all"
    (is (= :pure (effect/join-all [])))
    (is (= :pure (effect/join-all [:pure :pure :pure])))
    (is (= :io (effect/join-all [:pure :local :mutation :io])))
    (is (= :local (effect/join-all [:pure :local :pure]))))

  (testing "<=effect"
    (is (effect/<=effect :pure :pure))
    (is (effect/<=effect :pure :io))
    (is (not (effect/<=effect :io :pure)))
    (is (effect/<=effect :local :mutation)))

  (testing "within-budget?"
    (is (effect/within-budget? :pure :pure))
    (is (not (effect/within-budget? :pure :local)))
    (is (effect/within-budget? :local :local))
    (is (effect/within-budget? :local :pure))
    (is (not (effect/within-budget? :local :mutation)))
    (is (effect/within-budget? :io :io))))

(deftest effect-budgets
  (testing "compilation target budgets"
    (is (= :pure (effect/budget-for :ad)))
    (is (= :pure (effect/budget-for :cse)))
    (is (= :local (effect/budget-for :gpu)))
    (is (= :local (effect/budget-for :simd)))
    (is (= :local (effect/budget-for :parallel)))
    (is (= :io (effect/budget-for :sequential)))
    (is (= :io (effect/budget-for :inline)))))

;; ================================================================
;; Registry
;; ================================================================

(deftest registry-basics
  (testing "default registry has clojure.core annotations"
    (let [reg (registry/default-registry)]
      (is (= :pure (registry/lookup reg #'clojure.core/+)))
      (is (= :pure (registry/lookup reg #'clojure.core/map)))
      (is (= :local (registry/lookup reg #'clojure.core/aset)))
      (is (= :mutation (registry/lookup reg #'clojure.core/swap!)))
      (is (= :io (registry/lookup reg #'clojure.core/println)))))

  (testing "extend registry"
    (let [reg (registry/default-registry)
          ext (registry/with-entries reg {:my-custom-entry :pure})]
      (is (= :pure (registry/lookup ext :my-custom-entry)))
      ;; Original entries preserved
      (is (= :pure (registry/lookup ext #'clojure.core/+)))))

  (testing "java method annotations"
    (let [reg (registry/default-registry)]
      (is (= :pure (registry/lookup reg ["java.lang.Math" 'sin])))
      (is (= :pure (registry/lookup reg ["clojure.lang.Numbers" 'add])))
      (is (= :pure (registry/lookup reg ["clojure.lang.RT" 'seq]))))))

;; ================================================================
;; Expression analysis
;; ================================================================

(deftest pure-expressions
  (testing "arithmetic is pure"
    (is (= :pure (b/analyze '(+ 1 2))))
    (is (= :pure (b/analyze '(* 3.0 (+ 1.0 2.0)))))
    (is (= :pure (b/analyze '(inc (dec 5))))))

  (testing "math functions are pure"
    (is (= :pure (b/analyze '(Math/sin 1.0))))
    (is (= :pure (b/analyze '(Math/sqrt (Math/pow 3.0 2.0))))))

  (testing "collection operations are pure"
    (is (= :pure (b/analyze '(assoc {:a 1} :b 2))))
    (is (= :pure (b/analyze '(conj [1 2] 3))))
    (is (= :pure (b/analyze '(get {:a 1} :a)))))

  (testing "constants are pure"
    (is (= :pure (b/analyze '42)))
    (is (= :pure (b/analyze '"hello")))
    (is (= :pure (b/analyze ':keyword)))
    (is (= :pure (b/analyze 'nil))))

  (testing "let bindings are pure when body is pure"
    (is (= :pure (b/analyze '(let [x 1 y 2] (+ x y))))))

  (testing "if is pure when all branches are pure"
    (is (= :pure (b/analyze '(if true 1 2)))))

  (testing "fn is pure when body is pure"
    (is (= :pure (b/analyze '(fn [x] (+ x 1)))))))

(deftest impure-expressions
  (testing "println is :io"
    (is (= :io (b/analyze '(println "hello")))))

  (testing "swap! is :mutation"
    (is (= :mutation (b/analyze '(swap! (atom 0) inc)))))

  (testing "reset! is :mutation"
    (is (= :mutation (b/analyze '(reset! (atom 0) 42)))))

  (testing "impurity propagates through let"
    (is (= :io (b/analyze '(let [x (println "side effect")] x)))))

  (testing "impurity propagates through if"
    (is (= :io (b/analyze '(if true (println "yes") 0))))))

(deftest unknown-callable-effects
  (doseq [form ['(callback x)
                '(let [f callback] (f x))
                '(let [f (identity callback)] (f x))
                '(letfn* [f callback] (f x))
                '(loop [f inc n 1]
                   (if (pos? n) (recur callback (dec n)) (f x)))
                '(mapv callback xs)
                '(let [map-alias mapv] (map-alias callback xs))
                '(reduce callback 0 xs)
                '(sort-by identity callback xs)
                '(apply callback xs)
                '(apply mapv [callback xs])
                '(into [] callback xs)]]
    (let [opts {:locals '#{callback x xs} :source-resolver nil}]
      (is (= :io (b/analyze form opts)) (pr-str form))
      (is (= (effect/effect :io #{:unknown-call})
             (b/analyze-full form opts))
          (pr-str form))))
  (is (= :io (b/analyze '(fn [callback x] (callback x)))))
  (is (= :pure (b/analyze 'callback {:locals '#{callback}}))
      "Reading a local is distinct from invoking it"))

(deftest known-callable-effects
  (doseq [form ['(let [f inc g f] (g 1))
                '(let [f (fn [x] (inc x))] (f 1))
                '(letfn [(step [n] (if (pos? n) (step (dec n)) n))] (step 4))
                '(letfn [(even-step [n] (if (zero? n) true (odd-step (dec n))))
                         (odd-step [n] (if (zero? n) false (even-step (dec n))))]
                   (even-step 4))
                '((fn self [n] (if (pos? n) (self (dec n)) n)) 4)
                '(mapv inc [1 2])
                '(mapv :id [{:id 1}])
                '(let [f inc] (mapv f [1]))
                '(reduce + 0 [1 2])
                '(apply inc [1])
                '(into [] [1])]]
    (is (= :pure (b/analyze form)) (pr-str form))
    (is (= effect/pure (b/analyze-full form)) (pr-str form)))
  (is (= (effect/effect :io)
         (b/analyze-full '(let [f println] (mapv f [1])))))
  (is (= (effect/effect :pure #{:random})
         (b/analyze-full '(let [f rand] (mapv f [1]))))))

(deftest local-mutation-expressions
  (testing "aset is :local"
    (is (= :local (b/analyze '(aset (int-array 10) 0 42)))))

  (testing "transient operations are :local"
    (is (= :local (b/analyze '(persistent! (conj! (transient []) 1)))))))

;; ================================================================
;; Var analysis
;; ================================================================

(defn- pure-helper [x] (+ x 1))
(defn- impure-helper [x] (println x) x)
(defn- random-helper [] (rand))

(declare recursive-neighbor)
(defn- recursive-root [depth]
  (when (pos? depth) (recursive-neighbor (dec depth)))
  (println depth))

(defn- recursive-neighbor [depth]
  (when (pos? depth) (recursive-root (dec depth))))

(deftest var-analysis
  (testing "known pure vars"
    (is (= :pure (b/analyze-var #'clojure.core/+)))
    (is (= :pure (b/analyze-var #'clojure.core/map))))

  (testing "known impure vars"
    (is (= :io (b/analyze-var #'clojure.core/println)))
    (is (= :mutation (b/analyze-var #'clojure.core/swap!))))

  (testing "user-defined pure function"
    (is (= :pure (b/analyze-var #'pure-helper))))

  (testing "user-defined impure function"
    (is (= :io (b/analyze-var #'impure-helper)))))

;; ================================================================
;; Compilability checks
;; ================================================================

(deftest compilability
  (testing "pure code is compilable for all targets"
    (is (b/compilable? :ad '(+ 1 2)))
    (is (b/compilable? :gpu '(+ 1 2)))
    (is (b/compilable? :sequential '(+ 1 2))))

  (testing "local mutation is OK for GPU, not for AD"
    (is (b/compilable? :gpu '(aset (int-array 10) 0 42)))
    (is (not (b/compilable? :ad '(aset (int-array 10) 0 42)))))

  (testing "global mutation is not OK for GPU"
    (is (not (b/compilable? :gpu '(swap! (atom 0) inc))))
    (is (b/compilable? :sequential '(swap! (atom 0) inc))))

  (testing "I/O is only OK for sequential/inline"
    (is (not (b/compilable? :gpu '(println "hi"))))
    (is (not (b/compilable? :parallel '(println "hi"))))
    (is (b/compilable? :sequential '(println "hi")))))

;; ================================================================
;; Feature flags
;; ================================================================

(deftest feature-flags
  (testing "throw adds :throws flag"
    (let [desc (b/analyze-full '(throw (Exception. "boom")))]
      (is (= :pure (:effect desc)))
      (is (contains? (:flags desc) :throws))))

  (testing "pure code has no flags"
    (let [desc (b/analyze-full '(+ 1 2))]
      (is (= :pure (:effect desc)))
      (is (empty? (:flags desc)))))

  (testing "throw in impure context preserves both"
    (let [desc (b/analyze-full '(do (println "x") (throw (Exception. "y"))))]
      (is (= :io (:effect desc)))
      (is (contains? (:flags desc) :throws))))

  (testing "GPU rejects :throws"
    (is (not (b/compilable? :gpu '(throw (Exception. "x"))))))

  (testing "AD accepts :throws (divergence is OK for AD)"
    (is (b/compilable? :ad '(throw (Exception. "x")))))

  (testing "rand adds :random flag"
    (let [desc (b/analyze-full '(rand))]
      (is (contains? (:flags desc) :random))))

  (testing "rand-int adds :random flag"
    (let [desc (b/analyze-full '(rand-int 10))]
      (is (contains? (:flags desc) :random))))

  (testing "sequential accepts everything"
    (is (b/compilable? :sequential '(do (println "x") (throw (Exception. "y")))))))

(deftest effect-descriptors
  (testing "effect-join combines levels and flags"
    (let [a (effect/effect :pure #{:throws})
          b (effect/effect :local #{:random})]
      (is (= {:effect :local :flags #{:throws :random}}
             (effect/effect-join a b)))))

  (testing "effect-join-all"
    (is (= effect/pure (effect/effect-join-all [])))
    (is (= {:effect :io :flags #{:throws}}
           (effect/effect-join-all
            [(effect/effect :pure #{:throws})
             (effect/effect :io)])))))

;; ================================================================
;; Context (explicit caching)
;; ================================================================

(deftest declared-effect-descriptors
  (let [trace-op (effect/effect :pure #{::trace-op})
        host-op (effect/effect :local #{::host-op})
        class-op (effect/effect :pure #{::class-op})
        registry (b/extend-registry (b/default-registry)
                                    {#'pure-helper trace-op
                                     ["java.lang.String" 'length] host-op
                                     "java.lang.String" class-op})
        ctx (b/make-context {:registry registry :source-resolver nil})
        body '(letfn [(step [n]
                        (if (zero? n)
                          (beichte.core-test/pure-helper 1)
                          (+ (.length "s") (step (dec n)))))]
                (step 2))]
    (is (= :local (b/analyze body ctx)))
    (is (= (effect/effect :local #{::trace-op ::host-op})
           (b/analyze-full body ctx)))
    (is (= trace-op (b/analyze-var-full #'pure-helper ctx)))
    (is (= class-op (b/analyze-full 'java.lang.String ctx)))
    (is (= :pure (b/analyze '(+ 1 2) ctx))))
  (is (thrown? clojure.lang.ExceptionInfo
               (b/make-registry {:op {:effect :pure :flags [:trace-op]}})))
  (is (thrown? clojure.lang.ExceptionInfo
               (b/make-registry {:op {:effect :unsupported :flags #{}}}))))

(deftest context-caching
  (testing "context reuses cached results"
    (let [ctx (b/make-context)]
      ;; First call analyzes pure-helper from source
      (is (= :pure (b/analyze-var #'pure-helper ctx)))
      ;; Second call hits cache (we verify by checking cache atom)
      (is (= :pure (b/analyze-var #'pure-helper ctx)))
      ;; Cache should contain the var
      (is (contains? @(:cache ctx) #'pure-helper))))

  (testing "without context, no cross-call caching"
    ;; Each call creates fresh analysis — no shared state
    (is (= :pure (b/analyze '(+ 1 2))))
    (is (= :io (b/analyze '(println "hi")))))

  (testing "context with custom registry"
    (let [reg (b/extend-registry (b/default-registry)
                                 {:my-entry :pure})
          ctx (b/make-context {:registry reg})]
      ;; Custom entry is visible through context
      (is (= :pure (get (:registry ctx) :my-entry)))))

  (testing "context caches var analysis across calls"
    (let [ctx (b/make-context)]
      (b/analyze-var #'pure-helper ctx)
      (b/analyze-var #'impure-helper ctx)
      ;; Both should be cached now
      (is (contains? @(:cache ctx) #'pure-helper))
      (is (contains? @(:cache ctx) #'impure-helper))
      ;; Cached values are correct
      (is (= :pure (b/analyze-var #'pure-helper ctx)))
      (is (= :io (b/analyze-var #'impure-helper ctx))))))

;; ================================================================
;; Public API surface
;; ================================================================

(deftest level-analysis-does-not-cache-empty-flags
  (let [ctx (b/make-context)]
    (b/analyze-var #'random-helper ctx)
    (is (contains? (:flags (b/analyze-var-full #'random-helper ctx)) :random))))

(deftest recursive-source-cache-keeps-transitive-effects
  (let [ctx (b/make-context)]
    (is (= :io (b/analyze-var #'recursive-root ctx)))
    (is (= :io (b/analyze-var #'recursive-neighbor ctx))))
  (let [ctx (b/make-context)]
    (is (= :io (:effect (b/analyze-var-full #'recursive-root ctx))))
    (is (= :io (:effect (b/analyze-var-full #'recursive-neighbor ctx))))))

(deftest public-api
  (testing "levels constant"
    (is (= [:pure :local :mutation :io] b/levels)))

  (testing "flags constant"
    (is (contains? b/flags :throws))
    (is (contains? b/flags :random))
    (is (contains? b/flags :reflects))
    (is (contains? b/flags :allocates)))

  (testing "join convenience"
    (is (= :mutation (b/join :local :mutation))))

  (testing "within-budget? convenience"
    (is (b/within-budget? :local :pure))
    (is (not (b/within-budget? :pure :local))))

  (testing "budget-for convenience"
    (is (= :pure (b/budget-for :ad)))))

(deftest string-conversion-contract
  (doseq [form ['(str "step-" 42) '(fn [x] (str x)) '(String/valueOf [1])
                '(let [convert str] (convert 42)) '(mapv str [1 2])]]
    (is (= :pure (b/analyze form {:source-resolver nil})) (pr-str form)))
  (doseq [form ['(str (println 1)) '(str (mapv println [1]))
                '(fn [f] (str (f))) '(String/valueOf (read-line))]]
    (is (= :io (b/analyze form {:source-resolver nil})) (pr-str form))))

(deftest captured-printing-has-open-dispatch
  (doseq [form ['(pr-str (with-meta [1 2] {:type :custom/printer}))
                '(format "%s" 1)
                '(String/format "%s" (object-array [1]))
                '(prn-str 1) '(print-str 1) '(println-str 1)
                '(let [printer pr-str] (printer 1))
                '(mapv pr-str [1 2])]]
    (is (= :io (b/analyze form {:source-resolver nil})) (pr-str form))))

(deftest invoking-an-unknown-ifn-via-interop
  (is (= :io (b/analyze '(fn [^clojure.lang.IFn f] (.applyTo f nil))
                        {:source-resolver nil}))))
