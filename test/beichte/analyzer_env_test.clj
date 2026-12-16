(ns beichte.analyzer-env-test
  (:require [beichte.analyze :as analyze]
            [beichte.core :as b]
            [clojure.test :refer [deftest is]]
            [clojure.tools.analyzer.env :as env]
            [clojure.tools.analyzer.jvm :as jvm]))

(deftest inline-refresh-is-scoped-to-one-analysis
  (let [build jvm/build-ns-map
        calls (atom 0)
        form '(+ (* 1 2) (* 3 4))]
    (with-redefs [jvm/build-ns-map (fn [] (swap! calls inc) (build))]
      (dotimes [_ 2]
        (is (= :pure (b/analyze form))))
      (is (= 2 @calls)))
    (let [updates (atom 0)
          outer (assoc @(jvm/global-env) :update-ns-map! #(swap! updates inc))]
      (env/with-env outer
        (is (= :pure (b/analyze form)))
        (is (pos? @updates))))))

(deftest namespace-lifecycle-and-working-map
  (let [name (gensym "beichte.scratch.")
        check #(is (= (jvm/build-ns-map) (:namespaces @env/*env*)))]
    (try
      (env/with-env (#'analyze/analysis-env)
        (swap! env/*env* assoc :namespaces {})
        (jvm/update-ns-map!)
        (check)
        (let [n (create-ns name)]
          (jvm/update-ns-map!)
          (check)
          (intern n 'x 1)
          (jvm/update-ns-map!)
          (check)
          (ns-unmap n 'x)
          (remove-ns name)
          (jvm/update-ns-map!)
          (check)))
      (finally (when (find-ns name) (remove-ns name))))))

(deftest expansion-can-change-aliases-and-interns
  (let [scope (create-ns (gensym "beichte.scope."))
        other (create-ns (gensym "beichte.other."))]
    (try
      (binding [*ns* scope]
        (refer 'clojure.core)
        (alias 'ops 'clojure.core)
        (let [original (intern scope 'target identity)
              replacement (atom nil)
              run (fn [form]
                    (b/analyze form (b/make-context
                                     {:source-resolver nil
                                      :registry (b/extend-registry (b/default-registry)
                                                                   {original :pure})})))]
          (intern other 'inc println)
          (is (= :pure (run '(ops/inc 1))))
          (is (= :pure (run '(target 1))))
          (let [m (intern scope 'switch (fn [_ _]
                                          (ns-unalias scope 'ops)
                                          (alias 'ops (ns-name other))
                                          '(ops/inc 1)))]
            (.setMacro m)
            (is (= :io (run '(switch))))
            (alter-var-root m (constantly (fn [_ _] '(clojure.core/inc 1))))
            (is (= :pure (run '(switch)))))
          (alter-meta! (intern scope 'replace-target identity)
                       assoc :inline (fn [x]
                                       (ns-unmap scope 'target)
                                       (reset! replacement (intern scope 'target println))
                                       (list 'target x)))
          (is (= :io (run '(replace-target 1))))
          (is (not (identical? original @replacement)))
          (is (= :io (run '(target 1))))))
      (finally
        (remove-ns (ns-name scope))
        (remove-ns (ns-name other))))))

(deftest imports-and-same-name-namespace-replacement
  (let [name (gensym "beichte.replace.")
        n (create-ns name)]
    (try
      (env/with-env (#'analyze/analysis-env)
        (.importClass n java.util.UUID)
        (jvm/update-ns-map!)
        (is (= java.util.UUID (get-in @env/*env* [:namespaces name :mappings 'UUID]))))
      (env/with-env (#'analyze/analysis-env)
        (remove-ns name)
        (let [replacement (intern (create-ns name) 'x 1)]
          (jvm/update-ns-map!)
          (is (identical? replacement (get-in @env/*env* [:namespaces name :mappings 'x])))
          (is (nil? (get-in @env/*env* [:namespaces name :mappings 'UUID])))))
      (finally (remove-ns name)))))
