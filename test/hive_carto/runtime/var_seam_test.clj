;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.runtime.var-seam-test
  "Invariant: a seam that names another var resolves THROUGH the var.

   Two shapes are checked over every loaded hive-carto namespace:
     alias-def    (def f other/f)        must be (def f #'other/f)
     dispatch map (def m {:k handler})   must be (def m {:k #'handler})

   Both are enumerated from the running image, never from a list kept by hand."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-dsl.result :as r]
            [clojure.java.io :as io]
            [clojure.string :as str]))

;; =============================================================================
;; Collect — every hive-carto namespace on the source path
;; =============================================================================

(def ^:private src-root "src")

(defn- path->ns
  [^java.io.File root ^java.io.File f]
  (let [rel (-> (.toPath root) (.relativize (.toPath f)) str)]
    (when (re-find #"\.cljc?$" rel)
      (-> rel
          (str/replace #"\.cljc?$" "")
          (str/replace "/" ".")
          (str/replace "_" "-")
          symbol))))

(defn- source-namespaces []
  (let [root (io/file src-root)]
    (when (.isDirectory root)
      (->> (file-seq root)
           (filter #(.isFile ^java.io.File %))
           (keep #(path->ns root %))
           (filter #(str/starts-with? (str %) "hive-carto"))
           sort))))

(defn- load-all!
  "-> {:loaded n :failures [[ns message] ...]}"
  []
  (reduce (fn [acc n]
            (try (require n) (update acc :loaded inc)
                 (catch Throwable e
                   (update acc :failures conj [(str n) (str (.getSimpleName (class e)) ": " (ex-message e))]))))
          {:loaded 0 :failures []}
          (source-namespaces)))

(defn- carto-vars
  "Vars of the PRODUCTION surface only — namespaces that exist under src/.

   Scoping matters: the test tree legitimately aliases production fns to reach
   them, and those aliases are not a production reload hazard. Including them
   would also make the verdict depend on whether the suite happened to load the
   test tree, which a gate must never do."
  []
  (let [src (set (source-namespaces))]
    (for [n (->> (all-ns) (map ns-name) (filter src))
          [_ v] (ns-interns n)
          :when (and (var? v) (try (bound? v) (catch Throwable _ false)))]
      v)))

(defn- fn-roots
  "fn value -> the hive-carto var holding it as its root, keyed by IDENTITY.
   An IdentityHashMap, not a map keyed by identityHashCode: that hash is not
   injective over thousands of fn objects, and a collision would attribute a
   handler to a var that never held it."
  ^java.util.IdentityHashMap [vars]
  (let [m (java.util.IdentityHashMap.)]
    (doseq [v vars :let [x @v] :when (fn? x)]
      (.put m x v))
    m))

(defn- identity-classes
  "vars -> the groups of vars whose roots are the SAME object. Buckets by
   identity hash, then splits each bucket with `identical?`: two distinct fns
   can share an identityHashCode, and grouping by the hash alone reported
   two unrelated defns as one frozen alias on 2026-09-11."
  [vars]
  (->> vars
       (group-by (fn [v] (System/identityHashCode @v)))
       vals
       (mapcat (fn [bucket]
                 (reduce (fn [classes v]
                           (if-let [i (first (keep-indexed
                                              (fn [i c] (when (identical? @(first c) @v) i))
                                              classes))]
                             (update classes i conj v)
                             (conj classes [v])))
                         []
                         bucket)))))

;; =============================================================================
;; Exemptions — each carries the REASON it is not a defect
;; =============================================================================

(def ^:private alias-exempt
  "Alias defs whose value must stay a VALUE, not a var: malli schemas, records
   and data tables are consumed positionally, and a Var is not any of them."
  {})

(def ^:private dispatch-exempt
  "Dispatch maps whose fn values must stay raw fns, with the reason.

   EMPTY, and that is the point: the one entry it held was
   `tools/tool-def`, exempted because hive-addon 0.3.x declared
   `[:handler {:optional true} fn?]` and `validate-addon` therefore refused a
   Var. hive-addon 1.0.0 declares `ifn?`, matching the precondition its own
   registry always had, so the exemption is lifted and the gate below now
   covers that entry like any other."
  {})

;; =============================================================================
;; Gate 0 — the sweep is non-vacuous: every source namespace actually loaded
;; =============================================================================

(deftest every-source-namespace-loads
  (testing "a swallowed load error would make gates 1 and 2 pass over an empty image"
    (let [{:keys [loaded failures]} (load-all!)]
      (is (empty? failures)
          (str "namespaces failed to load — gates 1/2 cannot see what did not load:\n"
               (str/join "\n" (map pr-str failures))))
      (is (> loaded 300)
          (str "only " loaded " namespaces loaded; the sweep is not covering the library")))))

;; =============================================================================
;; Gate 1 — no alias-def freezes a fn value
;; =============================================================================

(deftest alias-defs-resolve-through-the-var
  (testing "a (def f other/f) alias holds #'other/f, so a reload of other takes effect"
    (load-all!)
    (let [vars    (carto-vars)
          groups  (->> (identity-classes vars)
                       (filter #(> (count %) 1)))
          frozen  (for [g groups
                        :when (fn? @(first g))
                        v g
                        :let [nm (symbol (str (symbol v)))]
                        :when (not (contains? alias-exempt nm))]
                    nm)]
      (is (empty? (set frozen))
          (str "these vars share one fn OBJECT, so at most one of them can be the\n"
               "definition and the rest are frozen aliases; make each alias (def x #'ns/x):\n"
               (str/join "\n" (sort (set frozen))))))))

;; =============================================================================
;; Gate 2 — no dispatch map freezes a handler
;; =============================================================================

(deftest dispatch-maps-hold-vars
  (testing "a map value naming a hive-carto fn is stored as #'the-fn"
    (load-all!)
    (let [vars  (carto-vars)
          roots (fn-roots vars)
          bad   (for [v vars
                      :let [x @v
                            nm (symbol (str (symbol v)))]
                      :when (and (map? x) (not (contains? dispatch-exempt nm)))
                      [k value] x
                      :let [root (when (fn? value) (.get roots value))]
                      :when root]
                  [nm k (symbol (str (symbol root)))])]
      (is (empty? (set bad))
          (str "these dispatch entries capture a fn VALUE, so a reload of the handler\n"
               "cannot take effect; store the var instead (#'handler):\n"
               (str/join "\n" (map pr-str (sort-by first (set bad)))))))))

;; =============================================================================
;; Gate 4 — a registration-call arg holds the VAR, not a frozen fn value
;; =============================================================================

(def ^:private registry-keys
  "The registered keys whose entries the gate inspects: the detector registry
   plus the formula rewrite-strategy registry. A registry added later must be
   listed here, or the gate silently stops covering it."
  {:detectors  #'detectors/detectors
   :rewrites   (requiring-resolve 'hive-carto.cartography.formulas.rewrites/rewrite-strategies)})

(deftest registration-args-hold-vars
  (testing "a registry entry stores #'f, so a reload of the registered fn takes effect"
    (load-all!)
    (let [roots (fn-roots (carto-vars))
          store (fn [reg]
                  ;; a registry var holds an ATOM; deref to the map, and stay
                  ;; tolerant of a plain map registry so the gate cannot break
                  ;; on a shape change.
                  (let [v @reg] (if (instance? clojure.lang.IAtom v) @v v)))
          bad   (for [[registry-k reg] registry-keys
                      :when (var? reg)
                      [k entry] (store reg)
                      [slot value] (when (map? entry) entry)
                      :when (fn? value)
                      :let [root (.get roots value)]
                      :when root]
                  [registry-k k slot (symbol (str (symbol root)))])]
      (is (empty? (set bad))
          (str "these registry entries capture a fn VALUE, so a reload of the "
               "registered fn cannot take effect; store the var instead (#'f):\n"
               (str/join "\n" (map pr-str (sort-by (juxt first #(str (second %))) (set bad)))))))))

;; =============================================================================
;; Gate 5 — a rule table (vector of maps) holds the VAR, not a frozen fn value
;; =============================================================================

(deftest rule-tables-hold-vars
  (testing "a {:match f} entry inside a top-level vector stores #'f"
    (load-all!)
    (let [vars  (carto-vars)
          roots (fn-roots vars)
          bad   (for [v vars
                      :let [x @v
                            nm (symbol (str (symbol v)))]
                      :when (vector? x)
                      [i entry] (map-indexed vector x)
                      :when (map? entry)
                      [slot value] entry
                      :let [root (when (fn? value) (.get roots value))]
                      :when root]
                  [nm i slot (symbol (str (symbol root)))])]
      (is (empty? (set bad))
          (str "these rule-table entries capture a fn VALUE, so a reload of the "
               "named fn cannot take effect; store the var instead (#'f):\n"
               (str/join "\n" (map pr-str (sort-by (juxt first second) (set bad)))))))))

(deftest a-var-in-a-rule-table-routes
  (testing "ask/route calls a var-valued :match"
    (let [route (requiring-resolve 'hive-carto.cartography.ask/route)]
      (is (= :definition (:modality (route "a.b/c")))))))

(deftest registration-args-are-invokable-through-the-var
  (testing "the detector schema admits a Var, so storing #'f is not refused"
    (let [v #'detectors/register!]
      (is (ifn? v))
      (is (not (fn? v))
          "a Var is IFn but not fn? — the registry guard must be widened to ifn?/invokable?"))))

;; =============================================================================
;; Gate 3 — a Var is still callable, so no call site changes
;; =============================================================================

(deftest a-var-is-invokable
  (testing "storing #'f instead of f keeps every call site working"
    (let [v #'clojure.core/inc]
      (is (ifn? v))
      (is (= 2 (v 1)))
      (is (not (fn? v))
          "a Var is IFn but not fn? — a seam guarded by fn? must be widened to ifn?"))))

(deftest a-var-injected-as-a-port-is-installed-and-reported-available
  ;; The concrete consequence of the reminder above. Under `fn?` this failed
  ;; TWICE and neither failure threw: install! refused the map as
  ;; :carto/invalid-runtime-ports, and available? answered false for a
  ;; capability that was present, sending every caller down the degraded branch.
  (ports/with-ports {}
    (let [installed (ports/install! {:kg/infer-scope #'clojure.core/identity})]
      (testing "the schema admits a Var, so the install is not refused"
        (is (r/ok? installed)
            (str "install! rejected a var-valued port: "
                 (pr-str (:error installed)))))
      (testing "and the capability reports PRESENT, not absent"
        (is (ports/available? :kg/infer-scope)))
      (testing "and it is actually callable through the port"
        (is (= :x (ports/invoke! :kg/infer-scope :x))))))

  (testing "an absent capability is still absent — the widening did not make it vacuous"
    (ports/with-ports {}
      (is (not (ports/available? :kg/infer-scope)))))

  (testing "a non-invokable value is still refused"
    (ports/with-ports {}
      (is (r/err? (ports/install! {:kg/infer-scope "not invokable"}))))))
