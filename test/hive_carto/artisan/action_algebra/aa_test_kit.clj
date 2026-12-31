;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.aa-test-kit
  "Reusable test kit for Action Algebra + carto EFFECTFUL round-trips.

   Automates what used to be manual nREPL probing: spin up an ephemeral fixture
   namespace ON THE CLASSPATH (under src/.../scratch, the only :path) so the real
   `behavior-iso/reload-changed-namespaces!` path actually fires, build a
   CartoPatch against it, drive a verb (commit! / verify-merge!), and report the
   verdict alongside whether disk bytes and the live var image were restored.

   `verify-merge!` ALWAYS rolls back, so its round-trips are side-effect-free and
   ideal for repeatable assertions (both divergent AND verified cases restore
   fully). commit! keeps the change on a verified commit (and touches the store),
   so the kit only offers its clean DIVERGENT round-trip for regression."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.merge-apply :as ma]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

;; =============================================================================
;; Ephemeral fixture lifecycle  (ns on the classpath so :reload resolves it)
;; =============================================================================

(def fixture-prefix
  "All fixture nses live under this prefix so they map to <src>/hive_carto/
   scratch/<leaf>.clj — a classpath-resolvable file `require ... :reload` finds."
  "hive-carto.scratch")

(defn fixtures-dir
  "The on-classpath directory fixture files are written to, derived from a known
   source file's resource URL (portable across checkouts; dev/source only)."
  []
  (let [src (-> (io/resource "hive_carto/artisan/carto/kernel/patch.clj")
                .toURI io/file
                .getParentFile .getParentFile .getParentFile
                .getParentFile .getParentFile)] ;; …/src
    (io/file src "hive_carto" "scratch")))

(defn- leaf->file [leaf]
  (io/file (fixtures-dir) (str (str/replace (name leaf) "-" "_") ".clj")))

(defn sweep-fixtures!
  "Delete every *.clj left in the scratch dir (crash-litter cleanup). Returns the
   count removed. Safe to call any time."
  []
  (let [d (fixtures-dir)]
    (if (.isDirectory d)
      (count (for [f (.listFiles d)
                   :when (str/ends-with? (.getName f) ".clj")
                   :when (.delete f)] f))
      0)))

(defn- scratch-snapshot
  "{file content} of every *.clj in the scratch dir right now."
  []
  (let [d (fixtures-dir)]
    (if (.isDirectory d)
      (into {} (for [f (.listFiles d)
                     :when (str/ends-with? (.getName f) ".clj")]
                 [f (slurp f)]))
      {})))

(defn preserving-scratch
  "A :once fixture: sweep the scratch dir, run the suite, sweep again, then put
   back every file the dir held before the run, byte for byte. The scratch dir
   lives under src/, so a file there may be TRACKED (one is:
   hive_carto/scratch/vm_div.clj, which is also the vm-div fixture's own path);
   a bare sweep deletes it from the checkout. The suite must leave the dir as
   it found it."
  [run]
  (let [snapshot (scratch-snapshot)]
    (try
      (sweep-fixtures!)
      (run)
      (finally
        (sweep-fixtures!)
        (doseq [[f content] snapshot]
          (io/make-parents f)
          (spit f content))))))

(defn make-fixture!
  "Write + (:reload) require an ephemeral fixture ns `<fixture-prefix>.<leaf>`
   whose body is `forms-str` (top-level forms; the ns form is prepended). Returns
   a handle {:ns :file :qn :call}. Caller MUST `destroy-fixture!` — `with-fixture`
   does it in a finally."
  [leaf forms-str]
  (let [ns-sym (symbol (str fixture-prefix "." (name leaf)))
        file   (leaf->file leaf)]
    (io/make-parents file)
    (spit file (str ";; EPHEMERAL AA TEST FIXTURE — auto-deleted, do not commit.\n"
                    "(ns " ns-sym ")\n\n" forms-str "\n"))
    (require ns-sym :reload)
    {:ns   ns-sym
     :file (str file)
     :qn   (fn [n] (str ns-sym "/" n))
     ;; resolve fresh on EVERY call so we observe the verb's mid-run reloads
     :call (fn [n & args] (apply @(requiring-resolve (symbol (str ns-sym) n)) args))}))

(defn destroy-fixture! [h]
  (some-> (:file h) io/file .delete)
  (some-> (:ns h) remove-ns))

(defmacro with-fixture
  "Bind `binding` to a fixture handle for ns `<prefix>.<leaf>` containing
   `forms-str`; run body; ALWAYS delete the file + remove-ns afterwards."
  [[binding leaf forms-str] & body]
  `(let [~binding (make-fixture! ~leaf ~forms-str)]
     (try ~@body (finally (destroy-fixture! ~binding)))))

;; =============================================================================
;; Patch builders
;; =============================================================================

(defn replace-form-patch
  "A single-op :patch/replace-form CartoPatch replacing `qn`'s form in `file`
   with `new-body` (a full defn string). Explicit :file means no scope/carto
   index is needed to resolve it."
  [qn new-body file]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body new-body :file file}))

;; =============================================================================
;; Round-trip runners — verdict + did-it-leave-a-trace
;; =============================================================================

(defn- restoration [h fn-name probe-args disk0 pre]
  {:disk-restored?  (= disk0 (slurp (:file h)))
   :image-restored? (= pre (apply (:call h) fn-name probe-args))})

(defn- samples-map
  "Build the `:samples-by-qn` arg: explicit samples when given, else `{}` so the
   verb's auto-gen (fdef-driven, B2) drives the behavioural leg. An empty vec is
   treated as 'auto-gen' — `{qn []}` would otherwise be a non-empty map of no
   samples (auto-fill skips qns that already carry an entry)."
  [qn samples]
  (if (seq samples) {qn samples} {}))

(defn verify-merge-roundtrip
  "Dry-run a replace-form on fixture `h`'s `fn-name` (-> `new-body`) through
   `ma/verify-merge!` with `samples` ([[arg…] …]) and report the verdict plus
   disk/image restoration probed at `probe-args`. verify-merge! always rolls
   back, so BOTH outcomes should restore fully.

   => {:verdict :behavior :samples-run :n-faults :disk-restored? :image-restored?}"
  [h fn-name new-body samples probe-args]
  (let [qn    ((:qn h) fn-name)
        disk0 (slurp (:file h))
        pre   (apply (:call h) fn-name probe-args)
        vd    (ma/verify-merge! (replace-form-patch qn new-body (:file h))
                                {:samples-by-qn (samples-map qn samples) :file-of {qn (:file h)}})]
    (merge {:verdict     (:verdict vd)
            :behavior    (:behavior vd)
            :samples-run (:samples-run vd)
            :n-faults    (count (:faults vd))}
           (restoration h fn-name probe-args disk0 pre))))

(defn commit-divergent-roundtrip
  "Drive real `commit!` over a replace-form on fixture `h`'s `fn-name` that is
   EXPECTED to diverge (so commit! blocks + rolls back + appends nothing — no
   store mutation). Reports the violation + restoration.

   => {:error :verdict :rolled-back? :disk-restored? :image-restored? :result}"
  [h fn-name new-body samples probe-args]
  (let [qn      ((:qn h) fn-name)
        disk0   (slurp (:file h))
        pre     (apply (:call h) fn-name probe-args)
        verdict {:law    {:ok? true}
                 :action {:adt/type :Action :adt/variant :action/rename-symbol :qn qn}
                 :patch  (replace-form-patch qn new-body (:file h))}
        res     (commit/commit! verdict
                                {:samples-by-qn (samples-map qn samples) :file-of {qn (:file h)} :callers {}})]
    (merge {:error        (:error res)
            :verdict      (get-in res [:verification :verdict])
            :rolled-back? (:rolled-back? res)
            :result       res}
           (restoration h fn-name probe-args disk0 pre))))
