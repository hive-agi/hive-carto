;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.classpath-test
  "Trifecta + behavioural tests for the pure target-classpath provenance
   resolver."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]
            [hive-carto.cartography.formulas.classpath :as cp]))

(def trust
  {:home "/home/u"
   :materialized-roots ["/tmp/hive-formula-verify-abc"]
   :target-source-roots ["/work/shared/src"]
   :workspace-local-roots ["/work/libs/dsl"]})

(def base-input
  {:project-root "/work/proj"
   :aliases [:test]
   :trust trust})

(defn evidence-of
  [raw-entries]
  (cp/resolve-evidence (assoc base-input :raw-entries raw-entries)))

(def cases
  {:project-sources ["src" "test" "resources"]
   :materialized ["/tmp/hive-formula-verify-abc/out"]
   :local-root ["/work/libs/dsl/src"]
   :maven ["/home/u/.m2/repository/org/clojure/clojure/1.12.6/clojure-1.12.6.jar"]
   :gitlib ["/home/u/.gitlibs/libs/io.github.x/y/abc123/src"]
   :broad ["/home/u" "/home" "/" "/work"]
   :special ["/proc/self" "/dev/shm/x" "/sys/kernel" "/run/user/1000"]
   :config ["/home/u/.config/hive" "/home/u/.ssh" "/etc/ssl"]
   :home-other ["/home/u/Documents/src"]
   :untrusted ["/opt/elsewhere/src"]
   :escape ["../outside" "src/../../../etc"]
   :blank ["" "   "]
   :duplicates ["src" "/work/proj/src" "src/."]
   :mixed ["src" "/home/u/.ssh" "/opt/x"]
   :empty []})

(defn summarize
  [{:keys [status entries refused shortfalls project-root]}]
  {:status status
   :project-root project-root
   :admitted (mapv (juxt :path :provenance) entries)
   :refused (mapv (juxt :raw :reason) refused)
   :shortfalls shortfalls})

(def entry-gen
  (gen/elements
   (into ["src" "x/y" "" "../up" "/proc/1" "/etc/passwd" "/opt/z"
          "/home/u" "/work/libs/dsl/src" "/work/shared/src/a"
          "/home/u/.m2/repository/a/b/1/b-1.jar"
          "/home/u/.gitlibs/libs/o/n/sha/src"
          "/tmp/hive-formula-verify-abc/x"]
         [])))

(def input-gen (gen/vector entry-gen 0 12))

(defn evidence-invariants?
  [ev]
  (let [paths (map :path (:entries ev))]
    (and (m/validate cp/Evidence ev)
         (= (count paths) (count (set paths)))
         (every? #(str/starts-with? % "/") paths)
         (not-any? #(or (str/starts-with? % "/proc")
                        (str/starts-with? % "/etc")
                        (str/starts-with? % "/home/u/.ssh")
                        (= % "/home/u")
                        (= % "/"))
                   paths)
         (= (:classpath ev)
            (str/join java.io.File/pathSeparator paths))
         (if (= :resolved (:status ev))
           (and (empty? (:shortfalls ev)) (empty? (:refused ev)))
           (seq (:shortfalls ev))))))

(deftrifecta classpath-provenance
  hive-carto.cartography.formulas.classpath-test/evidence-of
  {:golden-path "test/golden/formulas/classpath/provenance.edn"
   :cases cases
   :xf summarize
   :gen input-gen
   :pred evidence-invariants?
   :property-type :pred
   :num-tests 200
   :mutations
   [["admit-everything"
     (fn [raw-entries]
       {:resolver cp/resolver-identity
        :status :resolved
        :project-root "/work/proj"
        :aliases [:test]
        :entries (mapv (fn [e] {:raw e :path e :provenance :scoped-target-source})
                       raw-entries)
        :refused []
        :shortfalls []
        :classpath (str/join java.io.File/pathSeparator raw-entries)})]
    ["drop-shortfalls"
     (fn [raw-entries]
       (assoc (evidence-of raw-entries) :status :resolved :shortfalls []))]]})

(deftest classification-by-provenance
  (let [ev (evidence-of (mapcat cases [:project-sources :materialized
                                       :local-root :maven :gitlib]))]
    (is (= :resolved (:status ev)))
    (is (= [:scoped-target-source :scoped-target-source :scoped-target-source
            :materialized-root :workspace-local-root :maven-artifact
            :gitlib-artifact]
           (mapv :provenance (:entries ev))))
    (is (= "/work/proj/src" (get-in ev [:entries 0 :path])))
    (is (cp/valid-evidence? ev))))

(deftest refusals-are-reasoned
  (testing "each refusal class"
    (is (= [[ "/home/u" :broad-mount] ["/home" :broad-mount]
            ["/" :broad-mount] ["/work" :broad-mount]]
           (:refused (summarize (evidence-of (:broad cases))))))
    (is (every? #{:special-mount}
                (map :reason (:refused (evidence-of (:special cases))))))
    (is (every? #{:config-mount}
                (map :reason (:refused (evidence-of (:config cases))))))
    (is (= [:home-mount]
           (mapv :reason (:refused (evidence-of (:home-other cases))))))
    (is (= [:untrusted-path]
           (mapv :reason (:refused (evidence-of (:untrusted cases))))))
    (is (= [:blank-entry :blank-entry]
           (mapv :reason (:refused (evidence-of (:blank cases))))))))

(deftest relative-entries-need-a-root
  (let [ev (cp/resolve-evidence {:project-root nil :aliases []
                                 :raw-entries ["src"] :trust trust})]
    (is (= :shortfall (:status ev)))
    (is (= [:unresolved-relative] (mapv :reason (:refused ev))))
    (is (some #{:project-root-unresolved} (:shortfalls ev)))))

(deftest escaping-relative-entries-are-not-admitted
  (let [ev (evidence-of (:escape cases))]
    (is (empty? (:entries ev)))
    (is (= :shortfall (:status ev)))))

(deftest canonicalize-fn-defeats-symlink-escape
  (let [ev (cp/resolve-evidence
            (assoc base-input
                   :raw-entries ["src"]
                   :canonicalize-fn (fn [p] (str/replace p "/work/proj/src"
                                                         "/etc/shadow-dir"))))]
    (is (= [:config-mount] (mapv :reason (:refused ev))))
    (is (empty? (:entries ev)))))

(deftest gate-maps-shortfall-by-mode
  (let [ok (evidence-of ["src"])
        bad (evidence-of ["/etc/passwd"])]
    (is (= :accepted (:verdict (cp/gate ok :preview))))
    (is (= :accepted (:verdict (cp/gate ok :apply))))
    (is (= :needs-review (:verdict (cp/gate bad :preview))))
    (is (= :refused (:verdict (cp/gate bad :apply))))
    (is (= :refused (:verdict (cp/gate ok :other))))))

(deftest spath-command-is-absolute-and-scrubbed
  (let [{:keys [ok]} (cp/spath-command {:executable "/usr/bin/clojure"
                                        :aliases [:test :dev]
                                        :project-root "/work/proj"
                                        :home "/home/u"})]
    (is (= ["/usr/bin/clojure" "-Spath" "-A:test:dev"] (:argv ok)))
    (is (= "/work/proj" (:dir ok)))
    (is (= #{"HOME" "PATH" "LANG"} (set (keys (:env ok)))))
    (is (not-any? #(str/starts-with? % "JAVA") (keys (:env ok)))))
  (is (= :executable-not-absolute
         (:error (cp/spath-command {:executable "clojure" :aliases []
                                    :project-root "/w" :home "/h"}))))
  (is (= :invalid-alias
         (:error (cp/spath-command {:executable "/usr/bin/clojure"
                                    :aliases [(keyword "a:b")]
                                    :project-root "/w" :home "/h"}))))
  (is (= :project-root-not-absolute
         (:error (cp/spath-command {:executable "/usr/bin/clojure"
                                    :aliases [] :project-root "rel"
                                    :home "/h"})))))

(deftest parse-classpath-drops-blanks
  (is (= ["a" "b"]
         (cp/parse-classpath (str "a" java.io.File/pathSeparator
                                  java.io.File/pathSeparator "b"
                                  java.io.File/pathSeparator)))))

(deftest resolver-protocol-adapts-to-fn
  (let [resolver (reify cp/ITargetClasspathResolver
                   (resolve-classpath [_ session opts]
                     (evidence-of (:entries session))))
        f (cp/resolver->fn resolver)]
    (is (= :resolved (:status (f {:entries ["src"]} {}))))))

(deftest broad-project-root-admits-nothing
  (doseq [root ["/" "/work" "/home/u" "/home" "/etc/x" "/proc/1" "/home/u/.ssh"]]
    (let [ev (cp/resolve-evidence
              (assoc base-input :project-root root :raw-entries ["src" "test"]))]
      (is (= :shortfall (:status ev)) root)
      (is (empty? (:entries ev)) root)
      (is (some #{:project-root-untrusted} (:shortfalls ev)) root)
      (is (cp/valid-evidence? ev) root))))

(deftest invalid-trust-home-fails-closed
  (let [ev (cp/resolve-evidence
            (assoc base-input :trust {:home "relative"} :raw-entries ["src"]))]
    (is (= :shortfall (:status ev)))
    (is (empty? (:entries ev)))
    (is (some #{:trust-invalid} (:shortfalls ev)))
    (is (cp/valid-evidence? ev))))

(deftest separator-in-path-and-throwing-canonicalizer-are-refused
  (let [ev (evidence-of [(str "src" java.io.File/pathSeparator "etc")])]
    (is (empty? (:entries ev)))
    (is (= [:invalid-path] (mapv :reason (:refused ev)))))
  (let [ev (cp/resolve-evidence
            (assoc base-input :raw-entries ["src"]
                   :canonicalize-fn (fn [_] (throw (ex-info "io" {})))))]
    (is (empty? (:entries ev)))
    (is (= [:invalid-path] (mapv :reason (:refused ev))))))
