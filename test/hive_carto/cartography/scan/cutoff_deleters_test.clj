;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cutoff-deleters-test
  "CWF-2 review round 2: every single-file deleter drops the deleted file's
   early-cutoff checkpoint (`scan.cutoff/forget-files!`), so identical bytes
   coming back later project instead of being cut off against a projection
   the deleter removed. One test per kind of deleter.

   Runs on `test-support.universe-fixture`: the stores are the host ports a
   real JVM uses, so the production checkpoint (`cutoff/default-checkpoint`,
   keyed by the live :carto store) is armed and every deleter runs
   unmodified. No with-redefs."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-carto.cartography.handlers.sync :as sync]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.scan.cutoff :as cutoff]
            [hive-carto.cartography.scan.reap :as reap]
            [hive-carto.cartography.scan.universe :as universe]
            [hive-carto.carto-editing.path-rewrite :as path-rewrite]
            [hive-carto.cartography.test-support.universe-fixture :as fx]))

(use-fixtures :each fx/with-universe-fixture)

(defn- checkpoint! [pid & files]
  (cutoff/-record! cutoff/default-checkpoint pid
                   (into {} (map (fn [f] [f {:sha "s" :stamp 1}])) files)))

(defn- checkpointed? [pid file]
  (some? (cutoff/-projected cutoff/default-checkpoint pid file)))

(deftest the-production-checkpoint-is-armed-in-the-fixture
  (let [{:keys [pid own]} fx/*fx*]
    (checkpoint! pid own)
    (is (checkpointed? pid own) "the live store token vouches for a recorded entry")
    (cutoff/forget-files! [own])
    (is (not (checkpointed? pid own)) "forget-files! drops it")))

(deftest forget-files-drops-only-the-named-files-under-every-project
  (let [{:keys [pid own app]} fx/*fx*]
    (checkpoint! pid own app)
    (checkpoint! "other-scope" own)
    (cutoff/forget-files! [own nil 3])
    (is (not (checkpointed? pid own)))
    (is (not (checkpointed? "other-scope" own)) "the deleter need not name the scan's pid")
    (is (checkpointed? pid app) "every other file keeps its checkpoint")
    (cutoff/forget-project! pid)))

(deftest delete-file-keep-on-disk-drops-the-checkpoint
  (let [{:keys [pid own app]} fx/*fx*]
    (checkpoint! pid own app)
    (testing "a dry run keeps it"
      (delete-file/delete-file! {:file own :scope pid :keep-on-disk true}
                                {:git-repo? (constantly false) :git-tracked? (constantly false)
                                 :retract-edges (fn [_] {:retracted 0})})
      (is (checkpointed? pid own)))
    (delete-file/delete-file! {:file own :scope pid :i-mean-it true :keep-on-disk true}
                              {:git-repo? (constantly false) :git-tracked? (constantly false)
                               :retract-edges (fn [_] {:retracted 0})})
    (is (not (checkpointed? pid own)) "the reaped file projects again")
    (is (.exists (java.io.File. ^String own)) "and stays on disk")
    (is (checkpointed? pid app))
    (cutoff/forget-project! pid)))

(deftest scan-reap-drops-the-checkpoints-of-the-files-it-reaps
  (let [{:keys [pid own removed]} fx/*fx*]
    (checkpoint! pid own removed)
    (reap/reap-deleted-files! pid {:deleted-paths #{removed}})
    (is (not (checkpointed? pid removed)) "reap-deleted-files! (through sweep-deleted-files!)")
    (is (checkpointed? pid own))
    (testing "reap-orphan-files! over the index's own file set"
      (checkpoint! pid removed)
      (reap/reap-orphan-files! pid {:list-fn (constantly [removed own])})
      (is (not (checkpointed? pid removed)))
      (is (checkpointed? pid own) "a file on disk is no orphan"))
    (cutoff/forget-project! pid)))

(deftest a-partial-retraction-keeps-the-checkpoint
  (testing "only a whole-file retraction (empty keep set) forgets; a modified
            file's vanished-form sweep runs inside the pass that re-records it"
    (let [{:keys [pid own app]} fx/*fx*]
      (checkpoint! pid own app)
      (reconcile/retract-file-snippets! pid {own #{"demo.core/greet"} app #{}})
      (is (checkpointed? pid own))
      (is (not (checkpointed? pid app)))
      (cutoff/forget-project! pid))))

(deftest sync-removal-of-a-missing-file-drops-its-checkpoint
  (let [{:keys [root pid own removed]} fx/*fx*]
    (checkpoint! pid own removed)
    (sync/sync-scope!* fx/sync-deps {:scope root})
    (is (not (checkpointed? pid removed)) "the file gone from disk is reaped and forgotten")
    (cutoff/forget-project! pid)))

(deftest universe-retract-files-drops-the-checkpoints
  (let [{:keys [pid own removed]} fx/*fx*]
    (checkpoint! pid own removed)
    (universe/retract-files! pid [removed]
                             {:sweep-fn (fn [_ _] {:retracted 0 :retracted-ids []})
                              :edges-fn (fn [_ _] {:retracted 0})})
    (is (not (checkpointed? pid removed)) "even with an injected sweep, the reap forgets")
    (is (checkpointed? pid own))
    (cutoff/forget-project! pid)))

(deftest a-path-rewrite-forgets-old-and-new-paths
  (let [{:keys [pid own]} fx/*fx*
        moved (str own ".moved")]
    (checkpoint! pid own moved)
    (is (= 2 (#'path-rewrite/forget-rekeyed! [{:kind :entry :old own :new moved}])))
    (is (not (checkpointed? pid own)))
    (is (not (checkpointed? pid moved)))
    (cutoff/forget-project! pid)))
