;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.suggest.namers.role-token-test
  "Contract of the role-token namer: a cluster that shares a role but not a
   first token must get a name that identifies it, not `<ns>.extracted`
."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-carto.artisan.carto.suggest.namers.prefix :as prefix]
            [hive-carto.artisan.carto.suggest.namers.role-token :as rt]))

(def ^:private ctx {:source-ns "acme.core"})

(defn- name-of [namer qns] (p/suggest-name namer qns ctx))

(deftest the-degenerate-case-the-card-reported
  (let [qns ["acme.core/parse-request" "acme.core/decode-request" "acme.core/validate-request"]]
    (testing "the prefix namer has nothing to say — first tokens all differ"
      (is (= "acme.core.extracted" (name-of (prefix/->PrefixNamer) qns))))
    (testing "the role token names it"
      (is (= "acme.core.request" (name-of (rt/->RoleTokenNamer) qns))))))

(deftest a-real-shared-prefix-still-wins
  (testing "prefix gets first refusal, so existing suggestions do not move"
    (is (= "acme.core.parse"
           (name-of (rt/->RoleTokenNamer)
                    ["acme.core/parse-head" "acme.core/parse-body" "acme.core/parse-foot"]))))
  (testing "a multi-token prefix survives intact"
    (is (= "acme.core.parse-http"
           (name-of (rt/->RoleTokenNamer)
                    ["acme.core/parse-http-head" "acme.core/parse-http-body"])))))

(deftest a-token-needs-real-support
  (testing "a token only one member carries is not a role"
    (is (nil? (rt/role-token ["read-file" "write-socket" "close-pipe"]))))
  (testing "two of three is enough at the default half share"
    (is (= "file" (rt/role-token ["read-file" "write-file" "close-pipe"]))))
  (testing "the share is tunable and floors at two members"
    (is (nil? (rt/role-token ["read-file" "write-file" "close-pipe"] 1)))
    (is (nil? (rt/role-token ["only-file"])) "one member can never reach the floor")))

(deftest generic-tokens-never-name-a-module
  (testing "the how-it-is-written words are ignored"
    (is (= "session"
           (rt/role-token ["get-session-util" "make-session-util" "set-session-util"]))))
  (testing "a cluster of nothing but generic tokens yields no role"
    (is (nil? (rt/role-token ["get-util" "set-util" "make-util"]))
        "util is generic too — nothing identifying remains")))

(deftest naming-is-deterministic
  (let [qns ["acme.core/read-file-cache" "acme.core/write-cache-file"
             "acme.core/drop-file-cache"]]
    (testing "a tie between equally-supported tokens resolves the same way every time"
      (is (apply = (repeatedly 20 #(rt/role-token (map prefix/fn-name qns))))))
    (testing "and the winner is the longer token, then alphabetical"
      (is (= "cache" (rt/role-token (map prefix/fn-name qns)))))))

(deftest degenerate-input-falls-back-without-throwing
  (testing "empty, blank and nil clusters land on the documented fallback"
    (doseq [qns [[] nil [""]]]
      (is (= "acme.core.extracted" (name-of (rt/->RoleTokenNamer) qns))
          (pr-str qns)))))

(deftest registered-under-its-type-key
  (testing "make-namer resolves :role-token"
    (is (instance? hive_carto.artisan.carto.suggest.namers.role_token.RoleTokenNamer
                   (p/make-namer {:type :role-token})))))
