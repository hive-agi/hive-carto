(ns hive-carto.mangle.kernel-fixtures
  (:require [hive-carto.mangle.kernel :as kernel]))

(def base-request
  {:kernel/qns #{"secret.kernel/a" "secret.kernel/b" "secret.kernel/c"
                  "secret.kernel/d"}
   :kernel/private-qns #{"secret.kernel/a" "secret.kernel/b" "secret.kernel/c"
                         "secret.kernel/d"}
   :kernel/in-scope #{"secret.kernel/a" "secret.kernel/b" "secret.kernel/c"
                       "secret.kernel/d" "public.api/run"}
   :kernel/callee-idx {"secret.kernel/a" #{"secret.kernel/b"}
                       "secret.kernel/b" #{"secret.kernel/c"}
                       "secret.kernel/c" #{"secret.kernel/d"}
                       "secret.kernel/d" #{}}
   :kernel/portable-qns #{"secret.kernel/a" "secret.kernel/b"
                           "secret.kernel/c" "secret.kernel/d"}
   :kernel/reserved-names #{"run"}
   :mint/customer-id "acme"
   :mint/coordinate "io.github.hive-agi:hive-carto"
   :mint/version "0.5.2"
   :mint/server-key "server-only-test-key"})

(def hmac-vector
  (kernel/prf-hex "key" "The quick brown fox jumps over the lazy dog"))

(def base-plan (kernel/plan base-request))
