;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.scaffold-fixture
  "A real source namespace for test-scaffold-test's compile check. The rendered
   test skeleton `:require`s its source ns, so the fixture must be loadable from
   the classpath; a `create-ns` in the test is not, because `require` looks for
   a file.")

(defn one [x] x)

(defn pair ([a] a) ([a b] [a b]))

(defn zero [] :z)
