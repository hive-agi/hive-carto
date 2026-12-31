;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics.ports
  "L1 ports (DIP) for macro-grammar discovery and installation.

   A source answers WHICH grammars a scope contributes; a registry is the
   parser-side store they are installed into. Both are injected, so the pure
   fold and the precedence rule are testable against stubs with no filesystem,
   no classpath and no global registry.")

(defprotocol IMacroGrammarSource
  "Contributor of macro grammars for one scan context."
  (-grammars [source ctx]
    "Registrations this source contributes for `ctx`
     ({:project-dir str :dependency-entries {qn -> entry}}), keyed by head.
     Returns {} when the source has nothing to say; never throws."))

(defprotocol IGrammarRegistry
  "The parser-side store a grammar is installed into."
  (-registered [registry head]
    "Semantics value currently bound to `head`, or nil.")
  (-install! [registry head semantics]
    "Bind `head` to `semantics`, replacing any prior binding."))
