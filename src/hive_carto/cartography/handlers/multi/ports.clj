;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.ports
  "Ports for the carto batch subsystem. Protocols only - no implementation,
   no state, no I/O. Every layer above depends on these, never on a concrete
   adapter (DIP).

   Two roles, each sized to one reason to change (ISP):

   `ICommandDispatcher` is the single-op carto boundary seen as a role. The
   batch layer never names `tools/handle-codebase-map`; the host reifies this
   and hands it in.

   `IBatchStrategy` is how a validated op vector is executed. The set of
   strategies is OPEN - `multi.strategy/register!` admits a new one with no
   edit to the pipeline (OCP).")

;; =============================================================================
;; The single-op boundary, as a role
;; =============================================================================

(defprotocol ICommandDispatcher
  "The carto single-op entry point, plus the two questions the batch layer must
   ask about a command before it runs one."
  (dispatch [this params]
    "Run one carto command. `params` carries :command plus that command's own
     params. -> an MCP text result `{:type \"text\" :text json-string}`.")
  (canonical [this command]
    "Resolve a caller's command token to its canonical key, or nil when no such
     command exists. Separator- and prefix-insensitive, exactly as a lone call
     resolves it.")
  (mutating? [this canonical-command]
    "True when the canonical command writes files or rebuilds an index - the
     commands whose ORDER is load-bearing."))

;; =============================================================================
;; Execution strategy
;; =============================================================================

(defprotocol IBatchStrategy
  "How a validated op vector is turned into op rows.

   LSP contract, obeyed by every implementation:

   1. `admits?` returns nil when the strategy may run this batch, else a
      non-blank string naming the refusal. It NEVER throws and NEVER decides by
      silently changing behaviour.
   2. `execute` returns `{:results [OpRow ...]}`, optionally with
      `:stopped-after i`. `:results` is ordered by op index, and every row it
      contains carries the `:i` of the op it came from.
   3. `execute` never throws for an op-level failure: a failing op is a row
      with `:ok? false`.
   4. A strategy that refuses is not run; the caller falls back to the
      sequential baseline, which admits every batch."
  (strategy-id [this]
    "Keyword identifying this strategy, e.g. :sequential.")
  (admits? [this ops dispatcher]
    "nil when this strategy may run `ops`, else a refusal string.")
  (execute [this dispatcher shared ops]
    "-> {:results [OpRow ...] (:stopped-after i)?}"))
