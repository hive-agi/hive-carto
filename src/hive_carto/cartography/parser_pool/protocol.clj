;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.protocol
  "IParserPool — single ISP-aligned protocol for the warm parser pool.

   Three operations cover the whole surface:
     submit!  — dispatch a ParseJob; returns the reply-ch
     stats    — observation hatch (pending count, worker health)
     drain!   — graceful shutdown waiting for in-flight jobs

   No fat interface: scan-time and lifecycle code touch the same three
   methods. Polymorphism is reserved for swapping implementations
   (single-thread test stub, multi-worker prod, etc.).")

(defprotocol IParserPool
  "Closed surface for parser pool implementations."
  (submit!
    [pool job]
    "Dispatch ParseJob. Returns the job's reply-ch (a core.async chan that
     will receive exactly one ParseResult). Non-blocking unless the pool's
     dispatch buffer is full.")
  (stats
    [pool]
    "Snapshot of pool state:
       {:workers N
        :in-flight N      — jobs accepted, no result yet
        :submitted N      — total jobs submitted since start
        :completed N
        :errors N}
     Pure read; no side effects.")
  (drain!
    [pool]
    "Graceful shutdown. Stops accepting new jobs, waits for in-flight to
     complete, closes the dispatch channel. Idempotent — calling on a
     drained pool returns the final stats snapshot."))
