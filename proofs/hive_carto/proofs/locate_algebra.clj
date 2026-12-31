(ns hive-carto.proofs.locate-algebra
  "locate-leaf index<->locate agreement — proved + kernel-verified in the
   ansatz Lean-4 kernel (CARTO-VERIFY :proof rung).

   Model: an edn key path is a (List Nat) of encoded-segment tokens; childPath
   is the shared path-extension both walks use (parse-edn-tree emission and
   locate-key-path descent build child paths through the SAME expression);
   isPrefix is locate's descent guard; listApp models the emitted descendant
   path (ancestor ++ rest).

   Proves the agreement obligations — the only places the two walks could
   diverge, since the tree recursion is literally shared code:
   - :prune/soundness   locate_prunes_sound — the descent guard never prunes
                        the ancestor spine of an indexed target (isPrefix p
                        (listApp p q) = true, forall p q).
   - :prune/uniqueness  locate_branch_unique — two sibling child paths both
                        prefixing one target have equal segments (forall p s
                        t k), so descent cannot take a wrong branch when
                        sibling keys encode injectively.
   - :match/refl        prefix_refl — the guard accepts the exact node.

   Needs an Init store with List/Bool/Nat recursors + Nat.beq_refl +
   Nat.eq_of_beq_eq_true (init.ndjson or mathlib).

   Usage (load-file this from an ansatz-classpath REPL):
     (hive-carto.proofs.locate-algebra/install!)
     (hive-carto.proofs.locate-algebra/verify!)

   Persisted snapshot: proofs/exports/locate-algebra-proofs.cbor
   (hive-ansatz persistence, CBOR codec, written on ansatz 0.2.715: the three
   definitions, their generated equation lemmas and matchers, and the six
   theorems, 29 declarations. The generated ones must be in the file: the
   proof terms name them, and a cold import without them fails re-verification.
   Import recipe in hive memory, tag
   locate-algebra-snapshot: load-init! + wf lex/sizeof preludes, then
   hive-ansatz.persistence/import! -> :all-verified true)."
  (:require [ansatz.core :as a]
            [ansatz.kernel.env :as env]
            [ansatz.kernel.name :as nm]))

(defn- has? [s] (some? (env/lookup (a/env) (nm/from-string s))))

(defn- install-one!
  "Install `form` (an a/defn or a/theorem) under name `nm` unless already present."
  [nm form]
  (when-not (has? nm) (eval form))
  nm)

;; ── Collect — domain vocabulary ───────────────────────────────────────────────

(defn- def-child-path! []
  (install-one! "childPath"
    '(ansatz.core/defn childPath [p :- (List Nat), s :- Nat] (List Nat)
       (match-as p (List Nat) (List Nat)
         (nil (List.cons s (List.nil Nat)))
         (cons [x p'] (List.cons x (childPath p' s)))))))

(defn- def-is-prefix! []
  (install-one! "isPrefix"
    '(ansatz.core/defn isPrefix [p :- (List Nat), k :- (List Nat)] Bool
       (match-as p (List Nat) Bool
         (nil (Bool.true))
         (cons [x p']
           (match-as k (List Nat) Bool
             (nil (Bool.false))
             (cons [y k'] (Bool.and (Nat.beq x y) (isPrefix p' k')))))))))

(defn- def-list-app! []
  (install-one! "listApp"
    '(ansatz.core/defn listApp [xs :- (List Nat), ys :- (List Nat)] (List Nat)
       (match-as xs (List Nat) (List Nat)
         (nil ys)
         (cons [x xs'] (List.cons x (listApp xs' ys)))))))

;; ── Helper lemmas ─────────────────────────────────────────────────────────────

(defn- prove-beq-both-eq! []
  (install-one! "beq_both_eq"
    '(ansatz.core/theorem beq_both_eq [a :- Nat, b :- Nat, c :- Nat]
       (=> (= Bool ((Nat.beq a) c) (Bool.true))
           (=> (= Bool ((Nat.beq b) c) (Bool.true))
               (= Nat a b)))
       (intro h1) (intro h2)
       (have e1 (= Nat a c) (Nat.eq_of_beq_eq_true h1))
       (have e2 (= Nat b c) (Nat.eq_of_beq_eq_true h2))
       (rewrite e1) (rewrite e2) (rfl))))

(defn- prove-and-true-left! []
  (install-one! "and_true_left"
    '(ansatz.core/theorem and_true_left [a :- Bool, b :- Bool]
       (=> (= Bool ((Bool.and a) b) (Bool.true)) (= Bool a (Bool.true)))
       (cases a)
       (all_goals (intro h))
       (all_goals (try (rfl)))
       (all_goals (try (exact (Bool.noConfusion h)))))))

(defn- prove-and-true-right! []
  (install-one! "and_true_right"
    '(ansatz.core/theorem and_true_right [a :- Bool, b :- Bool]
       (=> (= Bool ((Bool.and a) b) (Bool.true)) (= Bool b (Bool.true)))
       (cases a)
       (all_goals (intro h))
       (all_goals (try (exact h)))
       (all_goals (try (exact (Bool.noConfusion h)))))))

;; ── Agreement laws ────────────────────────────────────────────────────────────

(defn- prove-prefix-refl! []
  (install-one! "prefix_refl"
    '(ansatz.core/theorem prefix_refl [p :- (List Nat)]
       (= Bool ((isPrefix p) p) (Bool.true))
       (induction p)
       (all_goals (simp_all [isPrefix Nat.beq_refl])))))

(defn- prove-prunes-sound! []
  (install-one! "locate_prunes_sound"
    '(ansatz.core/theorem locate_prunes_sound [p :- (List Nat), q :- (List Nat)]
       (= Bool ((isPrefix p) ((listApp p) q)) (Bool.true))
       (induction p)
       (all_goals (simp_all [isPrefix listApp Nat.beq_refl])))))

(defn- prove-branch-unique! []
  (install-one! "locate_branch_unique"
    '(ansatz.core/theorem locate_branch_unique
       [s :- Nat, t :- Nat, p :- (List Nat), k :- (List Nat)]
       (=> (= Bool ((isPrefix ((childPath p) s)) k) (Bool.true))
           (=> (= Bool ((isPrefix ((childPath p) t)) k) (Bool.true))
               (= Nat s t)))
       (revert k)
       (induction p)
       (all_goals (intro k))
       (all_goals (cases k))
       (all_goals (try (rewrite childPath.eq_1))) (all_goals (try (rewrite childPath.eq_1)))
       (all_goals (try (rewrite childPath.eq_2))) (all_goals (try (rewrite childPath.eq_2)))
       (all_goals (try (rewrite isPrefix.eq_2))) (all_goals (try (rewrite isPrefix.eq_2)))
       (all_goals (try (rewrite isPrefix.eq_3))) (all_goals (try (rewrite isPrefix.eq_3)))
       (all_goals (try (rewrite isPrefix.eq_1))) (all_goals (try (rewrite isPrefix.eq_1)))
       (all_goals (try (rewrite Bool.and_true))) (all_goals (try (rewrite Bool.and_true)))
       (all_goals (intro h1))
       (all_goals (try (intro h2)))
       (all_goals (try (exact (Bool.noConfusion h1))))
       (exact (beq_both_eq s t _ h1 h2))
       ;; induction and cases leave their names inaccessible; the last five
       ;; here are p's head, tail and hypothesis, then k's head and tail.
       (rename_i ph pt ih_tail kh kt)
       (exact (ih_tail _ (and_true_right _ _ h1) (and_true_right _ _ h2))))))

(defn install!
  "Install the development into the current env (idempotent). Returns :installed."
  []
  (def-child-path!) (def-is-prefix!) (def-list-app!)
  (prove-beq-both-eq!) (prove-and-true-left!) (prove-and-true-right!)
  (prove-prefix-refl!) (prove-prunes-sound!) (prove-branch-unique!)
  :installed)

(def ^:private theorems
  ["beq_both_eq" "and_true_left" "and_true_right"
   "prefix_refl" "locate_prunes_sound" "locate_branch_unique"])

(defn verify!
  "Kernel check-constant on each theorem. Returns {:all-verified bool :results {..}}."
  []
  (let [e (a/env)
        results (into {}
                      (for [s theorems]
                        (let [ci (env/lookup e (nm/from-string s))]
                          [s (boolean (and ci (env/verifies? e (.type ci) (.value ci))))])))]
    {:all-verified (every? val results)
     :results results}))
