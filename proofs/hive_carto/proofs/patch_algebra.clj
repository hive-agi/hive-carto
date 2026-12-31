(ns hive-carto.proofs.patch-algebra
  "CartoPatch algebra laws — proved + kernel-verified in the ansatz Lean-4 kernel.
   Model: a patch is a (List Nat) of op-codes; pconcat is patch concatenation;
   addop k / rmop k encode add-require / remove-require on anchor k;
   scancel is right-fold inverse-pair cancellation (the simplify fixpoint);
   reduced is the no-adjacent-cancelling-pair predicate.

   Proves the carto patch-algebra laws:
   - :monoid/identity-left   pconcat_nil_left
   - :monoid/identity-right  pconcat_nil_right
   - :monoid/associativity   pconcat_assoc
   - :cancel/add-remove-require  cancel_pair_scancel
   - :idempotence/simplify   scancel_idem (via scancel_reduced + scancel_fixed)

   Needs an Init store with List/Bool/Nat recursors + Nat.mul_mod_right +
   Nat.beq_refl (init.ndjson or mathlib).

   Usage (load-file this from an ansatz-classpath REPL):
     (hive-carto.proofs.patch-algebra/install!)
     (hive-carto.proofs.patch-algebra/verify!)"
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

(defn- def-pconcat! []
  (install-one! "pconcat"
    '(ansatz.core/defn pconcat [p :- (List Nat), q :- (List Nat)] (List Nat)
       (match-as p (List Nat) (List Nat)
         (nil q)
         (cons [h t] (List.cons Nat h (pconcat t q)))))))

(defn- def-addop! []
  (install-one! "addop"
    '(ansatz.core/defn addop [k :- Nat] Nat (Nat.mul 2 k))))

(defn- def-rmop! []
  (install-one! "rmop"
    '(ansatz.core/defn rmop [k :- Nat] Nat (Nat.succ (Nat.mul 2 k)))))

(defn- def-cancels! []
  (install-one! "cancels"
    '(ansatz.core/defn cancels [x :- Nat, y :- Nat] Bool
       (Bool.and (Nat.beq (Nat.mod x 2) 0) (Nat.beq y (Nat.succ x))))))

(defn- def-scancel! []
  (install-one! "scancel"
    '(ansatz.core/defn scancel [p :- (List Nat)] (List Nat)
       (match-as p (List Nat) (List Nat)
         (nil (List.nil Nat))
         (cons [h t]
           (match-as (scancel t) (List Nat) (List Nat)
             (nil (List.cons Nat h (List.nil Nat)))
             (cons [s ss] (if (cancels h s) ss
                              (List.cons Nat h (List.cons Nat s ss))))))))))

(defn- def-reduced! []
  (install-one! "reduced"
    '(ansatz.core/defn reduced [p :- (List Nat)] Bool
       (match-as p (List Nat) Bool
         (nil Bool.true)
         (cons [h t]
           (match-as t (List Nat) Bool
             (nil Bool.true)
             (cons [s ss] (if (cancels h s) Bool.false (reduced t)))))))))

(defn- def-push! []
  (install-one! "push"
    '(ansatz.core/defn push [h :- Nat, r :- (List Nat)] (List Nat)
       (match-as r (List Nat) (List Nat)
         (nil (List.cons Nat h (List.nil Nat)))
         (cons [s ss] (if (cancels h s) ss
                          (List.cons Nat h (List.cons Nat s ss))))))))

;; ── Monoid laws ───────────────────────────────────────────────────────────────

(defn- prove-nil-left! []
  (install-one! "pconcat_nil_left"
    '(ansatz.core/theorem pconcat_nil_left [q :- (List Nat)]
       (= (List Nat) (pconcat (List.nil Nat) q) q)
       (exact (pconcat.eq_1 q)))))

(defn- prove-nil-right! []
  (install-one! "pconcat_nil_right"
    '(ansatz.core/theorem pconcat_nil_right [p :- (List Nat)]
       (= (List Nat) (pconcat p (List.nil Nat)) p)
       (induction p) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (try (exact (pconcat.eq_1 (List.nil Nat)))))
       (rewrite pconcat.eq_2) (rewrite ih_tail) (rfl))))

(defn- prove-assoc! []
  (install-one! "pconcat_assoc"
    '(ansatz.core/theorem pconcat_assoc [a :- (List Nat), b :- (List Nat), c :- (List Nat)]
       (= (List Nat) (pconcat (pconcat a b) c) (pconcat a (pconcat b c)))
       (induction a) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (try (rewrite pconcat.eq_1) (rewrite pconcat.eq_1) (rfl)))
       (rewrite pconcat.eq_2) (rewrite pconcat.eq_2) (rewrite pconcat.eq_2)
       (rewrite ih_tail) (rfl))))

;; ── Cancellation law ──────────────────────────────────────────────────────────

(defn- prove-cancels-pair! []
  (install-one! "cancels_pair"
    '(ansatz.core/theorem cancels_pair [k :- Nat]
       (= Bool (cancels (addop k) (rmop k)) Bool.true)
       (unfold cancels) (unfold addop) (unfold rmop)
       (have h0 (= Nat (Nat.mod (Nat.mul 2 k) 2) 0) (Nat.mul_mod_right 2 k))
       (rewrite h0)
       (rewrite (Nat.beq_refl 0))
       (rewrite (Nat.beq_refl (Nat.succ (Nat.mul 2 k))))
       (rfl))))

(defn- prove-cancel-pair-scancel! []
  (install-one! "cancel_pair_scancel"
    '(ansatz.core/theorem cancel_pair_scancel [k :- Nat]
       (= (List Nat) (scancel (List.cons Nat (addop k) (List.cons Nat (rmop k) (List.nil Nat))))
          (List.nil Nat))
       (rewrite scancel.eq_2) (rewrite scancel.eq_2) (rewrite scancel.eq_1)
       (dsimp)
       (rewrite (cancels_pair k))
       (dsimp))))

;; ── Idempotence development ───────────────────────────────────────────────────
;; scancel (h::t) factors through push, whose eq lemmas + cases drive everything:
;; scancel_reduced (output is reduced) + scancel_fixed (identity on reduced)
;; compose into scancel_idem.

(defn- prove-scancel-push! []
  (install-one! "scancel_push"
    '(ansatz.core/theorem scancel_push [h :- Nat, t :- (List Nat)]
       (= (List Nat) (scancel (List.cons Nat h t)) (push h (scancel t)))
       (rewrite scancel.eq_2) (unfold push) (dsimp))))

(defn- prove-reduced-tail! []
  (install-one! "reduced_tail"
    '(ansatz.core/theorem reduced_tail [x :- Nat, xs :- (List Nat)]
       (=> (= Bool (reduced (List.cons Nat x xs)) Bool.true)
           (= Bool (reduced xs) Bool.true))
       (induction xs) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (intro ha))
       (all_goals (try (exact reduced.eq_1)))
       (cases hr2 (reduced (List.cons Nat head tail)))
       (all_goals (try (rfl)))
       (rewrite <- ha)
       (rewrite reduced.eq_3)
       (cases hc (cancels x head))
       (all_goals (try (dsimp)))
       (all_goals (try (rewrite hr2)))
       (all_goals (try (dsimp))))))

(defn- prove-reduced-head! []
  (install-one! "reduced_head"
    '(ansatz.core/theorem reduced_head [x :- Nat, y :- Nat, ys :- (List Nat)]
       (=> (= Bool (reduced (List.cons Nat x (List.cons Nat y ys))) Bool.true)
           (= Bool (cancels x y) Bool.false))
       (intro ha)
       (cases hc (cancels x y))
       (all_goals (try (rfl)))
       (rewrite <- ha)
       (rewrite reduced.eq_3)
       (rewrite hc)
       (dsimp))))

(defn- prove-push-reduced! []
  (install-one! "push_reduced"
    '(ansatz.core/theorem push_reduced [h :- Nat, r :- (List Nat)]
       (=> (= Bool (reduced r) Bool.true)
           (= Bool (reduced (push h r)) Bool.true))
       (induction r) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (intro hr))
       (all_goals (try (rewrite push.eq_1)))
       (all_goals (try (exact (reduced.eq_2 h))))
       (unfold push) (try (dsimp))
       (cases hc (cancels h head))
       (all_goals (try (dsimp)))
       (all_goals (try (exact (reduced_tail head tail hr))))
       (rewrite reduced.eq_3) (rewrite hc) (try (dsimp)) (exact hr))))

(defn- prove-push-fixed! []
  (install-one! "push_fixed"
    '(ansatz.core/theorem push_fixed [h :- Nat, r :- (List Nat)]
       (=> (= Bool (reduced (List.cons Nat h r)) Bool.true)
           (= (List Nat) (push h r) (List.cons Nat h r)))
       (induction r) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (intro hr))
       (all_goals (try (exact (push.eq_1 h))))
       (unfold push) (try (dsimp))
       (have hc (= Bool (cancels h head) Bool.false) (reduced_head h head tail hr))
       (rewrite hc) (try (dsimp)) (try (rfl)))))

(defn- prove-scancel-reduced! []
  (install-one! "scancel_reduced"
    '(ansatz.core/theorem scancel_reduced [p :- (List Nat)]
       (= Bool (reduced (scancel p)) Bool.true)
       (induction p) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (try (rewrite scancel.eq_1)))
       (all_goals (try (exact reduced.eq_1)))
       (rewrite (scancel_push head tail))
       (exact (push_reduced head (scancel tail) ih_tail)))))

(defn- prove-scancel-fixed! []
  (install-one! "scancel_fixed"
    '(ansatz.core/theorem scancel_fixed [q :- (List Nat)]
       (=> (= Bool (reduced q) Bool.true)
           (= (List Nat) (scancel q) q))
       (induction q) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (intro hr))
       (all_goals (try (exact scancel.eq_1)))
       (rewrite (scancel_push head tail))
       (have ht (= Bool (reduced tail) Bool.true) (reduced_tail head tail hr))
       (have hst (= (List Nat) (scancel tail) tail) (ih_tail ht))
       (rewrite hst)
       (exact (push_fixed head tail hr)))))

(defn- prove-scancel-idem! []
  (install-one! "scancel_idem"
    '(ansatz.core/theorem scancel_idem [p :- (List Nat)]
       (= (List Nat) (scancel (scancel p)) (scancel p))
       (exact (scancel_fixed (scancel p) (scancel_reduced p))))))

;; ── Compositionality ──────────────────────────────────────────────────────────
;; scancel is a right fold of push. Naming that fold `pushes` turns the
;; compositionality statement into the foldr-over-append homomorphism, which
;; induction on the left patch discharges directly.

(defn- def-pushes! []
  (install-one! "pushes"
    '(ansatz.core/defn pushes [p :- (List Nat), acc :- (List Nat)] (List Nat)
       (match-as p (List Nat) (List Nat)
         (nil acc)
         (cons [h t] (push h (pushes t acc)))))))

(defn- prove-scancel-pushes-nil! []
  (install-one! "scancel_pushes_nil"
    '(ansatz.core/theorem scancel_pushes_nil [p :- (List Nat)]
       (= (List Nat) (scancel p) (pushes p (List.nil Nat)))
       (induction p) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (try (rewrite scancel.eq_1) (rewrite pushes.eq_1) (rfl)))
       (rewrite (scancel_push head tail))
       (rewrite ih_tail)
       (rewrite pushes.eq_2)
       (rfl))))

(defn- prove-pushes-pconcat! []
  (install-one! "pushes_pconcat"
    '(ansatz.core/theorem pushes_pconcat [a :- (List Nat), b :- (List Nat), acc :- (List Nat)]
       (= (List Nat) (pushes (pconcat a b) acc) (pushes a (pushes b acc)))
       (induction a) (all_goals (try (rename_i head tail ih_tail)))
       (all_goals (try (rfl)))
       (rewrite pconcat.eq_2)
       (rewrite pushes.eq_2)
       (rewrite pushes.eq_2)
       (rewrite ih_tail)
       (rfl))))

(defn- prove-scancel-pconcat! []
  (install-one! "scancel_pconcat"
    '(ansatz.core/theorem scancel_pconcat [a :- (List Nat), b :- (List Nat)]
       (= (List Nat) (scancel (pconcat a b)) (pushes a (scancel b)))
       (rewrite (scancel_pushes_nil (pconcat a b)))
       (rewrite (scancel_pushes_nil b))
       (exact (pushes_pconcat a b (List.nil Nat))))))

(defn- prove-scancel-pconcat-norm! []
  (install-one! "scancel_pconcat_norm"
    '(ansatz.core/theorem scancel_pconcat_norm [a :- (List Nat), b :- (List Nat)]
       (= (List Nat) (scancel (pconcat a (scancel b))) (scancel (pconcat a b)))
       (rewrite (scancel_pconcat a (scancel b)))
       (rewrite (scancel_idem b))
       (rewrite (scancel_pconcat a b))
       (rfl))))

(defn- prove-scancel-pconcat-nil! []
  (install-one! "scancel_pconcat_nil"
    '(ansatz.core/theorem scancel_pconcat_nil [a :- (List Nat), b :- (List Nat)]
       (=> (= (List Nat) (scancel a) (List.nil Nat))
           (=> (= (List Nat) (scancel b) (List.nil Nat))
               (= (List Nat) (scancel (pconcat a b)) (List.nil Nat))))
       (intro ha)
       (intro hb)
       (rewrite (scancel_pconcat a b))
       (rewrite hb)
       (rewrite <- (scancel_pushes_nil a))
       (exact ha))))

(defn install!
  "Install the development into the current env (idempotent). Returns :installed."
  []
  (def-pconcat!) (def-addop!) (def-rmop!) (def-cancels!)
  (def-scancel!) (def-reduced!) (def-push!) (def-pushes!)
  (prove-nil-left!) (prove-nil-right!) (prove-assoc!)
  (prove-cancels-pair!) (prove-cancel-pair-scancel!)
  (prove-scancel-push!) (prove-reduced-tail!) (prove-reduced-head!)
  (prove-push-reduced!) (prove-push-fixed!)
  (prove-scancel-reduced!) (prove-scancel-fixed!) (prove-scancel-idem!)
  (prove-scancel-pushes-nil!) (prove-pushes-pconcat!) (prove-scancel-pconcat!)
  (prove-scancel-pconcat-norm!) (prove-scancel-pconcat-nil!)
  :installed)

(def ^:private theorems
  ["pconcat_nil_left" "pconcat_nil_right" "pconcat_assoc"
   "cancels_pair" "cancel_pair_scancel"
   "scancel_push" "reduced_tail" "reduced_head" "push_reduced" "push_fixed"
   "scancel_reduced" "scancel_fixed" "scancel_idem"
   "scancel_pushes_nil" "pushes_pconcat" "scancel_pconcat"
   "scancel_pconcat_norm" "scancel_pconcat_nil"])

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
