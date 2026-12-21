module

public import UnivariateML.Family.LogLogistic
public import UnivariateML.Family.LogisticHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional log-logistic localization

The public shape is logistic precision on the log sample. The logarithm
of the public scale is logistic location. The log Jacobian is independent
of both parameters.

## Deviations
These real likelihood results assume strict endpoint signs. They leave
checking those inequalities on binary64 inputs to the witness verifier.
-/

@[expose] public section

namespace UnivariateML.LogLogistic.Held

open Real Set

variable {n : ℕ} {x : Fin n → ℝ}

private theorem transfer (hx : ∀ i, 0 < x i) {k a : ℝ} (hk : 0 < k) (ha : 0 < a) :
    logLik x (k, a) = Logistic.objective (fun i ↦ log (x i)) (log a) k +
      -(∑ i, log (x i)) := by
  rw [logLik_transfer hx (show (k, a) ∈ domain from ⟨hk, ha⟩), Logistic.objective_eq,
    sub_eq_add_neg]
  rfl

/-- The signs at the logarithms of two positive scale cuts bracket the optimum at fixed shape. -/
theorem center {k l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (hk : 0 < k)
    (hl : 0 < l) (hu : 0 < u)
    (hs : 0 < Logistic.loc (fun i ↦ log (x i)) (log l) k)
    (ht : Logistic.loc (fun i ↦ log (x i)) (log u) k < 0) :
    ∃! a, (a ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x (k, t)) (Ioi 0) a) ∧
      a ∈ Ioo l u := by
  have hlog : BijOn log (Ioi 0) univ :=
    ⟨fun _ _ ↦ mem_univ _, log_injOn_pos, fun t _ ↦ ⟨exp t, exp_pos _, log_exp _⟩⟩
  have hm {a : ℝ} (ha : 0 < a) :
      IsMaxOn (fun t ↦ logLik x (k, t)) (Ioi 0) a ↔
      IsMaxOn (fun t ↦ Logistic.objective (fun i ↦ log (x i)) t k) univ (log a) :=
    Transfer.isMaxOn_iff (f := fun t ↦ logLik x (k, t))
      (g := fun t ↦ Logistic.objective (fun i ↦ log (x i)) t k)
      (c := -(∑ i, log (x i))) hlog (fun _ ht ↦ transfer hx hk ht) ha
  obtain ⟨c, hc, uniq⟩ := Logistic.Held.center hn hk hs ht
  have cuts {a : ℝ} (ha : 0 < a) : a ∈ Ioo l u ↔ log a ∈ Ioo (log l) (log u) :=
    and_congr (log_lt_log_iff hl ha).symm (log_lt_log_iff ha hu).symm
  refine ⟨exp c, ⟨⟨exp_pos _, (hm (exp_pos _)).mpr ?_⟩, (cuts (exp_pos _)).mpr ?_⟩, ?_⟩
  · rw [log_exp]
    exact hc.1
  · rw [log_exp]
    exact hc.2
  · intro b hb
    apply log_injOn_pos hb.1.1 (exp_pos c)
    rw [log_exp]
    exact uniq _ ⟨(hm hb.1.1).mp hb.1.2, (cuts hb.1.1).mp hb.2⟩

/-- Shape cuts are precision cuts when the positive scale is held. -/
theorem precision {a l u : ℝ} (hn : 0 < n) (hx : ∀ i, 0 < x i) (ha : 0 < a)
    (hl : 0 < l) (hu : 0 < u)
    (hs : Logistic.spread (fun i ↦ log (x i)) (log a) l < 0)
    (ht : 0 < Logistic.spread (fun i ↦ log (x i)) (log a) u) :
    ∃! k, (k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x (t, a)) (Ioi 0) k) ∧
      k ∈ Ioo l u := by
  have hid : BijOn id (Ioi (0 : ℝ)) (Ioi 0) :=
    ⟨fun _ h ↦ h, fun _ _ _ _ h ↦ h, fun t h ↦ ⟨t, h, rfl⟩⟩
  have hm {k : ℝ} (hk : 0 < k) :
      IsMaxOn (fun t ↦ logLik x (t, a)) (Ioi 0) k ↔
      IsMaxOn (Logistic.objective (fun i ↦ log (x i)) (log a)) (Ioi 0) k :=
    Transfer.isMaxOn_iff (f := fun t ↦ logLik x (t, a))
      (g := Logistic.objective (fun i ↦ log (x i)) (log a))
      (c := -(∑ i, log (x i))) hid (fun _ ht ↦ transfer hx ht ha) hk
  obtain ⟨k, h, uniq⟩ := Logistic.Held.precision hn hl hu hs ht
  exact ⟨k, ⟨⟨h.1.1, (hm h.1.1).mpr h.1.2⟩, h.2⟩,
    fun t ht ↦ uniq t ⟨⟨ht.1.1, (hm ht.1.1).mp ht.1.2⟩, ht.2⟩⟩

end UnivariateML.LogLogistic.Held
