module

public import UnivariateML.Family.StudentScaleCheck
public import UnivariateML.Family.StudentSkew
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Azzalini skew Student certificates with location and degrees of freedom held

The scale certificate checks adjacent rounding cuts by exact arithmetic.
A reflection involution also permits freeing slant at every scale.

## Deviations

The sample and holds are exact rationals. Unpaired nonzero slant searches,
machine conversion and the rounded support flag are external.
-/

@[expose] public section
namespace UnivariateML.StudentSkew.Check
open Set Filter Generic.Binary64 Generic.Binary64.Search TDist.Check
open scoped Topology
variable {n : ℕ} {x : Fin n → ℚ} {m v s : ℚ} {w : ℕ}

def Pairs (x : Fin n → ℚ) (m : ℚ) (p : Fin n → Fin n) :=
  ∀ i, p (p i) = i ∧ x (p i) - m = -(x i - m)
instance (x : Fin n → ℚ) (m : ℚ) (p : Fin n → Fin n) : Decidable (Pairs x m p) := by
  unfold Pairs
  infer_instance

private theorem Pairs.strict {p : Fin n → Fin n} (h : Pairs x m p)
    (hx : ∃ i, data x i ≠ m) (hv : 0 < v) {t a : ℝ} (ht : 0 < t) (ha : a ≠ 0) :
    likelihood (data x) m v a t < likelihood (data x) m v 0 t := by
  let e : Equiv.Perm (Fin n) := ⟨p,p,fun i ↦ (h i).1,fun i ↦ (h i).1⟩
  refine paired_slant_strict _ _ e (fun i ↦ ?_) hx (Rat.cast_pos.mpr hv) ht ha
  change (x (p i) : ℝ) - m = -((x i : ℝ) - m)
  exact_mod_cast (h i).2

private theorem plus_zero : rounds 0 0 := by
  refine ⟨by unfold finite mag; decide,by simp,cell_nearest unit_pos ?_⟩
  constructor
  · right
    simp [mag,lower]
  · left
    rw [abs_zero]
    exact mul_pos (Nat.cast_pos.mpr (by decide)) unit_pos

def Slant (x : Fin n → ℚ) (m v s : ℚ) (p : Fin n → Fin n) (w : ℕ) :=
  0 < v ∧ 0 < s ∧ (∃ i, x i ≠ m) ∧ Pairs x m p ∧ w = 0
instance (x : Fin n → ℚ) (m v s : ℚ) (p : Fin n → Fin n) (w : ℕ) :
    Decidable (Slant x m v s p w) := by unfold Slant; infer_instance

theorem Slant.correct {p : Fin n → Fin n} (ok : Slant x m v s p w) :
    rounds 0 w ∧ ∀ a : ℝ, a ≠ 0 →
      likelihood (data x) m v a s < likelihood (data x) m v 0 s := by
  obtain ⟨hv,hs,hx,hp,rfl⟩ := ok
  exact ⟨plus_zero,fun _ ha ↦ hp.strict (by simpa [data] using hx) hv (Rat.cast_pos.mpr hs) ha⟩

/-- A missing word denotes overflow. -/
def Cuts (x : Fin n → ℚ) (m v : ℚ) (out : Option ℕ) : Prop :=
  match out with
  | some k => k < stop ∧ bracket (cmp x m v v) k k
  | none => cmp x m v v (cut (stop-1)) ≠ Ordering.lt
instance (x : Fin n → ℚ) (m v : ℚ) (out : Option ℕ) : Decidable (Cuts x m v out) := by
  cases out <;> simp only [Cuts,bracket] <;> infer_instance

def Result (out : Option ℕ) (t : ℝ) : Prop :=
  match out with
  | some k => rounds t k
  | none => ∀ k, ¬ rounds t k

private theorem Cuts.sound {t : ℝ} {out : Option ℕ} (ok : Cuts x m v out)
    (ht : 0 < t) (hc : ExactCmp (cmp x m v v) t) : Result out t := by
  cases out with
  | some k =>
    obtain ⟨hk,hb⟩ := ok
    have bit : k < 2^63 := hk.trans (by decide)
    have eq : mag k = k := Nat.mod_eq_of_lt bit
    exact ⟨⟨bit.trans (by decide),eq.symm ▸ hk⟩,iff_of_true bit ht.le,
      by rw [eq]; exact cell_nearest unit_pos (bracket_cell hc hk hb)⟩
  | none =>
    apply no_rounds_of_overflow
    obtain ⟨gt,eq⟩ := hc (stop-1) (by decide)
    change cmp x m v v (cut (stop-1)) ≠ Ordering.lt at ok
    cases h : cmp x m v v (cut (stop-1)) with
    | lt => exact (ok h).elim
    | gt => exact (gt.mp h).le
    | eq => exact (eq.mp h).le

variable {out : Option ℕ} {p : Fin n → Fin n}

def Scale (x : Fin n → ℚ) (m v : ℚ) (out : Option ℕ) :=
  0 < v ∧ 0 < boundary x m v ∧ Cuts x m v out
instance (x : Fin n → ℚ) (m v : ℚ) (out : Option ℕ) : Decidable (Scale x m v out) := by
  unfold Scale
  infer_instance

private theorem away (hn : 0 < n) (he : 0 ≤ boundary x m v) : ∃ i, data x i ≠ m := by
  have h := (Rat.cast_nonneg (K := ℝ)).mpr he
  rw [boundary_cast] at h
  by_contra! eq
  rw [TDist.exponent_all_tied _ _ _ eq] at h
  exact (neg_neg_of_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n)).not_ge h

theorem Scale.correct (ok : Scale x m v out) :
    ∃ t > (0 : ℝ), Result out t ∧ ∀ r > (0 : ℝ), r ≠ t →
      likelihood (data x) m v 0 r < likelihood (data x) m v 0 t := by
  obtain ⟨hv,he,cuts⟩ := ok
  have hp : (0 : ℝ) < v := Rat.cast_pos.mpr hv
  have hex := (Rat.cast_pos (K := ℝ)).mpr he
  rw [boundary_cast] at hex
  have hx : ∃ i, data x i ≠ m := by
    by_contra! h
    rw [TDist.exponent_all_tied _ _ _ h] at hex
    exact (neg_nonpos.mpr (Nat.cast_nonneg _)).not_gt hex
  obtain ⟨⟨t,⟨ht,hz⟩,uniq⟩,opt⟩ := (TDist.heldLocation_maximum _ _ hp hx).2 hex
  have best := (opt t ht).mpr hz
  refine ⟨t,ht,cuts.sound ht (score_exact ht hz
    (TDist.scaleScore_strictAntiOn _ _ hp hx) ?_),fun r hr ne ↦ ?_⟩
  · intro a
    simp [score,TDist.scaleScore,data]
  rw [zero_slant _ _ _ hp,zero_slant _ _ _ hp,TDist.likelihood,TDist.likelihood,Real.exp_lt_exp]
  refine lt_of_le_of_ne (best (show r ∈ Ioi 0 from hr)) fun eq ↦ ?_
  exact ne (uniq r ⟨hr,(opt r hr).mp (fun z hz ↦ (best hz).trans_eq eq.symm)⟩)

def Joint (x : Fin n → ℚ) (m v : ℚ) (p : Fin n → Fin n) (out : Option ℕ) (w : ℕ) :=
  0 < n ∧ Pairs x m p ∧ w = 0 ∧ Scale x m v out
instance (x : Fin n → ℚ) (m v : ℚ) (p : Fin n → Fin n) (out : Option ℕ) (w : ℕ) :
    Decidable (Joint x m v p out w) := by unfold Joint; infer_instance

theorem Joint.correct (ok : Joint x m v p out w) :
    ∃ t > (0 : ℝ), Result out t ∧ rounds 0 w ∧
      ∀ r > (0 : ℝ), ∀ a : ℝ, (r,a) ≠ (t,0) →
      likelihood (data x) m v a r < likelihood (data x) m v 0 t := by
  obtain ⟨hn,pair,rfl,sc⟩ := ok
  obtain ⟨t,ht,word,best⟩ := sc.correct
  refine ⟨t,ht,word,plus_zero,fun r hr a ne ↦ ?_⟩
  by_cases ha : a = 0
  · exact ha.symm ▸ best r hr (fun e ↦ ne (Prod.ext e ha))
  have lt := pair.strict (away hn sc.2.1.le) sc.1 hr ha
  rcases eq_or_ne r t with rfl|h
  · exact lt
  exact lt.trans (best r hr h)

def Collapse (x : Fin n → ℚ) (m v : ℚ) := 0 < v ∧ boundary x m v < 0
instance (x : Fin n → ℚ) (m v : ℚ) : Decidable (Collapse x m v) := by
  unfold Collapse
  infer_instance

/-- Zero slant is feasible for both scale searches. -/
theorem Collapse.correct (ok : Collapse x m v) :
    Tendsto (likelihood (data x) m v 0) (𝓝[>] 0) atTop := by
  apply symmetric_collapse_unbounded _ _ (Rat.cast_pos.mpr ok.1)
  rw [← boundary_cast]
  exact Rat.cast_lt_zero.mpr ok.2

def Critical (x : Fin n → ℚ) (m v : ℚ) := 0 < n ∧ 0 < v ∧ boundary x m v = 0
instance (x : Fin n → ℚ) (m v : ℚ) : Decidable (Critical x m v) := by
  unfold Critical
  infer_instance

theorem Critical.correct (ok : Critical x m v) :
    ∃ B : ℝ, Tendsto (likelihood (data x) m v 0) (𝓝[>] 0) (𝓝 B) ∧
      ∀ t > (0 : ℝ), likelihood (data x) m v 0 t < B := by
  obtain ⟨hn,hv,he⟩ := ok
  have hp : (0 : ℝ) < v := Rat.cast_pos.mpr hv
  have eq : TDist.exponent (data x) m v = 0 := by rw [← boundary_cast,he]; simp
  obtain ⟨lim,_,strict,_⟩ := TDist.heldLocation_equality.{0} _ _ hp (away hn he.ge) eq
  have id : likelihood (data x) m v 0 = fun t ↦ Real.exp (TDist.logLik (data x) m v t) :=
    funext fun t ↦ zero_slant _ _ t hp
  rw [id]
  exact ⟨_,lim.rexp,fun t ht ↦ Real.exp_lt_exp.mpr (strict t ht)⟩

def JointCritical (x : Fin n → ℚ) (m v : ℚ) (p : Fin n → Fin n) :=
  Pairs x m p ∧ Critical x m v
instance (x : Fin n → ℚ) (m v : ℚ) (p : Fin n → Fin n) :
    Decidable (JointCritical x m v p) := by unfold JointCritical; infer_instance

theorem JointCritical.correct (ok : JointCritical x m v p) :
    ∃ B : ℝ, Tendsto (likelihood (data x) m v 0) (𝓝[>] 0) (𝓝 B) ∧
      ∀ t > (0 : ℝ), ∀ a, likelihood (data x) m v a t < B := by
  obtain ⟨B,lim,strict⟩ := ok.2.correct
  refine ⟨B,lim,fun t ht a ↦ ?_⟩
  rcases eq_or_ne a 0 with rfl|ne
  · exact strict t ht
  exact (ok.1.strict (away ok.2.1 ok.2.2.2.ge) ok.2.2.1 ht ne).trans (strict t ht)

def Flat (x : Fin n → ℚ) (m v s : ℚ) := 0 < n ∧ 0 < v ∧ 0 < s ∧ ∀ i, x i = m
instance (x : Fin n → ℚ) (m v s : ℚ) : Decidable (Flat x m v s) := by
  unfold Flat
  infer_instance

theorem Flat.correct (ok : Flat x m v s) (a : ℝ) :
    likelihood (data x) m v a s = likelihood (data x) m v 0 s := by
  simp [likelihood,data,ok.2.2.2]

def OneSide (x : Fin n → ℚ) (m v s : ℚ) (right : Bool) :=
  0 < v ∧ 0 < s ∧ (∃ i, x i ≠ m) ∧ ∀ i, if right then m ≤ x i else x i ≤ m
instance (x : Fin n → ℚ) (m v s : ℚ) (right : Bool) :
    Decidable (OneSide x m v s right) := by unfold OneSide; infer_instance

theorem OneSide.correct {right : Bool} (ok : OneSide x m v s right) :
    ∃ B : ℝ, Tendsto (fun a ↦ likelihood (data x) m v a s)
      (if right then atTop else atBot) (𝓝 B) ∧
      ∀ a, likelihood (data x) m v a s < B := by
  obtain ⟨hv,hs,hx,side⟩ := ok
  have hp : (0 : ℝ) < v := Rat.cast_pos.mpr hv
  have lim := skew_slant_paths (data x) m hp (Rat.cast_pos.mpr hs)
  have away : ∃ i, data x i ≠ m := by simpa [data] using hx
  refine ⟨_,?_,fun a ↦ slant_cap _ _ a _ hp away⟩
  cases right
  · have eq (i) : (if data x i < m then (2 : ℝ) else if data x i = m then 1 else 0) =
        (if data x i = m then 1 else 2) := by
      have le : data x i ≤ m := Rat.cast_le.mpr (side i)
      rcases le.eq_or_lt with h|h
      · simp [h]
      · simp [h,h.ne]
    simpa only [eq,Bool.false_eq_true,ite_false] using lim.2
  · have eq (i) : (if (m : ℝ) < data x i then (2 : ℝ) else if data x i = m then 1 else 0) =
        (if data x i = m then 1 else 2) := by
      have le : (m : ℝ) ≤ data x i := Rat.cast_le.mpr (side i)
      rcases le.eq_or_lt with h|h
      · simp [h]
      · simp [h,h.ne']
    simpa only [eq,ite_true] using lim.1

end UnivariateML.StudentSkew.Check
