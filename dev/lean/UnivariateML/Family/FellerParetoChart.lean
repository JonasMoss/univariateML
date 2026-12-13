module

public import UnivariateML.Family.FellerParetoScores
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Feller–Pareto chart at finite power

The positive centering root is chosen on the domain where all denominators
are positive. Uniqueness on this larger domain lets the implicit function
extend across both shape-fraction edges, including the zero-power corners.

## Deviations

The analytic statements allow arbitrary real power and arbitrary real input
log excesses. Strict positivity of g requires positive power and a nonconstant
sample. The lift to physical parameters is in FellerParetoChartLift.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart

open Real Set Filter Topology ContinuousLinearMap
open FellerParetoScores (avg avg_const avg_sub avg_mul)

noncomputable section

abbrev Point := ℝ × ℝ

variable {n : ℕ} (y : Fin n → ℝ)

def w (z : Point) (r : ℝ) (i : Fin n) : ℝ :=
  r * exp (z.1 * (y i - avg y))

def denom (z : Point) (r : ℝ) (i : Fin n) : ℝ :=
  1 + z.2 * (w y z r i - 1)

def transform (z : Point) (r : ℝ) (i : Fin n) : ℝ :=
  (w y z r i - 1) / denom y z r i

def admissible (z : Point) (r : ℝ) : Prop :=
  0 < r ∧ ∀ i, 0 < denom y z r i

def centered (z : Point) (r : ℝ) : Prop :=
  admissible y z r ∧ avg (transform y z r) = 0

/-- The unique positive solution on the positive-denominator branch.
The value off the solvable domain is immaterial. -/
def h (z : Point) : ℝ := by
  classical
  exact if e : ∃ r, centered y z r then e.choose else 1

def T (z : Point) : Fin n → ℝ := transform y z (h y z)

def g (z : Point) : ℝ := z.1 * avg (fun i ↦ T y z i * (y i - avg y))

variable {z : Point} {r s : ℝ}

private lemma univ_nonempty (hn : 0 < n) : (Finset.univ : Finset (Fin n)).Nonempty :=
  ⟨⟨0, hn⟩, Finset.mem_univ _⟩

lemma denom_pos (hm : z.2 ∈ Icc (0 : ℝ) 1) (hr : 0 < r) (i : Fin n) :
    0 < denom y z r i := by
  have hw : 0 < w y z r i := mul_pos hr (exp_pos _)
  unfold denom
  rcases hm.1.eq_or_lt with h₀ | h₀
  · rw [← h₀]; norm_num
  · linarith only [mul_pos h₀ hw, hm.2]

private lemma transform_lt (hr : admissible y z r) (hs : admissible y z s) (hrs : r < s)
    (i : Fin n) : transform y z r i < transform y z s i := by
  rw [transform, transform, div_lt_div_iff₀ (hr.2 i) (hs.2 i)]
  unfold denom
  have h₀ : w y z r i < w y z s i := mul_lt_mul_of_pos_right hrs (exp_pos _)
  linarith only [h₀]

lemma centered_unique (hn : 0 < n) (hr : centered y z r) (hs : centered y z s) :
    r = s := by
  have hlt {u v : ℝ} (hu : centered y z u) (hv : centered y z v) (huv : u < v) : False := by
    have h₀ : avg (transform y z u) < avg (transform y z v) :=
      div_lt_div_of_pos_right (Finset.sum_lt_sum_of_nonempty (univ_nonempty hn)
        (fun i _ ↦ transform_lt y hu.1 hv.1 huv i)) (by exact_mod_cast hn)
    rw [hu.2, hv.2] at h₀
    exact lt_irrefl _ h₀
  exact le_antisymm (le_of_not_gt (hlt hs hr)) (le_of_not_gt (hlt hr hs))

private def slope (z : Point) (r : ℝ) (i : Fin n) : ℝ :=
  exp (z.1 * (y i - avg y)) / denom y z r i ^ 2

private lemma mean_derivative (hr : admissible y z r) :
    HasDerivAt (fun u ↦ avg (transform y z u)) (avg (slope y z r)) r := by
  have hd (i : Fin n) : HasDerivAt (fun u ↦ transform y z u i) (slope y z r i) r := by
    let e := exp (z.1 * (y i - avg y))
    have ht : HasDerivAt (fun u ↦ w y z u i - 1) e r := by
      simpa only [one_mul] using! (((hasDerivAt_id r).mul_const e).sub_const 1)
    convert ht.div ((ht.const_mul z.2).const_add 1) (hr.2 i).ne' using 1
    · rfl
    unfold slope denom
    dsimp only [e]
    ring
  exact (HasDerivAt.fun_sum (u := Finset.univ) (A := fun i u ↦ transform y z u i)
    (fun i _ ↦ hd i)).div_const n

lemma centered_exists (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) :
    ∃ r, centered y z r := by
  let b (i : Fin n) := (exp (z.1 * (y i - avg y)))⁻¹
  have hb (i) : 0 < b i := inv_pos.mpr (exp_pos _)
  obtain ⟨l, _, hl⟩ := Finset.exists_min_image Finset.univ b (univ_nonempty hn)
  obtain ⟨u, _, hu⟩ := Finset.exists_max_image Finset.univ b (univ_nonempty hn)
  have ho : b l ≤ b u := hl u (Finset.mem_univ _)
  have hcont : ContinuousOn (fun r ↦ avg (transform y z r)) (Icc (b l) (b u)) := by
    intro r hr
    have hp := (hb l).trans_le hr.1
    exact (mean_derivative y ⟨hp, denom_pos y hm hp⟩).continuousAt.continuousWithinAt
  have h₁ : avg (transform y z (b l)) ≤ 0 := by
    refine div_nonpos_of_nonpos_of_nonneg (Finset.sum_nonpos fun i hi ↦ ?_) (Nat.cast_nonneg _)
    apply div_nonpos_of_nonpos_of_nonneg _ (denom_pos y hm (hb l) i).le
    exact sub_nonpos.mpr ((mul_le_mul_of_nonneg_right (hl i hi) (exp_pos _).le).trans_eq
      (inv_mul_cancel₀ (exp_pos _).ne'))
  have h₂ : 0 ≤ avg (transform y z (b u)) := by
    refine div_nonneg (Finset.sum_nonneg fun i hi ↦ ?_) (Nat.cast_nonneg _)
    apply div_nonneg _ (denom_pos y hm (hb u) i).le
    exact sub_nonneg.mpr ((inv_mul_cancel₀ (exp_pos _).ne').ge.trans
      (mul_le_mul_of_nonneg_right (hu i hi) (exp_pos _).le))
  obtain ⟨r, hr, he⟩ := intermediate_value_Icc ho hcont (show 0 ∈ Icc _ _ from ⟨h₁, h₂⟩)
  have hp := (hb l).trans_le hr.1
  exact ⟨r, ⟨hp, denom_pos y hm hp⟩, he⟩

theorem h_spec (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : centered y z (h y z) := by
  have e := centered_exists y hn hm
  rw [h, dite_eq_left e]
  exact e.choose_spec

theorem h_eq (hn : 0 < n) (hr : centered y z r) : h y z = r := by
  have e : ∃ r, centered y z r := ⟨r, hr⟩
  rw [h, dite_eq_left e]
  exact centered_unique y hn e.choose_spec hr

theorem h_pos (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : 0 < h y z := (h_spec y hn hm).1.1

theorem avg_T (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : avg (T y z) = 0 :=
  (h_spec y hn hm).2

theorem h_zero (hn : 0 < n) (m : ℝ) : h y (0, m) = 1 := by
  apply h_eq y hn
  simp [centered, admissible, denom, transform, w, avg]

theorem T_zero (hn : 0 < n) (m : ℝ) (i : Fin n) : T y (0, m) i = 0 := by
  simp [T, transform, w, h_zero y hn]

private lemma analytic_w (i : Fin n) (x : Point × ℝ) :
    AnalyticAt ℝ (fun u : Point × ℝ ↦ w y u.1 u.2 i) x := by
  have ha : AnalyticAt ℝ (fun u : Point × ℝ ↦ u.1.1) x := analyticAt_fst.comp analyticAt_fst
  exact analyticAt_snd.mul (ha.mul analyticAt_const).rexp'

private lemma analytic_denom (i : Fin n) (x : Point × ℝ) :
    AnalyticAt ℝ (fun u : Point × ℝ ↦ denom y u.1 u.2 i) x := by
  have hm : AnalyticAt ℝ (fun u : Point × ℝ ↦ u.1.2) x := analyticAt_snd.comp analyticAt_fst
  exact analyticAt_const.add (hm.mul ((analytic_w y i x).sub analyticAt_const))

private lemma analytic_transform (i : Fin n) (hr : admissible y z r) :
    AnalyticAt ℝ (fun u : Point × ℝ ↦ transform y u.1 u.2 i) (z, r) :=
  ((analytic_w y i _).sub analyticAt_const).div (analytic_denom y i _) (hr.2 i).ne'

/-- Analyticity holds on a full neighborhood of every admissible solution. -/
theorem analytic_h_of_centered (hn : 0 < n) (hr : centered y z r) :
    AnalyticAt ℝ (h y) z := by
  let x := (z, r)
  let Q := fun u : Point × ℝ ↦ avg (transform y u.1 u.2)
  let F := fun u : Point × ℝ ↦ (u.1, Q u)
  have hQ : AnalyticAt ℝ Q x := by
    unfold Q avg
    apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
    exact Finset.analyticAt_fun_sum Finset.univ (fun i _ ↦ analytic_transform y i hr.1)
  have hF : AnalyticAt ℝ F x := analyticAt_fst.prod hQ
  let A := (fst ℝ Point ℝ).prod (fderiv ℝ Q x)
  have hFA : HasStrictFDerivAt F A x := (fst ℝ Point ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  let D := avg (slope y z r)
  have hd : 0 < D := by
    apply div_pos _ (by exact_mod_cast hn)
    exact Finset.sum_pos (fun i _ ↦ div_pos (exp_pos _) (pow_pos (hr.1.2 i) 2))
      (univ_nonempty hn)
  have hcol : fderiv ℝ Q x (0, 1) = D := by
    have hpath : HasDerivAt (fun u : ℝ ↦ (z, u)) (0, 1) r :=
      (hasDerivAt_const r z).prodMk (hasDerivAt_id r)
    exact (hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt r hpath).unique
      (mean_derivative y hr.1)
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot.mpr
    intro u v he
    change A u = A v at he
    have h₁ : u.1 = v.1 := (congrArg Prod.fst he : (A u).1 = (A v).1)
    have h₂ : fderiv ℝ Q x u = fderiv ℝ Q x v := congrArg Prod.snd he
    have huv : u - v = (u.2 - v.2) • ((0, 1) : Point × ℝ) := by
      ext <;> simp [h₁]
    have ht := congrArg (fderiv ℝ Q x) huv
    rw [map_sub, h₂, sub_self, map_smul, hcol, smul_eq_mul] at ht
    exact Prod.ext h₁ (sub_eq_zero.mp ((mul_eq_zero.mp ht.symm).resolve_right hd.ne'))
  have hsurj : A.range = ⊤ :=
    LinearMap.range_eq_top.mpr (LinearMap.injective_iff_surjective.mp
      (LinearMap.ker_eq_bot.mp hinj))
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) x := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have hx : x ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F x) := R.analyticAt_symm' hx hF he.hasFDerivAt.fderiv
  let I := fun u : Point ↦ (u, (0 : ℝ))
  have hI : AnalyticAt ℝ I z := analyticAt_id.prod analyticAt_const
  have hFx : F x = I z := Prod.ext rfl hr.2
  rw [hFx] at hR
  let H := fun u ↦ (R.symm (I u)).2
  have hH : AnalyticAt ℝ H z := analyticAt_snd.comp (hR.comp hI)
  have hz : H z = r := by
    unfold H
    rw [← hFx]
    exact congrArg Prod.snd (R.left_inv hx)
  have htarget : ∀ᶠ u in 𝓝 z, I u ∈ R.target :=
    hI.continuousAt (R.open_target.mem_nhds (hFx ▸ R.mapsTo hx))
  have hp : ∀ᶠ u in 𝓝 z, 0 < H u :=
    hH.continuousAt (Ioi_mem_nhds (hz.symm ▸ hr.1.1))
  have hden : ∀ᶠ u in 𝓝 z, ∀ i, 0 < denom y u (H u) i := by
    apply eventually_all.mpr
    intro i
    have h₀ : AnalyticAt ℝ (fun u ↦ denom y u (H u) i) z :=
      (analytic_denom y i (z, H z)).comp (f := fun u ↦ (u, H u)) (analyticAt_id.prod hH)
    exact h₀.continuousAt (Ioi_mem_nhds (by rw [hz]; exact hr.1.2 i))
  apply hH.congr
  filter_upwards [htarget, hp, hden] with u hu hu₀ hu₁
  have hi : F (R.symm (I u)) = I u := R.right_inv hu
  have h₁ : (R.symm (I u)).1 = u := congrArg Prod.fst hi
  have h₂ : avg (transform y (R.symm (I u)).1 (H u)) = 0 := congrArg Prod.snd hi
  rw [h₁] at h₂
  exact (h_eq y hn ⟨⟨hu₀, hu₁⟩, h₂⟩).symm

theorem analytic_h (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : AnalyticAt ℝ (h y) z :=
  analytic_h_of_centered y hn (h_spec y hn hm)

theorem analytic_T (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) (i : Fin n) :
    AnalyticAt ℝ (fun u ↦ T y u i) z :=
  (analytic_transform y i (h_spec y hn hm).1).comp
    (f := fun u ↦ (u, h y u)) (analyticAt_id.prod (analytic_h y hn hm))

theorem analytic_g (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) : AnalyticAt ℝ (g y) z := by
  unfold g avg
  apply AnalyticAt.mul analyticAt_fst
  apply AnalyticAt.fun_div _ analyticAt_const (by exact_mod_cast hn.ne')
  apply Finset.analyticAt_fun_sum
  intro i _
  exact (analytic_T y hn hm i).mul analyticAt_const

/-- Strict positivity holds on both shape edges for a nonconstant sample. -/
theorem g_pos (hn : 0 < n) (hy : ∃ i j, y i ≠ y j) (ha : 0 < z.1)
    (hm : z.2 ∈ Icc (0 : ℝ) 1) : 0 < g y z := by
  let W := fun x ↦ h y z * exp (z.1 * (x - avg y))
  let B := fun x ↦ (W x - 1) / (1 + z.2 * (W x - 1))
  have hp := h_pos y hn hm
  have hd (x : ℝ) : 0 < 1 + z.2 * (W x - 1) := by
    have hw : 0 < W x := mul_pos hp (exp_pos _)
    rcases hm.1.eq_or_lt with h₀ | h₀
    · rw [← h₀]; norm_num
    · linarith only [mul_pos h₀ hw, hm.2]
  have hb : StrictMono B := by
    intro x x' h
    have hw : W x < W x' := mul_lt_mul_of_pos_left
      (exp_lt_exp.mpr (mul_lt_mul_of_pos_left (sub_lt_sub_right h _) ha)) hp
    apply (div_lt_div_iff₀ (hd x) (hd x')).mpr
    linarith only [hw]
  let v := fun i ↦ (B (y i) - B (avg y)) * (y i - avg y)
  have ht (i : Fin n) (hi : y i ≠ avg y) : 0 < v i := by
    rcases hi.lt_or_gt with h | h
    · exact mul_pos_of_neg_of_neg (sub_neg.mpr (hb h)) (sub_neg.mpr h)
    · exact mul_pos (sub_pos.mpr (hb h)) (sub_pos.mpr h)
  have hv (i : Fin n) : 0 ≤ v i := by
    by_cases hi : y i = avg y
    · simp [v, hi]
    · exact (ht i hi).le
  have he : ∃ i, y i ≠ avg y := by
    by_contra! h
    obtain ⟨i, j, hij⟩ := hy
    exact hij ((h i).trans (h j).symm)
  obtain ⟨i, hi⟩ := he
  have hsum : 0 < avg v :=
    div_pos (Finset.sum_pos' (fun j _ ↦ hv j) ⟨i, Finset.mem_univ _, ht i hi⟩)
      (by exact_mod_cast hn)
  have havg : avg v = avg (fun j ↦ T y z j * (y j - avg y)) := by
    simp only [v, sub_mul, avg_sub, avg_mul, avg_const hn, sub_self, mul_zero, sub_zero]
    rfl
  rw [g, ← havg]
  exact mul_pos ha hsum

theorem left_pos (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) (i : Fin n) :
    0 < 1 + (1 - z.2) * T y z i := by
  have hd := (h_spec y hn hm).1.2 i
  have hw : 0 < w y z (h y z) i := mul_pos (h_pos y hn hm) (exp_pos _)
  unfold T transform
  field_simp
  unfold denom
  linarith only [hw]

theorem right_pos (hn : 0 < n) (hm : z.2 ∈ Icc (0 : ℝ) 1) (i : Fin n) :
    0 < 1 - z.2 * T y z i := by
  have hd := (h_spec y hn hm).1.2 i
  unfold T transform
  field_simp
  unfold denom
  linarith

end
end UnivariateML.FellerParetoChart
