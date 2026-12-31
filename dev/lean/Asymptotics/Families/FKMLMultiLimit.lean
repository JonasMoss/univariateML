module

public import Asymptotics.Families.FKMLMultiOptimizer
public import Asymptotics.Families.FKMLMultiTrial
public import Asymptotics.Families.FKMLStrongSelection
import Asymptotics.Families.FKMLPivotPeak
import all Asymptotics.Families.FKMLPivotCompare
import all Asymptotics.Families.FKMLShiftCompare
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML fits with a multidimensional central block

## Deviations
Issue #114. Both results require the analytic likelihood estimate
`MultiBound`. All estimator properties follow from eventual global
maximization. Holding location requires free scale and fast shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {Q B : ℕ → Ω → Chart}

private theorem multi_cost {c D C S A F T L M : ℝ} (_hc : 0 < c) (_hD : 0 < D)
    (hS : 0 ≤ S) (hA : 0 ≤ A) (hle : T ≤ F) (hg : D * A ≤ L - M)
    (h : F - T + c * S ≤ M - L + C) :
    min c D * (A + S) ≤ C := by
  linarith only [hle,hg,h, mul_le_mul_of_nonneg_right (min_le_left c D) hS,
    mul_le_mul_of_nonneg_right (min_le_right c D) hA]

theorem multi_compare (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true)
    (hfit : MultiFit s hq d f Q) (hfB : PivotBase s hq (!f.loc) B)
    (h : MultiBound (!f.loc) (fromSide s d) (orient d q)) :
    multiCompare s d f ht hr Q B := by
  intro R hR
  obtain ⟨c,hc,hbound⟩ := h R hR
  obtain ⟨D,hD,hgrowth⟩ := multi_growth ht hr
  refine ⟨min c D, lt_min hc hD, ?_⟩
  intro ε hε
  let η := min ε (ε / 2 / R ^ 2)
  have hη : 0 < η := by unfold η; positivity
  have h₁ : η ≤ ε := min_le_left _ _
  have h₂ : η * R ^ 2 ≤ ε / 2 :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  obtain ⟨δ, hδ, K, hK, hcost⟩ := hbound η hη
  let z := orient d q
  have ht0 : 0 < z.2.1 := by unfold z; linarith [ht.1]
  filter_upwards [sample_interior s, multi_coordinates s d f hq ht0 hfit, hcost, hfit,
    multi_trial_data s d f hq ht hr hf hfit hfB R] with w hwi hconv hcw hwFit hw
  filter_upwards [hcw, hw, hwFit, hconv.2.1.eventually (ge_mem_nhds hδ),
    hconv.2.2.eventually (ge_mem_nhds hδ), rates (R := R) ht.1 hK hε hδ, eventually_gt_atTop 0]
    with n hn hn' hF hm' hx' hrate hn0 hB hY hclear
  let x := multiCoord (!f.loc) z (orient d (Q n w))
  let X := √(n : ℝ) • x
  let Y := optimizer ht hr f (central s d q n w)
  let y := (√(n : ℝ))⁻¹ • Y
  have hX : X ∈ cone z.2.1 z.2.2 f :=
    multiCoord_mem (orient_domain d hq) ht0 ⟨orient_domain d hF.1.1,hF.1.2⟩ hf n
  have hY' := (optimizer_spec ht hr f (central s d q n w)).1
  obtain ⟨hkx,hky,hdx,hdy,hd,hg,⟨u,hu,hsum⟩,hcmp⟩ := hn' hB Y hY' hY
  let b := shift z (orient d (B n w))
  have hshift : |(n : ℝ) ^ z.2.1 * -(z.2.1 * b)| ≤ R := by
    rw [mul_neg, abs_neg, mul_left_comm, abs_mul, abs_of_pos ht0]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans hB
  have hYn : |‖Y‖| ≤ R := by rw [abs_of_nonneg (norm_nonneg _)]; exact hY
  obtain ⟨_, hbδ, hyδ, hbk⟩ := hrate _ _ hshift hYn
  have hs := sqrt_pos.mpr (Nat.cast_pos.mpr hn0 : (0 : ℝ) < n)
  have heq : √(n : ℝ) • y = Y := smul_inv_smul₀ hs.ne' _
  have hyn : ‖y‖ = ‖Y‖ / √(n : ℝ) := by
    simp [y,norm_smul,abs_of_pos hs,div_eq_inv_mul]
  have hyδ' : ‖y‖ ≤ δ := by rw [hyn]; exact (le_abs_self _).trans hyδ
  have hclear' := all_clear s d (b := b) hR hn0 hwi hclear
  have hfit' := hn _ b x y hm' hbδ hx' hyδ' hB (by rw [heq]; exact hY) hclear'
    hkx hky hdx hdy hd hg u hu hsum
  dsimp only at hfit'
  rw [heq, add_assoc (_ - _)] at hfit'
  have hgrowth' := hgrowth f (central s d q n w) X hX
  have hcost' := charge_cost (x := ‖x‖) hn0 hη h₁ h₂ hbk hYn
  have hxn : ‖X‖ = √(n : ℝ) * ‖x‖ := by simp [X, norm_smul, abs_of_pos hs]
  rw [← hyn, ← hxn] at hcost'
  exact (multi_cost hc hD (Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) (sq_nonneg _)
    hcmp hgrowth' hfit').trans hcost'

/-- Both orientations, with the three central entries interpreted as
log scale, fast shape and slow shape on the endpoint-preserving tangent. -/
theorem multi_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d f Q)
    (h : MultiBound (!f.loc) (fromSide s d) (orient d q)) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, multiError d (!f.loc) q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr f z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  obtain ⟨B,hfB,hpB,haB⟩ := pivot_reference s d (!f.loc) hq ht hr
  exact multi_limit_of_compare s d f ht hr hm hpB haB
    (multi_compare s d f hq ht hr hf hfit hfB h)

/-- A strongly consistent measurable selection with the joint limit. -/
theorem exists_multi_limit (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : f.loc = false → f.scale = true ∧ f.fast = true)
    (h : MultiBound (!f.loc) (fromSide s d) (orient d q)) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ multiRegion d f q ∧
        IsMaxOn (extendedTotal (observed s hq) logE n w)
          (domain ∩ multiRegion d f q) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun n w ↦
        (scaledShift d q M.estimate n w, multiError d (!f.loc) q M.estimate n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        optimizer ht hr f z.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  obtain ⟨M,hM⟩ := Strong.selection hq (observed s hq)
    (multiRegion_closed d f q) (multiRegion_self d f q)
  refine ⟨M, hM, multi_limit s d f hq ht hr hf (fun n ↦
    (M.measurable_estimate n).aemeasurable) ?_ h⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLMixed
